#!/usr/bin/env python3
"""Collecte séquentielle avant/après AndExists, sans profilage."""
import argparse
from datetime import datetime, timezone
import json
import os
from pathlib import Path
import platform
import re
import signal
import statistics
import subprocess
import tempfile
from html import escape

import material_benchmark


def measure(command, monitor, timeout, memory_mib):
    env = dict(os.environ, ROBDD_C68_AND_CACHE_LIMIT='500000', ROBDD_C68_ANDEXISTS_CACHE_LIMIT='500000')
    env.pop('ROBDD_PROFILE', None)
    with tempfile.TemporaryFile() as out, tempfile.TemporaryFile() as err:
        process = subprocess.Popen([str(Path(monitor).resolve()), '--exec', str(timeout), str(memory_mib*1024**2),
                                    str(out.fileno()), str(err.fileno()), *command], env=env,
                                   pass_fds=(out.fileno(), err.fileno()), stdout=subprocess.PIPE,
                                   stderr=subprocess.PIPE, text=True, start_new_session=True)
        try:
            report, error = process.communicate(timeout=timeout+15)
        except BaseException:
            try:
                os.killpg(process.pid, signal.SIGKILL)
            except ProcessLookupError:
                pass
            process.communicate()
            raise
        if process.returncode:
            raise RuntimeError(error)
        code, expired, rss, seconds = report.split()
        out.seek(0); err.seek(0)
        stdout, stderr = out.read().decode(), err.read().decode(errors='replace')
    if int(code) or int(expired):
        raise RuntimeError(f'Echec {command}: {report}\n{stderr}')
    return dict(seconds=float(seconds), peak_rss_kib=int(rss)), stdout


def render(data, output):
    keys = ('material', 'c68', 'c68-noalloc')
    colors = ('#64748b', '#2563eb')
    rows = []
    for key in keys:
        values = []
        for phase in ('before', 'after'):
            runs = data['phases'][phase]['runs']
            samples = [r for r in runs if r['workload'] == key]
            values.append((statistics.median(r['seconds'] for r in samples),
                           statistics.median(r['peak_rss_kib'] for r in samples)/1024))
        rows.append((key, values))
    maximum = max(v[0] for _, values in rows for v in values)
    parts = ['<svg xmlns="http://www.w3.org/2000/svg" width="1200" height="400" role="img" aria-labelledby="title">',
             '<title id="title">AndExists : comparaison avant/après</title>',
             '<rect width="100%" height="100%" fill="#f8fafc"/><g font-family="sans-serif" fill="#0f172a">',
             '<text x="24" y="36" font-size="24">AndExists · temps médian et pic RSS médian</text>',
             '<text x="24" y="64" font-size="14">Gris : AND puis quantification · Bleu : AndExists · processus neufs, sans profilage</text>']
    for i, (key, values) in enumerate(rows):
        y = 100+i*88
        label = '11 matériels, 3 pièces · C68' if key == 'material' else 'Puissance 4 5×4 · '+key
        parts.append(f'<text x="24" y="{y+20}" font-size="16">{escape(label)}</text>')
        for j, (seconds, rss) in enumerate(values):
            width = 540*seconds/maximum
            parts += [f'<rect x="305" y="{y+j*30}" width="{width:.2f}" height="24" fill="{colors[j]}"/>',
                      f'<text x="{315+width:.2f}" y="{y+j*30+18}" font-size="14">{seconds:.3f} s · {rss:.1f} Mio</text>']
    parts += ['</g></svg>']
    Path(output).write_text('\n'.join(parts)+'\n')


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--phase', choices=('before','after'), required=True)
    parser.add_argument('--material-worker', required=True)
    parser.add_argument('--main', required=True)
    parser.add_argument('--monitor', required=True)
    parser.add_argument('--output', default='bench/and_exists_comparison.json')
    parser.add_argument('--reference', default='bench/material_reference.json')
    parser.add_argument('--samples', type=int, default=3)
    parser.add_argument('--timeout', type=int, default=1200)
    parser.add_argument('--memory-mib', type=int, default=8192)
    args = parser.parse_args()
    if min(args.samples,args.timeout,args.memory_mib)<1:
        parser.error('Les limites et le nombre de mesures doivent être positifs')
    output = Path(args.output)
    data = json.loads(output.read_text()) if output.exists() else {'metadata': {
        'platform': platform.platform(), 'profiling': False, 'and_cache_limit':500000,
        'and_exists_cache_limit':500000}, 'phases':{}}
    reference = json.loads(Path(args.reference).read_text())
    phase = {'date_utc':datetime.now(timezone.utc).isoformat(), 'samples_requested':args.samples,
             'timeout_seconds':args.timeout, 'memory_limit_mib':args.memory_mib, 'runs':[]}
    data['phases'][args.phase] = phase
    for sample in range(args.samples):
        for workload in ('material','c68','c68-noalloc'):
            print(f'{args.phase} {sample+1}/{args.samples} {workload}…',flush=True)
            command = ([str(Path(args.material_worker).resolve()),'--max-pieces','3','--variable-order','interleaved']
                       if workload=='material' else [str(Path(args.main).resolve()), '--width','5','--height','4',
                           '--align','4','--gravity','--implementation',workload,'--c-stats'])
            result, stdout = measure(command,args.monitor,args.timeout,args.memory_mib)
            result.update(workload=workload,sample=sample+1)
            if workload=='material':
                rows = [json.loads(line) for line in stdout.splitlines() if line.strip()]
                material_benchmark.validate(rows,reference,3)
                result['results'] = rows
                signature = {r['name']:(r['white'],r['black'],r['iterations']) for r in rows}
            else:
                # Compare every layer and the final classifications, not just the winner.
                result['layers'] = [list(map(int,line.split())) for line in stdout.splitlines()
                                    if re.fullmatch(r'\s*\d+(?:\s+\d+){4}\s*',line)]
                if not result['layers']:
                    raise ValueError('Couches Puissance 4 absentes')
                result['classification'] = next(line for line in stdout.splitlines() if line.startswith('NEGAMAX '))
                result['winner'] = next(line for line in stdout.splitlines() if line.startswith('Résultat depuis'))
                for prefix, name in (('BENCH_C68_CACHE ','and_cache'),('BENCH_C68_ANDEXISTS_CACHE ','and_exists_cache')):
                    line = next((s for s in stdout.splitlines() if s.startswith(prefix)),None)
                    result[name] = json.loads(line[len(prefix):]) if line else None
                signature = (result['layers'],result['classification'],result['winner'])
            # All samples/phases must classify exactly the same positions.
            previous = [r for p in data['phases'].values() for r in p['runs'] if r['workload']==workload]
            if previous:
                r = previous[0]
                old = ({r['name']:(r['white'],r['black'],r['iterations']) for r in r['results']}
                       if workload=='material' else (r['layers'],r['classification'],r['winner']))
                if signature != old:
                    raise ValueError('Les résultats avant/après diffèrent')
            phase['runs'].append(result)
            output.write_text(json.dumps(data,ensure_ascii=False,indent=2)+'\n')
            print(f"  {result['seconds']:.3f} s, {result['peak_rss_kib']/1024:.1f} Mio",flush=True)
    if all(p in data['phases'] for p in ('before','after')):
        render(data,output.with_suffix('.svg'))


if __name__=='__main__':
    main()
