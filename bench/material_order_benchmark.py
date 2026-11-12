#!/usr/bin/env python3
"""Compare les copies courantes/suivantes entrelacées ou séparées sur C68."""
import argparse
from datetime import datetime, timezone
from html import escape
import json
import os
from pathlib import Path
import platform
import statistics
import signal
import subprocess
import tempfile

import material_benchmark as material

ORDERS = ('interleaved', 'separated')
LABELS = {'interleaved': 'Entrelacé (actuel)', 'separated': 'Échiquiers séparés'}


def run_one(worker, monitor, order, timeout, memory_mib, cache_limit, reference):
    env = dict(os.environ, ROBDD_C68_AND_CACHE_LIMIT=str(cache_limit))
    env.pop('ROBDD_PROFILE', None)
    with tempfile.TemporaryFile() as out, tempfile.NamedTemporaryFile(prefix=f"material-order-{order}-", suffix=".log") as err:
        command = [str(Path(monitor).resolve()), '--exec', str(timeout), str(memory_mib * 1024**2),
                   str(out.fileno()), str(err.fileno()), str(Path(worker).resolve()),
                   '--max-pieces', '3', '--variable-order', order, '--canonicalization', 'none', '--copies', '2']
        process = subprocess.Popen(command, env=env, pass_fds=(out.fileno(), err.fileno()),
                                   stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True,
                                   start_new_session=True)
        try:
            report, monitor_error = process.communicate(timeout=timeout + 15)
        except BaseException:
            try:
                os.killpg(process.pid, signal.SIGKILL)
            except ProcessLookupError:
                pass
            process.communicate()
            raise
        if process.returncode != 0:
            raise RuntimeError(f'Échec du superviseur RSS : {monitor_error.strip()}')
        code, timed_out, rss, seconds = report.split()
        out.seek(0)
        err.seek(0)
        rows = [json.loads(line) for line in out.read().decode().splitlines() if line.strip()]
        stderr = err.read().decode(errors='replace')
    status = 'timeout' if int(timed_out) else 'ok' if int(code) == 0 else 'error'
    if status == 'error' and any(s in stderr.lower() for s in ('out_of_memory', 'out of memory', 'allocation failure')):
        status = 'memory'
    if status == 'ok':
        material.validate(rows, reference, 3)
    return {'order': order, 'status': status, 'seconds': float(seconds),
            'peak_rss_kib': int(rss), 'exit_code': int(code), 'results': rows,
            'stderr': stderr[-4000:] if status != 'ok' else None}


def summarize(runs):
    summary = {}
    for order in ORDERS:
        selected = [r for r in runs if r['order'] == order]
        good = [r for r in selected if r['status'] == 'ok']
        summary[order] = {'completed': len(good), 'attempted': len(selected)}
        if good:
            summary[order].update(
                median_seconds=statistics.median(r['seconds'] for r in good),
                min_seconds=min(r['seconds'] for r in good), max_seconds=max(r['seconds'] for r in good),
                median_peak_rss_kib=statistics.median(r['peak_rss_kib'] for r in good))
        verified = [r for r in selected if r.get('counts_verified', r['status'] == 'ok')]
        names = list(dict.fromkeys(row['name'] for r in verified for row in r['results']))
        summary[order]['materials'] = {
            name: statistics.median(row['generation_seconds'] for r in verified for row in r['results']
                                    if row['name'] == name) for name in names}
    return summary


def render(data, output):
    summary = data['summary']
    names = list(dict.fromkeys(row['name'] for r in data['runs'] for row in r['results']))
    height = 230 + 55 * len(names)
    maximum = max((s for v in summary.values() for s in v.get('materials', {}).values()), default=1) or 1
    parts = [f'<svg xmlns="http://www.w3.org/2000/svg" width="1200" height="{height}" role="img" aria-labelledby="title">',
             '<title id="title">Ordre des variables — finales jusqu’à trois pièces, C68</title>',
             '<rect width="100%" height="100%" fill="#f8fafc"/>',
             '<g font-family="sans-serif" fill="#0f172a">',
             '<text x="24" y="35" font-size="24">C68 · 3 pièces · ordre des deux échiquiers</text>',
             '<text x="24" y="60" font-size="13">Processus neufs, 11 matériels, comptes de référence vérifiés ; temps médians de génération par matériel.</text>']
    for j, order in enumerate(ORDERS):
        s = summary[order]
        color = ('#2563eb', '#ea580c')[j]
        detail = (f"{s['median_seconds']:.3f} s au total · {s['median_peak_rss_kib']/1024:.1f} Mio · {s['completed']} essais"
                  if s['completed'] else "non terminé · " + next(
                      f"{r['status']} après {r['seconds']:.1f} s · {r['peak_rss_kib']/1024:.1f} Mio"
                      for r in data['runs'] if r['order'] == order))
        parts.append(f'<text x="24" y="{90+j*24}" fill="{color}" font-size="15">{LABELS[order]} : {escape(detail)}</text>')
    for i, name in enumerate(names):
        y = 150 + 55 * i
        parts.append(f'<text x="24" y="{y+22}" font-size="16">{escape(name)}</text>')
        for j, order in enumerate(ORDERS):
            value = summary[order].get('materials', {}).get(name)
            if value is None:
                continue
            width = 820 * value / maximum
            color = ('#2563eb', '#ea580c')[j]
            parts += [f'<rect x="145" y="{y+j*22}" width="{width:.2f}" height="18" fill="{color}"/>',
                      f'<text x="{155+width:.2f}" y="{y+j*22+14}" font-size="13">{value:.3f} s</text>']
    parts += [f'<text x="24" y="{height-25}" font-size="12">Barres : matériels terminés et comptes vérifiés. Un essai interrompu ne fournit pas de temps total complet.</text>', '</g></svg>']
    Path(output).write_text('\n'.join(parts) + '\n')


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('worker')
    parser.add_argument('monitor')
    parser.add_argument('output')
    parser.add_argument('--svg')
    parser.add_argument('--reference', required=True)
    parser.add_argument('--samples', type=int, default=3)
    parser.add_argument('--timeout', type=int, default=600)
    parser.add_argument('--memory-mib', type=int, default=8192)
    parser.add_argument('--cache-limit', type=int, default=500000)
    args = parser.parse_args()
    if min(args.samples, args.timeout, args.memory_mib, args.cache_limit) < 1:
        parser.error('Les limites et le nombre de mesures doivent être positifs')
    reference = json.loads(Path(args.reference).read_text())
    data = {'metadata': {'date_utc': datetime.now(timezone.utc).isoformat(timespec='seconds'),
                         'platform': platform.platform(), 'backend': 'c68', 'max_pieces': 3, 'canonicalization': 'none', 'copies': 2,
                         'cache_limit_per_generation': args.cache_limit, 'profiling': False,
                         'samples_requested': args.samples, 'timeout_seconds': args.timeout,
                         'memory_limit_mib': args.memory_mib,
                         'orders': {'interleaved': '(bit0,current), (bit0,next), (bit1,current), (bit1,next), …',
                                    'separated': '(bit0,current), (bit1,current), …, (bit0,next), (bit1,next), …'}},
            'runs': []}
    failed = set()
    expected = None
    for sample in range(args.samples):
        for order in ORDERS if sample % 2 == 0 else reversed(ORDERS):
            if order in failed:
                continue
            print(f'{order}, essai {sample+1}…', flush=True)
            run = run_one(args.worker, args.monitor, order, args.timeout, args.memory_mib, args.cache_limit, reference)
            counts = {r['name']: (r['white'], r['black'], r['iterations']) for r in run['results']}
            if len(counts) != len(run['results']):
                raise ValueError('Matériels répétés')
            if run['status'] != 'ok':
                failed.add(order)
                if expected is not None:
                    if any(name not in expected or value != expected[name] for name, value in counts.items()):
                        raise ValueError('Les comptes partiels ne correspondent pas à la référence')
                    run['counts_verified'] = True
            else:
                if expected is None:
                    expected = counts
                elif counts != expected:
                    raise ValueError('Les ordres ne donnent pas les mêmes comptes ou itérations')
                run['counts_verified'] = True
            data['runs'].append(run)
            data['summary'] = summarize(data['runs'])
            Path(args.output).write_text(json.dumps(data, ensure_ascii=False, indent=2) + '\n')
            print(f"  {run['status']} : {run['seconds']:.3f} s, {run['peak_rss_kib']/1024:.1f} Mio, {len(run['results'])}/11 matériels", flush=True)
    render(data, args.svg or str(Path(args.output).with_suffix('.svg')))


if __name__ == '__main__':
    main()
