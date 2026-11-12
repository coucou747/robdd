#!/usr/bin/env python3
"""Qualifie les défauts des modèles spécialisés, après le benchmark matériel."""
import argparse
import json
import os
from pathlib import Path
import signal
import subprocess
import tempfile


def trial(args, model, strategy):
    command = [str(Path(args.worker).resolve()), '--model', model, '--canonicalization', strategy]
    env = dict(os.environ, ROBDD_C68_AND_CACHE_LIMIT='500000', ROBDD_C68_ANDEXISTS_CACHE_LIMIT='500000')
    env.pop('ROBDD_PROFILE', None)
    with tempfile.TemporaryFile() as out, tempfile.NamedTemporaryFile(prefix=f'canonical-special-{model}-{strategy}-', suffix='.log') as err:
        process = subprocess.Popen([str(Path(args.monitor).resolve()), '--exec', str(args.timeout),
                                    str(args.memory_mib * 1024**2), str(out.fileno()), str(err.fileno()), *command],
                                   pass_fds=(out.fileno(), err.fileno()), stdout=subprocess.PIPE,
                                   stderr=subprocess.PIPE, text=True, env=env, start_new_session=True)
        try:
            report, error = process.communicate(timeout=args.timeout + 15)
        except BaseException:
            try: os.killpg(process.pid, signal.SIGKILL)
            except ProcessLookupError: pass
            process.communicate()
            raise
        if process.returncode: raise RuntimeError(error)
        code, expired, rss, seconds = report.split()
        out.seek(0); err.seek(0)
        stdout = out.read().decode(); stderr = err.read().decode(errors='replace')
    return dict(model=model, strategy=strategy, status='timeout' if int(expired) else 'ok' if int(code)==0 else 'error',
                seconds=float(seconds), peak_rss_kib=int(rss), exit_code=int(code), stdout=stdout, stderr=stderr)


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument('--comparison', default='bench/canonical-chess.json')
    p.add_argument('--worker', default='_build/default/bench/canonical_special_worker.exe')
    p.add_argument('--monitor', default='_build/default/bench/rss_monitor.exe')
    p.add_argument('--output', default='bench/canonical-specialized.json')
    p.add_argument('--timeout', type=int, default=600)
    p.add_argument('--memory-mib', type=int, default=8192)
    args = p.parse_args()
    comparison = json.loads(Path(args.comparison).read_text())
    candidates = sorted((k for k in ('transition','project','filter') if comparison['summary'][k]['qualified']),
                        key=lambda k:(comparison['summary'][k]['median_seconds'],comparison['summary'][k]['median_peak_rss_kib']))
    data = dict(timeout_seconds=args.timeout, memory_limit_mib=args.memory_mib,
                candidates=candidates, selected_defaults={}, runs=[])
    for model in ('rook','kbn'):
        # La référence exhaustive est contrôlée même si aucun quotient n'est qualifié.
        for strategy in ['none', *candidates]:
            print(f'{model} {strategy}…', flush=True)
            r = trial(args, model, strategy)
            data['runs'].append(r)
            print(f"  {r['status']} {r['seconds']:.3f} s", flush=True)
            if strategy != 'none' and r['status']=='ok':
                data['selected_defaults'][model]=strategy
            Path(args.output).write_text(json.dumps(data, ensure_ascii=False, indent=2)+'\n')
            if model in data['selected_defaults']: break
        data['selected_defaults'].setdefault(model,'none')
        Path(args.output).write_text(json.dumps(data, ensure_ascii=False, indent=2)+'\n')

if __name__=='__main__': main()
