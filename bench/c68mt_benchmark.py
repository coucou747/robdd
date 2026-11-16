#!/usr/bin/env python3
"""Sequential, bounded C68/C68MT comparisons. Results are saved after each run.

Build with `dune build @all`, then run for example:
  python3 bench/c68mt_benchmark.py --output /tmp/c68mt.json
  python3 bench/c68mt_benchmark.py --workloads KQvK KRvK KBNvK connect4 \
      --timeout 45 --repeats 1 --output /tmp/c68mt-games.json
"""
import argparse
import json
import os
from pathlib import Path
import platform
import re
import signal
import subprocess
import tempfile
import time

NATIVE_WORKLOADS = ('and', 'multi_and', 'and_exists', 'count', 'rename')


def connect4_signature(lines):
    """Compare every ply (including 10+) and the initial-board outcome."""
    layers=[list(map(int,line.split())) for line in lines
            if re.fullmatch(r'\s*\d+(?:\s+\d+){4}\s*',line)]
    negamax=[line.strip() for line in lines if line.startswith('NEGAMAX ')]
    initial=[line.strip() for line in lines if line.startswith('Résultat depuis la position initiale ')]
    if not layers or len(negamax)!=1 or len(initial)!=1:return None
    if sorted(row[0] for row in layers)!=list(range(max(row[0] for row in layers)+1)):return None
    return dict(layers=layers,negamax=negamax[0],initial_result=initial[0])


def run_one(monitor, command, timeout, memory_mib):
    with tempfile.TemporaryFile() as out, tempfile.TemporaryFile() as err:
        process = subprocess.Popen(
            [str(monitor), '--exec-cpu', str(timeout), str(memory_mib * 1024**2),
             str(out.fileno()), str(err.fileno()), *map(str, command)],
            stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True,
            pass_fds=(out.fileno(), err.fileno()), start_new_session=True)
        try:
            report, error = process.communicate(timeout=timeout + 10)
        except BaseException:
            os.killpg(process.pid, signal.SIGKILL)
            process.communicate()
            raise
        if process.returncode:
            raise RuntimeError(error)
        code, expired, rss, wall, cpu = report.split()
        out.seek(0); stdout = out.read().decode(errors='replace')
        err.seek(0); stderr = err.read().decode(errors='replace')
        result = dict(status='timeout' if int(expired) else 'ok' if int(code) == 0 else 'error',
                      exit_code=int(code), wall_seconds=float(wall), cpu_seconds=float(cpu),
                      peak_rss_kib=int(rss), command=list(map(str, command)))
        if result['status'] == 'error' and any(marker in stderr.lower() for marker in ('out of memory', 'out_of_memory', 'cannot allocate memory')):
            result['status'] = 'memory'
        if result['status'] != 'ok':
            result.update(stdout=stdout[-4000:], stderr=stderr[-4000:])
            return result
        lines = stdout.splitlines()
        for line in lines:
            if line.startswith('BENCH_METRICS '):
                result['metrics_raw'] = json.loads(line.split(' ', 1)[1])
            if line.startswith('BENCH_CPU_PROFILE '):
                result['cpu_profile_raw'] = json.loads(line.split(' ', 1)[1])
            if line.startswith('BENCH_NATIVE_PROFILE '):
                result['native_profile'] = json.loads(line.split(' ', 1)[1])
            if line.startswith('BENCH_EXTERNAL_CALLS '):
                result['external_calls'] = int(line.split()[1])
            if line.startswith('BENCH_C68MT_STATS '):
                result['engine'] = json.loads(line.split(' ', 1)[1])
        json_lines = [json.loads(line) for line in lines if line.startswith('{')]
        if json_lines and 'checksum' in json_lines[-1]:
            result['native'] = json_lines[-1]
            result['signature'] = json_lines[-1]['checksum']
        elif json_lines:
            result['signature'] = [{k: row[k] for k in ('name', 'white', 'black', 'iterations') if k in row}
                                   for row in json_lines]
        elif any(line.startswith('Couches (affichées') for line in lines):
            result['signature']=connect4_signature(lines)
            if result['signature'] is None:result.update(status='unverified',stdout=stdout[-4000:])
        else:
            result['signature'] = [line for line in lines if
                                   line.startswith(('BENCH_COUNTS ', 'BENCH_LAYER ', 'BENCH_COMPLETE ',
                                                    'NEGAMAX ', 'Pli =', '    '))]
            if not result['signature']:
                result.update(status='unverified', stdout=stdout[-4000:])
        return result


def command(args, workload, workers):
    build = args.build.resolve()
    backend = 'c68' if workers == 0 else 'c68mt'
    config = [] if not workers else ['--workers', str(workers), '--segments', str(args.segments)]
    if workload in NATIVE_WORKLOADS:
        exe = 'c68_native_reference.exe' if not workers else 'c68mt_native.exe'
        return [build / 'bench' / exe, str(max(1, workers)), str(args.width), str(args.depth),
                str(NATIVE_WORKLOADS.index(workload)), str(args.segments), str(args.operands)]
    if workload == 'KQvK':
        return [build / 'bench/material_worker.exe', '--implementation', backend, '--material', 'KQvK', *config]
    if workload == 'KRvK':
        return [build / 'bench/king_rook_worker.exe', backend, *config]
    if workload == 'KBNvK':
        horizon = [] if args.full else ['--max-plies', str(args.max_plies)]
        return [build / 'bench/king_bishop_knight_worker.exe', backend, *config, *horizon]
    return [build / 'bin/main.exe', '--implementation', backend, '--width', '6', '--height', '5',
            '--align', '4', '--gravity', *config]


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--build', type=Path, default=Path('_build/default'))
    parser.add_argument('--output', type=Path, required=True)
    parser.add_argument('--workers', nargs='+', type=int, help='Default: 4/8/16 for games, 1/2/4/8/16 for native cases')
    parser.add_argument('--workloads', nargs='+', choices=[*NATIVE_WORKLOADS, 'KQvK', 'KRvK', 'KBNvK', 'connect4'],
                        default=['and', 'multi_and', 'and_exists'])
    parser.add_argument('--repeats', type=int, default=3)
    parser.add_argument('--timeout', type=float, help='Seconds per process (default: 45 for games, 30 for native cases)')
    parser.add_argument('--memory-mib', type=int, default=4096)
    parser.add_argument('--segments', type=int, default=256)
    parser.add_argument('--width', type=int, default=256)
    parser.add_argument('--depth', type=int, default=28)
    parser.add_argument('--operands', type=int, default=4)
    parser.add_argument('--max-plies', type=int, default=5)
    parser.add_argument('--full', action='store_true')
    args = parser.parse_args()
    games_only = all(w in ('KQvK', 'KRvK', 'KBNvK', 'connect4') for w in args.workloads)
    if args.workers is None:
        args.workers = [4, 8, 16] if games_only else [1, 2, 4, 8, 16]
    if args.timeout is None:
        args.timeout = 45 if games_only else 30
    if args.operands <= 0 or args.operands > 1024 or args.timeout <= 0 or args.repeats <= 0 or args.memory_mib <= 0 or any(w <= 0 for w in args.workers):
        parser.error('positive limits and worker counts required')
    cpu_name = platform.processor()
    if Path('/proc/cpuinfo').exists():
        cpu_name = next((line.split(':', 1)[1].strip() for line in Path('/proc/cpuinfo').read_text().splitlines()
                         if line.startswith('model name')), cpu_name)
    data = dict(metadata=dict(platform=platform.platform(), cpu=cpu_name, cpus=os.cpu_count(),
                              affinity=sorted(os.sched_getaffinity(0)) if hasattr(os, 'sched_getaffinity') else None,
                              timeout=args.timeout, memory_mib=args.memory_mib, segments=args.segments, workers=args.workers,
                              repeats=args.repeats, width=args.width, depth=args.depth, operands=args.operands,
                              max_plies=None if args.full else args.max_plies,
                              native_timing='apply_seconds measures 8 operations excluding validation; seconds includes validation and diagnostic snapshots, excludes construction; apply_worker_details covers only count/rename operations',
                              dispatch_policy='multi: nonempty batches, >=2 operands per partition, singleton direct, single pool task for final reduction, per-worker notifications; AND/AndExists: var > 30',
                              engine='adapted C68; value=16 bytes; C68 node=40 bytes; C68MT node=32 bytes',
                              recorded_at=time.strftime('%Y-%m-%dT%H:%M:%SZ', time.gmtime())), results=[])
    references = {}
    monitor = args.build.resolve() / 'bench/rss_monitor.exe'
    for workload in args.workloads:
        for repeat in range(args.repeats):
            for workers in [0, *args.workers]:
                result = run_one(monitor, command(args, workload, workers), args.timeout, args.memory_mib)
                result.update(workload=workload, workers=workers, repeat=repeat,
                              backend='c68mt' if workers else 'c68')
                if result['status'] == 'ok':
                    expected = references.setdefault(workload, result['signature'])
                    if result['signature'] != expected:
                        result['status'] = 'mismatch'
                data['results'].append(result)
                args.output.parent.mkdir(parents=True, exist_ok=True)
                args.output.write_text(json.dumps(data, indent=2) + '\n')
                print(f"{workload} {result['backend']} workers={workers}: {result['status']} "
                      f"{result['wall_seconds']:.3f}s CPU={result['cpu_seconds']:.3f}s RSS={result['peak_rss_kib']}KiB", flush=True)
    if any(row['status'] in ('mismatch', 'error', 'unverified') for row in data['results']):
        raise SystemExit(1)


if __name__ == '__main__':
    main()
