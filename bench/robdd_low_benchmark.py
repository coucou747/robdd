#!/usr/bin/env python3
"""Compare two builds of robdd_low_worker.exe using identical inputs."""

import argparse
from collections import defaultdict
import csv
import json
import os
from pathlib import Path
import statistics
import subprocess


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('before', type=Path)
    parser.add_argument('after', type=Path)
    parser.add_argument('--samples', type=int, default=7)
    parser.add_argument('--iterations', type=int, default=24000)
    parser.add_argument('--cpu', type=int)
    args = parser.parse_args()
    if args.samples < 1 or args.iterations < 1:
        parser.error('samples and iterations must be positive')
    allowed = os.sched_getaffinity(0)
    cpu = min(allowed) if args.cpu is None else args.cpu
    if cpu not in allowed:
        parser.error('CPU outside the allowed affinity')
    os.sched_setaffinity(0, {cpu})
    environment = {**os.environ, 'ROBDD_C68MT_METRICS': '0'}
    paths = {'before': args.before.resolve(), 'after': args.after.resolve()}
    results = defaultdict(lambda: defaultdict(list))
    for engine in ('table', 'c68mt'):
        for sample in range(args.samples):
            phases = ('before', 'after') if sample % 2 == 0 else ('after', 'before')
            for phase in phases:
                output = subprocess.check_output(
                    [str(paths[phase]), engine, str(args.iterations)],
                    env=environment, text=True, timeout=180)
                for operation, workload, mode, elapsed in csv.reader(output.splitlines()):
                    results[engine, operation, workload, mode][phase].append(float(elapsed))
    rows = []
    for (engine, operation, workload, mode), runs in results.items():
        before, after = (statistics.median(runs[phase]) for phase in ('before', 'after'))
        rows.append(dict(engine=engine, operation=operation, workload=workload, mode=mode,
                         samples_ns=runs, before_ns=before, after_ns=after, speedup=before / after))
    print(json.dumps(dict(cpu=cpu, samples=args.samples, iterations=args.iterations, rows=rows), indent=2))


if __name__ == '__main__':
    main()
