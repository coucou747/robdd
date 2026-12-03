#!/usr/bin/env python3
import argparse
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import time

from mcc_reference import STATE_FIELDS, partial_answers


def render(result, exam):
    status = result.get('status')
    if status == 'UNSUPPORTED':
        return ['DO_NOT_COMPETE']
    partial = result.get('partial', False)
    if status != 'SOLVED' and not partial:
        return ['CANNOT_COMPUTE']
    values = result.get('result', {})
    config = values.get('auto_strategy', {}).get('options', result.get('config', {}))
    symbolic = config.get('strategy') != 'explicit' and values.get('implementation') != 'initial_marking'
    parallel = symbolic and config.get('workers', 1) > 1 and values.get('implementation') != 'table'
    tech = ('DECISION_DIAGRAMS' if symbolic else 'EXPLICIT')+' '+(
        'PARALLEL_PROCESSING' if parallel else 'SEQUENTIAL_PROCESSING')
    if exam == 'StateSpace':
        return [f'STATE_SPACE {key.upper()} {values.get(key) if values.get(key) is not None else -1} TECHNIQUES {tech}'
                for key in STATE_FIELDS if not partial or values.get(key) is not None]
    verdicts = values.get('verdicts', {})
    if exam == 'ReachabilityDeadlock' and 'deadlock' in verdicts:
        verdicts = {'ReachabilityDeadlock': verdicts['deadlock']}
    return [f'FORMULA {name} {("TRUE" if value else "FALSE") if isinstance(value, bool) else value} TECHNIQUES {tech}'
            for name, value in verdicts.items() if value is not None]


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument('--repository', required=True)
    args = parser.parse_args()
    repository = Path(args.repository).resolve()
    directory = Path.cwd()
    exam = os.environ.get('BK_EXAMINATION', 'StateSpace')
    executable = os.environ.get('MCC_EXECUTABLE', str(repository / '_build/default/bin/mcc.exe'))
    options = [str(directory / 'model.pnml'), '--exam', exam, '--timeout',
               os.environ.get('BK_TIME_CONFINEMENT', '30'), '--memory',
               str(int(os.environ.get('BK_MEMORY_CONFINEMENT', '16384'))) + 'MiB',
               '--workers', os.environ.get('MCC_WORKERS', '4')]
    properties = directory / (exam + '.xml')
    if properties.exists():
        options += ['--properties', str(properties)]
    if os.environ.get('MCC_BOUND'):
        options += ['--bound', os.environ['MCC_BOUND']]

    emitted = set()

    def publish(lines):
        for line in lines:
            key = tuple(line.split()[:2])
            if key not in emitted:
                print(line, flush=True)
                emitted.add(key)

    try:
        with tempfile.TemporaryDirectory(prefix='mcc-benchkit-') as scratch, tempfile.TemporaryFile() as output:
            run_dir = Path(scratch)
            command = [sys.executable, str(repository / 'scripts/mcc_run.py'), '--executable',
                       executable, '--run-dir', str(run_dir), '--', *options]
            with subprocess.Popen(command, cwd=repository, stdout=output) as child:
                while child.poll() is None:
                    snap = partial_answers(run_dir / 'partial-result.json', exam)
                    if snap:
                        publish(render(snap, exam))
                    time.sleep(0.1)
            output.seek(0)
            result = json.load(output)
            lines = render(result, exam)
            if result.get('status') == 'SOLVED' or result.get('partial') or not emitted:
                publish(lines or ['CANNOT_COMPUTE'])
            print(json.dumps(result), file=sys.stderr)
    except (OSError, ValueError, subprocess.SubprocessError) as error:
        if not emitted:
            publish(['CANNOT_COMPUTE'])
        print(str(error), file=sys.stderr)


if __name__ == '__main__':
    main()
