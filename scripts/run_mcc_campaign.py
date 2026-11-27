#!/usr/bin/env python3
"""Build and run a local MCC campaign from the current checkout."""

import argparse
from datetime import datetime, timezone
import math
import os
from pathlib import Path
import shutil
import subprocess
import sys

PROJECT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(PROJECT / 'analysis_mcc'))
from run_auto_strategy_campaign import duration, physical_cpu_slot, pinned_converters, read

CONVERTERS = {
    'MCC_SPOT': '/tmp/mcc-deps/spot/bin/ltl2tgba',
    'MCC_UNFOLDER': '/tmp/mcc-deps/mcc-unfold',
}
DIAGNOSTICS = (
    'MCC_PROFILE_BFS', 'MCC_PROFILE_EVENTS', 'MCC_PROFILE_IMAGE_CACHE',
    'MCC_PROFILE_LTL', 'MCC_PROFILE_LIVE_ROOTS', 'MCC_LTL_ACCEPTING_SINK',
    'MCC_LTL_GUARDED_PRE', 'MCC_C68MT_EARLY_GC', 'MCC_C68MT_OCAML_GC',
    'MCC_C68MT_NATIVE_LIMIT', 'ROBDD_C68MT_METRICS',
)


def time_limit(name, default):
    seconds = duration(os.environ.get(name, default))
    if not math.isfinite(seconds) or seconds <= 0:
        raise ValueError(f'{name} must be a finite positive duration.')
    return seconds


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--hours', required=True, type=float, help='total campaign budget in hours')
    args = parser.parse_args()
    budget = args.hours * 3600
    if not math.isfinite(budget) or budget <= 0:
        parser.error('--hours must be finite and positive')
    os.chdir(PROJECT)
    timeout = time_limit('MCC_TRIAL_TIMEOUT', '240s')
    physical_cpu_slot()
    if shutil.which('systemd-run') is None:
        raise ValueError('Running the campaign requires a systemd user session.')

    commands = pinned_converters(read('data_mcc/converters.json'), os.environ,
                                 local_paths=CONVERTERS)
    spot_lib = str(Path(commands['MCC_SPOT']).parent.parent / 'lib')
    library_path = os.pathsep.join(filter(None, (spot_lib, os.environ.get('LD_LIBRARY_PATH'))))

    edition = read('data_mcc/catalogue.json')['edition']
    if not Path(f'data_mcc/corpus/{edition}/receipt.json').is_file():
        subprocess.run([sys.executable, 'scripts/mcc_data.py', 'fetch', '--edition', str(edition)],
                       check=True)

    build = ['dune', 'build', '--build-dir=_build', 'bin/mcc.exe']
    if shutil.which('dune') is None:
        build = ['opam', 'exec', '--', *build]
    subprocess.run(build, check=True)

    commit = subprocess.check_output(['git', 'rev-parse', 'HEAD'], text=True).strip()
    dirty = bool(subprocess.check_output(['git', 'status', '--porcelain'], text=True))
    timestamp = datetime.now(timezone.utc).strftime('%Y%m%dT%H%M%S%fZ')
    name = f'mcc-{timestamp}-{commit}' + ('-dirty' if dirty else '')
    directory = Path('data_mcc/runs') / name
    directory.mkdir(parents=True, exist_ok=False)
    print(f'MCC campaign: {directory}', flush=True)
    print(f'Report: {directory / "summary.json"}', flush=True)

    subprocess.run([
        'systemd-run', '--user', '--wait', '--pipe', '--collect', f'--unit={name}',
        f'--working-directory={PROJECT}', '--property=Delegate=memory',
        '--property=DelegateSubgroup=supervisor', '--property=MemoryMax=17G',
        '--property=MemorySwapMax=0',
        '--property=UnsetEnvironment=' + ' '.join(DIAGNOSTICS),
        *(f'--setenv={key}={value}' for key, value in commands.items()),
        f'--setenv=LD_LIBRARY_PATH={library_path}',
        sys.executable, 'analysis_mcc/run_auto_strategy_campaign.py',
        '--directory', str(directory), '--single-slot', '--prioritize-failures',
        '--budget', str(budget), '--trial-timeout', str(timeout),
    ], check=True)


if __name__ == '__main__':
    try:
        main()
    except (ValueError, OSError, subprocess.CalledProcessError) as error:
        raise SystemExit(f'MCC: {error}') from error
