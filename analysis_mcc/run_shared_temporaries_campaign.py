#!/usr/bin/env python3
"""Run the matched MCC comparison of shared temporary variables."""

import argparse
from collections import Counter
import fcntl
import json
import os
from pathlib import Path
import shutil
import subprocess
import sys

from run_confirmations import PROJECT, safe_path, signature
from mcc_data import atomic, sha
from mcc_run import run
from mcc_sweep import BASELINE, cgroup_root, configure_group, remove_group

DATA = PROJECT / 'data_mcc'
PLAN = DATA / 'analysis/shared-temporaries/ab-v1.json'


def read_json(path):
    return json.loads(path.read_text())


def load_plan(plan_path=PLAN):
    plan = read_json(plan_path)
    campaign = plan['campaign']
    if Path(campaign).name != campaign or campaign in ('', '.', '..'):
        raise ValueError('Le nom de campagne doit être un nom de dossier simple.')
    if set(plan['binaries']) != {'before', 'after'}:
        raise ValueError('Le plan doit contenir les deux binaires de comparaison.')
    if sha(DATA / 'references.json') != plan['references_sha256']:
        raise ValueError('Le registre des références diffère du plan A/B.')
    catalogue = {entry['id']: entry for entry in read_json(DATA / 'catalogue.json')['instances']}
    references = {(ref['model_sha256'], ref.get('properties_sha256'), ref['exam'])
                  for ref in read_json(DATA / 'references.json')['references']}
    binaries = {}
    for role, binary in plan['binaries'].items():
        path = safe_path(PROJECT, binary['path'])
        if not os.access(path, os.X_OK) or sha(path) != binary['sha256']:
            raise ValueError(f"Binaire {role} manquant ou différent du plan : {path}")
        binaries[role] = path

    cases = []
    seen = set()
    for case in plan['cases']:
        instance, exam = case['instance'], case['exam']
        entry = catalogue[instance]
        model = safe_path(DATA, entry['model'])
        prop = next((prop for prop in entry['properties'] if Path(prop['path']).stem == exam), None)
        properties = safe_path(DATA, prop['path']) if prop else None
        if entry['kind'] != 'pt' or (instance, exam) in seen:
            raise ValueError(f"Couple P/T invalide ou répété : {instance} / {exam}")
        seen.add((instance, exam))
        if sha(model) != case['model_sha256'] or (sha(properties) if properties else None) != case['properties_sha256']:
            raise ValueError(f"Empreinte différente du plan : {instance} / {exam}")
        timeout = case.get('timeout_seconds', plan['timeout_seconds'])
        if type(timeout) is not int or timeout <= 0:
            raise ValueError(f"Durée invalide : {instance} / {exam}")
        options = dict(BASELINE, workers=4, memory='16GiB', bound='auto', timeout=timeout)
        argv = [str(model), '--exam', exam]
        for name, value in options.items():
            argv.extend((f'--{name}', str(value)))
        if properties:
            argv.extend(('--properties', str(properties)))
        reference = (case['model_sha256'], case['properties_sha256'], exam) in references
        if case['cohort'] == 'official' and not reference:
            raise ValueError(f"Référence officielle manquante pour {instance} / {exam}")
        cases.append(dict(case, argv=argv, official_reference=reference, timeout_seconds=timeout))
    return plan, binaries, cases


def delegated_root():
    path, = [line.removeprefix('0::') for line in Path('/proc/self/cgroup').read_text().splitlines()
             if line.startswith('0::')]
    supervisor = Path('/sys/fs/cgroup') / path.lstrip('/')
    if supervisor.name != 'supervisor':
        raise RuntimeError('Le service systemd doit réserver le sous-groupe supervisor.')
    root = supervisor.parent
    (root / 'cgroup.subtree_control').write_text('+memory\n')
    os.environ['MCC_CGROUP_ROOT'] = str(root)
    return cgroup_root()


def probe(root):
    group = root / 'probe'
    group.mkdir()
    try:
        configure_group(group)
        if int((group / 'memory.max').read_text()) != 16 * 1024**3 or int((group / 'memory.swap.max').read_text()) != 0:
            raise RuntimeError('Configuration mémoire du cgroup inattendue.')
    finally:
        remove_group(group)


def summarize(directory, cases):
    rows, disagreements = [], []
    roles = ('before', 'after')
    results = {role: Counter() for role in roles}
    pairs = dict(solved_both=0, solved_after_only=0, solved_before_only=0, neither_solved=0)
    for index, case in enumerate(cases, 1):
        info = {key: case[key] for key in ('instance', 'exam', 'cohort', 'official_reference', 'timeout_seconds')}
        exact = {}
        for role in roles:
            path = directory / f'{index:02d}-{role}' / 'result.json'
            if not path.is_file():
                continue
            result = read_json(path)
            results[role][result['status']] += 1
            value = result.get('result', {})
            if result['status'] == 'SOLVED':
                exact[role] = signature(result)
            if result.get('reference_disagreement'):
                disagreements.append(dict(info, kind='official', role=role))
            info[role] = {key: result.get(key) for key in ('status', 'elapsed_seconds', 'cpu_seconds',
                          'peak_rss_kib', 'cgroup_peak_bytes', 'reference_checked', 'reference_disagreement', 'message')}
            info[role].update(variables=value.get('variables'), result_path=str(path.relative_to(PROJECT)))
        if len(exact) == 2 and exact['before'] != exact['after']:
            disagreements.append(dict(info, kind='paired', **exact))
        if all(role in info for role in roles):
            outcome = ('solved_both' if len(exact) == 2 else
                       'solved_after_only' if 'after' in exact else
                       'solved_before_only' if 'before' in exact else 'neither_solved')
            pairs[outcome] += 1
        rows.append(info)
    return dict(completed=sum(sum(counts.values()) for counts in results.values()), expected=2*len(cases),
                statuses=results, paired_outcomes=pairs, disagreements=disagreements, cases=rows)


def check_result(result, command, case):
    if result.get('command') != command or result.get('isolation') != 'cgroup-v2':
        raise RuntimeError(f"Résultat non conforme à la commande ou au cgroup : {command}")
    if result['status'] == 'SOLVED' or result.get('reference_disagreement'):
        for key in ('model_sha256', 'properties_sha256'):
            if result.get(key) != case[key]:
                raise RuntimeError(f"Empreinte inattendue dans le résultat : {key}")
        if bool(result.get('reference_checked')) != case['official_reference']:
            raise RuntimeError('Le contrôle de la référence ne correspond pas au plan.')


def execute(plan, binaries, cases, root, plan_path=PLAN):
    directory = DATA / 'runs' / plan['campaign']
    directory.mkdir(exist_ok=True)
    identity = dict(plan_sha256=sha(plan_path), driver_sha256=sha(Path(__file__)),
                    worker_sha256=sha(PROJECT / 'scripts/mcc_run.py'),
                    references_sha256=plan['references_sha256'],
                    binaries={role: binary['sha256'] for role, binary in plan['binaries'].items()})
    with (directory / 'campaign.lock').open('a') as lock:
        fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
        manifest = directory / 'campaign.json'
        if manifest.exists() and read_json(manifest) != identity:
            raise RuntimeError('Le dossier de campagne contient une autre version du plan ou des binaires.')
        for role, executable in binaries.items():
            snapshot = directory / f'{role}-mcc.exe'
            if not snapshot.exists():
                shutil.copy2(executable, snapshot)
            if sha(snapshot) != identity['binaries'][role]:
                raise RuntimeError(f"Le binaire de campagne a changé : {snapshot}")
        atomic(manifest, identity)
        for index, case in enumerate(cases, 1):
            roles = ('before', 'after') if index % 2 else ('after', 'before')
            for role in roles:
                folder = directory / f'{index:02d}-{role}'
                snapshot = directory / f'{role}-mcc.exe'
                command = [str(snapshot), '--child', *case['argv']]
                if (folder / 'result.json').is_file():
                    check_result(read_json(folder / 'result.json'), command, case)
                    continue
                if sha(DATA / 'references.json') != plan['references_sha256']:
                    raise RuntimeError('Le registre des références a changé pendant la campagne.')
                group = root / folder.name
                group.mkdir()
                try:
                    configure_group(group)
                    result = run(str(snapshot), case['argv'], run_dir=folder, cgroup=group)
                finally:
                    remove_group(group)
                check_result(result, command, case)
                summary = summarize(directory, cases)
                atomic(directory / 'summary.json', summary)
                print(f"{summary['completed']}/{summary['expected']} {role} {case['instance']} "
                      f"{case['exam']} {result['status']} ({result['elapsed_seconds']:.2f} s)", flush=True)
        summary = summarize(directory, cases)
        atomic(directory / 'summary.json', summary)
        print(directory / 'summary.json')
        return 2 if summary['disagreements'] else 0


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    mode = parser.add_mutually_exclusive_group()
    mode.add_argument('--dry-run', action='store_true')
    mode.add_argument('--check-cgroup', action='store_true')
    parser.add_argument('--plan', type=Path, default=PLAN)
    parser.add_argument('--delegated', action='store_true', help=argparse.SUPPRESS)
    args = parser.parse_args()
    plan_path = args.plan.resolve()
    os.chdir(PROJECT)
    plan, binaries, cases = load_plan(plan_path)
    if args.dry_run:
        for case in cases:
            configs = [json.loads(subprocess.check_output([path, '--inspect-config', *case['argv']]))
                       for path in binaries.values()]
            if configs[0] != configs[1] or configs[0]['status'] != 'CONFIG':
                raise RuntimeError(f"Configurations incompatibles : {case['instance']} / {case['exam']}")
        print(json.dumps(dict(cases=len(cases), trials=2*len(cases),
                              cohorts=Counter(case['cohort'] for case in cases),
                              official=sum(case['official_reference'] for case in cases),
                              worker_budget_seconds=2*sum(case['timeout_seconds'] for case in cases),
                              run_directory=str(DATA / 'runs' / plan['campaign'])), indent=2))
        return 0
    if not args.delegated:
        argv = ['systemd-run', '--user', '--wait', '--pipe', '--collect', f'--working-directory={PROJECT}',
                '--property=Delegate=memory', '--property=DelegateSubgroup=supervisor',
                sys.executable, str(Path(__file__).resolve()), '--delegated', '--plan', str(plan_path)]
        if args.check_cgroup:
            argv.append('--check-cgroup')
        os.execvp(argv[0], argv)
    root = delegated_root()
    probe(root)
    if args.check_cgroup:
        print('cgroup v2 vérifié, 16 Gio et swap désactivé.')
        return 0
    return execute(plan, binaries, cases, root, plan_path)


if __name__ == '__main__':
    try:
        sys.exit(main())
    except (KeyError, OSError, ValueError, RuntimeError, subprocess.CalledProcessError) as error:
        sys.exit(str(error))
