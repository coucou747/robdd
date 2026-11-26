#!/usr/bin/env python3
"""Replay the Table pilot with its original, digest-pinned solver binaries."""

import argparse
from collections import Counter
import fcntl
import json
import os
from pathlib import Path
import shutil
import sys

from run_confirmations import PROJECT, safe_path, signature
from run_shared_temporaries_campaign import delegated_root, probe
from mcc_data import atomic, sha
from mcc_reference import compare
from mcc_run import run
from mcc_sweep import BASELINE, configure_group, remove_group

PLAN = PROJECT / 'data_mcc/analysis/table-pilot/v1.json'
DATA = PROJECT / 'data_mcc'
EXAMS = ('QuasiLiveness', 'StateSpace')


def read(path):
    return json.loads(path.read_text())


def prepare(plan_path):
    plan = read(plan_path)
    campaign_name = plan.get('campaign', 'table-pilot-v1')
    if Path(campaign_name).name != campaign_name or campaign_name in ('', '.', '..'):
        raise ValueError("Le nom de campagne doit être un nom de dossier simple.")
    mode = plan.get('temporaries', 'auto')
    if mode not in ('auto', 'shared'):
        raise ValueError("Mode de partage des temporaires inconnu.")
    binary = safe_path(PROJECT, plan['binary']['path'])
    if sha(binary) != plan['binary']['sha256']:
        raise ValueError("Le binaire diffère de celui qui a servi à sélectionner les modèles.")
    archive = safe_path(PROJECT, plan['official_archive']['path'])
    if sha(archive) != plan['official_archive']['sha256']:
        raise ValueError("L’archive MCC diffère de celle du plan.")
    fixed = {}
    if 'fixed_baseline' in plan:
        baseline = plan['fixed_baseline']
        path = safe_path(PROJECT, baseline['path'])
        if sha(path) != baseline['sha256']:
            raise ValueError("Le résumé du pilote fixe diffère du plan.")
        previous = read(path)
        if previous['completed'] != previous['expected'] or previous['timeout_seconds'] != plan['timeout_seconds']:
            raise ValueError("Le pilote fixe doit être complet et utiliser la même limite de temps.")
        fixed = {(row['instance'], row['exam']): row for row in previous['trials']}
    trials, references = [], []
    for model in plan['models']:
        path = safe_path(DATA, model['model'])
        if sha(path) != model['sha256'] or int(model['c68mt']['required_variables']) <= 256:
            raise ValueError(f"Modèle ou capacité native différent du plan : {model['instance']}")
        for exam in EXAMS:
            expected = model['references'].get(exam)
            if expected is not None:
                references.append(dict(model_sha256=model['sha256'], properties_sha256=None, exam=exam,
                    result=expected, source=dict(kind='official_weighted_consensus',
                        instance=model['instance'], archive_sha256=plan['official_archive']['sha256'])))
            argv = [str(path), '--exam', exam]
            # Both archived binaries predate automatic backend selection.
            options = dict(BASELINE, implementation='table', workers=1, memory='16GiB',
                           timeout=plan['timeout_seconds'], bound='auto')
            for name, value in options.items():
                argv.extend((f'--{name}', str(value)))
            trial = dict(instance=model['instance'], family=model['family'], exam=exam,
                         c68mt_variables=int(model['c68mt']['required_variables']),
                         planned_variables=int(model['table']['required_variables']),
                         model_sha256=model['sha256'], official_reference=expected is not None, argv=argv)
            if fixed:
                row = fixed[model['instance'], exam]
                result = read(safe_path(PROJECT, row['result_path']))
                if result.get('command', [])[2:] != argv or result.get('isolation') != 'cgroup-v2':
                    raise ValueError(f"Essai fixe non comparable : {model['instance']} / {exam}")
                trial['fixed'] = {key: row[key] for key in ('status', 'planned_variables', 'elapsed_seconds',
                                                           'cgroup_peak_bytes', 'result_path')}
                trial['fixed_signature'] = signature(result) if row['status'] == 'SOLVED' else None
            if mode == 'shared':
                argv.extend(('--temporaries', mode))
            trials.append(trial)
    if fixed and len(fixed) != len(trials):
        raise ValueError("Le plan partagé doit reprendre tous les couples du pilote fixe.")
    return plan, DATA / 'runs' / campaign_name, binary, trials, references


def summarize(plan, campaign, trials):
    rows, disagreements = [], []
    changes = Counter()
    for index, trial in enumerate(trials, 1):
        path = campaign / f'trial-{index:02d}' / 'result.json'
        if not path.is_file():
            continue
        result = read(path)
        solution = result.get('result', {})
        row = {key: trial[key] for key in ('instance', 'family', 'exam', 'c68mt_variables',
                     'planned_variables', 'official_reference')} | {
            key: result.get(key) for key in ('status', 'elapsed_seconds', 'cpu_seconds', 'peak_rss_kib',
                   'cgroup_peak_bytes', 'last_progress', 'reference_checked', 'reference_disagreement')
        } | dict(variables=solution.get('variables'), states=solution.get('states'), verdicts=solution.get('verdicts'),
                 result_path=str(path.relative_to(PROJECT)))
        if 'fixed' in trial:
            row['fixed'] = trial['fixed']
            fixed_solved = trial['fixed_signature'] is not None
            shared_solved = result['status'] == 'SOLVED'
            if fixed_solved and shared_solved:
                changes['both_solved'] += 1
                if trial['fixed_signature'] != signature(result):
                    disagreements.append(dict(instance=trial['instance'], exam=trial['exam'], kind='paired'))
            elif fixed_solved:
                changes['fixed_only'] += 1
            elif shared_solved:
                changes['shared_only'] += 1
            else:
                changes['neither_solved'] += 1
        if row.get('reference_disagreement'):
            disagreements.append(dict(instance=trial['instance'], exam=trial['exam'], kind='official'))
        rows.append(row)
    summary = dict(completed=len(rows), expected=len(trials), models=len(plan['models']),
                families=len({model['family'] for model in plan['models']}), implementation='table',
                timeout_seconds=plan['timeout_seconds'], isolation='cgroup-v2', memory_max_bytes=16*1024**3,
                swap_max_bytes=0, statuses=Counter(row['status'] for row in rows),
                disagreements=disagreements, trials=rows)
    if 'fixed_baseline' in plan:
        summary.update(temporaries=plan['temporaries'], fixed_baseline=plan['fixed_baseline']['path'],
                       paired_outcomes=changes)
    return summary


def execute(plan, plan_path, campaign, binary, trials, references, root):
    campaign.mkdir(exist_ok=True)
    identity = dict(plan_sha256=sha(plan_path), driver_sha256=sha(Path(__file__)),
                    binary_sha256=sha(binary), worker_sha256=sha(PROJECT/'scripts/mcc_run.py'))
    with (campaign/'campaign.lock').open('a') as lock:
        fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
        manifest=campaign/'campaign.json'
        if manifest.exists() and read(manifest) != identity:
            raise RuntimeError("Le dossier de campagne contient déjà un autre plan ou binaire.")
        atomic(manifest,identity)
        snapshot=campaign/'mcc.exe'
        if not snapshot.exists():
            shutil.copy2(binary,snapshot)
        if sha(snapshot) != identity['binary_sha256']:
            raise RuntimeError("Le binaire de campagne a changé.")
        registry=campaign/'references.json'
        atomic(registry,dict(references=references))
        summary_path=campaign/'summary.json'
        atomic(summary_path,summarize(plan,campaign,trials))
        for index, trial in enumerate(trials, 1):
            folder=campaign/f'trial-{index:02d}'
            path=folder/'result.json'
            if path.exists():
                result=read(path)
            else:
                group=root/folder.name
                group.mkdir()
                try:
                    configure_group(group)
                    result=run(str(snapshot),trial['argv'],run_dir=folder,cgroup=group)
                finally:
                    remove_group(group)
            if result.get('isolation') != 'cgroup-v2' or result.get('command') != [str(snapshot),'--child',*trial['argv']]:
                raise RuntimeError(f"Mesure manquante ou incompatible : {folder}")
            if result['status']=='SOLVED':
                if result.get('model_sha256') != trial['model_sha256']:
                    raise RuntimeError(f"Empreinte du modèle inattendue : {folder}")
                if trial['official_reference']:
                    compare(result,registry)
            atomic(path,result)
            summary=summarize(plan,campaign,trials)
            atomic(summary_path,summary)
            print(f"{summary['completed']}/{len(trials)} {trial['instance']} {trial['exam']} "
                  f"{result['status']} ({result['elapsed_seconds']:.2f} s)",flush=True)
        return 2 if summary['disagreements'] else 0


def main():
    parser=argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--plan',type=Path,default=PLAN)
    parser.add_argument('--dry-run',action='store_true')
    args=parser.parse_args()
    plan_path=args.plan.resolve()
    os.chdir(PROJECT)
    plan,campaign,binary,trials,references=prepare(plan_path)
    if args.dry_run:
        print(json.dumps(dict(models=len(plan['models']),trials=len(trials),official_references=len(references),
                              worker_budget_seconds=len(trials)*plan['timeout_seconds'],
                              run_directory=str(campaign)),indent=2))
        return 0
    root=delegated_root()
    probe(root)
    return execute(plan,plan_path,campaign,binary,trials,references,root)


if __name__=='__main__':
    try:
        sys.exit(main())
    except (OSError, RuntimeError, ValueError, KeyError) as error:
        sys.exit(str(error))
