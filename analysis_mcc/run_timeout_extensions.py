#!/usr/bin/env python3
"""Re-run selected 30-second MCC timeouts with a one-hour limit."""
import argparse
import collections
import fcntl
import hashlib
import json
import os
import pathlib
import shutil
import sys
import time

PROJECT = pathlib.Path(__file__).resolve().parents[1]
sys.path.insert(0, str(PROJECT / 'scripts'))
from mcc_data import atomic, sha
from mcc_run import run as run_worker
from mcc_sweep import cgroup_root, configure_group, duration, remove_group, trial_path


def signature(result):
    value = result.get('result', {})
    return {key: value.get(key) for key in ('states', 'deadlocks', 'verdicts')}


def source_manifest(project):
    paths = []
    for folder in ('lib_mcc', 'lib/robdd', 'scripts'):
        paths.extend(path for path in (project / folder).rglob('*')
                     if path.is_file() and path.suffix in ('.ml', '.mli', '.c', '.h', '.py', '.sh')
                     and not any(part.startswith('.') for part in path.parts))
    paths.extend((project / name for name in
                  ('bin/mcc.ml', 'lib_mcc/dune', 'lib/robdd/dune', 'bin/dune',
                   'fourinarow.opam', 'data_mcc/converters.json')))
    return {str(path.relative_to(project)): sha(path) for path in sorted(set(paths)) if path.is_file()}


def key_for(trial):
    return trial['instance'] + ':' + trial['exam'] + ':' + json.dumps(trial['options'], sort_keys=True)


def parse_command(result, entry, data_root):
    command = result.get('command')
    if not isinstance(command, list) or len(command) < 4 or command[1] != '--child':
        raise ValueError('source timeout has no complete child command')
    args = command[2:]
    model = pathlib.Path(args[0])
    expected_model = (data_root / entry['model']).resolve()
    if not model.is_absolute():
        model = (PROJECT / model).resolve()
    if model != expected_model:
        raise ValueError('source command model differs from the catalogue')
    flags = {}
    index = 1
    while index < len(args):
        name = args[index]
        if not name.startswith('--') or index + 1 >= len(args):
            raise ValueError('source command has malformed options')
        if name in flags:
            raise ValueError('source command repeats ' + name)
        flags[name[2:]] = args[index + 1]
        index += 2
    if flags.get('exam') != entry.get('_planned_exam'):
        raise ValueError('source command exam differs from the plan')
    if flags.get('workers') != '4' or flags.get('memory') != '16GiB' or flags.get('timeout') != '30':
        raise ValueError('source trial did not use the standard 4-worker, 16-GiB, 30-second limits')
    for name, value in entry['_planned_options'].items():
        expected = str(value).lower() if isinstance(value, bool) else str(value)
        if flags.get(name) != expected:
            raise ValueError('source command option differs: --' + name)
    properties = next((row for row in entry.get('properties', [])
                       if pathlib.Path(row['path']).stem == entry['_planned_exam']), None)
    if properties:
        actual = pathlib.Path(flags.get('properties', ''))
        if not actual.is_absolute():
            actual = (PROJECT / actual).resolve()
        if actual != (data_root / properties['path']).resolve():
            raise ValueError('source command property file differs from the catalogue')
    elif 'properties' in flags:
        raise ValueError('source command has unexpected property file')
    return args, flags


def resolve_plan(plan_path, data_root):
    plan = json.loads(plan_path.read_text())
    timeout = plan.get('timeout_seconds')
    if timeout != 3600:
        raise ValueError('this campaign plan must use exactly 3600 seconds per trial')
    source_name = plan.get('source_campaign')
    if not isinstance(source_name, str) or pathlib.Path(source_name).name != source_name:
        raise ValueError('source_campaign must be a campaign directory name')
    source_dir = data_root / 'runs' / source_name
    source_state_path = source_dir / 'campaign.json'
    if not source_state_path.is_file():
        raise ValueError('source campaign state is missing')
    source_state = json.loads(source_state_path.read_text())
    if source_state.get('status') == 'running':
        raise ValueError('source campaign must be finished before extending its timeouts')
    completed = set(source_state.get('completed', []))
    catalogue = {entry['id']: entry for entry in json.loads((data_root / 'catalogue.json').read_text())['instances']}
    targets = plan.get('trials')
    if not isinstance(targets, list) or len(targets) != 10:
        raise ValueError('the timeout-extension plan must contain exactly ten trials')
    ids, pairs, resolved = set(), set(), []
    for target in targets:
        test_id = target.get('id')
        if not isinstance(test_id, str) or test_id in ids:
            raise ValueError('test IDs must be unique strings')
        ids.add(test_id)
        instance, exam = target['instance'], target['exam']
        pair = instance, exam
        if pair in pairs:
            raise ValueError('timeout extension trials must use ten distinct model/exam pairs')
        pairs.add(pair)
        if instance not in catalogue or catalogue[instance].get('kind') != 'pt':
            raise ValueError('plan contains a missing or non-P/T model: ' + instance)
        entry = catalogue[instance]
        source_key = key_for(target)
        if source_key not in completed:
            raise ValueError('source campaign did not record this exact configuration: ' + test_id)
        old_dir = trial_path(source_dir, source_key)
        old_result_path = old_dir / 'result.json'
        if not old_result_path.is_file():
            raise ValueError('source timeout result is missing: ' + test_id)
        old_result = json.loads(old_result_path.read_text())
        if old_result.get('status') != 'TIMEOUT' or old_result.get('isolation') != 'cgroup-v2':
            raise ValueError('source trial must be a cgroup-isolated TIMEOUT: ' + test_id)
        if (old_result.get('last_progress') or {}).get('phase') != target.get('last_phase'):
            raise ValueError('source timeout phase differs from the plan: ' + test_id)
        if old_result.get('elapsed_seconds', 0) < 29:
            raise ValueError('source timeout did not consume a full 30-second limit: ' + test_id)
        model_path = (data_root / entry['model']).resolve()
        if not model_path.is_relative_to(data_root.resolve()) or sha(model_path) != entry['sha256']:
            raise ValueError('model digest mismatch: ' + instance)
        properties = next((row for row in entry.get('properties', [])
                           if pathlib.Path(row['path']).stem == exam), None)
        if properties:
            prop_path = (data_root / properties['path']).resolve()
            if not prop_path.is_relative_to(data_root.resolve()) or sha(prop_path) != properties['sha256']:
                raise ValueError('property digest mismatch: ' + instance + ' ' + exam)
        args, flags = parse_command(old_result, dict(entry, _planned_exam=exam,
                                                     _planned_options=target['options']), data_root)
        args[args.index('--timeout') + 1] = str(timeout)
        key = hashlib.sha256((source_key + ':timeout=' + str(timeout)).encode()).hexdigest()[:24]
        expected = set()
        for other_key in source_state.get('completed', []):
            if not other_key.startswith(instance + ':' + exam + ':') or other_key == source_key:
                continue
            other_result_path = trial_path(source_dir, other_key) / 'result.json'
            if other_result_path.exists():
                other_result = json.loads(other_result_path.read_text())
                if other_result.get('status') == 'SOLVED' and not other_result.get('reference_disagreement'):
                    expected.add(json.dumps(signature(other_result), sort_keys=True))
        resolved.append(dict(id=test_id, key=key, source_key=source_key, source_result=str(old_result_path),
                             instance=instance, exam=exam, last_phase=target['last_phase'],
                             options=target['options'], args=args, old_result=old_result,
                             expected_signatures=sorted(expected)))
    return plan, source_state_path, source_dir, resolved


def make_identity(plan_path, source_state_path, source_dir, resolved, executable, data_root):
    inputs = source_manifest(PROJECT)
    paths = [pathlib.Path(__file__), plan_path, source_state_path, executable, data_root / 'catalogue.json',
             data_root / 'references.json', source_dir / 'mcc.exe']
    paths.extend(pathlib.Path(item['source_result']) for item in resolved)
    for path in paths:
        if path.is_file():
            inputs[str(path.resolve())] = sha(path)
    return hashlib.sha256(json.dumps(inputs, sort_keys=True).encode()).hexdigest()


def summarize(items, directory, completed):
    statuses = collections.Counter()
    trials = []
    for item in items:
        if item['key'] not in completed:
            continue
        result = json.loads((directory / ('trial-' + item['key']) / 'result.json').read_text())
        statuses[result['status']] += 1
        trials.append(dict(id=item['id'], instance=item['instance'], exam=item['exam'],
                           source_status='TIMEOUT', source_phase=item['last_phase'],
                           status=result['status'], solved=(result['status'] == 'SOLVED'),
                           previous_profiles_available=len(item['expected_signatures']),
                           previous_profiles_agree=(None if result['status'] != 'SOLVED'
                              or not item['expected_signatures'] else
                              json.dumps(signature(result), sort_keys=True) in item['expected_signatures']),
                           timeout_seconds=3600, elapsed_seconds=result.get('elapsed_seconds'),
                           last_progress=result.get('last_progress'),
                           bound_expansions=len(result.get('bound_history') or []),
                           peak_rss_kib=result.get('peak_rss_kib'),
                           cgroup_peak_bytes=result.get('cgroup_peak_bytes'),
                           reference_checked=result.get('reference_checked'),
                           reference_disagreement=result.get('reference_disagreement')))
    return dict(planned_trials=len(items), completed_count=len(completed),
                trial_statuses=dict(statuses), trials=trials,
                interpretation='One-hour diagnostic limit; a timeout is not a proof of unboundedness.')


def execute(plan_path, executable, campaign, budget, *, data_root, dry_run=False):
    if pathlib.Path(campaign).name != campaign or campaign in ('', '.', '..'):
        raise ValueError('campaign must be a simple name')
    if budget <= 0:
        raise ValueError('budget must be positive')
    os.chdir(PROJECT)
    executable = executable.resolve()
    data_root = data_root.resolve()
    plan_path = plan_path.resolve()
    plan, source_state_path, source_dir, items = resolve_plan(plan_path, data_root)
    if source_dir.name == campaign:
        raise ValueError('use a new campaign; preserve the 30-second source measurements')
    source_binary = source_dir / 'mcc.exe'
    if not source_binary.is_file() or sha(source_binary) != sha(executable):
        raise ValueError('executable differs from the source campaign snapshot')
    identity = make_identity(plan_path, source_state_path, source_dir, items, executable, data_root)
    expected_source = hashlib.sha256(json.dumps(source_manifest(PROJECT), sort_keys=True).encode()).hexdigest()
    if dry_run:
        return dict(status='PLAN', campaign=campaign, source_campaign=source_dir.name,
                    trials=len(items), timeout_seconds=plan['timeout_seconds'],
                    max_worker_time_seconds=len(items) * plan['timeout_seconds'],
                    isolation='required: cgroup-v2, 16GiB, no swap, sequential',
                    tests=[{k: item[k] for k in ('id','instance','exam','last_phase','options')} for item in items])
    directory = data_root / 'runs' / campaign
    directory.mkdir(parents=True, exist_ok=True)
    with (directory / 'campaign.lock').open('a') as lock:
        try:
            fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
        except BlockingIOError as error:
            raise RuntimeError('timeout extension campaign already running') from error
        state_path = directory / 'campaign.json'
        state = json.loads(state_path.read_text()) if state_path.exists() else dict(
            kind='timeout-extensions-v1', identity=identity, source_campaign=source_dir.name,
            plan_sha256=sha(plan_path), executable_sha256=sha(executable), elapsed_seconds=0,
            completed=[], status='running')
        valid_keys = {item['key'] for item in items}
        if state.get('kind') != 'timeout-extensions-v1':
            raise ValueError('campaign state has an unexpected format; use a new campaign name')
        if state.get('identity') != identity:
            # Recover a run stopped by the old, incomplete source-manifest check.
            # Accept it only when the plan/executable are unchanged and each saved
            # result carries the exact source manifest generated by mcc_run.py.
            compatible = (state.get('source_campaign') == source_dir.name
                          and state.get('plan_sha256') == sha(plan_path)
                          and state.get('executable_sha256') == sha(executable))
            expected_manifest = source_manifest(PROJECT)
            for folder in directory.glob('trial-*'):
                key = folder.name.removeprefix('trial-')
                item = next((row for row in items if row['key'] == key), None)
                meta_path, result_path = folder / 'trial.json', folder / 'result.json'
                manifest_path = folder / 'source-manifest.json'
                if item is None or not meta_path.is_file() or not result_path.is_file() or not manifest_path.is_file():
                    compatible = False
                    break
                meta, result = json.loads(meta_path.read_text()), json.loads(result_path.read_text())
                expected_trial = {k: item[k] for k in
                                  ('id', 'source_key', 'instance', 'exam', 'last_phase', 'options', 'args')}
                actual_manifest = json.loads(manifest_path.read_text())
                source_digest = hashlib.sha256(json.dumps(actual_manifest, sort_keys=True).encode()).hexdigest()
                if (meta.get('trial') != expected_trial or actual_manifest != expected_manifest
                        or result.get('source_sha256') != source_digest):
                    compatible = False
                    break
                meta['identity'] = identity
                atomic(meta_path, meta)
            if not compatible:
                raise ValueError('plan, source data or executable changed; use a new campaign name')
            state['identity'] = identity
            atomic(state_path, state)
        completed = set(state.get('completed', []))
        if not completed.issubset(valid_keys):
            raise ValueError('campaign contains trials outside this plan')
        snapshot = directory / 'mcc.exe'
        if snapshot.exists() and sha(snapshot) != sha(executable):
            raise ValueError('campaign executable snapshot mismatch')
        if not snapshot.exists():
            shutil.copy2(executable, snapshot)
        state.update(status='running', planned_trials=len(items))
        atomic(state_path, state)
        start, prior = time.monotonic(), state.get('elapsed_seconds', 0)
        result_code = 0
        try:
            root = None
            probed_cgroup = False
            for item in items:
                if item['key'] in completed:
                    continue
                elapsed = prior + time.monotonic() - start
                if budget - elapsed < plan['timeout_seconds']:
                    break
                if make_identity(plan_path, source_state_path, source_dir, items, executable, data_root) != identity:
                    raise RuntimeError('campaign inputs changed during the run')
                folder = directory / ('trial-' + item['key'])
                meta = dict(identity=identity, trial={k:item[k] for k in
                            ('id','source_key','instance','exam','last_phase','options','args')})
                result_path = folder / 'result.json'
                if result_path.exists():
                    if not (folder / 'trial.json').exists() or json.loads((folder/'trial.json').read_text()) != meta:
                        raise ValueError('orphan result has no matching timeout-extension identity')
                    result = json.loads(result_path.read_text())
                else:
                    if root is None:
                        root = cgroup_root()
                    if not probed_cgroup:
                        probe = root / ('mcc-timeout-probe-' + str(os.getpid()))
                        probe.mkdir()
                        try:
                            configure_group(probe)
                        finally:
                            remove_group(probe)
                        probed_cgroup = True
                    folder.mkdir(parents=True, exist_ok=True)
                    atomic(folder / 'trial.json', meta)
                    group = root / ('mcc-timeout-' + str(os.getpid()))
                    group.mkdir()
                    try:
                        configure_group(group)
                        result = run_worker(str(snapshot.resolve()), list(item['args']), run_dir=folder, cgroup=group)
                    finally:
                        remove_group(group)
                if make_identity(plan_path, source_state_path, source_dir, items, executable, data_root) != identity:
                    raise RuntimeError('campaign inputs changed during a trial; result retained')
                if result.get('source_sha256') not in (None, expected_source):
                    raise ValueError('worker source manifest differs from the campaign')
                if result.get('status') == 'SOLVED' and item['expected_signatures'] \
                        and json.dumps(signature(result), sort_keys=True) not in item['expected_signatures']:
                    result.update(status='INTERNAL_ERROR', timeout_extension_disagreement=True,
                                  message='one-hour result disagrees with an already solved profile')
                    atomic(result_path, result)
                if item['key'] not in completed:
                    completed.add(item['key']); state['completed'].append(item['key'])
                    state['elapsed_seconds'] = prior + time.monotonic() - start
                    atomic(state_path, state)
                    atomic(directory / 'summary.json', summarize(items, directory, completed))
                print(json.dumps(dict(test=item['id'], completed=len(completed), total=len(items),
                                      status=result.get('status'), elapsed_seconds=result.get('elapsed_seconds')),
                                 ensure_ascii=False), flush=True)
            elapsed = prior + time.monotonic() - start
            state.update(status='completed' if len(completed) == len(items) else 'budget_exhausted',
                         elapsed_seconds=elapsed)
            if len(completed) == len(items):
                state.pop('infrastructure_error', None)
        except KeyboardInterrupt:
            state.update(status='interrupted', elapsed_seconds=prior + time.monotonic() - start)
            result_code = 130
        except (OSError, RuntimeError, ValueError, StopIteration) as error:
            state.update(status='INTERNAL_ERROR', infrastructure_error=str(error),
                         elapsed_seconds=prior + time.monotonic() - start)
            result_code = 2
        summary = summarize(items, directory, completed)
        atomic(state_path, state)
        atomic(directory / 'summary.json', summary)
        return dict(status=state['status'], campaign_path=str(state_path),
                    summary_path=str(directory/'summary.json'), completed_count=len(completed),
                    planned_trials=len(items), trial_statuses=summary['trial_statuses'],
                    elapsed_seconds=state.get('elapsed_seconds', 0),
                    infrastructure_error=state.get('infrastructure_error'), exit_code=result_code)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--plan', type=pathlib.Path, default=pathlib.Path(
        'data_mcc/analysis/pilot-2026-other-exams-v1/timeout-extension-1h.json'))
    parser.add_argument('--executable', type=pathlib.Path, default=pathlib.Path('_build/default/bin/mcc.exe'))
    parser.add_argument('--campaign', default='timeout-extension-1h-v1')
    parser.add_argument('--budget', default='11h', help='cumulative wall budget; leaves room for ten one-hour workers')
    parser.add_argument('--dry-run', action='store_true', help='validate and print the plan without starting workers')
    args = parser.parse_args()
    result = execute(args.plan, args.executable, args.campaign, duration(args.budget),
                     data_root=PROJECT/'data_mcc', dry_run=args.dry_run)
    print(json.dumps(result, indent=2, ensure_ascii=False))
    return 0 if result.get('exit_code', 0) == 0 else result['exit_code']


if __name__ == '__main__':
    try:
        raise SystemExit(main())
    except (ValueError, OSError, RuntimeError, KeyError) as error:
        print(json.dumps(dict(status='INVALID_INPUT', message=str(error)), ensure_ascii=False))
        raise SystemExit(2)
