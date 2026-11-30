#!/usr/bin/env python3
"""Repeat the proposed matched comparisons in fresh, memory-isolated workers."""
import argparse
import collections
import fcntl
import hashlib
import json
import math
import os
import pathlib
import statistics
import sys
import tempfile
import time

PROJECT = pathlib.Path(__file__).resolve().parents[1]
sys.path.insert(0, str(PROJECT / 'scripts'))
from mcc_data import atomic, sha
from mcc_run import run as run_worker
from mcc_sweep import cgroup_root, configure_group, duration, remove_group

ALLOWED_OPTIONS = {'strategy', 'relation', 'encoding', 'order', 'group', 'transition-repr',
                   'event-order', 'event-groups', 'batch-limit', 'diagnostics', 'reduction',
                   'bound', 'seed-repeated-bounds', 'workers', 'memory'}


def signature(result):
    value = result.get('result', {})
    return {key: value.get(key) for key in ['states', 'deadlocks', 'verdicts']}


def source_manifest(project):
    paths = []
    for folder in ['lib_mcc', 'lib/robdd', 'scripts']:
        paths.extend(p for p in (project / folder).rglob('*') if p.is_file()
                     and p.suffix in ['.ml', '.mli', '.c', '.h', '.py', '.sh']
                     and not any(part.startswith('.') for part in p.relative_to(project).parts))
    paths += [project / p for p in ['bin/mcc.ml', 'lib_mcc/dune', 'lib/robdd/dune',
                                   'bin/dune', 'fourinarow.opam', 'data_mcc/converters.json']]
    return {str(p.relative_to(project)): sha(p) for p in sorted(set(paths)) if p.exists()}


def identity(project, executable, plan_path, data_root):
    inputs = source_manifest(project)
    for p in [pathlib.Path(__file__), executable, plan_path, data_root / 'catalogue.json',
              data_root / 'references.json']:
        if p.exists():
            inputs[str(p.resolve())] = sha(p)
    return hashlib.sha256(json.dumps(inputs, sort_keys=True).encode()).hexdigest()


def safe_path(data_root, relative):
    path = (data_root / relative).resolve()
    if not path.is_relative_to(data_root.resolve()):
        raise ValueError('catalogue path escapes data root')
    return path


def resolve_trials(plan, catalogue, data_root):
    resolved, seen = [], set()
    proposed = plan.get('repeated_comparisons', [])
    if not proposed:
        raise ValueError('plan has no repeated comparisons')
    for trial in proposed:
        if trial['role'] not in ['baseline', 'alternative'] or type(trial['repeat']) is not int or trial['repeat'] < 1:
            raise ValueError('invalid role or repetition')
        options = {k: (str(v).lower() if isinstance(v,bool) else str(v)) for k, v in trial['options'].items()}
        if set(options) - ALLOWED_OPTIONS:
            raise ValueError('unknown options in confirmation plan')
        if options.get('workers', '4') != '4' or options.get('memory', '16GiB') != '16GiB':
            raise ValueError('confirmations require 4 workers and 16GiB')
        if trial.get('timeout_seconds', 30) != 30:
            raise ValueError('confirmations require a full 30-second trial limit')
        entry = catalogue[trial['instance']]
        if entry['kind'] != 'pt':
            raise ValueError('confirmation plan requires P/T models')
        model = safe_path(data_root, entry['model'])
        args = [str(model), '--exam', trial['exam']]
        options.update(workers='4', memory='16GiB')
        for name, value in sorted(options.items()):
            args += ['--' + name, value]
        args += ['--timeout', '30']
        files = [(model, entry['sha256'])]
        properties = next((p for p in entry['properties'] if pathlib.Path(p['path']).stem == trial['exam']), None)
        if properties:
            path = safe_path(data_root, properties['path'])
            args += ['--properties', str(path)]
            files.append((path, properties['sha256']))
        key_fields = {k: trial[k] for k in ['instance', 'exam', 'profile', 'role', 'repeat']}
        key_fields['options'] = options
        key = hashlib.sha256(json.dumps(key_fields, sort_keys=True).encode()).hexdigest()[:24]
        if key in seen:
            raise ValueError('duplicate confirmation trial')
        seen.add(key)
        expected = None
        previous = pathlib.Path(trial['prior_run'])
        if previous.exists():
            old = json.loads(previous.read_text())
            if old.get('status') == 'SOLVED' and not old.get('reference_disagreement'):
                if old.get('model_sha256') != entry['sha256']:
                    raise ValueError('historical trial model digest mismatch')
                expected = signature(old)
        resolved.append(dict(key=key, trial=trial, args=args, files=files, expected=expected))
    # Each comparison must have the same repetitions on both sides.
    cases = collections.defaultdict(lambda: collections.defaultdict(set))
    for item in resolved:
        t = item['trial']
        cases[t['instance'], t['exam'], t['profile']][t['role']].add(t['repeat'])
    for roles in cases.values():
        if roles.get('baseline') != roles.get('alternative') or not roles.get('baseline'):
            raise ValueError('unbalanced confirmation plan')
    contexts = collections.defaultdict(lambda: collections.defaultdict(set))
    for item in resolved:
        t = item['trial']
        contexts[t['instance'],t['exam'],t['profile']][t['role']].add(json.dumps(t['options'],sort_keys=True))
    for roles in contexts.values():
        if any(len(values) != 1 for values in roles.values()):
            raise ValueError('configuration changed between repetitions')
        common = [{k:json.loads(next(iter(values))).get(k) for k in ['bound','reduction','diagnostics']}
                  for values in roles.values()]
        if common[0] != common[1]:
            raise ValueError('different bounds or diagnostics in the matched comparison')
    return resolved


def distribution(values):
    if not values:
        return None
    median = statistics.median(values)
    return dict(n=len(values), median=median, minimum=min(values), maximum=max(values),
                median_absolute_deviation=statistics.median(abs(value-median) for value in values))


def summarize(items, directory, completed):
    groups = collections.defaultdict(list)
    statuses = collections.Counter()
    for item in items:
        trial = item['trial']
        groups[trial['instance'], trial['exam'], trial['profile']].append(item)
    cases = []
    for (instance, exam, profile), group in sorted(groups.items()):
        roles, signatures = {}, set()
        for role in ['baseline', 'alternative']:
            planned = [item for item in group if item['trial']['role'] == role]
            results = [json.loads((directory / ('trial-' + item['key']) / 'result.json').read_text())
                       for item in planned if item['key'] in completed]
            counts = collections.Counter(result['status'] for result in results)
            statuses.update(counts)
            good = [r for r in results if r['status'] == 'SOLVED'
                    and r.get('isolation') == 'cgroup-v2'
                    and not r.get('reference_disagreement') and not r.get('confirmation_disagreement')]
            signatures.update(json.dumps(signature(r), sort_keys=True) for r in good)
            roles[role] = dict(planned=len(planned), completed=len(results), statuses=dict(counts),
                               all_solved=len(good) == len(planned),
                               wall_seconds=distribution([r['elapsed_seconds'] for r in good]),
                               solve_seconds=distribution([r['result']['timings']['solve'] for r in good
                                                           if 'solve' in r.get('result', {}).get('timings', {})]),
                               cpu_seconds=distribution([r['cpu_seconds'] for r in good if 'cpu_seconds' in r]),
                               rss_kib=distribution([r['peak_rss_kib'] for r in good if 'peak_rss_kib' in r]))
        consistent = len(signatures) <= 1
        complete_pair = all(role['all_solved'] for role in roles.values()) and consistent
        speedup = None
        if complete_pair:
            speedup = roles['baseline']['wall_seconds']['median'] / roles['alternative']['wall_seconds']['median']
        confirmed_rescue = consistent and roles['alternative']['all_solved'] and roles['baseline']['statuses'].get('TIMEOUT',0) == roles['baseline']['planned']
        cases.append(dict(instance=instance, exam=exam, profile=profile, roles=roles, confirmed_rescue=confirmed_rescue,
                          solved_results_consistent=consistent,
                          complete_comparison=complete_pair, median_wall_speedup=speedup))
    return dict(cases=cases, trial_statuses=dict(statuses), completed_count=len(completed),
                limitations='Three observations per role describe dispersion; no statistical significance or optimality claim.',
                selected_strategy_yaml=False)


def preserve_binary(executable, destination):
    binary = executable.read_bytes()
    if destination.exists():
        if destination.read_bytes() != binary:
            raise ValueError('confirmation executable snapshot differs')
        return
    fd, temporary = tempfile.mkstemp(dir=destination.parent)
    try:
        with os.fdopen(fd, 'wb') as stream:
            stream.write(binary)
        os.chmod(temporary, 0o755)
        os.replace(temporary, destination)
    finally:
        if os.path.exists(temporary):
            os.unlink(temporary)


def check_historical(result, expected):
    if expected is not None and result.get('status') == 'SOLVED' and signature(result) != expected:
        result.update(status='INTERNAL_ERROR', solver_status='SOLVED', confirmation_disagreement=True,
                      historical_expected=expected, message='confirmation differs from the historical solved result')
    return result


def execute(plan_path, executable, campaign, budget, *, data_root, project=PROJECT, dry_run=False):
    if pathlib.Path(campaign).name != campaign or campaign in ['', '.', '..']:
        raise ValueError('campaign must be a simple name')
    if not math.isfinite(budget) or budget <= 0:
        raise ValueError('budget must be positive and finite')
    plan = json.loads(plan_path.read_text())
    companion = plan_path.with_name('report.json')
    if companion.exists():
        recorded = json.loads(companion.read_text())
        if recorded.get('catalogue_sha256') and sha(data_root/'catalogue.json') != recorded['catalogue_sha256']:
            raise ValueError('catalogue changed since the analysis; regenerate the plan')
    catalogue = {e['id']: e for e in json.loads((data_root/'catalogue.json').read_text())['instances']}
    items = resolve_trials(plan, catalogue, data_root)
    for item in items:
        for path, digest in item['files']:
            if sha(path) != digest:
                raise ValueError('model or properties digest mismatch: ' + str(path))
    fingerprint = identity(project, executable, plan_path, data_root)
    expected_source = hashlib.sha256(json.dumps(source_manifest(project), sort_keys=True).encode()).hexdigest()
    if dry_run:
        return dict(status='PLAN', trials=len(items), full_trial_timeout_seconds=30,
                    timeout_budget_seconds=30*len(items), identity=fingerprint,
                    isolation='required: cgroup-v2, 16GiB, no swap',
                    preview=[dict(key=item['key'], role=item['trial']['role'], repeat=item['trial']['repeat'],
                                  args=item['args']) for item in items[:6]])
    directory = data_root/'runs'/campaign
    if directory.resolve() == (data_root/'runs'/plan.get('source_campaign', '')).resolve():
        raise ValueError('use a new campaign; preserve the source measurements')
    directory.mkdir(parents=True, exist_ok=True)
    with (directory/'campaign.lock').open('a') as lock:
        try:
            fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
        except BlockingIOError as error:
            raise RuntimeError('confirmation campaign already running') from error
        path = directory/'campaign.json'
        state = json.loads(path.read_text()) if path.exists() else dict(
            kind='matched-confirmations-v1', identity=fingerprint, completed=[], elapsed_seconds=0)
        if state.get('kind') != 'matched-confirmations-v1' or state['identity'] != fingerprint:
            raise ValueError('confirmation plan or code changed; use a new campaign')
        if not set(state['completed']).issubset(item['key'] for item in items):
            raise ValueError('completed trials do not belong to this plan')
        snapshot = directory/'mcc.exe'
        preserve_binary(executable, snapshot)
        start, prior = time.monotonic(), state['elapsed_seconds']
        completed = set(state['completed'])
        if len(completed) != len(state['completed']):
            raise ValueError('duplicate completed confirmation trials')
        for key in completed:
            if not (directory/('trial-'+key)/'result.json').exists():
                raise ValueError('completed confirmation result is missing')
        state.update(status='running', planned_trials=len(items), executable_sha256=sha(snapshot),
                     plan_sha256=sha(plan_path))
        state.pop('infrastructure_error', None)
        state.pop('error', None)
        atomic(path, state)
        result_code = 0
        try:
            root = cgroup_root()
            probe = root/('mcc-confirm-probe-' + str(os.getpid()))
            probe.mkdir()
            try:
                configure_group(probe)
            finally:
                remove_group(probe)
            for item in items:
                if item['key'] in completed:
                    continue
                folder = directory/('trial-' + item['key'])
                result_path = folder/'result.json'
                metadata = dict(identity=fingerprint, key=item['key'], trial=item['trial'], args=item['args'])
                if result_path.exists():
                    if not (folder/'trial.json').exists() or json.loads((folder/'trial.json').read_text()) != metadata:
                        raise ValueError('orphan result has no matching trial identity')
                    result = json.loads(result_path.read_text())
                    if result.get('confirmation_identity', fingerprint) != fingerprint:
                        raise ValueError('orphan result code identity mismatch')
                    if result.get('command') not in (None, [str(snapshot.resolve()), '--child'] + item['args']):
                        raise ValueError('orphan worker command mismatch')
                    prior += result.get('elapsed_seconds', 0)
                else:
                    # A short tail cannot give one side a smaller comparison budget.
                    if budget - prior - (time.monotonic()-start) < 30:
                        break
                    if identity(project, executable, plan_path, data_root) != fingerprint:
                        raise RuntimeError('solver or controller changed during confirmations')
                    for source, digest in item['files']:
                        if sha(source) != digest:
                            raise RuntimeError('model or properties changed during confirmations')
                    folder.mkdir(parents=True, exist_ok=True)
                    if (folder/'trial.json').exists() and json.loads((folder/'trial.json').read_text()) != metadata:
                        raise ValueError('trial identity mismatch')
                    atomic(folder/'trial.json', metadata)
                    group = root/('mcc-confirm-' + str(os.getpid()))
                    group.mkdir()
                    try:
                        configure_group(group)
                        result = run_worker(str(snapshot.resolve()), item['args'], run_dir=folder, cgroup=group)
                    finally:
                        remove_group(group)
                if identity(project, executable, plan_path, data_root) != fingerprint:
                    raise RuntimeError('solver or controller changed during a trial; result retained without completion')
                for source, digest in item['files']:
                    if sha(source) != digest:
                        raise RuntimeError('model or properties changed during a trial')
                if result.get('source_sha256') not in (None, expected_source):
                    raise ValueError('worker source manifest mismatch; result cannot be reused')
                result = check_historical(result, item['expected'])
                result['confirmation_identity'] = fingerprint
                atomic(result_path, result)
                completed.add(item['key']);state['completed'].append(item['key'])
                state['elapsed_seconds'] = prior + time.monotonic()-start
                atomic(path, state)
                atomic(directory/'summary.json', summarize(items, directory, completed))
                print(json.dumps(dict(completed=len(completed), total=len(items), instance=item['trial']['instance'],
                                      role=item['trial']['role'], profile=item['trial']['profile'], repeat=item['trial']['repeat'], status=result['status'])), flush=True)
            state['status'] = 'completed' if len(completed)==len(items) else 'budget_exhausted'
        except KeyboardInterrupt:
            state['status'] = 'interrupted';result_code = 130
        except (OSError, RuntimeError, ValueError, StopIteration) as error:
            state.update(status='INTERNAL_ERROR', infrastructure_error=str(error));result_code = 2
        finally:
            state['elapsed_seconds'] = prior + time.monotonic()-start
            summary = summarize(items, directory, completed)
            if any(not case['solved_results_consistent'] for case in summary['cases']) or summary['trial_statuses'].get('INTERNAL_ERROR',0):
                state.update(status='INTERNAL_ERROR', error='confirmation errors or disagreeing solved results; evidence retained')
                result_code = 2
            atomic(path, state)
            atomic(directory/'summary.json', summary)
        return dict(status=state['status'], campaign_path=str(path), summary_path=str(directory/'summary.json'),
                    completed_count=len(completed), planned_trials=len(items), trial_statuses=summary['trial_statuses'],
                    elapsed_seconds=state['elapsed_seconds'], infrastructure_error=state.get('infrastructure_error'), error=state.get('error'),
                    exit_code=result_code)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--plan', type=pathlib.Path, default=pathlib.Path('data_mcc/analysis/pilot-2026-v4/next_trials.json'))
    parser.add_argument('--executable', type=pathlib.Path, default=pathlib.Path('_build/default/bin/mcc.exe'))
    parser.add_argument('--campaign', default='confirm-2026-v5')
    parser.add_argument('--budget', default='1h')
    parser.add_argument('--dry-run', action='store_true')
    args = parser.parse_args()
    os.chdir(PROJECT)
    result = execute(args.plan.resolve(), args.executable.resolve(), args.campaign, duration(args.budget),
                     data_root=(PROJECT/'data_mcc'), dry_run=args.dry_run)
    print(json.dumps(result, indent=2))
    return result.get('exit_code', 0)


if __name__ == '__main__':
    try:
        raise SystemExit(main())
    except (ValueError, OSError, RuntimeError, KeyError) as error:
        print(json.dumps(dict(status='INVALID_INPUT', message=str(error))))
        raise SystemExit(2)
