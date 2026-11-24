#!/usr/bin/env python3
"""Sequential MCC selection, with small-first, fair rounds and resumable evidence."""
import argparse
import collections
import shutil
import hashlib
import heapq
import itertools
import math
import fcntl
import json
import os
import pathlib
import subprocess
import sys
import time
from mcc_data import ROOT, atomic
from mcc_prepare import identity as preparation_identity

EXAMS = ('StateSpace', 'ReachabilityDeadlock', 'OneSafe', 'StableMarking',
         'QuasiLiveness', 'Liveness', 'UpperBounds', 'ReachabilityCardinality',
         'ReachabilityFireability', 'CTLCardinality', 'CTLFireability',
         'LTLCardinality', 'LTLFireability')
BASELINE = dict(strategy='bfs-frontier', relation='local', encoding='binary',
                order='pnml', group=8, **{'transition-repr': 'auto',
                                       'event-order': 'pnml', 'event-groups': 'size'})


def duration(text):
    return float(text[:-1]) * {'h': 3600, 'm': 60, 's': 1}[text[-1]] if text[-1:] in ('h', 'm', 's') else float(text)


def coarse_profiles():
    return [dict(BASELINE), dict(BASELINE, strategy='chaining'),
            dict(BASELINE, strategy='delta-worklist'),
            dict(BASELINE, strategy='block-closure', **{'event-groups': 'support'}),
            dict(BASELINE, strategy='bfs-reached'),
            dict(BASELINE, strategy='hierarchical-closure'),
            dict(BASELINE, **{'transition-repr': 'relation'}),
            dict(BASELINE, relation='global', **{'transition-repr': 'relation'}),
            dict(BASELINE, relation='partitioned', **{'transition-repr': 'relation'})]


def grid():
    # Compare algorithm families before fine-tuning orders and group sizes.
    seen = set()
    candidates = coarse_profiles()
    for strategy, relation, encoding, order, group in itertools.product(
            ['bfs-frontier', 'bfs-reached', 'chaining', 'delta-worklist', 'block-closure', 'hierarchical-closure'],
            ['local', 'partitioned', 'global'], ['binary', 'one-hot', 'nupn'],
            ['pnml', 'interaction', 'nupn', 'leaf-6', 'hybrid'], [1, 8, 32]):
        if strategy not in ('bfs-frontier', 'bfs-reached') and relation == 'global':
            continue
        if (strategy in ('chaining', 'delta-worklist') or relation == 'global') and group != 8:
            continue
        candidates.append(dict(BASELINE, strategy=strategy, relation=relation, encoding=encoding, order=order, group=group))
    for strategy, event_order, event_groups in itertools.product(
            ['chaining', 'delta-worklist', 'block-closure'],
            ['pnml', 'reverse', 'top', 'support'], ['size', 'support', 'component', 'nupn']):
        if strategy != 'block-closure' and event_groups != 'size':
            continue
        candidates.append(dict(BASELINE, strategy=strategy, **{'event-order': event_order, 'event-groups': event_groups}))
    candidates.extend(dict(BASELINE, strategy='delta-worklist', **{'batch-limit': limit}) for limit in [1, 8])
    for candidate in candidates:
        key = json.dumps(candidate, sort_keys=True)
        if key not in seen:
            seen.add(key)
            yield candidate


def size(entry):
    # Relation construction matters as much as the number of state variables.
    return (entry['places'] + entry['transitions'], entry['places'],
            entry['transitions'], entry.get('bytes', 0), entry['id'])


def profile_admissible(layout, option):
    if option['encoding'] == 'nupn':
        return layout.get('admissible') is not False
    field = 'layout' if option.get('transition-repr', 'auto') == 'auto' and option['relation'] == 'local' else 'relation_layout'
    plan = layout.get(field, {})
    if 'required_variables' in plan:
        return int(plan['required_variables']) <= 256
    # A report without this representation's estimate cannot exclude it.
    return True


def options_for(entry, options):
    # Unknown preparation is kept: only the solver may reject it after reducing.
    layouts = entry.get('preparation', {}).get('layouts', {})
    return tuple(option for option in options
                 if profile_admissible(layouts.get(option['encoding'], {}), option))


def families(entries):
    result = {}
    options = tuple(grid())
    for entry in entries:
        if entry['kind'] == 'pt' and not entry.get('error') and options_for(entry, options):
            result.setdefault(entry['family'], []).append(entry)
    for rows in result.values():
        rows.sort(key=size)
    return result


def schedule(entries):
    """Instance rounds, ordered by the smallest available model of each family."""
    groups = families(entries)
    for index in range(max(map(len, groups.values()), default=0)):
        yield from sorted((rows[index] for rows in groups.values() if index < len(rows)), key=size)


def exams(entry, selected=None):
    properties = {pathlib.Path(p['path']).stem for p in entry.get('properties', [])}
    available = [exam for index, exam in enumerate(EXAMS) if index < 6 or exam in properties]
    return [exam for exam in available if selected is None or exam in selected]


def filter_instances(entries, manifest):
    """Restrict a sweep to the IDs in a newline-delimited manifest."""
    if manifest is None:
        return entries, None
    requested = []
    for line_number, line in enumerate(pathlib.Path(manifest).read_text().splitlines(), 1):
        value = line.split('#', 1)[0].strip()
        if value:
            requested.append((line_number, value))
    ids = [value for _, value in requested]
    if not ids:
        raise ValueError('instance manifest is empty: ' + str(manifest))
    duplicates = sorted({value for value in ids if ids.count(value) > 1})
    if duplicates:
        raise ValueError('duplicate instance IDs in manifest: ' + ', '.join(duplicates))
    by_id = {entry['id']: entry for entry in entries}
    unknown = sorted(set(ids) - set(by_id))
    if unknown:
        raise ValueError('unknown or wrong-edition instance IDs: ' + ', '.join(unknown))
    invalid = sorted(value for value in ids if by_id[value]['kind'] != 'pt' or by_id[value].get('error'))
    if invalid:
        raise ValueError('manifest contains unsupported catalogue entries: ' + ', '.join(invalid))
    chosen = set(ids)
    # Preserve catalogue order so a manifest's textual ordering cannot
    # accidentally change the scheduler's family round-robin.
    return [entry for entry in entries if entry['id'] in chosen], ids


def trials(entries, selected_exams=None, exam_first=False):
    """Dovetail instance, exam and configuration ranks across all families.

    Each small family model gets the coarse algorithm profiles before tuning.
    Diagonal rounds then spread work across instances, exams and profile blocks.
    """
    groups = families(entries)
    options = tuple(grid())
    if exam_first:
        # Run one configuration across the exam/model schedule before tuning
        # variants. This gives a useful broad-coverage sample under a fixed
        # wall-clock budget.
        ordered_entries = tuple(entry for index in range(max(map(len, groups.values()), default=0))
                                for entry in sorted((rows[index] for rows in groups.values() if index < len(rows)), key=size))
        choices_by_id = {e['id']: options_for(e, options) for rows in groups.values() for e in rows}
        for option in options:
            for entry in ordered_entries:
                if option not in choices_by_id[entry['id']]:
                    continue
                for exam in exams(entry, selected_exams):
                    yield entry, exam, dict(option)
        return
    coarse_count = len(coarse_profiles())
    choices_by_id = {e['id']: options_for(e, options) for rows in groups.values() for e in rows}
    queue, seen = [], set()

    def push(family, instance_index, exam_index, option_index):
        key = family, instance_index, exam_index, option_index
        if key in seen or instance_index >= len(groups[family]):
            return
        entry = groups[family][instance_index]
        choices = choices_by_id[entry['id']]
        if exam_index >= len(exams(entry, selected_exams)) or option_index >= len(choices):
            return
        seen.add(key)
        heapq.heappush(queue, (instance_index + exam_index + option_index // coarse_count,
                              size(entry), option_index, exam_index, family, instance_index))

    for family in groups:
        push(family, 0, 0, 0)
    while queue:
        _, _, option_index, exam_index, family, instance_index = heapq.heappop(queue)
        entry = groups[family][instance_index]
        choices = choices_by_id[entry['id']]
        push(family, instance_index + 1, exam_index, option_index)
        push(family, instance_index, exam_index + 1, option_index)
        push(family, instance_index, exam_index, option_index + 1)
        yield entry, exams(entry, selected_exams)[exam_index], dict(choices[option_index])


def trial_key(entry, exam, options):
    return entry['id'] + ':' + exam + ':' + json.dumps(options, sort_keys=True)


def reuse_key(entry, exam, options):
    """Canonical cache key across CLI JSON representations (8 and "8")."""
    defaults = {'batch-limit': '64', 'bound': 'auto', 'diagnostics': 'false',
                'reduction': 'structural', 'workers': '4', 'memory': '16GiB'}
    normalized = {key: str(value).lower() if isinstance(value, bool) else str(value)
                 for key, value in options.items()
                 if key not in defaults or str(value).lower() != defaults[key]}
    return entry['id'] + ':' + exam + ':' + json.dumps(normalized, sort_keys=True)


def trial_path(directory, key):
    return directory / ('trial-' + hashlib.sha256(key.encode()).hexdigest()[:24])


def reusable_trials(entries, executable, target):
    """Index exact successful configurations from campaigns with this binary.

    A cached result is evidence only when the original campaign kept its
    executable, the model/properties digests still match, and the completed
    run used cgroup-v2. Old failures are deliberately retried.
    """
    binary = hashlib.sha256(pathlib.Path(executable).read_bytes()).hexdigest()
    by_id = {entry['id']: entry for entry in entries}
    index = {}
    runs_root = ROOT / 'runs'
    if not runs_root.is_dir():
        return index
    for campaign in sorted(runs_root.iterdir()):
        if not campaign.is_dir() or campaign.resolve() == target.resolve():
            continue
        snapshot = campaign / 'mcc.exe'
        if not snapshot.is_file() or hashlib.sha256(snapshot.read_bytes()).hexdigest() != binary:
            continue
        state_path = campaign / 'campaign.json'
        if not state_path.is_file():
            continue
        try:
            state = json.loads(state_path.read_text())
        except (OSError, ValueError):
            continue
        for old_key in state.get('completed', []):
            try:
                old_dir = trial_path(campaign, old_key) if ':' in old_key else campaign / ('trial-' + old_key)
                if ':' in old_key:
                    instance, exam, encoded = old_key.split(':', 2)
                    options = json.loads(encoded)
                else:
                    metadata = json.loads((old_dir / 'trial.json').read_text())
                    trial = metadata.get('trial', metadata)
                    instance, exam = trial['instance'], trial['exam']
                    options = trial['options']
                entry = by_id[instance]
                result_path = old_dir / 'result.json'
                if not result_path.is_file():
                    continue
                result = json.loads(result_path.read_text())
                if result.get('status') != 'SOLVED' or result.get('isolation') != 'cgroup-v2':
                    continue
                if result.get('reference_disagreement') or result.get('model_sha256') != entry['sha256']:
                    continue
                property_row = next((p for p in entry.get('properties', [])
                                     if pathlib.Path(p['path']).stem == exam), None)
                expected_properties = property_row['sha256'] if property_row else None
                if result.get('properties_sha256') != expected_properties:
                    continue
                config = result.get('config', {})
                if float(config.get('timeout', 0)) < 30:
                    continue
                if any(str(config.get(name)) != str(value) for name, value in options.items()):
                    continue
                identity = reuse_key(entry, exam, options)
                index.setdefault(identity, []).append((result_path, campaign.name))
            except (KeyError, TypeError, ValueError, OSError):
                continue
    return index


def reuse_trial(source, campaign_name, destination, key, directory):
    destination.mkdir(parents=True, exist_ok=True)
    result = json.loads(source.read_text())
    result['run_id'] = str(destination)
    result['reused_from'] = str(source.parent)
    result['reused_from_campaign'] = campaign_name
    atomic(destination / 'result.json', result)
    atomic(destination / 'trial.json', dict(key=key, reused_from=str(source.parent),
                                             reused_from_campaign=campaign_name))
    return result


def rank(run):
    if run.get('status') != 'SOLVED' or run.get('reference_disagreement') or run.get('isolation') != 'cgroup-v2':
        return None
    return (-len(run.get('result', {}).get('verdicts', {})),
            run['elapsed_seconds'], run['peak_rss_kib'])


def nupn_failure(result, options):
    if result.get('status') != 'UNSUPPORTED':
        return None
    message = result.get('message', '')
    if options['encoding'] == 'nupn' and message == 'NUPN unit safety needs a stronger invariant certificate':
        return 'encoding:nupn'
    if message == 'NUPN metadata absent' and (options['encoding'] == 'nupn' or options['order'] == 'nupn' or options.get('event-groups') == 'nupn'):
        return 'metadata:nupn'
    return None


def pruned(state, entry, options):
    proofs = state.get('pruned', {}).get(entry['id'], {})
    return ((options['encoding'] == 'nupn' and 'encoding:nupn' in proofs)
            or ((options['encoding'] == 'nupn' or options['order'] == 'nupn' or options.get('event-groups') == 'nupn') and 'metadata:nupn' in proofs))


def select_section(entry, exam, directory, executable):
    path = ROOT / 'strategies' / str(entry['edition']) / (entry['id'] + '.yaml')
    config = json.loads(subprocess.check_output([executable, '--yaml-json', str(path)], text=True))
    section = config['exams'].setdefault(exam, dict(state='untested', evidence=[]))
    current = []
    for trial in section.get('evidence', []):
        run_dir = pathlib.Path(trial)
        # Keep earlier evidence, but do not compare different solver campaigns.
        if run_dir.parent.resolve() == directory.resolve() and (run_dir / 'result.json').exists():
            current.append(json.loads((run_dir / 'result.json').read_text()))
    solved = [r for r in current if rank(r) is not None]
    if solved:
        best = min(solved, key=rank)
        section.update(state='selected', options=best['config'], result=best['result'],
                       resources={k: best[k] for k in ['elapsed_seconds', 'peak_rss_kib', 'cpu_seconds']},
                       selected_run=best['run_id'], code_revision=best['code_revision'],
                       source_sha256=best['source_sha256'], model_sha256=best['model_sha256'],
                       properties_sha256=best['properties_sha256'], campaign=directory.name)
    elif current:
        # An unsupported configuration does not prove the entire exam unsupported.
        section.update(state='no_successful_run', options=None, campaign=directory.name)
        for key in ['selected_run', 'result', 'resources', 'code_revision', 'source_sha256']:
            section.pop(key, None)
    if current:
        section['trial_statuses'] = dict(collections.Counter(r['status'] for r in current))
    atomic(path, config)
    return bool(solved)


def record_evidence(entry, exam, run_dir, directory, executable):
    path = ROOT / 'strategies' / str(entry['edition']) / (entry['id'] + '.yaml')
    config = json.loads(subprocess.check_output([executable, '--yaml-json', str(path)], text=True))
    section = config['exams'].setdefault(exam, dict(state='untested', evidence=[]))
    if str(run_dir) not in section['evidence']:
        section['evidence'].append(str(run_dir))
        atomic(path, config)
    return select_section(entry, exam, directory, executable)


def cgroup_root():
    raw = os.environ.get('MCC_CGROUP_ROOT')
    if raw:
        root = pathlib.Path(raw).resolve()
    else:
        entry = next(line for line in pathlib.Path('/proc/self/cgroup').read_text().splitlines() if line.startswith('0::'))
        root = pathlib.Path('/sys/fs/cgroup') / entry.split('::', 1)[1].lstrip('/')
    if not str(root).startswith('/sys/fs/cgroup/') and root != pathlib.Path('/sys/fs/cgroup'):
        raise RuntimeError('MCC_CGROUP_ROOT must be a delegated cgroup under /sys/fs/cgroup')
    if 'memory' not in (root / 'cgroup.controllers').read_text().split():
        raise RuntimeError('memory controller unavailable')
    return root


def configure_group(group):
    (group / 'memory.max').write_text(str(16 * 1024**3))
    (group / 'memory.swap.max').write_text('0')


def remove_group(group):
    events = group / 'cgroup.events'
    if events.exists() and 'populated 1' in events.read_text():
        (group / 'cgroup.kill').write_text('1')
        deadline = time.monotonic() + 2
        while 'populated 1' in events.read_text() and time.monotonic() < deadline:
            time.sleep(0.01)
    group.rmdir()


def print_summary(state, state_path, verbose=False):
    summary = state if verbose else {k: v for k, v in state.items() if k not in ('completed', 'pruned')}
    summary = dict(summary, completed_count=len(state['completed']), campaign_path=str(state_path))
    print(json.dumps(summary, indent=2))


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument('--edition', type=int, default=2026)
    ap.add_argument('--budget', default='2h')
    ap.add_argument('--campaign', default='pilot-2026')
    ap.add_argument('--executable', required=True)
    ap.add_argument('--exams', help='Comma-separated exam names to run (default: all available exams)')
    ap.add_argument('--instances-file', type=pathlib.Path,
                    help='Optional newline-delimited instance IDs (blank lines and # comments are ignored)')
    ap.add_argument('--exam-first', action='store_true', help='Prioritize coverage across selected exams before testing many solver variants')
    ap.add_argument('--plan', type=int, metavar='N', help='Show the first N planned trials, without running or modifying anything')
    ap.add_argument('--preparation', type=pathlib.Path, help='Digest-verified report from mcc prepare; filter only after reduction')
    ap.add_argument('--no-reuse', action='store_true', help='Do not import exact solved trials from other campaigns using this executable')
    ap.add_argument('--verbose', action='store_true', help='Also print the full completed-trial list')
    args = ap.parse_args()
    if pathlib.Path(args.campaign).name != args.campaign:
        raise ValueError('campaign must be a simple name')
    selected_exams = None
    if args.exams:
        requested = [name.strip() for name in args.exams.split(',') if name.strip()]
        unknown = sorted(set(requested) - set(EXAMS))
        if unknown:
            raise ValueError('unknown exams: ' + ', '.join(unknown))
        if not requested or len(requested) != len(set(requested)):
            raise ValueError('--exams must contain unique exam names')
        selected_exams = tuple(exam for exam in EXAMS if exam in requested)
    budget = duration(args.budget)
    if not math.isfinite(budget) or budget <= 0:
        raise ValueError('campaign budget must be finite and positive')
    entries = [e for e in json.loads((ROOT / 'catalogue.json').read_text())['instances'] if e['edition'] == args.edition]
    entries, selected_instances = filter_instances(entries, args.instances_file)
    if args.preparation:
        report = json.loads(args.preparation.read_text())
        if (report['edition'], report['bound'], report['solver_sha256']) != (args.edition, 'auto', preparation_identity(args.executable)):
            raise ValueError('preparation code, corpus or bound changed; regenerate the report')
        for entry in entries:
            row = report['instances'].get(entry['id'])
            if row:
                if row['model_sha256'] != entry['sha256']:
                    raise ValueError('preparation model digest mismatch: ' + entry['id'])
                entry['preparation'] = row
    directory = ROOT / 'runs' / args.campaign
    reuse_index = {} if args.no_reuse else reusable_trials(entries, args.executable, directory)
    if args.plan is not None:
        if args.plan < 1:
            raise ValueError('--plan must be positive')
        plan = []
        for e, exam, options in itertools.islice(trials(entries, selected_exams, args.exam_first), args.plan):
            key = trial_key(e, exam, options)
            candidates = reuse_index.get(reuse_key(e, exam, options), [])
            plan.append(dict(instance=e['id'], family=e['family'], places=e['places'], transitions=e['transitions'],
                             exam=exam, options=options, preparation=e.get('preparation', {}).get('layouts', {}).get(options['encoding']),
                             reusable_from=candidates[0][1] if candidates else None))
        print(json.dumps(dict(edition=args.edition, exams=list(selected_exams) if selected_exams else 'all-available',
                              instances=selected_instances if selected_instances is not None else 'all-eligible',
                              scheduler='exam-first-diagonal-v1' if args.exam_first else 'coarse-algorithms-first-v4',
                              reusable_trials=sum(bool(x['reusable_from']) for x in plan), plan=plan), indent=2))
        return 0
    directory.mkdir(parents=True, exist_ok=True)
    with (directory / 'campaign.lock').open('a') as campaign_lock:
        try:
            fcntl.flock(campaign_lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
        except BlockingIOError as error:
            raise RuntimeError('campaign already running: ' + args.campaign) from error
        state_path = directory / 'campaign.json'
        state = json.loads(state_path.read_text()) if state_path.exists() else dict(
            edition=args.edition, elapsed_seconds=0, completed=[], status='running',
            exams=list(selected_exams) if selected_exams else None,
            instances=selected_instances)
        if state['edition'] != args.edition:
            raise ValueError('campaign edition mismatch')
        requested_exams = list(selected_exams) if selected_exams else None
        if state.get('exams') != requested_exams:
            raise ValueError('campaign exam selection mismatch; use a new campaign name')
        if state.get('instances') != selected_instances:
            raise ValueError('campaign instance selection mismatch; use a new campaign name')
        identity = hashlib.sha256()
        if args.preparation:
            identity.update(args.preparation.read_bytes())
        inputs = [pathlib.Path(args.executable), ROOT / 'catalogue.json', ROOT / 'converters.json'] + sorted(pathlib.Path('scripts').glob('*.py'))
        if (ROOT / 'references.json').exists():
            inputs.append(ROOT / 'references.json')
        for path in inputs:
            identity.update(str(path).encode())
            identity.update(path.read_bytes())
        identity = identity.hexdigest()
        if state.get('solver_sha256', identity) != identity and state['completed']:
            raise ValueError('campaign solver or corpus changed; start a new campaign')
        state['solver_sha256'] = identity
        scheduler = 'exam-first-diagonal-v1' if args.exam_first else 'coarse-algorithms-first-v4'
        if state.get('scheduler', scheduler) != scheduler and state['completed']:
            raise ValueError('campaign scheduler mismatch; use a new campaign name')
        state['scheduler'] = scheduler
        state.setdefault('pruned', {})
        snapshot = directory / 'mcc.exe'
        if not snapshot.exists():
            shutil.copy2(args.executable, snapshot)
        elif hashlib.sha256(snapshot.read_bytes()).hexdigest() != hashlib.sha256(pathlib.Path(args.executable).read_bytes()).hexdigest():
            raise ValueError('campaign executable snapshot mismatch')
        try:
            root = cgroup_root()
            probe = root / ('mcc-probe-' + str(os.getpid()))
            probe.mkdir()
            try:
                configure_group(probe)
            finally:
                remove_group(probe)
        except (OSError, RuntimeError, StopIteration) as error:
            state.update(status='INTERNAL_ERROR', infrastructure_error='cgroup-v2 memory isolation unavailable: ' + str(error))
            atomic(state_path, state)
            print_summary(state, state_path, args.verbose)
            return 2
        completed = set(state['completed'])
        by_id = {e['id']: e for e in entries}
        statuses = collections.Counter()
        selected = set()
        # Reconstruct pruning and YAML after a crash between committing a result,
        # recording completion, and publishing the selected section.
        for key in state['completed']:
            instance, exam, encoded = key.split(':', 2)
            run_dir = trial_path(directory, key)
            result = json.loads((run_dir / 'result.json').read_text())
            statuses[result['status']] += 1
            reason = nupn_failure(result, json.loads(encoded))
            if reason:
                state['pruned'].setdefault(instance, {})[reason] = str(run_dir)
            entry = by_id[instance]
            path = ROOT / 'strategies' / str(entry['edition']) / (instance + '.yaml')
            config = json.loads(subprocess.check_output([args.executable, '--yaml-json', str(path)], text=True))
            section = config['exams'].setdefault(exam, dict(state='untested', evidence=[]))
            if str(run_dir) not in section['evidence']:
                section['evidence'].append(str(run_dir))
                atomic(path, config)
        for instance, exam in {tuple(key.split(':', 2)[:2]) for key in state['completed']}:
            if select_section(by_id[instance], exam, directory, args.executable):
                selected.add((instance, exam))
        state.update(status='running')
        state.pop('infrastructure_error', None)
        start, prior = time.monotonic(), state['elapsed_seconds']
        reused_count = int(state.get('reused_count', 0))
        for entry, exam, options in trials(entries, selected_exams, args.exam_first):
            elapsed = prior + time.monotonic() - start
            if elapsed >= budget:
                break
            key = trial_key(entry, exam, options)
            if key in completed or pruned(state, entry, options):
                continue
            run_dir = trial_path(directory, key)
            reusable = reuse_index.get(reuse_key(entry, exam, options), [])
            if reusable:
                source, source_campaign = reusable[0]
                result = reuse_trial(source, source_campaign, run_dir, key, directory)
                completed.add(key)
                state['completed'].append(key)
                reused_count += 1
                state['reused_count'] = reused_count
                statuses[result['status']] += 1
                state['trial_statuses'] = dict(statuses)
                atomic(state_path, state)
                if record_evidence(entry, exam, run_dir, directory, args.executable):
                    selected.add((entry['id'], exam))
                state['selected_sections'] = len(selected)
                state['instances_tried'] = len({k.split(':', 1)[0] for k in state['completed']})
                atomic(state_path, state)
                continue
            group = root / ('mcc-' + str(os.getpid()))
            group.mkdir()
            try:
                configure_group(group)
                timeout = min(30, budget - elapsed)
                command_args = [str(ROOT / entry['model']), '--exam', exam, '--workers', '4',
                                '--timeout', str(timeout), '--memory', '16GiB']
                for name, value in options.items():
                    command_args.extend(['--' + name, str(value)])
                properties = next((p for p in entry['properties'] if pathlib.Path(p['path']).stem == exam), None)
                if properties:
                    command_args.extend(['--properties', str(ROOT / properties['path'])])
                command = [sys.executable, 'scripts/mcc_run.py', '--executable', args.executable,
                           '--run-dir', str(run_dir), '--cgroup', str(group), '--'] + command_args
                saved = run_dir / 'result.json'
                if saved.exists():
                    result = json.loads(saved.read_text())
                    prior += result.get('elapsed_seconds', 0)
                else:
                    process = subprocess.run(command, capture_output=True, text=True)
                    result = json.loads(process.stdout)
                    if not saved.exists():
                        result.setdefault('run_id', str(run_dir))
                        result['launch_command'] = command
                        atomic(saved, result)
            finally:
                remove_group(group)
            completed.add(key)
            state['completed'].append(key)
            reason = nupn_failure(result, options)
            if reason:
                state['pruned'].setdefault(entry['id'], {})[reason] = str(run_dir)
            statuses[result['status']] += 1
            state['elapsed_seconds'] = prior + time.monotonic() - start
            state['trial_statuses'] = dict(statuses)
            atomic(state_path, state)
            if record_evidence(entry, exam, run_dir, directory, args.executable):
                selected.add((entry['id'], exam))
            state['selected_sections'] = len(selected)
            state['instances_tried'] = len({k.split(':', 1)[0] for k in state['completed']})
            atomic(state_path, state)
        elapsed = prior + time.monotonic() - start
        state.update(status='budget_exhausted' if elapsed >= budget else 'completed', elapsed_seconds=elapsed,
                     trial_statuses=dict(statuses), selected_sections=len(selected))
        atomic(state_path, state)
        print_summary(state, state_path, args.verbose)
        return 0


if __name__ == '__main__':
    try:
        sys.exit(main())
    except Exception as error:
        print(json.dumps(dict(status='INTERNAL_ERROR', message=str(error))))
        sys.exit(2)
