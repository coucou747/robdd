#!/usr/bin/env python3
"""Sequential MCC selection, with small-first, fair rounds and resumable evidence."""
import argparse
import collections
import hashlib
import heapq
import itertools
import json
import os
import pathlib
import subprocess
import sys
import time
from mcc_data import ROOT, atomic

EXAMS = ('StateSpace', 'ReachabilityDeadlock', 'OneSafe', 'StableMarking',
         'QuasiLiveness', 'Liveness', 'UpperBounds', 'ReachabilityCardinality',
         'ReachabilityFireability', 'CTLCardinality', 'CTLFireability',
         'LTLCardinality', 'LTLFireability')
BASELINE = dict(strategy='bfs-frontier', relation='local', encoding='binary',
                order='pnml', group=8)


def duration(text):
    return float(text[:-1]) * {'h': 3600, 'm': 60, 's': 1}[text[-1]] if text[-1:] in ('h', 'm', 's') else float(text)


def grid():
    # Give different algorithms a chance before fine-tuning their group sizes.
    first = [BASELINE,
             dict(BASELINE, strategy='saturation'),
             dict(BASELINE, strategy='bfs-reached'),
             dict(BASELINE, relation='partitioned'),
             dict(BASELINE, relation='global'),
             dict(BASELINE, encoding='one-hot')]
    yield from (dict(options) for options in first)
    for strategy, relation, encoding, order, group in itertools.product(
            ['bfs-frontier', 'bfs-reached', 'saturation'], ['local', 'partitioned', 'global'],
            ['binary', 'one-hot', 'nupn'], ['pnml', 'interaction', 'nupn', 'leaf-6', 'hybrid'], [1, 8, 32]):
        if strategy == 'saturation' and relation == 'global':
            continue
        options = dict(strategy=strategy, relation=relation, encoding=encoding, order=order, group=group)
        if options not in first:
            yield options


def size(entry):
    # Relation construction matters as much as the number of state variables.
    return (entry['places'] + entry['transitions'], entry['places'],
            entry['transitions'], entry.get('bytes', 0), entry['id'])


def families(entries):
    result = {}
    for entry in entries:
        if entry['kind'] == 'pt' and not entry['error'] and entry['places'] <= 128:
            result.setdefault(entry['family'], []).append(entry)
    for rows in result.values():
        rows.sort(key=size)
    return result


def schedule(entries):
    """Instance rounds, ordered by the smallest available model of each family."""
    groups = families(entries)
    for index in range(max(map(len, groups.values()), default=0)):
        yield from sorted((rows[index] for rows in groups.values() if index < len(rows)), key=size)


def exams(entry):
    properties = {pathlib.Path(p['path']).stem for p in entry.get('properties', [])}
    return [exam for index, exam in enumerate(EXAMS) if index < 6 or exam in properties]


def trials(entries):
    """Dovetail instance, exam and configuration ranks across all families.

    Every family's first StateSpace baseline precedes any second examination
    or configuration. No family can consume its whole grid before the others.
    """
    groups = families(entries)
    options = tuple(grid())
    compact = tuple(o for o in options if o['encoding'] != 'one-hot')
    queue, seen = [], set()

    def push(family, instance_index, exam_index, option_index):
        key = family, instance_index, exam_index, option_index
        if key in seen or instance_index >= len(groups[family]):
            return
        entry = groups[family][instance_index]
        choices = options if 4 * entry['places'] <= 256 else compact
        if exam_index >= len(exams(entry)) or option_index >= len(choices):
            return
        seen.add(key)
        heapq.heappush(queue, (instance_index + exam_index + option_index,
                              option_index, size(entry), exam_index, family,
                              instance_index))

    for family in groups:
        push(family, 0, 0, 0)
    while queue:
        _, option_index, _, exam_index, family, instance_index = heapq.heappop(queue)
        entry = groups[family][instance_index]
        choices = options if 4 * entry['places'] <= 256 else compact
        push(family, instance_index + 1, exam_index, option_index)
        push(family, instance_index, exam_index + 1, option_index)
        push(family, instance_index, exam_index, option_index + 1)
        yield entry, exams(entry)[exam_index], dict(choices[option_index])


def trial_key(entry, exam, options):
    return entry['id'] + ':' + exam + ':' + json.dumps(options, sort_keys=True)


def trial_path(directory, key):
    return directory / ('trial-' + hashlib.sha256(key.encode()).hexdigest()[:24])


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
    if message == 'NUPN metadata absent' and (options['encoding'] == 'nupn' or options['order'] == 'nupn'):
        return 'metadata:nupn'
    return None


def pruned(state, entry, options):
    proofs = state.get('pruned', {}).get(entry['id'], {})
    return ((options['encoding'] == 'nupn' and 'encoding:nupn' in proofs)
            or ((options['encoding'] == 'nupn' or options['order'] == 'nupn') and 'metadata:nupn' in proofs))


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
    ap.add_argument('--plan', type=int, metavar='N', help='Show the first N planned trials, without running or modifying anything')
    ap.add_argument('--verbose', action='store_true', help='Also print the full completed-trial list')
    args = ap.parse_args()
    if pathlib.Path(args.campaign).name != args.campaign:
        raise ValueError('campaign must be a simple name')
    budget = duration(args.budget)
    if not 0 < budget <= 7200:
        raise ValueError('campaign budget must be between 0 and two hours')
    entries = [e for e in json.loads((ROOT / 'catalogue.json').read_text())['instances'] if e['edition'] == args.edition]
    if args.plan is not None:
        if args.plan < 1:
            raise ValueError('--plan must be positive')
        plan = [dict(instance=e['id'], family=e['family'], places=e['places'], transitions=e['transitions'],
                     exam=exam, options=options) for e, exam, options in itertools.islice(trials(entries), args.plan)]
        print(json.dumps(dict(edition=args.edition, plan=plan), indent=2))
        return 0
    directory = ROOT / 'runs' / args.campaign
    directory.mkdir(parents=True, exist_ok=True)
    state_path = directory / 'campaign.json'
    state = json.loads(state_path.read_text()) if state_path.exists() else dict(
        edition=args.edition, elapsed_seconds=0, completed=[], status='running')
    if state['edition'] != args.edition:
        raise ValueError('campaign edition mismatch')
    identity = hashlib.sha256()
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
    state['scheduler'] = 'small-first-diagonal-v2'
    state.setdefault('pruned', {})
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
    for entry, exam, options in trials(entries):
        elapsed = prior + time.monotonic() - start
        if elapsed >= budget:
            break
        key = trial_key(entry, exam, options)
        if key in completed or pruned(state, entry, options):
            continue
        run_dir = trial_path(directory, key)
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
