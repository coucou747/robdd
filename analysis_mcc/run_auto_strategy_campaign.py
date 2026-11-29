#!/usr/bin/env python3
"""Benchmark only --auto-strat, or replay the planner on prior successes."""

import argparse
from collections import Counter, defaultdict, deque
from concurrent.futures import FIRST_COMPLETED, ThreadPoolExecutor, wait
import fcntl
import json
import math
import os
from pathlib import Path
import shutil
import signal
import subprocess
import sys
import time

PROJECT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(PROJECT / 'scripts'))
from mcc_data import atomic, sha
from mcc_run import run
from mcc_sweep import EXAMS, configure_group, duration, exams, remove_group

CPUS = ([0, 2, 4, 6], [8, 10, 12, 14])
KINDS = ('pt', 'colored')
COMPLETED_STATUSES = {
    'SOLVED', 'TIMEOUT', 'OUT_OF_MEMORY', 'BOUND_EXCEEDED',
    'UNSUPPORTED', 'INVALID_INPUT', 'INTERNAL_ERROR',
}


def read(path):
    return json.loads(Path(path).read_text())


def size(entry):
    return (entry['places'] + entry['transitions'], entry['bytes'], entry['id'])


def panel(catalogue):
    """Order every eligible case, starting with all kind/exam strata."""
    buckets = {kind: {exam: defaultdict(list) for exam in EXAMS} for kind in KINDS}
    for entry in catalogue['instances']:
        if entry['edition'] != catalogue['edition'] or entry['kind'] not in buckets or entry.get('error'):
            continue
        for exam in exams(entry):
            buckets[entry['kind']][exam][entry['family']].append(entry)

    def stream(kind):
        families_seen = Counter()
        exam_queues = buckets[kind]
        for exam_index, (exam, families) in enumerate(exam_queues.items()):
            for family_index, family in enumerate(sorted(families)):
                entries = sorted(families[family], key=size)
                rotation = (family_index + exam_index) % 3
                # Rotate small, medium and large representatives across exams.
                indices = list(dict.fromkeys([0, len(entries)//2, len(entries)-1]))
                indices = indices[rotation % len(indices):] + indices[:rotation % len(indices)]
                indices.extend(i for i in range(len(entries)) if i not in indices)
                families[family] = deque(entries[i] for i in indices)
        while any(exam_queues.values()):
            for exam, families in exam_queues.items():
                if not families:
                    continue
                family = min(families, key=lambda name: (families_seen[name], name))
                entry = families[family].popleft()
                families_seen[family] += 1
                if not families[family]:
                    del families[family]
                prop = next((p for p in entry['properties'] if Path(p['path']).stem == exam), None)
                yield dict(instance=entry['id'], kind=kind, family=family, exam=exam,
                           places=entry['places'], transitions=entry['transitions'],
                           model=entry['model'], model_sha256=entry['sha256'],
                           properties=prop['path'] if prop else None,
                           properties_sha256=prop['sha256'] if prop else None)

    streams = {kind: stream(kind) for kind in KINDS}
    for _ in EXAMS:
        for kind in KINDS:
            item = next(streams[kind], None)
            if item is not None:
                yield item
    while streams:
        for kind in ('pt', 'colored', 'pt', 'pt'):
            if kind in streams:
                item = next(streams[kind], None)
                if item is None:
                    del streams[kind]
                else:
                    yield item


def corpus_path(filename):
    if not isinstance(filename, str):
        return None
    parts = Path(filename).parts
    if 'corpus' not in parts:
        return None
    return Path(*parts[parts.index('corpus'):]).as_posix()


def prioritize(cases, runs):
    """Use the last completed result for the same model and full exam."""
    inputs = {(case['model'], case['exam'], case['properties']): case for case in cases}
    latest = {}
    for path in runs.rglob('result.json'):
        try:
            timestamp = path.stat().st_mtime_ns
            result = read(path)
        except (OSError, ValueError):
            continue
        if not isinstance(result, dict):
            continue
        status = result.get('status')
        if not isinstance(status, str) or status not in COMPLETED_STATUSES:
            continue
        command = result.get('command')
        if not isinstance(command, list) or len(command) < 3 or command[1] != '--child':
            continue
        options = {key: value for key, value in zip(command[3:], command[4:])
                   if key in ('--exam', '--properties')}
        properties = options.get('--properties')
        property_path = corpus_path(properties)
        if properties is not None and property_path is None:
            continue
        exam = options.get('--exam', 'StateSpace')
        case = inputs.get((corpus_path(command[2]), exam, property_path))
        if case is None:
            continue
        if any(result.get(key) not in (None, case[key])
               for key in ('model_sha256', 'properties_sha256')):
            continue
        pair = (case['instance'], exam)
        if result.get('reference_disagreement'):
            status = 'REFERENCE_DISAGREEMENT'
        record = (timestamp, str(path), status)
        if pair not in latest or record[:2] > latest[pair][:2]:
            latest[pair] = record

    buckets = {'failed': [], 'untested': [], 'solved': []}
    for case in cases:
        previous = latest.get((case['instance'], case['exam']))
        if previous is None:
            buckets['untested'].append(dict(case, priority='untested'))
        else:
            _, path, status = previous
            priority = 'solved' if status == 'SOLVED' else 'failed'
            buckets[priority].append(dict(case, priority=priority, previous_status=status,
                                          previous_result=path))
    return [case for bucket in buckets.values() for case in bucket]


def model_args(case, data):
    model = data / case['model']
    properties = data / case['properties'] if case['properties'] else None
    if sha(model) != case['model_sha256'] or (sha(properties) if properties else None) != case['properties_sha256']:
        raise ValueError(f"Input digest changed for {case['instance']} / {case['exam']}")
    args = [str(model), '--exam', case['exam']]
    if properties:
        args += ['--properties', str(properties)]
    return args


def physical_cpu_slot():
    """Select four available CPUs from distinct physical cores."""
    slot, cores = [], set()
    for cpu in sorted(os.sched_getaffinity(0)):
        topology = Path(f'/sys/devices/system/cpu/cpu{cpu}/topology/thread_siblings_list')
        siblings = topology.read_text().strip()
        if siblings in cores:
            continue
        cores.add(siblings)
        slot.append(cpu)
        if len(slot) == 4:
            return slot
    raise ValueError('The MCC campaign needs four available physical cores.')


def pinned_converters(lock, env, *, local_paths=None):
    local_paths = local_paths or {}
    commands = {}
    for kind, variable, default in (('spot', 'MCC_SPOT', 'ltl2tgba'), ('unfolder', 'MCC_UNFOLDER', 'mcc-unfold')):
        names = [env[variable]] if env.get(variable) else [local_paths.get(variable), default]
        for name in filter(None, names):
            path = shutil.which(name, path=env.get('PATH'))
            if path is not None and sha(Path(path)) == lock[kind]['binary_sha256']:
                commands[variable] = str(Path(path).resolve())
                break
        else:
            if kind == 'spot':
                raise ValueError(f'Missing pinned MCC converter: {variable}')
    spot_lib = Path(commands['MCC_SPOT']).parent.parent / 'lib'
    for name, digest in lock['spot'].get('libraries', {}).items():
        library = spot_lib / name
        if not library.is_file() or sha(library) != digest:
            raise ValueError(f'Spot library differs from converter lock: {name}')
    return commands


def init(directory, binary, budget, trial_timeout, *, single_slot=False, prioritize_failures=False):
    directory.mkdir(parents=True, exist_ok=True)
    runtime = directory / 'runtime'
    metadata = runtime / 'data_mcc'
    for path in (metadata, runtime / 'scripts', runtime / 'analysis_mcc'):
        path.mkdir(parents=True, exist_ok=True)
    for name in ('catalogue.json', 'converters.json', 'references.json'):
        shutil.copy2(PROJECT / 'data_mcc' / name, metadata / name)
    (metadata / 'corpus').symlink_to(PROJECT / 'data_mcc/corpus', target_is_directory=True)
    for script in (PROJECT / 'scripts').glob('*.py'):
        shutil.copy2(script, runtime / 'scripts')
    shutil.copy2(__file__, runtime / 'analysis_mcc')
    shutil.copy2(binary, directory / 'mcc.exe')
    commands = pinned_converters(read(metadata / 'converters.json'), os.environ)
    catalogue = read(metadata / 'catalogue.json')
    cases = list(panel(catalogue))
    if prioritize_failures:
        cases = prioritize(cases, PROJECT / 'data_mcc/runs')
    plan = dict(edition=catalogue['edition'], budget_seconds=budget, trial_timeout_seconds=trial_timeout,
                binary_sha256=sha(directory / 'mcc.exe'), catalogue_sha256=sha(metadata / 'catalogue.json'),
                engine_revision=subprocess.check_output(['git', 'rev-parse', 'HEAD'], cwd=PROJECT, text=True).strip(),
                engine_dirty=bool(subprocess.check_output(['git', 'status', '--porcelain'], cwd=PROJECT)),
                converters=commands, converter_lock_sha256=sha(metadata / 'converters.json'),
                references_sha256=sha(metadata / 'references.json'),
                scripts={p.name:sha(p) for p in sorted((runtime / 'scripts').glob('*.py'))},
                driver_sha256=sha(Path(__file__)), workers_per_trial=4,
                cpu_slots=[physical_cpu_slot()] if single_slot else CPUS,
                memory_gib=16, aggregate_memory_gib=17 if single_slot else 28, swap_bytes=0,
                options={'auto-strat': True}, cases=cases)
    if prioritize_failures:
        plan['priority_counts'] = dict(Counter(case['priority'] for case in cases))
    atomic(directory / 'plan.json', plan)
    return plan


def worker(directory, number, group, slot, timeout):
    plan = read(directory / 'plan.json')
    case = plan['cases'][number]
    os.sched_setaffinity(0, plan['cpu_slots'][slot])
    os.environ.update(plan['converters'])
    os.chdir(PROJECT)
    args = model_args(case, PROJECT / 'data_mcc')
    args += ['--auto-strat', '--workers', str(plan['workers_per_trial']),
             '--memory', f"{plan['memory_gib']}GiB", '--timeout', str(timeout)]
    destination = directory / f'trial-{number+1:05d}'
    group.mkdir()
    try:
        configure_group(group)
        result = run(str(directory / 'mcc.exe'), args, destination, group)
    finally:
        remove_group(group)
    value = result.get('result', {})
    history_path = destination / 'auto-strategy-history.json'
    history = value.get('auto_strategy_history') or (read(history_path) if history_path.exists() else [])
    record = dict(case, number=number, timeout_seconds=timeout, auto_strategy_history=history,
                  auto_strategy=history[-1] if history else None, result_path=str(destination / 'result.json'),
                  verdict_count=len(value.get('verdicts', {})), states=value.get('states'))
    record.update({k: result.get(k) for k in ('status','elapsed_seconds','cpu_seconds','cgroup_peak_bytes',
                   'reference_checked','reference_disagreement','last_progress','message','isolation')})
    if result.get('isolation') != 'cgroup-v2':
        raise RuntimeError(f"Trial was not isolated: {result.get('message')}")
    if result['status'] == 'SOLVED':
        if not history or value.get('auto_strategy') != history[-1]:
            raise RuntimeError('Solved trial did not record the applied strategy')
        if (result['model_sha256'], result.get('properties_sha256')) != (case['model_sha256'], case['properties_sha256']):
            raise RuntimeError('Solver input fingerprints do not match the plan')
    atomic(destination / 'trial.json', record)
    print(json.dumps(record), flush=True)


def campaign(directory, binary, budget, trial_timeout, *, single_slot=False, prioritize_failures=False):
    directory.mkdir(parents=True, exist_ok=True)
    with (directory / 'campaign.lock').open('a') as lock:
        fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
        if (directory / 'plan.json').exists():
            raise ValueError('Campaign already has a plan. Use a new directory.')
        plan = init(directory, binary, budget, trial_timeout, single_slot=single_slot,
                    prioritize_failures=prioritize_failures)
        location = next(line[3:] for line in Path('/proc/self/cgroup').read_text().splitlines() if line.startswith('0::'))
        supervisor = Path('/sys/fs/cgroup') / location.lstrip('/')
        if supervisor.name != 'supervisor':
            raise RuntimeError('Run in a systemd service with a delegated supervisor subgroup.')
        root = supervisor.parent
        (root / 'cgroup.subtree_control').write_text('+memory\n')
        start = time.monotonic()
        rows = []
        active = {}
        statuses = Counter()
        decision_counts = Counter()
        coverage = defaultdict(Counter)
        families_seen = set()
        report = dict(status='running', started_utc=time.strftime('%Y-%m-%dT%H:%M:%SZ', time.gmtime()),
                      plan_pairs=len(plan['cases']), budget_seconds=budget, trials=rows,
                      engine_revision=plan['engine_revision'], engine_dirty=plan['engine_dirty'],
                      binary_sha256=plan['binary_sha256'],
                      source_plan=str(directory / 'plan.json'), service_cgroup=str(root))
        if prioritize_failures:
            report['priority_counts'] = plan['priority_counts']

        def save():
            report.update(completed=len(rows), elapsed_seconds=time.monotonic()-start,
                          active=list(active.values()), statuses=dict(statuses), auto_choices=dict(decision_counts),
                          families_seen=len(families_seen), coverage={k:dict(v) for k,v in coverage.items()})
            atomic(directory / 'summary.json', report)

        runner = directory / 'runtime/analysis_mcc' / Path(__file__).name
        pending = iter(enumerate(plan['cases']))

        def launch(pool, slot):
            remaining = budget - (time.monotonic() - start)
            if remaining <= 0.5:
                return
            item = next(pending, None)
            if item is None:
                return
            number, case = item
            group = root / f'trial-{number+1:05d}'
            argv = [sys.executable, str(runner), '--worker', str(directory), str(number),
                    str(group), str(slot), str(min(trial_timeout, remaining))]
            job = pool.submit(subprocess.check_output, argv, cwd=PROJECT, text=True)
            active[job] = dict(number=number, slot=slot, instance=case['instance'], exam=case['exam'])

        save()
        try:
            slot_count = len(plan['cpu_slots'])
            with ThreadPoolExecutor(max_workers=slot_count) as pool:
                for slot in range(slot_count):
                    launch(pool, slot)
                save()
                while active:
                    done, _ = wait(active, return_when=FIRST_COMPLETED)
                    for job in done:
                        slot = active.pop(job)['slot']
                        row = json.loads(job.result())
                        rows.append(row)
                        statuses[row['status']] += 1
                        coverage[f"{row['kind']}/{row['exam']}"][row['status']] += 1
                        families_seen.add(row['family'])
                        choice = row['auto_strategy']
                        decision_counts[choice['reason'] if choice else 'not_selected'] += 1
                        print(row['instance'], row['exam'], row['status'],
                              choice['reason'] if choice else '-', flush=True)
                        launch(pool, slot)
                    save()
        except Exception as error:
            report.update(status='error', infrastructure_error=str(error))
            save()
            raise
        report.update(status='completed' if len(rows) == len(plan['cases']) else 'budget_exhausted',
                      aggregate_memory_events=dict(l.split() for l in (root/'memory.events.local').read_text().splitlines()))
        save()


def profile_signature(choice):
    options = {key:value for key,value in choice['options'].items() if key not in
               ('timeout', 'memory', 'workers', 'diagnostics', 'exam')}
    return options, choice['implementation']


def replay(summary, binary, output, timeout):
    source = read(summary)
    source_plan = read(source['source_plan'])
    env = {**source_plan['converters'], **os.environ}
    if 'LD_LIBRARY_PATH' not in env and env.get('MCC_SPOT'):
        env['LD_LIBRARY_PATH'] = str(Path(env['MCC_SPOT']).parent.parent / 'lib')
    digest = sha(binary)
    rows = []
    report = dict(source_summary=str(summary), binary_sha256=digest, trials=rows, statuses={})
    statuses = Counter()
    for case in source['trials']:
        if case['status'] != 'SOLVED' or case.get('reference_disagreement'):
            continue
        directory = Path(case['result_path']).parent
        history = directory / 'bound-history.json'
        args = [str(binary), '--inspect-auto-strat',
                *model_args(case, PROJECT / 'data_mcc'), '--timeout', str(timeout)]
        if history.exists():
            args += ['--bound-history', str(history)]
        execution = subprocess.Popen(args, cwd=PROJECT, env=env, start_new_session=True, text=True,
                                     stdout=subprocess.PIPE, stderr=subprocess.PIPE)
        try:
            stdout, _ = execution.communicate(timeout=timeout)
            candidate = json.loads(stdout)
        except subprocess.TimeoutExpired:
            try:
                os.killpg(execution.pid, signal.SIGKILL)
            except ProcessLookupError:
                pass
            execution.communicate()
            candidate = dict(status='TIMEOUT')
        except ValueError:
            candidate = dict(status='INTERNAL_ERROR', message='Invalid strategy inspection JSON')
        before = case['auto_strategy_history']
        after = candidate.get('auto_strategy_history', [])
        status = candidate.get('status')
        if status == 'PREPARED':
            same = list(map(profile_signature,before)) == list(map(profile_signature,after))
            status = 'SAME_PROFILE' if same else 'CHANGED_PROFILE'
        statuses[status] += 1
        rows.append(dict(instance=case['instance'], exam=case['exam'], status=status,
                         before=before, after=after, message=candidate.get('message')))
        report['statuses'] = dict(statuses)
        atomic(output, report)
    atomic(output, report)


def main():
    if len(sys.argv) > 1 and sys.argv[1] == '--worker':
        _, _, directory, number, group, slot, timeout = sys.argv
        worker(Path(directory), int(number), Path(group), int(slot), float(timeout))
        return
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--directory', type=Path)
    parser.add_argument('--binary', type=Path, default=PROJECT / '_build/default/bin/mcc.exe')
    parser.add_argument('--budget', type=duration, default=16 * 3600)
    parser.add_argument('--trial-timeout', type=duration, default=240)
    parser.add_argument('--single-slot', action='store_true',
                        help='run one trial at a time on four distinct physical cores')
    parser.add_argument('--prioritize-failures', action='store_true',
                        help='schedule previous failures, then untested cases, then previous successes')
    parser.add_argument('--replay', type=Path)
    parser.add_argument('--output', type=Path)
    args = parser.parse_args()
    if not all(math.isfinite(seconds) and seconds > 0 for seconds in (args.budget, args.trial_timeout)):
        parser.error('time limits must be finite and positive')
    binary = args.binary.resolve()
    if args.replay and args.output and not args.directory:
        replay(args.replay.resolve(), binary, args.output, args.trial_timeout)
    elif args.directory and not args.replay and not args.output:
        campaign(args.directory.resolve(), binary, args.budget, args.trial_timeout,
                 single_slot=args.single_slot, prioritize_failures=args.prioritize_failures)
    else:
        parser.error('use --directory for a campaign or --replay with --output for selection-only comparison')


if __name__ == '__main__':
    main()
