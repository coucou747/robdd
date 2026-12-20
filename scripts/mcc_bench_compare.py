"""Read-only comparisons of completed MCC tests and campaign histories."""

from collections import Counter, defaultdict
import json
from math import fsum
from mcc_reference import allows_partial, completed_answers, fields


def metric(before, after):
    """Keep unavailable measurements distinct from zero."""
    numeric = type(before) in (int, float) and type(after) in (int, float)
    return {'before': before, 'after': after,
            'delta': after - before if numeric else None,
            'ratio': after / before if numeric and before else None}


def cardinality_metric(before, after):
    result = metric(before, after)
    if isinstance(before, str) and isinstance(after, str) and before.isdecimal() and after.isdecimal():
        try:
            old, new = int(before), int(after)
            result['delta'] = str(new - old)
            result['ratio'] = new / old if old else None
        except (ValueError, OverflowError):
            pass
    return result


def numeric_metrics(before, after):
    return {key: metric(before.get(key), after.get(key))
            for key in sorted(before.keys() | after.keys())
            if (type(before.get(key)) in (int, float) or type(after.get(key)) in (int, float))}


def snapshot(job, campaign, scorecard=None):
    result = job['result'] or {}
    solver = result.get('solver') or {}
    status = solver.get('solver_status') if solver.get('reference_disagreement') else solver.get('status')
    usable = status == 'SOLVED' or (allows_partial(solver, status) and solver.get('partial'))
    answers = completed_answers(solver, job['exam']) if usable else {}
    score = None
    if scorecard is not None and (job['instance'], job['exam']) in scorecard.catalogue:
        verified, unverified = scorecard.score(job['instance'], job['exam'], solver)
        score = {group: {key: float(value) if key in {'points', 'potential_points', 'possible'} else value
                         for key, value in values.items()}
                 for group, values in (('verified', verified), ('unverified', unverified))}
    prefix = '/api/v1' if campaign == 'active' else f'/api/v1/archives/{campaign}'
    return {
        'id': job['id'], 'campaign': campaign, 'url': f"{prefix}/tests/{job['id']}",
        'instance': job['instance'], 'exam': job['exam'], 'source': job['source'],
        'options': job['options'], 'finished_at': job['finished_at'], 'attempts': job['attempts'],
        'outcome': result.get('outcome'), 'status': solver.get('status'),
        'partial': bool(solver.get('partial')), 'reference_disagreement': bool(solver.get('reference_disagreement')),
        'model_sha256': solver.get('model_sha256'), 'properties_sha256': solver.get('properties_sha256'),
        'build': result.get('build'), 'elapsed_seconds': result.get('elapsed_seconds'),
        'cgroup_peak_bytes': result.get('cgroup_peak_bytes'), 'timeout_seconds': result.get('timeout_seconds'),
        'memory_bytes': result.get('memory_bytes'), 'cpus': result.get('cpus'),
        'answers': dict(fields(answers.get('result', {}))), 'score': score,
    }


def public_snapshot(entry):
    return {**{key: value for key, value in entry.items() if key != 'answers'},
            'answer_count': len(entry['answers'])}


def same_input(before, after):
    if (before['instance'], before['exam']) != (after['instance'], after['exam']):
        return False
    if not before['model_sha256'] or not after['model_sha256']:
        return None  # Older failures may have no solver fingerprint.
    return (before['model_sha256'], before['properties_sha256']) == (
        after['model_sha256'], after['properties_sha256'])


def changed_values(before, after):
    return {key: {'before': before.get(key), 'after': after.get(key)}
            for key in sorted(before.keys() | after.keys())
            if key not in before or key not in after or before[key] != after[key]}


def score_delta(before, after):
    if before is None or after is None:
        return None
    return {group: numeric_metrics(before[group], after[group]) for group in ('verified', 'unverified')}


def compare(before, after):
    compatible = same_input(before, after)
    left, right = before['answers'], after['answers']
    lost, gained, changed = [], [], []
    regressions, improvements = [], []
    scores = None
    if compatible is not False:
        lost = [{'path': list(path), 'value': left[path]} for path in sorted(left.keys() - right.keys())]
        gained = [{'path': list(path), 'value': right[path]} for path in sorted(right.keys() - left.keys())]
        changed = [{'path': list(path), 'before': left[path], 'after': right[path]}
                   for path in sorted(left.keys() & right.keys())
                   if type(left[path]) is not type(right[path]) or left[path] != right[path]]
        if before['outcome'] == 'success' and after['outcome'] != 'success':
            regressions.append('success-lost')
        elif before['outcome'] != 'success' and after['outcome'] == 'success':
            improvements.append('success-gained')
        if lost:
            regressions.append('answers-lost')
        if gained:
            improvements.append('answers-gained')
        if after['reference_disagreement'] and not before['reference_disagreement']:
            regressions.append('reference-disagreement')
        if changed and not (before['reference_disagreement'] and not after['reference_disagreement']):
            regressions.append('answers-changed')
        scores = score_delta(before['score'], after['score'])
        if scores:
            for group, name in (('verified', 'points'), ('unverified', 'potential_points')):
                delta = scores[group][name]['delta']
                if delta < 0:
                    regressions.append(f'{group}-points-lost')
                elif delta > 0:
                    improvements.append(f'{group}-points-gained')
    classification = ('incompatible' if compatible is False else 'mixed' if regressions and improvements
                      else 'regression' if regressions else 'improvement' if improvements else 'unchanged')
    return {
        'before': public_snapshot(before), 'after': public_snapshot(after),
        'same_input': compatible, 'classification': classification,
        'regressions': regressions, 'improvements': improvements,
        'outcome': {'before': before['outcome'], 'after': after['outcome']},
        'elapsed_seconds': metric(before['elapsed_seconds'], after['elapsed_seconds']),
        'cgroup_peak_bytes': metric(before['cgroup_peak_bytes'], after['cgroup_peak_bytes']),
        'options_changed': changed_values(before['options'], after['options']),
        'answers': {'before': len(left), 'after': len(right), 'lost': lost, 'gained': gained, 'changed': changed}
                   if compatible is not False else None,
        'score': scores,
    }


def quality(entry):
    score = entry['score'] or {}
    return (not entry['reference_disagreement'], entry['outcome'] == 'success',
            score.get('verified', {}).get('points', 0), len(entry['answers']),
            score.get('unverified', {}).get('potential_points', 0))


def regressions(history, campaign, *, scope='latest'):
    """Compare to the best earlier compatible attempt, even after repeated failures."""
    by_case = defaultdict(list)
    for entry in history:
        by_case[entry['instance'], entry['exam']].append(entry)
    result = []
    for entries in by_case.values():
        candidates = range(len(entries)) if scope == 'history' else [len(entries) - 1]
        for index in candidates:
            after = entries[index]
            if scope == 'latest' and after['campaign'] != campaign:
                continue
            previous = [entry for entry in entries[:index] if same_input(entry, after) is not False]
            if not previous:
                continue
            # Reverse chronological order breaks quality ties in favour of the most recent attempt.
            before = max(reversed(previous), key=quality)
            change = compare(before, after)
            if change['regressions']:
                result.append(change)
    return sorted(result, key=lambda change: change['after']['finished_at'], reverse=True)


def regression_summary(changes):
    """Sum losses over the complete result set, independently of pagination.

    Improvements in other cases or score groups do not cancel regressions.
    Potential points stay distinct from points checked against references.
    """
    def lost(change, group, metric):
        delta = ((change.get('score') or {}).get(group, {}).get(metric) or {}).get('delta')
        return max(0, -delta) if delta is not None else 0
    verified = fsum(lost(change, 'verified', 'points') for change in changes)
    potential = fsum(lost(change, 'unverified', 'potential_points') for change in changes)
    return {'tests': len(changes), 'points_lost': verified + potential,
            'verified_points_lost': verified, 'potential_points_lost': potential}


def compare_campaigns(before, after):
    left = {(entry['instance'], entry['exam']): entry for entry in before}
    right = {(entry['instance'], entry['exam']): entry for entry in after}
    changes = []
    counts = Counter(dict.fromkeys(('regression', 'improvement', 'mixed', 'unchanged',
                                   'incompatible', 'only-before', 'only-after'), 0))
    for pair in sorted(left.keys() | right.keys()):
        if pair in left and pair in right:
            change = compare(left[pair], right[pair])
        else:
            change = {'before': public_snapshot(left[pair]) if pair in left else None,
                      'after': public_snapshot(right[pair]) if pair in right else None,
                      'classification': 'only-before' if pair in left else 'only-after',
                      'regressions': [], 'improvements': []}
        counts[change['classification']] += 1
        changes.append(change)
    return counts, changes


def read_progress(directory, job):
    try:
        path = directory / 'runs' / job['id'] / f"attempt-{job['attempts']:03}" / 'progress.json'
        progress = json.loads(path.read_text())
        return progress if isinstance(progress, dict) else {}
    except (OSError, ValueError, RecursionError):
        return {}


def diagnostics(before, before_dir, after, after_dir):
    """Compare the recorded final operation counters and phase checkpoints."""
    left, right = ((job.get('result') or {}).get('solver') or {} for job in (before, after))
    def operation_stats(solver):
        stats = solver.get('table_stats') or (solver.get('result') or {}).get('table_stats') or {}
        return stats.get('operations', {})
    a, b = map(operation_stats, (left, right))
    operations = {}
    for name in sorted(a.keys() | b.keys()):
        old, new = a.get(name, {}), b.get(name, {})
        operations[name] = numeric_metrics(old, new)
        def seconds(value):
            return (value['microseconds'] + value.get('active_microseconds', 0)) / 1e6 if 'microseconds' in value else None
        operations[name]['elapsed_seconds'] = metric(seconds(old), seconds(new))
    progress_before, progress_after = read_progress(before_dir, before), read_progress(after_dir, after)
    keys = ('step', 'phase', 'completed_phases', 'phase_variables', 'phase_compact_variables',
            'phase_round', 'phase_images', 'enumerated_states', 'enumerated_transitions')
    phase_keys = ('step', 'phase_variables', 'phase_compact_variables', 'phase_auxiliary_certificates',
                  'phase_auxiliary_proved', 'phase_auxiliary_closed_events', 'phase_auxiliary_bits_removed',
                  'phase_auxiliary_fallback_components', 'phase_auxiliary_compact_fallback_closed',
                  'phase_auxiliary_compact_fallback_rounds', 'phase_auxiliary_persistent_populations',
                  'phase_auxiliary_seconds', 'phase_auxiliary_transitive_spent')
    def phase_history(progress):
        return {tuple(entry['phase']): {key: entry[key] for key in phase_keys if key in entry}
                for entry in (progress.get('phase_auxiliary_history') or [])
                if isinstance(entry, dict) and isinstance(entry.get('phase'), list)
                and all(type(value) is int for value in entry['phase'])}
    old_phases, new_phases = (phase_history(progress) for progress in (progress_before, progress_after))
    return {
        'solver_config_changed': changed_values(left.get('config') or {}, right.get('config') or {}),
        'table_operations': operations,
        'progress': {key: (cardinality_metric if key.startswith('enumerated_') else metric)(
                         progress_before.get(key), progress_after.get(key))
                     for key in keys if key in progress_before or key in progress_after},
        'phases': [{'phase': list(phase), 'before': old_phases.get(phase), 'after': new_phases.get(phase),
                    'metrics': numeric_metrics(old_phases.get(phase, {}), new_phases.get(phase, {}))}
                   for phase in sorted(old_phases.keys() | new_phases.keys())],
    }
