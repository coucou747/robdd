#!/usr/bin/env python3
"""Read-only MCC campaign analysis. No solver runs, YAML edits or controller imports."""
import argparse
import collections
import csv
import hashlib
import json
import math
import pathlib
import statistics
import xml.etree.ElementTree as ET

DEFAULTS = {'strategy': 'bfs-frontier', 'relation': 'local', 'encoding': 'binary',
            'order': 'pnml', 'group': '8', 'transition-repr': 'auto', 'event-order': 'pnml',
            'event-groups': 'size', 'batch-limit': '64', 'diagnostics': 'false',
            'reduction': 'structural', 'bound': 'auto', 'workers': '4', 'memory': '16GiB'}
PROFILES = {
    'frontier_auto': {}, 'chaining': {'strategy': 'chaining'},
    'delta_worklist': {'strategy': 'delta-worklist'},
    'block_support': {'strategy': 'block-closure', 'event-groups': 'support'},
    'full_set': {'strategy': 'bfs-reached'},
    'hierarchical': {'strategy': 'hierarchical-closure'},
    'frontier_relation': {'transition-repr': 'relation'},
    'frontier_global': {'relation': 'global', 'transition-repr': 'relation'},
    'frontier_partitioned': {'relation': 'partitioned', 'transition-repr': 'relation'},
}


def sha(path):
    digest = hashlib.sha256()
    with pathlib.Path(path).open('rb') as stream:
        for block in iter(lambda: stream.read(1024 * 1024), b''):
            digest.update(block)
    return digest.hexdigest()


def normalized(value):
    if isinstance(value, bool):
        return str(value).lower()
    return str(value)


def effective_options(key_options, result):
    params = dict(DEFAULTS)
    params.update({k: normalized(v) for k, v in key_options.items()})
    params.update({k: normalized(v) for k, v in result.get('config', {}).items()
                   if k not in ('exam', 'timeout')})
    command = result.get('command', [])
    # Failed workers need not emit config; retain the actual resource arguments.
    for index, arg in enumerate(command[:-1]):
        if arg.startswith('--') and arg != '--child' and not command[index + 1].startswith('--'):
            name = arg[2:]
            if name not in ('exam', 'properties', 'config'):
                params[name] = command[index + 1]
    timeout = float(params.pop('timeout', result.get('config', {}).get('timeout', 30)))
    return params, timeout


def load_trials(directory):
    state = json.loads((directory / 'campaign.json').read_text())
    keys = state['completed']
    if len(keys) != len(set(keys)):
        raise ValueError('duplicate completed trial keys')
    rows = []
    digest = hashlib.sha256()
    for key in keys:
        instance, exam, encoded = key.split(':', 2)
        path = directory / ('trial-' + hashlib.sha256(key.encode()).hexdigest()[:24]) / 'result.json'
        content = path.read_bytes()
        digest.update(key.encode()); digest.update(hashlib.sha256(content).digest())
        result = json.loads(content)
        params, timeout = effective_options(json.loads(encoded), result)
        rows.append(dict(instance=instance, exam=exam, options=params, timeout=timeout,
                         full_budget=timeout >= 29.999, result=result, path=str(path), key=key))
    actual = dict(collections.Counter(row['result']['status'] for row in rows))
    if 'trial_statuses' in state and actual != state['trial_statuses']:
        raise ValueError('status counters differ from campaign state')
    state = dict(state, analysis_results_sha256=digest.hexdigest())
    return state, rows


def success(row):
    r = row['result']
    return r['status'] == 'SOLVED' and not r.get('reference_disagreement') and r.get('isolation') == 'cgroup-v2'


def result_signature(row):
    r = row['result']['result']
    return json.dumps({k: r.get(k) for k in ['states', 'deadlocks', 'verdicts']}, sort_keys=True)


def consistency(rows):
    buckets = collections.defaultdict(list)
    for row in rows:
        if success(row):
            buckets[row['instance'], row['exam'], row['options']['bound'], row['result'].get('source_sha256')].append(row)
    differences = []
    for key, group in sorted(buckets.items()):
        if len({result_signature(row) for row in group}) > 1:
            differences.append(dict(instance=key[0], exam=key[1], bound=key[2],
                                    runs=[row['path'] for row in group]))
    return differences


def metric(row, name):
    if name == 'wall':
        return row['result'].get('elapsed_seconds')
    if name == 'cpu':
        return row['result'].get('cpu_seconds')
    if name == 'rss':
        value = row['result'].get('peak_rss_kib')
        return None if value is None else value * 1024
    if name == 'variables':
        return row['result'].get('result', {}).get('variables')
    if name == 'native_memory':
        return row['result'].get('result', {}).get('native_peak_bytes')
    return row['result'].get('result', {}).get('timings', {}).get(name)


def ratios(pairs, name, floor=0.1, unit="seconds"):
    values = []
    for base, other in pairs:
        a, b = metric(base, name), metric(other, name)
        if a is not None and b is not None and a > 0 and b > 0 and max(a, b) >= floor:
            values.append(a / b)
    return dict(pairs=len(values), minimum_pair_maximum=floor, unit=unit,
                median=(statistics.median(values) if values else None),
                geometric_mean=(math.exp(statistics.mean(map(math.log, values))) if values else None),
                faster_by_20_percent=sum(x >= 1.2 for x in values),
                slower_by_20_percent=sum(x <= 1 / 1.2 for x in values))


def pair_summary(pairs):
    both = [(a, b) for a, b in pairs if success(a) and success(b) and result_signature(a) == result_signature(b)]
    disagreements = [(a, b) for a, b in pairs if success(a) and success(b) and result_signature(a) != result_signature(b)]
    gains = [(a, b) for a, b in pairs if a['result']['status'] == 'TIMEOUT' and success(b)]
    losses = [(a, b) for a, b in pairs if success(a) and b['result']['status'] == 'TIMEOUT']
    return dict(paired=len(pairs), both_solved=len(both), disagreements=len(disagreements),
                alternative_solves_baseline_timeout=len(gains), baseline_solves_alternative_timeout=len(losses),
                wall_speedup=ratios(both, 'wall'), solve_speedup=ratios(both, 'solve'),
                cpu_ratio=ratios(both, 'cpu'), rss_ratio=ratios(both, 'rss', 1024**2, 'bytes'),
                native_memory_ratio=ratios(both, 'native_memory', 1024**2, 'bytes'),
                variable_ratio=ratios(both, 'variables', 1, 'variables'),
                distinct_instance_exam_pairs=len({(a['instance'],a['exam']) for a,b in pairs}),
                gains=[dict(instance=b['instance'], exam=b['exam'], baseline=a['path'], alternative=b['path'],
                            alternative_wall=metric(b, 'wall'), alternative_solve=metric(b, 'solve')) for a, b in gains])


def comparable_context(row, excluded=()):
    return (row['instance'], row['exam'], row['result'].get('source_sha256'), row['result'].get('isolation'),
            tuple(sorted((k, v) for k, v in row['options'].items() if k not in excluded)))


def strict_comparisons(rows):
    buckets = collections.defaultdict(dict)
    for row in rows:
        if row['full_budget']:
            context = comparable_context(row, ['strategy'])
            strategy = row['options']['strategy']
            if strategy in buckets[context]:
                raise ValueError('duplicate effective configuration; no silent best-of selection')
            buckets[context][strategy] = row
    pairs = collections.defaultdict(list)
    for group in buckets.values():
        if 'bfs-frontier' in group:
            for strategy, other in group.items():
                if strategy != 'bfs-frontier':
                    pairs[strategy].append((group['bfs-frontier'], other))
    return {strategy: pair_summary(group) for strategy, group in sorted(pairs.items())}


def order_comparisons(rows):
    buckets = collections.defaultdict(dict)
    for row in rows:
        if row['full_budget']:
            context = comparable_context(row, ['order'])
            order = row['options']['order']
            if order in buckets[context]:
                raise ValueError('duplicate order comparison')
            buckets[context][order] = row
    pairs = collections.defaultdict(list)
    for group in buckets.values():
        if 'pnml' in group:
            for order, row in group.items():
                if order != 'pnml':
                    pairs[order].append((group['pnml'], row))
    return {name: pair_summary(group) for name, group in sorted(pairs.items())}


def coarse_comparisons(rows):
    buckets = collections.defaultdict(dict)
    varied = ['strategy', 'relation', 'transition-repr', 'event-groups']
    for row in rows:
        if not row['full_budget']:
            continue
        for name, changes in PROFILES.items():
            expected = dict(DEFAULTS, **changes)
            if row['options'] == expected:
                context = comparable_context(row, varied)
                if name in buckets[context]:
                    raise ValueError('duplicate coarse profile')
                buckets[context][name] = row
    pairs = collections.defaultdict(list)
    for group in buckets.values():
        if 'frontier_auto' in group:
            for name, other in group.items():
                if name != 'frontier_auto':
                    pairs[name].append((group['frontier_auto'], other))
    return {name: pair_summary(group) for name, group in sorted(pairs.items())}


def strategy_coverage(rows):
    solved = collections.defaultdict(set)
    instances = collections.defaultdict(set)
    counters = collections.defaultdict(collections.Counter)
    for row in rows:
        strategy = row['options']['strategy']
        counters[strategy][row['result']['status']] += 1
        if success(row):
            solved[strategy].add((row['instance'], row['exam']))
            instances[strategy].add(row['instance'])
    baseline = solved['bfs-frontier']
    result = {}
    for strategy in sorted(counters):
        others = set().union(*(values for key, values in solved.items() if key != strategy))
        result[strategy] = dict(trials=sum(counters[strategy].values()), statuses=dict(counters[strategy]),
                                solved_pairs=len(solved[strategy]), solved_instances=len(instances[strategy]),
                                additional_to_any_frontier_profile=[list(k) for k in sorted(solved[strategy] - baseline)],
                                exclusive_pairs=[list(k) for k in sorted(solved[strategy] - others)])
    return result


def marking(path):
    """Stream semantic PNML places, excluding toolspecific identifier maps."""
    places, stack = {}, []
    for event, element in ET.iterparse(path, events=['start', 'end']):
        if event == 'start':
            stack.append(element)
            continue
        tag = element.tag.rsplit('}', 1)[-1]
        parent = stack[-2] if len(stack) > 1 else None
        parent_tag = parent.tag.rsplit('}', 1)[-1] if parent is not None else None
        if tag == 'place' and parent_tag == 'page' and element.get('id') and not any(n.tag.rsplit('}',1)[-1]=='toolspecific' for n in stack):
            initial = next((n for n in element if n.tag.rsplit('}', 1)[-1] == 'initialMarking'), None)
            text = next((n.text for n in initial if n.tag.rsplit('}', 1)[-1] == 'text'), '0') if initial is not None else '0'
            name = element.get('id')
            if name in places:
                raise ValueError('duplicate semantic place')
            places[name] = int(text.strip())
        if tag in ['page', 'toolspecific'] or (parent_tag == 'page' and tag in ['place', 'transition', 'arc']):
            element.clear()
            if parent is not None:
                parent.remove(element)
        stack.pop()
    return places


def bounds_diagnostics(rows, data_root, catalogue, preparation):
    grouped = collections.defaultdict(list)
    for row in rows:
        if row['result']['status'] == 'BOUND_EXCEEDED':
            grouped[row['instance']].append(row)
    details = []
    for instance, trials in sorted(grouped.items()):
        entry = catalogue[instance]
        path = data_root / entry['model']
        if sha(path) != entry['sha256']:
            raise ValueError('model differs from catalogue: ' + instance)
        initial = marking(path)
        prepared = preparation.get('instances', {}).get(instance, {})
        binary = {}
        if prepared.get('detail_path'):
            detail_path = pathlib.Path(prepared['detail_path'])
            if detail_path.exists():
                if prepared.get('detail_sha256') and sha(detail_path) != prepared['detail_sha256']:
                    raise ValueError('preparation detail digest mismatch')
                detail = json.loads(detail_path.read_text())
                if detail.get('model_sha256') != entry['sha256']:
                    raise ValueError('preparation refers to a different model')
                binary = detail.get('layouts', {}).get('binary', {})
        bound_by_id = {p['place']: p for p in binary.get('bounds', [])}
        offending = [dict(place=name, initial=str(value), bound=bound_by_id[name]['bound'],
                          certificate=bound_by_id[name].get('certificate'))
                     for name, value in initial.items() if name in bound_by_id and value > int(bound_by_id[name]['bound'])]
        causes = collections.Counter(t['result'].get('message', '') for t in trials)
        details.append(dict(instance=instance, family=entry['family'], places=entry['places'],
                            trials=len(trials), seconds=sum(t['result']['elapsed_seconds'] for t in trials),
                            causes=dict(causes), model_sha256=entry['sha256'],
                            maximum_initial=str(max(initial.values(), default=0)),
                            initial_over_one=sum(v > 1 for v in initial.values()),
                            preparation_available=bool(bound_by_id), offending_places=offending,
                            fallback_violations=sum(p['certificate'] is False for p in offending),
                            certified_violations=sum(p['certificate'] is True for p in offending)))
    return details


def phases(rows):
    totals = collections.Counter()
    for row in rows:
        if success(row):
            totals.update(row['result'].get('result', {}).get('timings', {}))
    # count_nodes is included in diagnostics; never sum it twice.
    additive = {k: v for k, v in totals.items() if k != 'count_nodes'}
    examples = {}
    for phase in ['prepare', 'count_exact']:
        candidates = sorted((r for r in rows if success(r) and metric(r, 'wall') >= 1),
                            key=lambda r: metric(r, phase) or 0, reverse=True)
        seen, chosen = set(), []
        for row in candidates:
            if row['instance'] not in seen and (metric(row, phase) or 0) >= 1:
                seen.add(row['instance'])
                chosen.append(dict(instance=row['instance'], exam=row['exam'], run=row['path'],
                                   wall=metric(row,'wall'), phase_seconds=metric(row,phase), solve=metric(row,'solve')))
                if len(chosen) == 3:
                    break
        examples[phase] = chosen
    return dict(solved_phase_seconds=dict(totals), additive_phase_seconds=additive, examples=examples,
                timeout_phase='unknown: killed workers do not provide partial phase timings')


def portfolio_coverage(rows):
    solved = {name: set() for name in PROFILES}
    leaf = set()
    all_solved = set()
    for row in rows:
        if success(row):
            pair = row['instance'], row['exam']
            all_solved.add(pair)
            for name, changes in PROFILES.items():
                if row['options'] == dict(DEFAULTS, **changes):
                    solved[name].add(pair)
            if row['options'] == dict(DEFAULTS, order='leaf-6', group='1'):
                leaf.add(pair)
    profiles = ['frontier_auto', 'frontier_global', 'block_support']
    three = set().union(*(solved[name] for name in profiles))
    four = three | leaf
    return dict(profiles=profiles, observed_coverage=len(three), total_observed_coverage=len(all_solved),
                missing_pairs=[list(pair) for pair in sorted(all_solved-three)],
                fourth_profile=dict(DEFAULTS, order='leaf-6', group='1'),
                four_profile_observed_coverage=len(four),
                caution='In-sample portfolio, selected after observing outcomes; not an unbiased estimate of future coverage.')


def audit_source(rows, data_root):
    if not rows:
        return {}
    path = pathlib.Path(rows[0]['path']).with_name('source-manifest.json')
    if not path.exists():
        return dict(status='manifest_unavailable')
    manifest = json.loads(path.read_text())
    digest = hashlib.sha256(json.dumps(manifest,sort_keys=True).encode()).hexdigest()
    if digest != rows[0]['result'].get('source_sha256'):
        raise ValueError('recorded source manifest digest mismatch')
    differences = []
    for name, expected in manifest.items():
        current = data_root.parent/name
        if not current.exists() or sha(current) != expected:
            differences.append(name)
    return dict(manifest=str(path), recorded_source_sha256=digest,
                trials_with_matching_source=sum(r['result'].get('source_sha256')==digest for r in rows),
                current_file_differences=differences)


def resources(rows):
    peaks = [(row['result'].get('cgroup_peak_bytes'), row) for row in rows if row['result'].get('cgroup_peak_bytes') is not None]
    rss = [row['result'].get('peak_rss_kib',0)*1024 for row in rows]
    cpu = collections.Counter()
    for row in rows:
        cpu[row['result']['status']] += row['result'].get('cpu_seconds',0)
    top = sorted(peaks,key=lambda x:x[0],reverse=True)[:5]
    return dict(maximum_cgroup_bytes=max((value for value,row in peaks),default=None),
                maximum_rss_bytes=max(rss,default=None),cpu_seconds_by_status=dict(cpu),
                peak_runs=[dict(instance=row['instance'],exam=row['exam'],status=row['result']['status'],bytes=value,run=row['path']) for value,row in top])


def build_report(state, rows, directory, data_root, preparation):
    catalogue = {e['id']: e for e in json.loads((data_root / 'catalogue.json').read_text())['instances']}
    solved = {(r['instance'], r['exam']) for r in rows if success(r)}
    seconds = collections.Counter()
    messages = collections.defaultdict(collections.Counter)
    for row in rows:
        status = row['result']['status']
        seconds[status] += row['result']['elapsed_seconds']
        if row['result'].get('message'):
            messages[status][row['result']['message']] += 1
    strict, coarse = strict_comparisons(rows), coarse_comparisons(rows)
    return dict(format_version=1, campaign=directory.name,
                campaign_sha256=sha(directory / 'campaign.json'), results_sha256=state['analysis_results_sha256'],
                catalogue_sha256=sha(data_root/'catalogue.json'),
                preparation_sha256=(hashlib.sha256(json.dumps(preparation,sort_keys=True).encode()).hexdigest() if preparation else None),
                solver_sha256=state.get('solver_sha256'),
                trial_sources=dict(collections.Counter(r['result'].get('source_sha256', 'missing') for r in rows)),
                analysis_sha256=sha(__file__), source_audit=audit_source(rows,data_root), elapsed_seconds=state['elapsed_seconds'],
                trials=len(rows), statuses=dict(collections.Counter(r['result']['status'] for r in rows)),
                solved_pairs=len(solved), solved_instances=len({i for i, e in solved}),
                exams=dict(collections.Counter(r['exam'] for r in rows)),
                solved_pairs_by_exam=dict(collections.Counter(e for i, e in sorted(solved))),
                reference_checked=sum(bool(r['result'].get('reference_checked')) for r in rows),
                reference_disagreements=[r['path'] for r in rows if r['result'].get('reference_disagreement')],
                cross_profile_disagreements=consistency(rows), truncated_budget_trials=sum(not r['full_budget'] for r in rows),
                worker_seconds_by_status=dict(seconds),
                nonworker_elapsed_seconds=state['elapsed_seconds'] - sum(seconds.values()),
                messages={k: dict(v) for k, v in messages.items()}, strategy_coverage=strategy_coverage(rows),
                strict_strategy_comparisons=strict, order_comparisons=order_comparisons(rows),
                configuration_exposure={name:dict(collections.Counter(r['options'].get(name) for r in rows))
                                        for name in ['encoding','order','relation','transition-repr','event-groups']},
                coarse_profile_comparisons=coarse, portfolio=portfolio_coverage(rows),
                bounds=bounds_diagnostics(rows, data_root, catalogue, preparation), phases=phases(rows), resources=resources(rows),
                limitations=['One observation per configuration; no statistical significance claim.',
                             'Raw success totals have unequal exposure; matched comparisons are separate.',
                             'Speedups use successful, agreeing pairs only; timeouts are censored, never set to 30 seconds.',
                             'Ratios exclude pairs whose two measured times are both below 0.1 seconds.',
                             'block_support changes both algorithm and event grouping.',
                             'No inference on untried CTL/LTL examinations or absent encodings.'])


def next_plan(report, rows):
    targets = {}
    for name, comparison in report['coarse_profile_comparisons'].items():
        for gain in comparison['gains']:
            pair = gain['instance'], gain['exam']
            target = dict(gain, profile=name)
            if pair not in targets or target['alternative_wall'] < targets[pair]['alternative_wall']:
                targets[pair] = target
    chosen = sorted(targets.values(), key=lambda g: (g['alternative_wall'], g['instance'], g['exam']))[:12]
    by_path = {r['path']: r for r in rows}
    trials = []
    for index, target in enumerate(chosen):
        for repeat in range(3):
            roles = ['baseline', 'alternative'] if (index+repeat)%2 == 0 else ['alternative', 'baseline']
            for role in roles:
                row = by_path[target[role]]
                trials.append(dict(instance=row['instance'], exam=row['exam'], role=role, repeat=repeat + 1,
                                   profile=target['profile'], options=row['options'], prior_run=row['path'],
                                   command=row['result']['command'], timeout_seconds=30))
    initial = [b for b in report['bounds'] if 'initial marking exceeds bound' in b['causes']]
    runtime = [b for b in report['bounds'] if 'enabled firing leaves the encoded domain' in b['causes']]
    return dict(status='proposal_only_not_executed', source_campaign=report['campaign'],
                initial_bound_priority=[dict(instance=b['instance'], model_sha256=b['model_sha256'],
                                             maximum_initial=b['maximum_initial'], offending_places=b['offending_places']) for b in initial],
                initial_bound_change='For uncertified places only, start at max(1, initial). Keep explicit uniform caps and runtime overflow checks. Recompute variable capacity before solving.',
                runtime_bound_candidates=[dict(instance=b['instance'], maximum_initial=b['maximum_initial']) for b in runtime],
                caution='Do not assume runtime overflow proves unboundedness, or increase all bounds blindly.',
                repeated_comparisons=trials, comparison_timeout_budget_seconds=30 * len(trials),
                objective='Confirm marginal coverage gains in fresh cgroup-v2 processes before selecting a default portfolio.',
                new_campaign_required_for_solver_changes=True,
                untried_examinations=[exam for exam in ['OneSafe','StableMarking','QuasiLiveness','Liveness','UpperBounds','ReachabilityCardinality','ReachabilityFireability','CTLCardinality','CTLFireability','LTLCardinality','LTLFireability'] if exam not in report['exams']],
                coverage_portfolio=report['portfolio'],
                selection_bias='Fastest observed rescue profile per pair is selected for confirmation only. Run order alternates; do not call this profile optimal.',
                isolation='cgroup-v2 16GiB, 4 workers, one process at a time. Commands are recorded worker argv, not a standalone cgroup runner.')


def write_csv(path, rows):
    columns = ['instance', 'exam', 'strategy', 'relation', 'transition-repr', 'encoding', 'order', 'group',
               'event-groups', 'status', 'elapsed_seconds', 'solve_seconds', 'peak_rss_kib', 'native_peak_bytes', 'cpu_seconds', 'timeout', 'run']
    with path.open('w', newline='') as stream:
        writer = csv.DictWriter(stream, fieldnames=columns)
        writer.writeheader()
        for row in rows:
            record = {k: row['options'].get(k) for k in columns}
            record.update(instance=row['instance'], exam=row['exam'], status=row['result']['status'],
                          elapsed_seconds=metric(row, 'wall'), solve_seconds=metric(row, 'solve'),
                          peak_rss_kib=row['result'].get('peak_rss_kib'), native_peak_bytes=metric(row,'native_memory'),
                          cpu_seconds=metric(row,'cpu'), timeout=row['timeout'], run=row['path'])
            writer.writerow(record)


def number(value):
    return '—' if value is None else f'{value:.2f}'


def write_markdown(path, report, plan):
    seconds = report['worker_seconds_by_status']
    total = report['elapsed_seconds']
    bounds = report['bounds']
    initial = [b for b in bounds if 'initial marking exceeds bound' in b['causes']]
    runtime = [b for b in bounds if 'enabled firing leaves the encoded domain' in b['causes']]
    lines = [f"# Analyse de {report['campaign']}", '',
             f"{report['trials']} essais, {report['solved_pairs']} couples modèle/examen résolus sur {report['solved_instances']} modèles.",
             f"Références vérifiées : {report['reference_checked']} essais ; désaccords officiels : {len(report['reference_disagreements'])} ; désaccords entre profils : {len(report['cross_profile_disagreements'])}.", '',
             '## Couverture et budget', '',
             f"Examens essayés : `{report['exams']}`. Examens résolus : `{report['solved_pairs_by_exam']}`.",
             'La campagne ne permet aucune conclusion sur CTL, LTL ou les examens génériques non essayés.', '',
             '| Statut | Essais | Temps processus (s) | Part du budget global |', '|---|---:|---:|---:|']
    for status, count in report['statuses'].items():
        lines.append(f'| {status} | {count} | {seconds[status]:.1f} | {100*seconds[status]/total:.1f} % |')
    lines += ['', f"Le résidu hors durée des workers vaut {report['nonworker_elapsed_seconds']:.1f} s : orchestration, publication des YAML et autres frais. Il ne peut être attribué exclusivement à une de ces opérations.", '',
              '## Apport des moteurs', '', 'Les essais ne sont pas répartis également. Cette table décrit la couverture constatée, sans classement brut de taux de succès.', '',
              '| Moteur | Essais | Couples résolus | Suppléments aux profils BFS-frontier | Exclusifs parmi les moteurs essayés |', '|---|---:|---:|---:|---:|']
    for strategy, row in report['strategy_coverage'].items():
        lines.append(f"| {strategy} | {row['trials']} | {row['solved_pairs']} | {len(row['additional_to_any_frontier_profile'])} | {len(row['exclusive_pairs'])} |")
    lines += ['', '## Comparaisons appariées aux profils initiaux', '',
              'Même instance/examen, version, ressources et délai complet. `block_support` change aussi le groupement : son effet ne peut être attribué au seul algorithme.',
              'Les ratios sont BFS-frontier / alternative, donc supérieurs à 1 quand l’alternative est plus rapide. La médiane porte sur les succès concordants, avec au moins un des deux temps ≥ 0,1 s ; elle exclut les timeouts. Un seul essai par configuration ne permet pas de conclure statistiquement.', '',
              '| Profil | Paires | Deux succès | Alternative seule face au timeout BFS | BFS seul face au timeout alternatif | Médiane temps complet | N | Médiane résolution | N |',
              '|---|---:|---:|---:|---:|---:|---:|---:|---:|']
    for name, row in report['coarse_profile_comparisons'].items():
        lines.append(f"| {name} | {row['paired']} | {row['both_solved']} | {row['alternative_solves_baseline_timeout']} | {row['baseline_solves_alternative_timeout']} | {number(row['wall_speedup']['median'])} | {row['wall_speedup']['pairs']} | {number(row['solve_speedup']['median'])} | {row['solve_speedup']['pairs']} |")
    lines += ['', f"Les répétitions de dépassements de borne consomment {100*seconds.get('BOUND_EXCEEDED',0)/total:.1f} % du budget ; améliorer ce point vise surtout la couverture. Les timeouts concentrent le principal enjeu de temps.", '', 'Les comparaisons strictes où seul `strategy` change sont conservées séparément dans le JSON. Les contrôles de représentation et de relation ne sont pas des algorithmes supplémentaires.', '',
              '## Dépassements de borne', '',
              f"Le marquage initial dépasse le domaine dans {sum(b['causes'].get('initial marking exceeds bound',0) for b in initial)} essais sur {len(initial)} modèles. Un tir dépasse ensuite le domaine dans {sum(b['causes'].get('enabled firing leaves the encoded domain',0) for b in runtime)} essais sur {len(runtime)} modèles.",
              f"Des détails de préparation sont disponibles pour {sum(b['preparation_available'] for b in bounds)} des {len(bounds)} modèles concernés.",
              f"Places initiales hors borne documentées : {sum(b['fallback_violations'] for b in bounds)} sans certificat, {sum(b['certified_violations'] for b in bounds)} avec certificat.", '',
              'La borne par défaut 1 des places non certifiées peut être inférieure au nombre de jetons initial. Le programme le signale correctement, mais la campagne dépense plusieurs profils sur le même refus initial.',
              'Prochaine correction à vérifier : partir de `max(1, initial)` pour ces places, conserver les plafonds explicitement demandés, recomposer les temporaires et contrôler à nouveau la limite de 256 variables. Cela ne constitue pas une preuve de bornitude ; un tir sortant du domaine doit toujours donner BOUND_EXCEEDED.', '',
              'Un dépassement lors d’un tir ne démontre pas que le réseau est non borné. Il faut examiner le marquage et les places en cause avant de choisir une borne supérieure.', '',
              '## Proposition ciblée', '',
              f"Le manifeste `next_trials.json` propose {len(plan['repeated_comparisons'])} essais de confirmation, soit au plus {plan['comparison_timeout_budget_seconds']/60:.0f} minutes de délais workers, hors orchestration : trois répétitions de chaque profil sur les gains marginaux retenus.",
              'Aucun de ces nouveaux essais n’a été lancé. Les commandes enregistrées sont celles des workers : elles doivent être supervisées avec cgroup, timeout et journaux avant toute sélection.', '',
              f"Portefeuille exploratoire : BFS-frontier local, BFS-frontier global et block-closure/support couvrent {report['portfolio']['observed_coverage']} des {report['solved_pairs']} couples déjà résolus. Ajouter BFS-frontier avec leaf-6/groupe 1 porte cette couverture observée à {report['portfolio']['four_profile_observed_coverage']}. Ce portefeuille est choisi après observation : il doit être confirmé sur de nouvelles instances.", '',
              'Priorités :', '',
              '1. Corriger et tester les bornes initiales par place ; préfiltrer les refus structurels indépendants des moteurs après préparation.',
              '2. Confirmer les gains marginaux sur les mêmes problèmes, puis retenir un petit portefeuille plutôt que répéter toute la grille.',
              '3. Ajouter un marqueur de phase persistant pour les timeouts : les journaux actuels ne permettent pas de répartir leur temps entre parsing, préparation, exploration et comptage.',
              '4. Réserver une partie du prochain budget aux examens encore absents. Ne pas prolonger aveuglément la grille actuelle.', '',
              '## Phases et ressources', '',
              f"Sur les seuls succès, les temps cumulés sont : préparation {report['phases']['solved_phase_seconds'].get('prepare',0):.1f} s, résolution {report['phases']['solved_phase_seconds'].get('solve',0):.1f} s et comptage exact {report['phases']['solved_phase_seconds'].get('count_exact',0):.1f} s. Ce constat ne décrit pas les {report['statuses'].get('TIMEOUT',0)} timeouts, dont la phase reste inconnue.",
              f"Pic cgroup maximal enregistré : {(report['resources']['maximum_cgroup_bytes'] or 0)/1024**3:.2f} Gio sur les 16 Gio autorisés. Ce pic inclut les essais tués. Verdicts OUT_OF_MEMORY : {report['statuses'].get('OUT_OF_MEMORY',0)}.",
              'Les ratios CPU, RSS et mémoire native sont conservés pour les paires concordantes dans le JSON. Le CSV conserve ces mesures par essai. Les timeouts ne sont pas imputés artificiellement à une phase.',
              'Une différence de statut près du délai ne prouve donc pas un gain dû au seul moteur d’exploration. Les exemples ci-dessous proviennent des phases réellement enregistrées.', '',
              '## Reproduction', '', '```sh',
              f'python3 analysis_mcc/analyze_campaign.py --campaign data_mcc/runs/{report["campaign"]} \\',
              f'  --output data_mcc/analysis/{report["campaign"]}',
              'python3 -m unittest discover -s analysis_mcc -p "test_*.py"', '```', '',
              'Fichiers : [report.json](report.json) (résultats détaillés et limites), [trials.csv](trials.csv) (mesures par essai), [next_trials.json](next_trials.json) (proposition). Les campagnes, YAML et scripts du solveur restent inchangés.', '']
    lines += ['## Ordres et phases détaillés', '',
              'Comparaisons à ordre PNML, tous les autres réglages identiques. Les nombres sont des profils appariés, avec parfois plusieurs profils d’un même modèle ; ils ne sont pas des répétitions indépendantes.', '',
              '| Ordre | Profils appariés | Instances/examens distincts | Ordre seul face au timeout PNML | Médiane temps complet | N |',
              '|---|---:|---:|---:|---:|---:|']
    for name, row in report['order_comparisons'].items():
        lines.append(f"| {name} | {row['paired']} | {row['distinct_instance_exam_pairs']} | {row['alternative_solves_baseline_timeout']} | {number(row['wall_speedup']['median'])} | {row['wall_speedup']['pairs']} |")
    lines += ['', f"Encodages effectivement essayés : `{report['configuration_exposure']['encoding']}`. Aucune conclusion n’est tirée sur les encodages absents.", '']
    for phase, examples in report['phases']['examples'].items():
        for item in examples:
            lines.append(f"- `{item['instance']}` / {item['exam']} : {phase} {item['phase_seconds']:.2f} s, résolution {item['solve']:.2f} s, processus complet {item['wall']:.2f} s. Voir `{item['run']}`.")
    lines.append('')
    path.write_text('\n'.join(lines))


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--campaign', type=pathlib.Path, required=True)
    parser.add_argument('--output', type=pathlib.Path, required=True)
    parser.add_argument('--data-root', type=pathlib.Path, default=pathlib.Path('data_mcc'))
    parser.add_argument('--preparation', type=pathlib.Path, default=pathlib.Path('data_mcc/runs/preparation-2026-v4.json'))
    args = parser.parse_args()
    if args.output.resolve().is_relative_to(args.campaign.resolve()):
        parser.error('analysis output must be outside the original campaign')
    state, rows = load_trials(args.campaign)
    if state.get('status') == 'running':
        parser.error('wait until the campaign is finished')
    preparation = json.loads(args.preparation.read_text()) if args.preparation.exists() else {}
    report = build_report(state, rows, args.campaign, args.data_root, preparation)
    plan = next_plan(report, rows)
    args.output.mkdir(parents=True, exist_ok=True)
    for name, value in [('report.json', report), ('next_trials.json', plan)]:
        (args.output / name).write_text(json.dumps(value, indent=2, sort_keys=True) + '\n')
    write_csv(args.output / 'trials.csv', rows)
    write_markdown(args.output / 'README.md', report, plan)
    print(json.dumps(dict(report=str(args.output / 'README.md'), trials=report['trials'],
                          solved_pairs=report['solved_pairs'], cross_profile_disagreements=report['cross_profile_disagreements'],
                          proposed_confirmation_trials=len(plan['repeated_comparisons'])), indent=2))


if __name__ == '__main__':
    main()
