"""Digest-scoped references and provisional MCC answer counts."""

from collections import defaultdict
from fractions import Fraction
import json
from pathlib import Path
import xml.etree.ElementTree as ET


STATE_FIELDS = ('states', 'transitions', 'max_token_per_marking', 'max_token_in_place')
GLOBAL_EXAMS = {'ReachabilityDeadlock', 'QuasiLiveness', 'StableMarking', 'Liveness', 'OneSafe'}
RESOURCE_FAILURES = {'TIMEOUT', 'OUT_OF_MEMORY'}


def allows_partial(result, status=None):
    status = result.get('status') if status is None else status
    return status in RESOURCE_FAILURES or (
        status == 'UNSUPPORTED' and result.get('variable_limit') is True)


def reference_index(registry):
    matches = defaultdict(list)
    if registry.exists():
        for row in json.loads(registry.read_text()).get('references', []):
            matches[(row['model_sha256'], row.get('properties_sha256'), row['exam'])].append(row)
    return matches


def fingerprint(result):
    return result.get('model_sha256'), result.get('properties_sha256'), (result.get('config') or {}).get('exam')


def fields(values):
    for key, value in values.items():
        if isinstance(value, dict):
            for path, leaf in fields(value):
                yield (key, *path), leaf
        elif value is not None:
            yield (key,), value


def check_references(result, references):
    status = result.get('status')
    if status != 'SOLVED' and not (allows_partial(result) and result.get('partial')):
        return
    matches = references.get(fingerprint(result), ())
    actual = dict(fields(result.get('result') or {}))
    differences, checked = [], set()
    for row in matches:
        for path, expected in fields(row['result']):
            if path not in actual:
                continue  # An unanswered question is worth zero.
            value = actual[path]
            checked.add(path)
            if type(value) is not type(expected) or value != expected:
                differences.append(dict(field='.'.join(('result', *path)), expected=expected,
                                        actual=value, source=row['source']))
    result.update(reference_available=bool(matches), reference_checked=bool(checked),
                  reference_compared_values=len(checked), reference_disagreement=bool(differences),
                  reference_differences=differences)
    if differences:
        result.update(solver_status=status, status='INTERNAL_ERROR',
                      message='reference disagreement; results retained for diagnosis')


def compare(result, registry=Path('data_mcc/references.json')):
    check_references(result, reference_index(registry))


def completed_answers(snapshot, exam, case=None):
    """Keep definitive answers from a checkpoint or solver result."""
    try:
        model, properties, actual_exam = fingerprint(snapshot)
        values = snapshot['result']
        if not isinstance(model, str) or not model or actual_exam != exam:
            return {}
        if case is not None and (model, properties) != (case['model_sha256'], case['properties_sha256']):
            return {}
        verdicts = {id: value for id, value in values.get('verdicts', {}).items()
                    if type(value) is bool or (isinstance(value, str) and value.isdecimal())}
        result = {key: values[key] for key in (*STATE_FIELDS, 'deadlocks')
                  if isinstance(values.get(key), str) and values[key].isdecimal()}
        if verdicts:
            result['verdicts'] = verdicts
        if result:
            return dict(partial=True, model_sha256=model, properties_sha256=properties,
                        config=snapshot['config'], result=result)
    except (KeyError, TypeError, AttributeError):
        pass
    return {}


def partial_answers(path, exam, case=None):
    try:
        return completed_answers(json.loads(path.read_text()), exam, case)
    except (OSError, ValueError, RecursionError):
        return {}


class Scorecard:
    """Answer counts for the latest finished attempt of each pair."""

    def __init__(self, cases, data):
        self.catalogue = {(case['instance'], case['exam']): case for case in cases}
        self.data = data
        self.references = reference_index(data / 'references.json')
        self.specs = {}
        self.has_reference = {key for key, case in self.catalogue.items()
                              if self.reference_rows(case) and self.spec(*key)[0]}

    def reference_rows(self, case):
        return self.references.get((case.get('model_sha256'), case.get('properties_sha256'), case['exam']), ())

    def spec(self, instance, exam):
        key = instance, exam
        if key in self.specs:
            return self.specs[key]
        case = self.catalogue[key]
        if exam == 'StateSpace':
            paths = {(key,) for key in STATE_FIELDS}
        elif exam in GLOBAL_EXAMS:
            paths = {('verdicts', 'deadlock' if exam == 'ReachabilityDeadlock' else exam)}
        else:
            ids = set()
            if case.get('properties'):
                try:
                    root = ET.parse(self.data / case['properties']).getroot()
                    ids = {node.text.strip() for node in root.iter()
                           if node.tag.rsplit('}', 1)[-1] == 'id' and node.text}
                except (OSError, ET.ParseError):
                    pass
            paths = {('verdicts', id) for id in ids}
        expected, conflicts = {}, set()
        for row in self.reference_rows(case):
            for path, value in fields(row['result']):
                if path in paths:
                    if path in expected and (type(expected[path]) is not type(value) or expected[path] != value):
                        conflicts.add(path)
                    expected[path] = value
        for path in conflicts:
            del expected[path]
        self.specs[key] = expected, paths
        return self.specs[key]

    def score(self, instance, exam, result):
        case = self.catalogue[instance, exam]
        expected, paths = self.spec(instance, exam)
        status = result.get('status')
        if result.get('reference_disagreement'):
            status = result.get('solver_status')
        authenticated = case.get('model_sha256') and fingerprint(result) == (
            case['model_sha256'], case.get('properties_sha256'), exam)
        usable = status == 'SOLVED' or (allows_partial(result, status) and result.get('partial'))
        actual = dict(fields(result.get('result') or {})) if authenticated and usable else {}
        correct = sum(path in actual and type(actual[path]) is type(value) and actual[path] == value
                      for path, value in expected.items())
        wrong = len(expected.keys() & actual.keys()) - correct
        unverified = paths - expected.keys()
        computed = len(unverified & actual.keys())
        weight = Fraction(16, 5 if exam in GLOBAL_EXAMS else len(paths)) if paths else Fraction(0)
        return (
            {'correct': correct, 'missed': len(expected) - correct,
             'points': weight * (correct - 2 * wrong), 'possible': weight * len(expected)},
            {'computed': computed, 'missed': len(unverified) - computed,
             'potential_points': weight * computed, 'possible': weight * len(unverified)},
        )

def import_official(archive,instances):
    import csv,hashlib,io,tarfile,xml.etree.ElementTree as ET
    from mcc_data import ROOT,sha,atomic
    catalogue=json.loads((ROOT/'catalogue.json').read_text())['instances'];by_id={e['id']:e for e in catalogue}
    observed={}
    with tarfile.open(archive) as tar:
        for row in csv.DictReader(io.TextIOWrapper(tar.extractfile('raw-result-analysis.csv'))):
            if row['Input'] in instances:
                observed.setdefault((row['Input'],row['Examination']),set()).add(row['estimated result'].strip())
    registry=ROOT/'references.json';rows=json.loads(registry.read_text()).get('references',[]) if registry.exists() else []
    rows=[r for r in rows if r['source'].get('kind')!='official_weighted_consensus' or r['source'].get('instance') not in instances]
    for (instance,exam),estimates in sorted(observed.items()):
        if len(estimates)!=1:raise ValueError('inconsistent official estimates for '+instance+' '+exam)
        estimate=next(iter(estimates));entry=by_id[instance];prop=next((p for p in entry['properties'] if Path(p['path']).stem==exam),None)
        source=dict(kind='official_weighted_consensus',instance=instance,url='https://mcc.lip6.fr/2026/archives/raw-result-analysis.csv.tar.gz',archive_sha256=sha(archive))
        if exam=='StateSpace':
            states=estimate.split()[0]
            if not states.isdecimal():continue  # scientific notation can be rounded in the published CSV
            expected={'states':states}
        elif exam in ['OneSafe','StableMarking','QuasiLiveness','Liveness','ReachabilityDeadlock']:
            if estimate not in ('T','F'):continue
            expected={'verdicts':{'deadlock' if exam=='ReachabilityDeadlock' else exam:estimate=='T'}}
        elif prop:
            ids=sorted(x.text.strip() for x in ET.parse(ROOT/prop['path']).getroot().iter() if x.tag.rsplit('}',1)[-1]=='id')
            values=estimate.split() if exam=='UpperBounds' else list(estimate)
            if len(ids)!=len(values):raise ValueError('official reference vector length mismatch')
            expected={'verdicts':{}}
            for id,value in zip(ids,values):
                if exam=='UpperBounds' and value.isdecimal():expected['verdicts'][id]=value
                elif value in ('T','F'):expected['verdicts'][id]=value=='T'
            if not expected['verdicts']:continue
        else:continue
        rows.append(dict(model_sha256=entry['sha256'],properties_sha256=prop['sha256'] if prop else None,exam=exam,result=expected,source=source))
    atomic(registry,dict(references=rows))

if __name__=='__main__':
    import argparse
    ap=argparse.ArgumentParser();ap.add_argument('--archive',type=Path,default=Path('data_mcc/archives/raw-result-analysis.csv.tar.gz'));ap.add_argument('--instances',nargs='+',required=True);a=ap.parse_args();import_official(a.archive,set(a.instances))
