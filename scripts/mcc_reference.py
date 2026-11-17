"""Digest-scoped references; a mismatch is retained and cannot win selection."""
import json,pathlib

def compare(result,registry=pathlib.Path('data_mcc/references.json')):
    if result.get('status')!='SOLVED':return
    matches=[]
    if registry.exists():
        for row in json.loads(registry.read_text()).get('references',[]):
            if row['model_sha256']==result['model_sha256'] and row['exam']==result['config']['exam'] and row.get('properties_sha256')==result.get('properties_sha256'): matches.append(row)
    differences=[]
    for row in matches:
        def check(expected,actual,path='result'):
            if isinstance(expected,dict):
                for key,value in expected.items():check(value,actual.get(key) if isinstance(actual,dict) else None,path+'.'+key)
            elif actual!=expected:differences.append(dict(field=path,expected=expected,actual=actual,source=row['source']))
        check(row['result'],result['result'])
    result.update(reference_checked=bool(matches),reference_disagreement=bool(differences),reference_differences=differences)
    if differences:result.update(solver_status=result['status'],status='INTERNAL_ERROR',message='reference disagreement; results retained for diagnosis')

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
        estimate=next(iter(estimates));entry=by_id[instance];prop=next((p for p in entry['properties'] if pathlib.Path(p['path']).stem==exam),None)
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
    ap=argparse.ArgumentParser();ap.add_argument('--archive',type=pathlib.Path,default=pathlib.Path('data_mcc/archives/raw-result-analysis.csv.tar.gz'));ap.add_argument('--instances',nargs='+',required=True);a=ap.parse_args();import_official(a.archive,set(a.instances))
