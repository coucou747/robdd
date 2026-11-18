#!/usr/bin/env python3
"""Re-inspect the initial-bound failures without solving or selecting strategies."""
import argparse
import collections
import hashlib
import json
import os
import pathlib
import resource
import subprocess

PROJECT = pathlib.Path(__file__).resolve().parents[1]


def sha(path):
    h=hashlib.sha256()
    with path.open('rb') as stream:
        for block in iter(lambda:stream.read(1024*1024),b''):h.update(block)
    return h.hexdigest()


def limits():
    resource.setrlimit(resource.RLIMIT_AS,(2*1024**3,2*1024**3))


def main():
    parser=argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--timeout',type=float,default=5)
    parser.add_argument('--output',type=pathlib.Path,default=pathlib.Path('data_mcc/initial-bounds-v5-validation.json'))
    args=parser.parse_args()
    if not 0<args.timeout<3600:parser.error('invalid timeout')
    os.chdir(PROJECT)
    plan_path=pathlib.Path('data_mcc/analysis/pilot-2026-v4/next_trials.json')
    plan=json.loads(plan_path.read_text());catalogue={e['id']:e for e in json.loads(pathlib.Path('data_mcc/catalogue.json').read_text())['instances']}
    folder=pathlib.Path('data_mcc/runs/initial-bounds-v5');folder.mkdir(parents=True,exist_ok=True)
    executable=pathlib.Path('_build/default/bin/mcc.exe');snapshot=folder/'mcc.exe'
    binary=executable.read_bytes()
    if snapshot.exists() and snapshot.read_bytes()!=binary:raise ValueError('validation binary changed; preserve this run and use a new directory')
    if not snapshot.exists():snapshot.write_bytes(binary);snapshot.chmod(0o755)
    rows=[]
    for target in plan['initial_bound_priority']:
        entry=catalogue[target['instance']];model=pathlib.Path('data_mcc')/entry['model']
        if sha(model)!=entry['sha256'] or target['model_sha256']!=entry['sha256']:raise ValueError('model digest mismatch')
        command=[str(snapshot.resolve()),'--analyze',str(model),'--bound','auto','--timeout',str(args.timeout)]
        raw=folder/(target['instance']+'.json')
        try:
            process=subprocess.run(command,capture_output=True,text=True,timeout=args.timeout,preexec_fn=limits)
            result=json.loads(process.stdout)
        except subprocess.TimeoutExpired:result={'status':'TIMEOUT'}
        raw.write_text(json.dumps(result,indent=2)+'\n')
        layout=result.get('layouts',{}).get('binary',{})
        initial=layout.get('initial_within_bounds')
        if initial is False:status='INITIAL_STILL_EXCEEDED'
        elif initial is True:status='ADMISSIBLE' if layout.get('admissible') else 'UNSUPPORTED_CAPACITY'
        else:status=result.get('status','INTERNAL_ERROR') if result.get('status')!='PREPARED' else 'UNKNOWN'
        rows.append(dict(instance=target['instance'],status=status,initial_within_bounds=initial,
                         native_variables=layout.get('layout',{}).get('required_variables'),
                         initial_floor_places=layout.get('initial_floor_places'),
                         command=command,model_sha256=entry['sha256'],result_path=str(raw)))
        if len(rows)%10==0:print(json.dumps({'checked':len(rows),'statuses':dict(collections.Counter(r['status'] for r in rows))}),flush=True)
    summary=dict(analysis_only=True,executable_sha256=sha(snapshot),plan_sha256=sha(plan_path),
                 timeout_seconds=args.timeout,checked=len(rows),statuses=dict(collections.Counter(r['status'] for r in rows)),
                 cases=rows,solver_campaigns_modified=False)
    args.output.write_text(json.dumps(summary,indent=2)+'\n')
    print(json.dumps({'report':str(args.output),'checked':len(rows),'statuses':summary['statuses']},indent=2))
    return 2 if any(r['status']=='INITIAL_STILL_EXCEEDED' for r in rows) else 0


if __name__=='__main__':raise SystemExit(main())
