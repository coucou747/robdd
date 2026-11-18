#!/usr/bin/env python3
"""Serial local A/B check of exact counting; never publishes strategy YAML."""
import argparse
import json
import os
import pathlib
import sys
import zipfile

sys.path.insert(0,str(pathlib.Path(__file__).resolve().parent))
from benchmark_preparation import PROJECT, run, stats, digest


def main():
    parser=argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--baseline',type=pathlib.Path,default=PROJECT/'data_mcc/runs/count-opt/baseline-mcc.exe')
    parser.add_argument('--executable',type=pathlib.Path,default=PROJECT/'_build/default/bin/mcc.exe')
    parser.add_argument('--run-dir',type=pathlib.Path,default=PROJECT/'data_mcc/runs/count-opt/validated')
    parser.add_argument('--output',type=pathlib.Path,default=PROJECT/'data_mcc/counting-optimization.json')
    parser.add_argument('--repetitions',type=int,default=3)
    args=parser.parse_args();os.chdir(PROJECT)
    if args.repetitions<1:parser.error('repetitions must be positive')
    if args.run_dir.exists():raise ValueError('choose a fresh run directory to preserve previous observations')
    args.run_dir.mkdir(parents=True)
    optimized=args.run_dir/'optimized-mcc.exe';optimized.write_bytes(args.executable.read_bytes());optimized.chmod(0o755)
    with zipfile.ZipFile(args.run_dir/'optimized-source.zip','w') as archive:
        for base in ['lib/robdd','lib_mcc']:
            for p in (PROJECT/base).rglob('*'):
                if p.is_file():archive.write(p,p.relative_to(PROJECT))
        archive.write(PROJECT/'bin/mcc.ml','bin/mcc.ml')
    binaries={'baseline':args.baseline.resolve(),'optimized':optimized.resolve()}
    trials=list((PROJECT/'data_mcc/runs/confirm-2026-v6').glob('trial-*/trial.json'))
    rows=[];summaries=[]
    for name in ['SupplyChain-PT-00005','Parking-PT-208']:
        trial=next(json.loads(p.read_text())['trial'] for p in trials
                   if json.loads(p.read_text())['trial']['instance']==name
                   and json.loads(p.read_text())['trial']['role']=='alternative')
        arguments=trial['command'][2:]
        arguments[arguments.index('--timeout')+1]='90'
        model_sha=digest(PROJECT/arguments[0])
        expected=None;values={'baseline':[],'optimized':[]}
        for repeat in range(args.repetitions):
            for role in (['baseline','optimized'] if repeat%2==0 else ['optimized','baseline']):
                folder=args.run_dir/name/f'{repeat+1}-{role}'
                result=run(binaries[role],arguments,folder,90)
                row=dict(instance=name,role=role,repeat=repeat+1,command=[str(binaries[role]),'--child']+arguments,
                         model_sha256=result.get('model_sha256'),run=str(folder),status=result['status'],
                         wall_seconds=result['wall_seconds'],cpu_seconds=result['cpu_seconds'],peak_rss_kib=result['peak_rss_kib'])
                if result['status']=='SOLVED':
                    assert result['exit_code']==0
                    assert result['model_sha256']==model_sha
                    signature={k:result['result'][k] for k in ['states','deadlocks','verdicts','nodes','variables','state_variables']}
                    if expected is None:expected=signature
                    assert expected==signature,'exact result or node count disagreement'
                    row.update(result=signature,timings=result['result']['timings'],counting=result['result'].get('counting'))
                    values[role].append(row)
                rows.append(row)
                (args.run_dir/'observations.json').write_text(json.dumps(rows,indent=2)+'\n')
                print(json.dumps(row),flush=True)
        summaries.append(dict(instance=name,result=expected,roles={role:dict(solved=len(v),planned=args.repetitions,
            wall_seconds=stats([r['wall_seconds'] for r in v]) if v else None,
            count_exact_seconds=stats([r['timings']['count_exact'] for r in v]) if v else None,
            count_nodes_seconds=stats([r['timings']['count_nodes'] for r in v]) if v else None) for role,v in values.items()}))
    report=dict(status='passed' if all(r['status']=='SOLVED' for r in rows) else 'incomplete',
                measurement_scope='Local serial A/B, fresh processes, 4 workers, RLIMIT_AS 16GiB, native 12GiB, timeout 90s. Not cgroup selection evidence.',
                baseline_sha256=digest(binaries['baseline']),optimized_sha256=digest(binaries['optimized']),
                driver_sha256=digest(pathlib.Path(__file__)),worker_driver_sha256=digest(PROJECT/'analysis_mcc/benchmark_preparation.py'),
                optimized_source_sha256=digest(args.run_dir/'optimized-source.zip'),
                repetitions=args.repetitions,summary=summaries,trials=rows)
    args.output.write_text(json.dumps(report,indent=2)+'\n')
    print(json.dumps(dict(output=str(args.output),status=report['status']),indent=2))


if __name__=='__main__':main()
