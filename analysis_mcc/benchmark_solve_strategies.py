#!/usr/bin/env python3
"""Deterministic local strategy comparison for v7 solve-timeout cases."""
import json,os,pathlib,sys
sys.path.insert(0,str(pathlib.Path(__file__).resolve().parent))
from benchmark_preparation import PROJECT,run,digest

CASES=['CSRepetitions-PT-03','CircadianClock-PT-000100','FireWire-PT-01','Parking-PT-208']
PROFILES=[('bfs-frontier','local'),('bfs-frontier','global'),('bfs-reached','local'),('bfs-reached','global'),('chaining','local'),('delta-worklist','local'),('block-closure','local'),('hierarchical-closure','local')]

def main():
 os.chdir(PROJECT);outdir=PROJECT/'data_mcc/runs/solve-strategies-transition-order-v1';outdir.mkdir(parents=True,exist_ok=True)
 exe=PROJECT/'_build/default/bin/mcc.exe';catalogue=json.loads((PROJECT/'data_mcc/catalogue.json').read_text())['instances'];entries={x['id']:x for x in catalogue}
 rows=[]
 for name in CASES:
  entry=entries[name];model=PROJECT/'data_mcc'/entry['model'];assert digest(model)==entry['sha256']
  for strategy,relation in PROFILES:
   args=[str(model),'--exam','StateSpace','--workers','4','--timeout','30','--memory','16GiB','--strategy',strategy,'--relation',relation,'--encoding','binary','--order','transition-interleaved','--group','8','--transition-repr','auto','--event-order','pnml','--event-groups','support','--batch-limit','64']
   role=f'{strategy}-{relation}';folder=outdir/name/role
   result=run(exe,args,folder,32)
   row=dict(instance=name,strategy=strategy,relation=relation,status=result['status'],wall_seconds=result['wall_seconds'],cpu_seconds=result['cpu_seconds'],peak_rss_kib=result['peak_rss_kib'],last_progress=result.get('last_progress'),result={k:result['result'].get(k) for k in ['states','deadlocks','verdicts','nodes','variables']} if result.get('status')=='SOLVED' else None)
   rows.append(row);(outdir/'observations.json').write_text(json.dumps(rows,indent=2)+'\n');print(json.dumps(row),flush=True)
 report=dict(status='completed',scope='serial local RLIMIT_AS 16GiB, native 12GiB, 4 workers, 30s solve timeout; exploratory, not cgroup selection evidence',executable_sha256=digest(exe),trials=rows)
 (PROJECT/'data_mcc/solve-strategies-transition-order-v1.json').write_text(json.dumps(report,indent=2)+'\n')
 print(json.dumps(dict(completed=len(rows),solved=sum(x['status']=='SOLVED' for x in rows),report='data_mcc/solve-strategies-transition-order-v1.json')))
if __name__=='__main__':main()
