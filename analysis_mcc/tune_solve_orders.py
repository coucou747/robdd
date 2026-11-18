#!/usr/bin/env python3
"""Tune variable and event orders for the hardest completed solve profiles."""
import json,os,pathlib,sys
sys.path.insert(0,str(pathlib.Path(__file__).resolve().parent))
from benchmark_preparation import PROJECT,run,digest

def main():
 os.chdir(PROJECT);out=PROJECT/'data_mcc/runs/solve-orders-v7';out.mkdir(parents=True,exist_ok=True)
 exe=PROJECT/'_build/default/bin/mcc.exe';catalogue={x['id']:x for x in json.loads((PROJECT/'data_mcc/catalogue.json').read_text())['instances']};rows=[]
 cases=[('CSRepetitions-PT-03','bfs-frontier','global'),('Parking-PT-208','block-closure','local')]
 for name,strategy,relation in cases:
  model=PROJECT/'data_mcc'/catalogue[name]['model'];assert digest(model)==catalogue[name]['sha256']
  configs=[(o,e,g) for o,e,g in [('pnml','pnml',8),('interaction','pnml',8),('nupn','pnml',8),('leaf-6','pnml',8),('hybrid','pnml',8),('pnml','support',8),('pnml','top',8),('pnml','pnml',1),('pnml','pnml',32)]]
  for order,event_order,group in configs:
   args=[str(model),'--exam','StateSpace','--workers','4','--timeout','30','--memory','16GiB','--strategy',strategy,'--relation',relation,'--encoding','binary','--order',order,'--group',str(group),'--transition-repr','auto','--event-order',event_order,'--event-groups','support','--batch-limit','64']
   result=run(exe,args,out/name/f'{order}-{event_order}-{group}',32)
   row=dict(instance=name,strategy=strategy,relation=relation,order=order,event_order=event_order,group=group,status=result['status'],wall_seconds=result['wall_seconds'],cpu_seconds=result['cpu_seconds'],peak_rss_kib=result['peak_rss_kib'],result={k:result['result'].get(k) for k in ['states','deadlocks','verdicts','nodes','variables']} if result['status']=='SOLVED' else None)
   rows.append(row);(out/'observations.json').write_text(json.dumps(rows,indent=2)+'\n');print(json.dumps(row),flush=True)
 (PROJECT/'data_mcc/solve-orders-v7.json').write_text(json.dumps(dict(status='completed',executable_sha256=digest(exe),scope='serial local exploratory, 30s timeout, RLIMIT_AS 16GiB',trials=rows),indent=2)+'\n')
if __name__=='__main__':main()
