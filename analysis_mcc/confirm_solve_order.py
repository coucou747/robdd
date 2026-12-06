#!/usr/bin/env python3
"""Compare transition-derived interleaving with leaf-6 on Parking."""
import json,os,pathlib,sys
sys.path.insert(0,str(pathlib.Path(__file__).resolve().parent))
from benchmark_preparation import PROJECT,run,digest

def main():
 os.chdir(PROJECT);root=PROJECT/'data_mcc/runs/solve-orders-transition-v1';root.mkdir(parents=True,exist_ok=True)
 exe=PROJECT/'_build/default/bin/mcc.exe';entry=next(x for x in json.loads((PROJECT/'data_mcc/catalogue.json').read_text())['instances'] if x['id']=='Parking-PT-208');model=PROJECT/'data_mcc'/entry['model'];assert digest(model)==entry['sha256'];rows=[]
 for repeat in range(1,4):
  for order in (['transition-interleaved','leaf-6'] if repeat%2 else ['leaf-6','transition-interleaved']):
   args=[str(model),'--exam','StateSpace','--workers','4','--timeout','30','--memory','16GiB','--strategy','block-closure','--relation','local','--encoding','binary','--order',order,'--group','8','--transition-repr','auto','--event-order','pnml','--event-groups','support','--batch-limit','64']
   r=run(exe,args,root/f'{repeat}-{order}',32)
   row=dict(repeat=repeat,order=order,status=r['status'],wall_seconds=r['wall_seconds'],cpu_seconds=r['cpu_seconds'],peak_rss_kib=r['peak_rss_kib'],result={k:r['result'].get(k) for k in ['states','deadlocks','verdicts','nodes','variables']} if r['status']=='SOLVED' else None)
   rows.append(row);(root/'observations.json').write_text(json.dumps(rows,indent=2)+'\n');print(json.dumps(row),flush=True)
 (PROJECT/'data_mcc/solve-orders-transition-v1.json').write_text(json.dumps(dict(status='completed' if len(rows)==6 else 'incomplete',instance='Parking-PT-208',executable_sha256=digest(exe),scope='local serial RLIMIT_AS 16GiB; no cgroup selection claim',trials=rows),indent=2)+'\n')
if __name__=='__main__':main()
