#!/usr/bin/env python3
"""Compare les trois quotients et deux placements de référence, sans profilage."""
import argparse
from datetime import datetime, timezone
from html import escape
import json
import os
from pathlib import Path
import platform
import re
import signal
import statistics
import subprocess
import tempfile
import material_benchmark

CONFIGS=[('none2','none',2),('none3','none',3),('transition','transition',3),('project','project',3),('filter','filter',3)]
LABELS={'none2':'Sans canonisation · 2 copies','none3':'Sans canonisation · 3 copies',
        'transition':'Transition canonique','project':'Projection puis C','filter':'Projection puis IsCanonical'}

def run(args, key, strategy, copies):
    flags=(['--max-pieces','3','--variable-order',args.variable_order] if args.game=='chess' else
           ['--width','5','--height','4','--align','4','--gravity','--implementation','c68','--c-stats'])
    command=[str(Path(args.worker).resolve()),*flags,'--canonicalization',strategy,'--copies',str(copies)]
    env=dict(os.environ,ROBDD_C68_AND_CACHE_LIMIT='500000',ROBDD_C68_ANDEXISTS_CACHE_LIMIT='500000')
    env.pop('ROBDD_PROFILE',None)
    with tempfile.TemporaryFile() as out, tempfile.NamedTemporaryFile(prefix=f'canonical-{args.game}-{key}-',suffix='.log') as err:
        process=subprocess.Popen([str(Path(args.monitor).resolve()),'--exec',str(args.timeout),str(args.memory_mib*1024**2),
                                  str(out.fileno()),str(err.fileno()),*command],env=env,pass_fds=(out.fileno(),err.fileno()),
                                 stdout=subprocess.PIPE,stderr=subprocess.PIPE,text=True,start_new_session=True)
        try:
            report,error=process.communicate(timeout=args.timeout+15)
        except BaseException:
            try: os.killpg(process.pid,signal.SIGKILL)
            except ProcessLookupError: pass
            process.communicate();raise
        if process.returncode: raise RuntimeError(error)
        code,expired,rss,seconds=report.split()
        out.seek(0);err.seek(0)
        stdout=out.read().decode();stderr=err.read().decode(errors='replace')
    status='timeout' if int(expired) else 'ok' if int(code)==0 else 'error'
    if status=='error' and any(x in stderr.lower() for x in ('out_of_memory','out of memory','allocation failure')):status='memory'
    result=dict(configuration=key,strategy=strategy,copies=copies,status=status,seconds=float(seconds),
                peak_rss_kib=int(rss),exit_code=int(code),stderr=stderr[-4000:] if status!='ok' else None)
    if args.game=='chess':
        result['results']=[json.loads(line) for line in stdout.splitlines() if line.strip()]
        if status=='ok': material_benchmark.validate(result['results'],json.loads(Path(args.reference).read_text()),3)
    else:
        result['layers']=[list(map(int,line.split())) for line in stdout.splitlines() if re.fullmatch(r'\s*\d+(?:\s+\d+){4}\s*',line)]
        stats=next((line for line in stdout.splitlines() if line.startswith('CANONICAL_STATS ')),None)
        result['canonical_stats']=json.loads(stats.split(' ',1)[1]) if stats else None
        result['classification']=next((line for line in stdout.splitlines() if line.startswith('NEGAMAX ')),None)
        result['winner']=next((line for line in stdout.splitlines() if line.startswith('Résultat depuis')),None)
        if status=='ok' and (not result['layers'] or not result['classification'] or not result['winner']):raise ValueError('résultats Puissance 4 absents')
    return result

def signature(run,game):
    if game=='chess':return {r['name']:(r['white'],r['black'],r['iterations']) for r in run['results']}
    return run['layers'],run['classification'],run['winner']

def summaries(data):
    result={}
    for key,_,_ in CONFIGS:
        runs=[r for r in data['runs'] if r['configuration']==key];good=[r for r in runs if r['status']=='ok']
        d=dict(attempted=len(runs),completed=len(good),qualified=len(good)>=3 and len(good)==data['metadata']['samples'])
        if good:d.update(median_seconds=statistics.median(r['seconds'] for r in good),
                         min_seconds=min(r['seconds'] for r in good),max_seconds=max(r['seconds'] for r in good),
                         median_peak_rss_kib=statistics.median(r['peak_rss_kib'] for r in good))
        result[key]=d
    return result

def render(data,path):
    label='Échecs · 11 matériels jusqu’à 3 pièces' if data['metadata']['game']=='chess' else 'Puissance 4 · 5 × 4 · alignement 4 · gravité'
    summary=data['summary'];max_seconds=max([v.get('median_seconds',0) for v in summary.values()]+[1])
    parts=['<svg xmlns="http://www.w3.org/2000/svg" width="1400" height="540" role="img" aria-labelledby="title">',
           f'<title id="title">Canonisation · {label}</title>',
           '<rect width="100%" height="100%" fill="#f8fafc"/><g font-family="sans-serif" fill="#0f172a">',
           f'<text x="24" y="36" font-size="25">Canonisation · {label} · C68</text>',
           '<text x="24" y="65" font-size="14">Temps total médian, expansion physique et comptage inclus · processus neufs · profilage désactivé</text>']
    for i,(key,_,_) in enumerate(CONFIGS):
        y=100+i*72;s=summary[key]
        parts.append(f'<text x="24" y="{y+20}" font-size="17">{LABELS[key]}</text>')
        if s['completed']:
            seconds=s['median_seconds'];width=580*seconds/max_seconds
            color='#64748b' if key.startswith('none') else '#2563eb'
            parts.extend([f'<rect x="350" y="{y}" width="{width:.2f}" height="28" fill="{color}"/>',
                          f'<text x="{360+width:.2f}" y="{y+20}" font-size="15">{seconds:.3f} s · {s["median_peak_rss_kib"]/1024:.1f} Mio · {s["completed"]} essais</text>'])
        else:
            r=next((r for r in data['runs'] if r['configuration']==key),None)
            text='non exécuté' if r is None else f"{r['status']} après {r['seconds']:.1f} s · {r['peak_rss_kib']/1024:.1f} Mio"
            parts.append(f'<text x="350" y="{y+20}" fill="#be123c" font-size="15">{escape(text)}</text>')
    parts.extend([f'<text x="24" y="490" font-size="14">Défaut retenu : {escape(data["selected_default"])} · limites {data["metadata"]["timeout_seconds"]} s / {data["metadata"]["memory_limit_mib"]} Mio virtuels</text>',
                  '<text x="24" y="515" font-size="12">Les essais interrompus ne sont pas des temps complets. Seuls trois essais complets et corrects qualifient un candidat canonique.</text>','</g></svg>'])
    Path(path).write_text('\n'.join(parts)+'\n')

def main():
    p=argparse.ArgumentParser(description=__doc__)
    p.add_argument('--game',choices=('chess','connect4'),required=True);p.add_argument('--worker',required=True)
    p.add_argument('--variable-order',choices=('interleaved','separated','coordinates'),default='interleaved')
    p.add_argument('--monitor',required=True);p.add_argument('--output',required=True)
    p.add_argument('--reference',default='bench/material_reference.json');p.add_argument('--samples',type=int,default=3)
    p.add_argument('--timeout',type=int,default=600);p.add_argument('--memory-mib',type=int,default=8192)
    args=p.parse_args()
    if args.game=='connect4' and args.variable_order!='interleaved':p.error('ordre paramétrable uniquement pour les échecs')
    if min(args.samples,args.timeout,args.memory_mib)<1:p.error('limites positives requises')
    data=dict(metadata=dict(game=args.game,date_utc=datetime.now(timezone.utc).isoformat(),platform=platform.platform(),
                            samples=args.samples,timeout_seconds=args.timeout,memory_limit_mib=args.memory_mib,
                            and_cache_limit=500000,and_exists_cache_limit=500000,profiling=False,
                            **({'variable_order':args.variable_order} if args.game=='chess' else {})),runs=[])
    failed=set();expected=None
    for sample in range(args.samples):
        for key,strategy,copies in CONFIGS if sample%2==0 else reversed(CONFIGS):
            if key in failed:continue
            print(f'{args.game} {key} {sample+1}/{args.samples}…',flush=True)
            r=run(args,key,strategy,copies);r['sample']=sample+1
            if r['status']!='ok':failed.add(key)
            else:
                actual=signature(r,args.game)
                if expected is None:expected=actual
                elif expected!=actual:raise ValueError('classifications physiques différentes')
                r['counts_verified']=True
            if r['status']!='ok' and args.game=='chess' and expected is not None:
                if any(expected.get(k)!=v for k,v in signature(r,args.game).items()):raise ValueError('comptes partiels différents')
                r['counts_verified']=True
            data['runs'].append(r);data['summary']=summaries(data)
            candidates=[k for k in ('transition','project','filter') if data['summary'][k]['qualified']]
            data['selected_default']=min(candidates,key=lambda k:(data['summary'][k]['median_seconds'],data['summary'][k]['median_peak_rss_kib'])) if candidates else 'none'
            Path(args.output).write_text(json.dumps(data,ensure_ascii=False,indent=2)+'\n')
            print(f"  {r['status']} {r['seconds']:.3f} s {r['peak_rss_kib']/1024:.1f} Mio",flush=True)
            render(data,Path(args.output).with_suffix('.svg'))
if __name__=='__main__':main()
