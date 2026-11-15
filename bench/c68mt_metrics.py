#!/usr/bin/env python3
"""Update the single C68MT metrics document and its SVG. Raw runs stay in /tmp.

The SVG embeds the normalized data. --render-only regenerates these same
artifacts without compiling or running benchmarks. Text outside the generated
Markdown block is preserved.
"""
import argparse
from collections import Counter,defaultdict
import hashlib
from html import escape
import importlib.util
import json
import os
import platform
from pathlib import Path
import re
import shutil
import statistics as st
import struct
import subprocess
import sys
import tempfile
import time
import xml.etree.ElementTree as ET
sys.dont_write_bytecode=True
ROOT=Path(__file__).resolve().parents[1]
from c68mt_plot import SVG,GREY,BLUE,GREEN,ORANGE
from c68mt_benchmark import run_one
WORK=['and_calls','and_exists_calls','make_calls','binary_retains','binary_releases',
      'preflight_calls','preflight_lookups','preflight_hits']
TABLES=['unique','and','and_exists','polarity_flip']
BEGIN='<!-- BEGIN GENERATED METRICS -->'
END='<!-- END GENERATED METRICS -->'
WORKLOADS=['KBNvK','KQvK','P4_5x4']


def workload_title(workload):
    return {'KBNvK':'KBNvK · horizon 5','KQvK':'KQvK · point fixe','P4_5x4':'Puissance 4 · 5 × 4 · alignement 4 · gravité'}[workload]


def workload_label(workload):
    return 'Puissance 4 · 5×4' if workload=='P4_5x4' else workload


def comparable_workloads(data,rows):
    available={r['workload'] for r in rows}
    return [w for w in check_data(data) if w in available]


def workload_command(build,workload,workers):
    backend='c68mt' if workers else 'c68'
    if workload=='KBNvK':cmd=[build/'bench/king_bishop_knight_worker.exe',backend,'--max-plies','5']
    elif workload=='KQvK':cmd=[build/'bench/material_worker.exe','--implementation',backend,'--material','KQvK']
    elif workload=='P4_5x4':cmd=[build/'bin/main.exe','--implementation',backend,'--width','5','--height','4','--align','4','--gravity']
    else:raise ValueError('Unknown workload: '+workload)
    if workers:cmd+=['--workers',str(workers),'--segments','256']
    return cmd



def host_info():
    cpu=next((line.split(':',1)[1].strip() for line in Path('/proc/cpuinfo').read_text().splitlines() if line.startswith('model name')),'unknown')
    quota=Path('/sys/fs/cgroup/cpu.max')
    return dict(machine=platform.machine(),cpu=cpu,logical_cpus=os.cpu_count(),
                affinity=sorted(os.sched_getaffinity(0)),cpu_quota=quota.read_text().strip() if quota.exists() else None)


def source_hashes():
    names=['lib/robdd/c/robdd_68.c','lib/robdd/c/robdd_68mt.c','lib/robdd/c/c68mt_runtime.h',
           'lib/robdd/c/backend_68mt.c','lib/robdd/c/stubs.c','lib/robdd/c68MT.ml','bench/c68mt_metrics.py','bench/c68mt_cpu_sampler.h']
    return {name:hashlib.sha256((ROOT/name).read_bytes()).hexdigest() for name in names}


def instrument(tree):
    c=tree/'lib/robdd/c'
    p=tree/'lib/robdd/dune';s=p.read_text().replace('-fgnu89-inline -w','-fgnu89-inline -g -w');p.write_text(s)
    p=c/'robdd_68.c';s=p.read_text()
    marker='static uint64_t global_uid = 0, live_nodes68;'
    assert marker in s;s=s.replace(marker,'static int audit_work_enabled;\nstatic uint64_t audit_work[9];\n'+marker,1)
    for signature,index in [('static inline robdd and_body68(robdd a, robdd b) {',0),
                            ('static robdd and_exists_rec68(robdd a, robdd b) {',1),
                            ('static inline robdd make(int var, robdd t, robdd f){',2)]:
        assert signature in s;s=s.replace(signature,signature+f'\n  if(audit_work_enabled) ++audit_work[{index}];',1)
    for signature,index in [('static inline void retain(robdd a){',3),('static inline void release(robdd a){',4)]:
        assert signature in s;s=s.replace(signature,signature+f'\n  if(audit_work_enabled && a.i==binary) ++audit_work[{index}];',1)
    marker='    ++live_nodes68;';assert marker in s;s=s.replace(marker,marker+' if(audit_work_enabled) ++audit_work[8];',1);p.write_text(s)
    for filename,mt in [('backend_68.c',False),('backend_68mt.c',True)]:
        p=c/filename;s=p.read_text();declaration='''
static int audit_registered;
static void audit_dump(void);
static void audit_register(void) {
  if(!audit_registered) { audit_registered=1; atexit(audit_dump); }
'''
        if not mt: declaration+='  const char *flag=getenv("ROBDD_C68MT_METRICS"); audit_work_enabled=flag && !strcmp(flag,"1");\n'
        declaration+='}\n'
        marker='static mt_bdd *mt_box(' if mt else 'static void *constant('
        assert marker in s;s=s.replace(marker,declaration+marker,1)
        marker='static void *mt_constant(int x) {' if mt else 'static void *constant(int x) {'
        assert marker in s;s=s.replace(marker,marker+'\n  audit_register();',1)
        if mt:
            dump=r'''
static void audit_dump(void) {
  size_t n=backend_68mt_stats(NULL,0); uint64_t *data=calloc(n,sizeof(*data)); if(!data) abort();
  backend_68mt_stats(data,n); printf("BENCH_METRICS {\"engine\":\"c68mt\",\"raw\":[");
  for(size_t i=0;i<n;i++) printf("%s%llu",i?",":"",(unsigned long long)data[i]);
  unsigned aligned=(uintptr_t)mt.shards%MT_CACHE_LINE==0;
  for(unsigned i=0;i<mt.segments;i++) for(unsigned op=0;op<3;op++)
    aligned&=(uintptr_t)&mt.shards[i].cache[op].lock%MT_CACHE_LINE==0;
  printf("],\"layout\":{\"key_bytes\":%zu,\"entry_bytes\":%zu,\"cache_bytes\":%zu,\"shard_bytes\":%zu,\"alignment\":%zu,\"shard_storage_bytes\":%zu,\"locks_aligned\":%u,\"hash_prefix_bytes\":%zu}}\n",
    sizeof(struct mt_key),sizeof(struct mt_entry),sizeof(struct mt_cache),sizeof(struct mt_shard),
    _Alignof(struct mt_shard),((union mt_header *)mt.shards_storage-1)->bytes,aligned,offsetof(struct mt_entry,a));
  free(data);
}
'''
        else:
            dump=r'''
static void audit_dump(void) {
  printf("BENCH_METRICS {\"engine\":\"c68\",\"work\":[");
  for(unsigned i=0;i<9;i++) printf("%s%llu",i?",":"",(unsigned long long)audit_work[i]);
  printf("],\"memory_bytes\":%zu,\"memory_limit\":%zu,\"resident_nodes\":%llu,\"context_changes\":%llu,\"caches\":[",memory_used68,memory_limit68,(unsigned long long)live_nodes68,(unsigned long long)and_exists_vars_changes68);
  struct result_cache68 *caches[]={&and_cache68,&and_exists_cache68,&polarity_flip_cache68};
  for(unsigned i=0;i<3;i++) {
    struct result_cache68 *cache=caches[i];
    printf("%s{\"hits_new\":%llu,\"hits_old\":%llu,\"misses\":%llu,\"promotions\":%llu,\"rotations\":%llu,\"new_entries\":%zu,\"old_entries\":%zu}",i?",":"",(unsigned long long)cache->hits_new,(unsigned long long)cache->hits_old,(unsigned long long)cache->misses,(unsigned long long)cache->promotions,(unsigned long long)cache->rotations,cache->new_generation?kh_size(cache->new_generation):0,cache->old_generation?kh_size(cache->old_generation):0);
  }
  puts("]}");
}
'''
        s=s+dump;p.write_text(s)


def build_sampler(folder):
    source=folder/'sampler.c';library=folder/'sampler.so'
    source.write_text(r'''
#include "c68mt_cpu_sampler.h"
static _Atomic unsigned next_lane=1;
struct start_sampled_thread { void *(*function)(void *); void *argument; unsigned lane; };
static void *sampled_thread(void *argument) {
  struct start_sampled_thread start=*(struct start_sampled_thread *)argument;free(argument);
  cpu_sample_start(start.lane);void *result=start.function(start.argument);cpu_sample_finish(start.lane);return result;
}
int pthread_create(pthread_t *thread,const pthread_attr_t *attributes,void *(*function)(void *),void *argument) {
  int (*original)(pthread_t *,const pthread_attr_t *,void *(*)(void *),void *)=dlsym(RTLD_NEXT,"pthread_create");
  if(!original) return ENOSYS;
  struct start_sampled_thread *start=malloc(sizeof(*start));if(!start) return ENOMEM;
  *start=(struct start_sampled_thread){function,argument,atomic_fetch_add(&next_lane,1)};
  int error=original(thread,attributes,sampled_thread,start);if(error)free(start);return error;
}
__attribute__((constructor)) static void start_sampling_main(void) {cpu_sample_start(0);}
''')
    subprocess.run(['cc','-shared','-fPIC','-std=gnu11','-O2','-g','-pthread',
        '-I'+str(ROOT/'bench'),str(source),'-ldl','-lrt','-o',str(library)],check=True)
    return library


def decode_metrics(raw):
    if raw['engine']=='c68':
        return dict(engine='c68',work=dict(zip(WORK,raw['work'][:8])),insertions=raw['work'][8],
                    memory_bytes=raw['memory_bytes'],memory_limit=raw['memory_limit'],resident_nodes=raw['resident_nodes'],
                    context_changes=raw['context_changes'],caches=raw['caches'])
    a=raw['raw'];w,s=a[13:15];tail=16+s*43+w*2;details=tail+6
    version=a[details];assert version in (1,2,3)
    assert len(a)==details+2+s*12+(w+1)*13+8+(3+w if version>=2 else 0)+(w if version>=3 else 0)
    m=dict(engine='c68mt',enabled=bool(a[details+1]),memory_bytes=a[0],peak_bytes=a[1],memory_limit=a[2],
           refused=a[3],collections=a[4],old_purges=a[5],gc_seconds=a[7]*1e-9,reclaimed_bytes=a[8],
           tasks=a[9],helped=a[10],duplicate_creations=a[11],operations=a[12],resident_nodes=a[15],
           slabs=a[tail],free_slots=a[tail+1],node_bytes=a[tail+3],
           pause_seconds=a[tail+4]*1e-9,rendezvous_seconds=a[tail+5]*1e-9,
           tables={k:dict(wait_ns=0,contentions=0,max_wait_ns=0) for k in TABLES},caches=[],workers=[])
    m['intern_attempts']=sum(a[16+i*16] for i in range(s));m['insertions']=sum(a[16+i*16+2] for i in range(s))
    m['intern_hits']=sum(a[16+i*16+1] for i in range(s));m['probes']=sum(a[16+i*16+4] for i in range(s))
    m['max_probe']=max(a[16+i*16+5] for i in range(s))
    for i in range(s):
        p=details+2+i*12
        for t,name in enumerate(TABLES):
            d=m['tables'][name];d['wait_ns']+=a[p+t*3];d['contentions']+=a[p+t*3+1]
            d['max_wait_ns']=max(d['max_wait_ns'],a[p+t*3+2])
    for op in range(3):
        names=['hits_new','hits_old','misses','promotions','rotations','evictions','new_entries','old_entries','bytes']
        sums=[sum(a[16+s*16+w*2+(i*3+op)*9+j] for i in range(s)) for j in range(9)]
        m['caches'].append(dict(zip(names,sums)))
    p=details+2+s*12;total=Counter()
    for lane in range(w+1):
        q=p+lane*13;work=dict(zip(WORK,a[q:q+8]));total.update(work)
        d=dict(id=lane,work=work,join_calls=a[q+8],join_parks=a[q+9],join_wait_ns=a[q+10],pool_waits=a[q+11],pool_wait_ns=a[q+12])
        if lane:d.update(tasks=a[16+s*16+(lane-1)*2],cpu_seconds=a[16+s*16+(lane-1)*2+1]*1e-9);m['workers'].append(d)
        else:m['caller']=d
    m['work']=dict(total);p+=(w+1)*13
    m['contexts']=[dict(zip(['comparisons','changes','cleared_entries','clear_ns'],a[p+i*4:p+i*4+4])) for i in range(2)]
    if version>=2:
        p+=8;m['placement']=dict(socket_id=a[p],physical_cores=a[p+1],logical_cpus=a[p+2],worker_cpus=a[p+3:p+3+w])
    if version>=3:
        for i,worker in enumerate(m['workers']):worker['local_interned']=a[p+3+w+i]
        m['local_interned']=sum(worker['local_interned'] for worker in m['workers'])
        assert m['local_interned']<=m['insertions']
        if not m['enabled']:assert m['local_interned']==0
    if raw.get('layout'):m['layout']=raw['layout']
    return m


def symbolize(profile):
    modules=defaultdict(set)
    for lane in profile['threads']:
        for pc in lane['pcs']:
            if pc['module']:modules[pc['module']].add((pc['pc'],pc['relative']))
    symbols={}
    for module,addresses in modules.items():
        path=Path(module)
        if not path.exists():continue
        header=path.read_bytes()[:20];endian='<' if header[5]==1 else '>'
        executable=struct.unpack(endian+'H',header[16:18])[0]==2
        ordered=sorted(addresses);values=[hex(pc if executable else relative) for pc,relative in ordered]
        for start in range(0,len(values),256):
            part=ordered[start:start+256]
            result=subprocess.run(['addr2line','-a','-f','-C','-i','-e',module,*values[start:start+256]],capture_output=True,text=True,check=True)
            groups=[];current=None
            for line in result.stdout.splitlines():
                if re.fullmatch(r'0x[0-9a-fA-F]+',line):
                    current=[];groups.append(current)
                elif current is not None:current.append(line)
            assert len(groups)==len(part)
            for pair,group in zip(part,groups):
                symbols[(module,pair[0])]=(group[0] if group and group[0]!='??' else '['+path.name+']',group[1] if len(group)>1 else '')
    totals=defaultdict(lambda:dict(samples=0,cpu_seconds=0.0,locations=set()))
    total_cpu=0.0;thread_rows=[]
    for lane in profile['threads']:
        cpu=lane.get('cpu_seconds',0.0);total_cpu+=cpu
        thread_rows.append({k:v for k,v in lane.items() if k!='pcs'})
        for pc in lane['pcs']:
            name,location=symbols.get((pc['module'],pc['pc']),('[unknown]',''))
            d=totals[name];d['samples']+=pc['samples'];d['cpu_seconds']+=cpu*pc['samples']/lane['samples'] if lane['samples'] else 0
            if location:d['locations'].add(location)
    functions=[dict(function=name,samples=d['samples'],cpu_seconds=d['cpu_seconds'],percent=100*d['cpu_seconds']/total_cpu if total_cpu else 0,
                    locations=sorted(d['locations'])[:3]) for name,d in totals.items()]
    return dict(hz=profile['hz'],error=profile['error'],threads=thread_rows,cpu_seconds=total_cpu,
                samples=sum(t['samples'] for t in thread_rows),dropped=sum(t['dropped'] for t in thread_rows),
                overruns=sum(t.get('overruns',0) for t in thread_rows),functions=sorted(functions,key=lambda f:-f['cpu_seconds']))


def collect(args):
    data=dict(metadata=dict(recorded_at=time.strftime('%Y-%m-%dT%H:%M:%SZ',time.gmtime()),sources=source_hashes(),
             workers=[1,4],segments=256,repeats=args.repeats,timeout=args.timeout,memory_mib=4096,native_budget='2GiB',
             sampler_hz=250,host=host_info(),placement_policy='same_socket',cache_access_policy='stored_hash_aligned',method='Production controls; separate counter-copy runs; per-thread CPU sampling of production binaries with a preloaded library. Timings are not mixed.'),results=[])
    env=dict(os.environ,ROBDD_C68_MEMORY_LIMIT='2GiB',ROBDD_C68MT_MEMORY_LIMIT='2GiB')
    with tempfile.TemporaryDirectory(prefix='c68mt-metrics-') as folder:
        tree=Path(folder)/'source';tree.mkdir()
        for name in ['lib','bin','bench','test']:shutil.copytree(ROOT/name,tree/name)
        shutil.copy2(ROOT/'dune-project',tree/'dune-project');instrument(tree)
        build=subprocess.run(['dune','build','--root',str(tree),'--build-dir',str(tree/'_build'),
            'bench/king_bishop_knight_worker.exe','bench/material_worker.exe','bin/main.exe'],capture_output=True,text=True)
        if build.returncode:raise RuntimeError(build.stderr)
        sampler=build_sampler(Path(folder))
        expected={}
        for phase in getattr(args,'phases',['control','probe_control','counters','cpu_profile']):
            os.environ.update(env);os.environ['ROBDD_C68MT_METRICS']='1' if phase=='counters' else '0'
            os.environ['ROBDD_C68_CPU_PROFILE']='1' if phase=='cpu_profile' else '0'
            for workload in args.workloads:
                repeats=args.repeats if phase=='control' else 1
                for repeat in range(repeats):
                    variants=[('c68',0),('mt1',1),('mt4',4)];variants=variants[repeat:]+variants[:repeat]
                    for variant,workers in variants:
                        build_root=(ROOT if phase in ('control','cpu_profile') else tree)/'_build/default'
                        cmd=workload_command(build_root,workload,workers)
                        if phase=='cpu_profile':
                            preload=str(sampler)+(':'+env['LD_PRELOAD'] if env.get('LD_PRELOAD') else '')
                            cmd=['/usr/bin/env','LD_PRELOAD='+preload,*cmd]
                        row=run_one(ROOT/'_build/default/bench/rss_monitor.exe',cmd,args.timeout,4096)
                        row.update(phase=phase,variant=variant,workers=workers,workload=workload,repeat=repeat)
                        if row['status']!='ok':raise RuntimeError(row)
                        if workload not in expected:expected[workload]=row['signature']
                        if row['signature']!=expected[workload]:raise ValueError('Different results: '+str((phase,workload,variant)))
                        if 'metrics_raw' in row:row['metrics']=decode_metrics(row.pop('metrics_raw'))
                        if 'cpu_profile_raw' in row:
                            row['profile']=symbolize(row.pop('cpu_profile_raw'))
                            if row['profile']['error'] or any(t['error'] for t in row['profile']['threads']) or not row['profile']['samples']:raise RuntimeError('CPU profiler unavailable: '+str(row['profile']))
                        data['results'].append(row)
                        args.raw.write_text(json.dumps(data,indent=2)+'\n')
                        print(phase,workload,variant,f"{row['wall_seconds']:.3f}s",flush=True)
    return data



def rows_for(data,phase,workload,variant):
    return [r for r in data['results'] if r['phase']==phase and r['workload']==workload and r['variant']==variant]


def median(data,workload,variant,field='wall_seconds',phase='control'):
    rows=rows_for(data,phase,workload,variant)
    if not rows:raise ValueError(f'Missing {phase}/{workload}/{variant}')
    return st.median(r[field] for r in rows)


def measurement(data,phase,workload,variant):
    rows=rows_for(data,phase,workload,variant)
    if len(rows)!=1:raise ValueError(f'Expected one {phase}/{workload}/{variant} record')
    return rows[0]


def integer(value): return f'{value:,.0f}'.replace(',',' ')


def check_data(data):
    expected={}
    for row in data['results']:
        if row['status']!='ok':raise ValueError('Unverified measurement')
        signature=json.dumps(row['signature'],sort_keys=True)
        if row['workload'] in expected and signature!=expected[row['workload']]:raise ValueError('Different results')
        expected[row['workload']]=signature
    if data.get('optimization_comparison'):
        comparison=data['optimization_comparison']
        for row in comparison['reference_controls']:
            if row['workload'] in expected and (row['status']!='ok' or json.dumps(row['signature'],sort_keys=True)!=expected[row['workload']]):
                raise ValueError('Different reference results')
        for row in comparison.get('affinity_trials',[]):
            if row['workload'] in expected and (row['status']!='ok' or json.dumps(row['signature'],sort_keys=True)!=expected[row['workload']]):
                raise ValueError('Different affinity-control results')
        if 'KQvK' in expected:
            for row in comparison['stages']:
                if row['status']!='ok' or json.dumps(row['signature'],sort_keys=True)!=expected['KQvK']:
                    raise ValueError('Different intermediate results')
    if data.get('cache_access_comparison'):
        for row in data['cache_access_comparison']['reference_controls']:
            if row['workload'] in expected and (row['status']!='ok' or json.dumps(row['signature'],sort_keys=True)!=expected[row['workload']]):
                raise ValueError('Different cache-access reference results')
    if data.get('intern_comparison'):
        for row in data['intern_comparison']['reference_controls']:
            if row['workload'] in expected and (row['status']!='ok' or json.dumps(row['signature'],sort_keys=True)!=expected[row['workload']]):
                raise ValueError('Different local-intern reference results')
    if data.get('socket_comparison'):
        for row in data['socket_comparison']['reference_controls']:
            if row['workload'] in expected and (row['status']!='ok' or json.dumps(row['signature'],sort_keys=True)!=expected[row['workload']]):
                raise ValueError('Different automatic-socket reference results')
    for name in ['optimization_comparison','socket_comparison','cache_access_comparison','intern_comparison']:
        for row in data.get(name,{}).get('after_controls',[]):
            if row['workload'] in expected and (row['status']!='ok' or json.dumps(row['signature'],sort_keys=True)!=expected[row['workload']]):
                raise ValueError('Different historical after-results')
    return list(expected)


def cache_access_markdown(data):
    if data['metadata'].get('cache_access_policy')!='stored_hash_aligned':return ''
    lines=['### Hash mémorisés et alignement des caches\n',
           'Les entrées mémorisent le hash complet sans changer leur taille. Le préfixe hash/état occupe 16 octets ; une égalité de hash est toujours suivie de la comparaison complète de la clé. Les corps AND, AndExists et polarity_flip réutilisent le hash entre recherche et insertion, et le rehash déplace les entrées avec ce hash. Les conteneurs de caches et leur tableau de segments sont alignés sur 64 octets avec une allocation compatible et un padding comptabilisé.\n']
    def table(headers,rows):
        lines.append('| '+' | '.join(headers)+' |');lines.append('| '+' | '.join('---' for _ in headers)+' |')
        lines.extend('| '+' | '.join(map(str,row))+' |' for row in rows);lines.append('')
    m=measurement(data,'counters',check_data(data)[0],'mt4')['metrics'];layout=m['layout']
    table(['Mesure sur cette cible','Avant','Après'],[
        ['Nœud',40,m['node_bytes']],['Clé temporaire',24,layout['key_bytes']],['Entrée persistante',48,layout['entry_bytes']],
        ['Conteneur de cache',160,layout['cache_bytes']],['Segment',608,layout['shard_bytes']],['Alignement des conteneurs',8,layout['alignment']]])
    lines.append('Les mutex réellement alloués ont été vérifiés alignés. Le surcoût fixe est d’environ 24 Kio pour 256 segments, padding compris dans le budget natif. Le cache reste partagé entre workers ; les générations, la politique mémoire et le seuil de parallélisation sont conservés.\n')
    if data.get('cache_access_comparison'):
        previous={'results':data['cache_access_comparison']['reference_controls']}
        after={'results':data['cache_access_comparison'].get('after_controls',data['results'])}
        lines.append('**Avant / après ces deux changements**, trois répétitions par configuration, avec le même placement automatique sur un socket dans les deux campagnes. Les variations de charge et de fréquence restent possibles.\n')
        table(['Jeu','Moteur','Avant (s)','Après (s)','Après/avant','CPU avant (s)','CPU après (s)'],[
            [workload,variant.upper(),f"{median(previous,workload,variant):.3f}",f"{median(after,workload,variant):.3f}",
             f"{median(after,workload,variant)/median(previous,workload,variant):.3f}×",
             f"{median(previous,workload,variant,'cpu_seconds'):.3f}",f"{median(after,workload,variant,'cpu_seconds'):.3f}"]
            for workload in comparable_workloads(data,previous['results']) for variant in ['c68','mt1','mt4']])
    lines.append('Validation spécifique : collisions forcées du hash avec comparaison des deux opérandes et des tags, séparation des caches par opération, hash nul avec résultat faux, conservation du hash à travers les agrandissements, références après rehash/promotion, alignement réel des mutex et comptabilité de l’allocation incluant le padding.\n')
    return '\n'.join(lines)


def intern_markdown(data):
    if not data.get('intern_comparison'):return ''
    previous={'results':data['intern_comparison']['reference_controls']}
    lines=['### Internement avec les réserves locales du worker\n',
           'Après un miss de la table unique, un worker qui possède un emplacement libre, un UID réservé et une table avec assez de place initialise puis publie le nœud sous le verrou déjà détenu. Chaque publication par ce chemin évite exactement une seconde recherche et une seconde acquisition du mutex de la table unique. Les allocations, réservations globales et croissances utilisent le repli existant hors verrou. Les hits existants restent canoniques. Aucun changement de taille des nœuds (40 octets), des entrées (48 octets) ou des segments (704 octets).\n',
           'Comparaison avec la campagne immédiatement précédente : trois contrôles de production par configuration, même budget et même politique de placement. Les campagnes sont successives ; les variations de charge et de fréquence ne sont pas isolées. C68 sert de témoin séquentiel.\n']
    def table(headers,rows):
        lines.append('| '+' | '.join(headers)+' |');lines.append('| '+' | '.join('---' for _ in headers)+' |')
        lines.extend('| '+' | '.join(map(str,row))+' |' for row in rows);lines.append('')
    table(['Jeu','Moteur','Avant (s)','Après (s)','Après/avant','CPU avant (s)','CPU après (s)'],[
        [w,v.upper(),f"{median(previous,w,v):.3f}",f"{median(data,w,v):.3f}",f"{median(data,w,v)/median(previous,w,v):.3f}×",
         f"{median(previous,w,v,'cpu_seconds'):.3f}",f"{median(data,w,v,'cpu_seconds'):.3f}"]
        for w in comparable_workloads(data,previous['results']) for v in ['c68','mt1','mt4']])
    table(['Jeu','Moteur','Tentatives sous verrou','Publications locales = recherches et acquisitions évitées','Part des insertions'],[
        [w,v.upper(),integer(m['intern_attempts']),integer(m.get('local_interned',0)),
         f"{100*m.get('local_interned',0)/m['insertions']:.1f} %" if m['insertions'] else '—']
        for w in check_data(data) for v in ['mt1','mt4'] for m in [measurement(data,'counters',w,v)['metrics']]])
    lines.append('Le nouveau compteur `local_interned` est privé à chaque worker et activé uniquement dans la campagne de compteurs. Il réutilise le padding existant ; il ne compte ni les hits, ni les créations du thread appelant, ni les replis. Il mesure une acquisition évitée par publication, indépendamment des variations de travail entre deux exécutions. Le sondage des caches de résultats (`mt_gen_pos`) reste présent à la recherche et à l’insertion.\n')
    return '\n'.join(lines)


def socket_markdown(data):
    if data['metadata'].get('placement_policy')!='same_socket':return ''
    lines=['### Placement automatique sur un socket\n',
           'Le lanceur ne fixe aucune affinité externe. C68MT choisit un socket parmi les CPU autorisés et épingle chaque worker dès sa création. Il utilise un cœur physique par worker en priorité, puis les frères SMT, et réutilise les CPU du socket si le nombre de workers dépasse leur nombre. Le thread initialisant le moteur est limité aux mêmes CPU pour ses appels et allocations natives. C68 conserve son placement habituel.\n']
    def table(headers,rows):
        lines.append('| '+' | '.join(headers)+' |');lines.append('| '+' | '.join('---' for _ in headers)+' |')
        lines.extend('| '+' | '.join(map(str,row))+' |' for row in rows);lines.append('')
    table(['Jeu','Moteur','Socket','Cœurs autorisés du socket','CPU logiques autorisés du socket','CPU des workers'],[
        [workload,variant.upper(),p['socket_id'],p['physical_cores'],p['logical_cpus'],', '.join(map(str,p['worker_cpus']))]
        for workload in check_data(data) for variant in ['mt1','mt4']
        for p in [measurement(data,'counters',workload,variant)['metrics']['placement']]])
    if data.get('socket_comparison'):
        previous={'results':data['socket_comparison']['reference_controls']}
        after={'results':data['socket_comparison'].get('after_controls',data['results'])}
        lines.append('**Comparaison historique avant / après le placement automatique**, trois répétitions de production par configuration, sans `taskset` dans les deux campagnes. La référence avant placement possède déjà les quatre optimisations précédentes. Les campagnes sont successives ; les variations de charge et de fréquence restent possibles.\n')
        table(['Jeu','Moteur','Avant placement (s)','Placement automatique (s)','Après/avant','CPU avant (s)','CPU après (s)'],[
            [workload,variant.upper(),f"{median(previous,workload,variant):.3f}",f"{median(after,workload,variant):.3f}",
             f"{median(after,workload,variant)/median(previous,workload,variant):.3f}×",
             f"{median(previous,workload,variant,'cpu_seconds'):.3f}",f"{median(after,workload,variant,'cpu_seconds'):.3f}"]
            for workload in comparable_workloads(data,previous['results']) for variant in ['c68','mt1','mt4']])
    lines.append('Le socket et les CPU sont exposés par les statistiques natives. Les tests interrogent également les masques réels de chaque pthread, leur appartenance au même socket et le respect du masque initial, y compris avec des CPU restreints et de la surallocation de workers.\n')
    return '\n'.join(lines)


def optimization_markdown(data):
    comparison=data.get('optimization_comparison')
    if not comparison:return ''
    previous={'results':comparison['reference_controls']};after={'results':comparison.get('after_controls',data['results'])};lines=['### Historique des quatre optimisations\n']
    def table(headers,rows):
        lines.append('| '+' | '.join(headers)+' |');lines.append('| '+' | '.join('---' for _ in headers)+' |')
        lines.extend('| '+' | '.join(map(str,row))+' |' for row in rows);lines.append('')
    lines.append(('La version actuelle inclut des changements ultérieurs. Les tableaux historiques ci-dessous conservent les résultats des étapes correspondantes. ' if comparison.get('after_controls') else '')+'Optimisations précédentes : placement par décalage, transfert des références au rehash et aux promotions, notifications ciblées, et maintien du worker comme participant au GC entre tâches disponibles. Le seuil de variable > 30, les formats de nœuds/entrées et les budgets sont conservés.\n')
    lines.append('La référence avant les quatre optimisations et la version après ces quatre changements ont chacune trois répétitions de production. Elles proviennent de campagnes successives ; les variations de charge et de fréquence restent possibles. Les temps ci-dessous portent sur tout le processus.\n')
    table(['Jeu','Moteur','Avant médian (s)','Après médian (s)','Après/avant','CPU avant (s)','CPU après (s)'],[
        [workload,variant.upper(),f"{median(previous,workload,variant):.3f}",f"{median(after,workload,variant):.3f}",
         f"{median(after,workload,variant)/median(previous,workload,variant):.3f}×",
         f"{median(previous,workload,variant,'cpu_seconds'):.3f}",f"{median(after,workload,variant,'cpu_seconds'):.3f}"]
        for workload in comparable_workloads(data,previous['results']) for variant in ['c68','mt1','mt4']])
    labels={'before':'Avant, contrôle dans cette session','shift':'1. Décalages','references':'2. + transfert des références',
            'notifications':'3. + notifications ciblées','batching':'4. + enchaînement des tâches'}
    lines.append('**Essais intermédiaires KQvK : une seule exécution par étape et moteur.** Ils suivent les changements cumulés et ne suffisent pas à isoler précisément leur gain individuel. C68, inchangé, vaut '+f"{next(r['wall_seconds'] for r in comparison['stages'] if r['variant']=='c68'):.3f}"+' s dans le contrôle initial de cette session.\n')
    rows=[]
    for stage,label in labels.items():
        selected={r['variant']:r for r in comparison['stages'] if r['stage']==stage}
        rows.append([label,*[f"{selected[v]['wall_seconds']:.3f} / {selected[v]['cpu_seconds']:.3f}" for v in ['mt1','mt4']]])
    table(['Étape cumulative','MT1 écoulé / CPU (s)','MT4 écoulé / CPU (s)'],rows)
    if 'KQvK' not in check_data(data):return '\n'.join(lines)
    lines.append('**Opérations binaires de référence sur KQvK, campagnes de compteurs distinctes.**\n')
    table(['Moteur','Avant : retenues + libérations','Après : retenues + libérations'],[
        [v.upper(),integer(sum(comparison['reference_work'][v][k] for k in ['binary_retains','binary_releases'])),
         integer(sum(comparison.get('after_work',{}).get(v,measurement(data,'counters','KQvK',v)['metrics']['work'])[k] for k in ['binary_retains','binary_releases']))]
        for v in ['c68','mt1','mt4']])
    if comparison.get('affinity_trials'):
        trials=comparison['affinity_trials']
        lines.append('**Contrôle supplémentaire avec affinité CPU fixe.** Les processus sont bornés aux CPU logiques 0–3, quatre cœurs physiques distincts du socket et nœud NUMA 0 de cette machine. Les exécutables avant/après sont compilés sans sondes supplémentaires, avec les mêmes budgets et limites. Les trois configurations sont alternées sur trois répétitions. Ce contrôle est distinct des mesures sans affinité ci-dessus : il ne les remplace pas.\n')
        rows=[]
        for workload in comparable_workloads(data,trials):
            for stage,variant,label in [('batching','c68','C68'),('before','mt4','MT4 avant'),('batching','mt4','MT4 après')]:
                selected=[r for r in trials if r['workload']==workload and r['stage']==stage and r['variant']==variant]
                values=[r['wall_seconds'] for r in selected]
                rows.append([workload,label,f'{st.median(values):.3f}',f'{min(values):.3f}–{max(values):.3f}',
                             f"{st.median(r['cpu_seconds'] for r in selected):.3f}"])
        table(['Jeu','Configuration, affinité 0–3','Écoulé médian (s)','Min–max (s)','CPU médian (s)'],rows)
        lines.append('Les résultats dépendent fortement du placement des threads. Le contrôle à affinité fixe réduit ce facteur ; il ne mesure pas isolément la part du NUMA, des fréquences ou de la charge extérieure. Ce contrôle historique utilisait le moteur avant placement automatique. Le tableau principal montre la version actuelle et sa politique de placement.\n')
        intermediates=[r for r in trials if r['stage'] in ['shift','references','notifications']]
        if intermediates:
            table(['KBNvK MT4, affinité 0–3, essai unique','Écoulé (s)','CPU (s)'],[
                [labels[r['stage']],f"{r['wall_seconds']:.3f}",f"{r['cpu_seconds']:.3f}"] for r in intermediates])
    lines.append('Les tests vérifient le transfert sans opérations de référence supplémentaires, les réveils de parents distincts, les notifications de travail admissible, le GC pendant les jonctions garées et une seule entrée/sortie du monde GC pour un lot de quatre tâches.\n')
    return '\n'.join(lines)


def connect4_markdown(data):
    if 'P4_5x4' not in check_data(data):return ''
    workload='P4_5x4';reference=median(data,workload,'c68');parallel=median(data,workload,'mt4')
    ref_cpu=median(data,workload,'c68','cpu_seconds');mt_cpu=median(data,workload,'mt4','cpu_seconds')
    signature=rows_for(data,'control',workload,'c68')[0]['signature']
    return '\n'.join(['### Puissance 4 : grille 5 × 4, alignement 4, gravité\n',
        'Cas demandé : `dune exec bin/main.exe -- --width 5 --height 4 --align 4 --gravity`. La campagne sélectionne explicitement `--implementation c68` ou `--implementation c68mt`, avec 1 ou 4 workers et 256 segments pour C68MT. La résolution est complète, sans limite de plis.\n',
        f"MT4 prend {parallel:.3f} s contre {reference:.3f} s pour C68 ({parallel/reference:.2f}×). Le CPU cumulé vaut {mt_cpu:.3f} s contre {ref_cpu:.3f} s ({mt_cpu/ref_cpu:.2f}×). Le temps écoulé est {'réduit' if parallel<reference else 'augmenté'} de {abs(100*(parallel/reference-1)):.1f} % ; le temps CPU cumulé est {'augmenté' if mt_cpu>ref_cpu else 'réduit'} de {abs(100*(mt_cpu/ref_cpu-1)):.1f} %.\n",
        f"La signature compare les {len(signature['layers'])} couches (tous les plis, y compris 10–20), le bilan négamax et l’issue du plateau initial entre moteurs et campagnes. {signature['initial_result']}\n",
        'Pour actualiser uniquement ce cas en conservant les mesures d’échecs dont le moteur est identique :\n',
        '```sh\npython3 -B bench/c68mt_metrics.py --workloads P4_5x4\n```\n'])


def generated_markdown(data,svg_name):
    workloads=check_data(data);meta=data['metadata'];lines=[]
    def line(text=''):lines.append(text)
    def table(headers,body):
        line('| '+' | '.join(headers)+' |');line('| '+' | '.join('---' for _ in headers)+' |')
        for row in body:line('| '+' | '.join(map(str,row))+' |')
        line()
    line(f"Mise à jour du **{meta['recorded_at']}**. Les compteurs et profils CPU proviennent d’exécutions distinctes des contrôles de production.")
    table(['Cas','Date de sa collecte (UTC)','Répétitions de contrôle','Délai (s)'],[(workload_title(w),meta.get('workload_recorded_at',{}).get(w,meta['recorded_at']),meta.get('workload_metadata',{}).get(w,meta)['repeats'],meta.get('workload_metadata',{}).get(w,meta)['timeout']) for w in workloads])
    line(f"\n![Vue des métriques]({svg_name})\n")
    stale=[name for name,sha in meta['sources'].items() if name.startswith('lib/') and (not (ROOT/name).exists() or hashlib.sha256((ROOT/name).read_bytes()).hexdigest()!=sha)]
    if stale:line('**Résultats antérieurs au code actuel :** '+', '.join(stale)+'. Relancer la collecte avant de conclure sur cette version.\n')
    line('### Conditions et périmètre\n')
    line('OCaml monothread ; un appel C distribue ses sous-tâches. C68 séquentiel, C68MT à un worker (MT1) et à quatre workers (MT4). 256 segments, budget natif identique de 2 Gio, plafond virtuel de 4 Gio et délai de '+str(meta['timeout'])+' s par processus. KBNvK : horizon 5 ; KQvK : point fixe ; Puissance 4 : grille 5 × 4, alignement 4, gravité, résolution complète. Les signatures concordent entre toutes les configurations et campagnes.\n')
    line('Les contrôles utilisent les exécutables de production avec les compteurs détaillés désactivés. La campagne de compteurs utilise une copie temporaire munie des points de collecte ; le profil CPU utilise les exécutables de production avec une bibliothèque de mesure préchargée (`LD_PRELOAD`). Les temps de ces campagnes ne servent pas à annoncer une accélération. MT1 sert ici au diagnostic du coût du moteur concurrent, indépendamment du gain entre workers.\n')
    if 'host' in meta:line('Environnement : `'+json.dumps(meta['host'],ensure_ascii=False)+'`.\n')
    table(['Source du moteur','SHA-256 au moment de la mesure'],[(name,'`'+sha+'`') for name,sha in meta['sources'].items() if name.startswith('lib/')])
    line('### Temps, CPU et mémoire des contrôles\n')
    body=[]
    for workload in workloads:
        for variant in ['c68','mt1','mt4']:
            selected=rows_for(data,'control',workload,variant);samples=[r['wall_seconds'] for r in selected]
            body.append([workload,variant.upper(),f"{st.median(samples):.3f}",f'{min(samples):.3f}–{max(samples):.3f}',
                f"{median(data,workload,variant,'cpu_seconds'):.3f}",
                f"{st.median(r['cpu_seconds']/r['wall_seconds'] for r in selected):.2f}",
                f"{median(data,workload,variant,'peak_rss_kib')/1024:.0f}"])
    table(['Jeu','Moteur','Écoulé médian (s)','Min–max (s)','CPU médian (s)','CPU/écoulé','RSS médian des pics (Mio)'],body)
    line('CPU/écoulé est le nombre moyen de cœurs consommés par le processus, pas la quantité de travail utile. Le CPU inclut calculs, synchronisations actives et runtime OCaml. Les durées d’attente ci-dessous sont des secondes-thread qui peuvent se chevaucher ; elles ne s’additionnent pas au temps écoulé.\n')
    line(connect4_markdown(data))
    line(intern_markdown(data))
    line(cache_access_markdown(data))
    line(socket_markdown(data))
    line(optimization_markdown(data))
    line('### Volume de travail exécuté en C\n')
    for workload in workloads:
        line(f'**{workload} — campagne de compteurs.**\n')
        body=[]
        metrics={v:measurement(data,'counters',workload,v)['metrics'] for v in ['c68','mt1','mt4']}
        labels=dict(and_calls='Entrées du corps AND',and_exists_calls='Entrées du corps AndExists',make_calls='Appels à make',
                    binary_retains='Retenues binaires',binary_releases='Libérations binaires',
                    preflight_calls='Prétests MT',preflight_lookups='Recherches de cache des prétests',preflight_hits='Hits de cache des prétests')
        for key in WORK:body.append([labels[key],*[integer(metrics[v]['work'][key]) for v in metrics]])
        body.append(['Nœuds insérés',*[integer(metrics[v]['insertions']) for v in metrics]])
        body.append(['Créations candidates perdues en concurrence','—',integer(metrics['mt1']['duplicate_creations']),integer(metrics['mt4']['duplicate_creations'])])
        table(['Mesure','C68','MT1','MT4'],body)
    line('Les compteurs couvrent tout le lancement, construction des graphes incluse. Une entrée dans un corps récursif n’est pas un sous-problème distinct : des cas triviaux, des hits et des calculs répétés sont compris. Les prétests MT peuvent résoudre un cas avant d’entrer dans ce corps. Les sondages de la table unique sont des comparaisons de slots occupés par tentative d’internement, pas des sondages de cache. `duplicate_creations` ne compte que les candidats de nœuds perdus lors d’une course d’internement.\n')
    line('### Table unique — campagne de compteurs MT\n')
    table(['Jeu','Moteur','Tentatives','Hits','Insertions','Sondages occupés/tentative','Maximum de sondages'],[
        [workload,variant.upper(),integer(m['intern_attempts']),integer(m['intern_hits']),integer(m['insertions']),
         f"{m['probes']/m['intern_attempts']:.2f}" if m['intern_attempts'] else '—',integer(m['max_probe'])]
        for workload in workloads for variant in ['mt1','mt4']
        for m in [measurement(data,'counters',workload,variant)['metrics']]])
    line('### Réutilisation des caches\n')
    body=[]
    for workload in workloads:
        for variant in ['c68','mt1','mt4']:
            m=measurement(data,'counters',workload,variant)['metrics']
            for op,name in enumerate(TABLES[1:]):
                c=m['caches'][op];hits=c['hits_new']+c['hits_old'];queries=hits+c['misses']
                body.append([workload,variant.upper(),name,integer(hits),integer(c['misses']),f'{100*hits/queries:.1f} %' if queries else '—',integer(c['rotations']),integer(c['new_entries']+c['old_entries'])])
    table(['Jeu','Moteur','Cache','Hits','Misses','Taux de hits','Rotations','Entrées au snapshot'],body)
    line('Les recherches des prétests sont comprises dans les hits/misses MT : un miss n’est donc pas nécessairement une nouvelle expansion récursive. Les taux doivent être lus avec les compteurs de travail et non isolément.\n')
    line('### Contention séparée par table — MT4\n')
    body=[]
    for workload in workloads:
        m=measurement(data,'counters',workload,'mt4')['metrics']
        for name in TABLES:
            d=m['tables'][name];count=d['contentions']
            body.append([workload,name,integer(count),f"{d['wait_ns']/1e9:.6f}",f"{d['wait_ns']/count/1000:.2f}" if count else '—',f"{d['max_wait_ns']/1000:.2f}"])
    table(['Jeu','Table','Acquisitions disputées','Attente cumulée (s-thread)','Attente moyenne disputée (µs)','Maximum (µs)'],body)
    line('Une acquisition immédiatement réussie ne déclenche pas d’horloge. Les durées comprennent l’attente avant acquisition, pas la tenue du verrou. Un maximum élevé peut notamment accompagner un rehash, mais ne prouve pas sa cause. Le profil CPU montre aussi le coût des acquisitions non disputées, absent de ces sommes.\n')
    line('### Répartition et jonctions — MT4, campagne de compteurs\n')
    body=[]
    for workload in workloads:
        m=measurement(data,'counters',workload,'mt4')['metrics']
        for w in m['workers']:
            body.append([workload,w['id'],f"{w['cpu_seconds']:.3f}",integer(w['tasks']),integer(w['join_calls']),integer(w['join_parks']),f"{w['join_wait_ns']/1e9:.3f}",f"{w['pool_wait_ns']/1e9:.3f}"])
    table(['Jeu','Worker','CPU des tâches (s)','Tâches','Jonctions','Attentes sur condition','Attente jonction (s-thread)','Attente pool (s-thread)'],body)
    line('Le CPU par worker est mesuré autour des tâches prises dans le pool ; il inclut les aides imbriquées sans les compter deux fois. Les tâches ont des tailles différentes : leur nombre seul ne mesure pas l’équilibre. Les attentes de jonction mesurent la condition, réacquisition du mutex comprise, et excluent le travail effectué en aidant. L’attente du pool inclut l’initialisation et la période ouverte au snapshot. Ces colonnes ne forment pas une partition exacte de la durée du processus : GC, réentrée dans le moteur et ordonnanceur système interviennent aussi.\n')
    line('### Contextes, mémoire et GC — MT4\n')
    body=[]
    for workload in workloads:
        m=measurement(data,'counters',workload,'mt4')['metrics']
        for op,name in enumerate(['AndExists','polarity_flip']):
            c=m['contexts'][op];body.append([workload,name,integer(c['comparisons']),integer(c['changes']),integer(c['cleared_entries']),f"{c['clear_ns']/1e6:.3f}"])
    table(['Jeu','Opération','Comparaisons à l’entrée','Contextes installés','Entrées libérées','Nettoyage cumulé (ms)'],body)
    line('Le premier contexte installé est compté. Un même ensemble dans un ordre différent reste le même contexte. Le temps de nettoyage est écoulé : une éventuelle pause GC rencontrée pendant son parcours peut être comprise. Il ne s’ajoute donc pas sans précaution aux pauses GC.\n')
    table(['Jeu','Collections complètes','Purges old','Travail GC (s)','Pause avec rendez-vous (s)','Dont rendez-vous (s)','Mémoire native (Mio)','Caches (Mio)','Slots libres'],[
        [w,measurement(data,'counters',w,'mt4')['metrics']['collections'],measurement(data,'counters',w,'mt4')['metrics']['old_purges'],
         *[f"{measurement(data,'counters',w,'mt4')['metrics'][key]:.6f}" for key in ['gc_seconds','pause_seconds','rendezvous_seconds']],
         f"{measurement(data,'counters',w,'mt4')['metrics']['memory_bytes']/1024**2:.1f}",
         f"{sum(c['bytes'] for c in measurement(data,'counters',w,'mt4')['metrics']['caches'])/1024**2:.1f}",
         integer(measurement(data,'counters',w,'mt4')['metrics']['free_slots'])] for w in workloads])
    line('La mémoire native est celle du budget du moteur ; le RSS comprend aussi le runtime et les allocations externes. Avant un GC, le nombre de nœuds résidents peut comprendre des nœuds morts : il ne faut pas l’appeler nombre de nœuds vivants.\n')
    line('### Profil CPU par fonction\n')
    line('Échantillonnage du PC par minuteur CPU de chaque thread, demandé à 250 Hz, sur les exécutables de production via `LD_PRELOAD`, sans réécriture de leur code. Le gestionnaire de signal ne fait ni allocation ni déroulement de pile. Les adresses sont résolues ensuite avec `addr2line`, fonctions inlinées comprises. Les pourcentages représentent une estimation du CPU propre à chaque fonction, pondérée par le CPU mesuré du thread ; ils ne sont ni des temps inclusifs ni des temps bloqués. Le profil inclut le thread appelant, les workers et les éventuels threads du runtime. Ses identifiants suivent la création des threads et ne correspondent pas aux indices des workers dans les compteurs.\n')
    quality=[]
    for workload in workloads:
        for variant in ['c68','mt1','mt4']:
            p=measurement(data,'cpu_profile',workload,variant)['profile']
            quality.append([workload,variant.upper(),integer(p['samples']),integer(p['overruns']),integer(p['dropped']),f"{p['cpu_seconds']:.3f}"])
            line(f'**{workload} — {variant.upper()}, fonctions les plus échantillonnées.**\n')
            table(['Fonction','Échantillons','CPU propre estimé (%)'],[[f"`{f['function']}`",integer(f['samples']),f"{f['percent']:.1f}"] for f in p['functions'][:10]])
    table(['Jeu','Moteur','Échantillons reçus','Périodes coalescées','Tampon saturé','CPU des threads observés (s)'],quality)
    line('Les périodes coalescées sont signalées par le noyau : plusieurs échéances peuvent produire une seule interruption. Elles ne sont pas réattribuées artificiellement à une fonction. Un petit pourcentage ou une différence de quelques échantillons n’est pas une mesure précise. Le CPU observé démarre au chargement de la bibliothèque pour le thread principal et au démarrage des autres threads ; une petite partie du démarrage du processus est exclue. Les appels système et les attentes actives peuvent apparaître dans la libc ; une fonction de lecture mémoire peut aussi porter le coût d’un accès au cache matériel.\n')
    line('### Perturbation de la mesure\n')
    body=[]
    for workload in workloads:
        for variant in ['c68','mt1','mt4']:
            probe=rows_for(data,'probe_control',workload,variant)
            if not probe:continue
            production=median(data,workload,variant);base=probe[0]['wall_seconds'];count=median(data,workload,variant,phase='counters');sample=median(data,workload,variant,phase='cpu_profile')
            body.append([workload,variant.upper(),f'{production:.3f}',f'{base:.3f}',f'{count:.3f}',f'{sample:.3f}',f'{base/production:.2f}×',f'{count/base:.2f}×',f'{sample/production:.2f}×'])
    table(['Jeu','Moteur','Production médiane (s)','Copie sans compteurs (s)','Copie avec compteurs (s)','Production échantillonnée (s)','Copie/production','Compteurs/copie','Profil/production'],body)
    line('Hors référence de production, une seule exécution par case de cette calibration : elle confond encore bruit d’exécution et perturbation. La présence des sondes dans une copie, même désactivées, peut changer le code compilé et sa disposition ; le rapport copie/production expose aussi cet effet et le bruit. Les profils et compteurs orientent le diagnostic ; les contrôles de production répétés établissent les performances. On ne multiplie pas un pourcentage du profil instrumenté par le temps de production pour annoncer un gain garanti.\n')
    line('### Conclusions exploitables et hypothèses à vérifier\n')
    for workload in workloads:
        c=measurement(data,'counters',workload,'c68')['metrics'];one=measurement(data,'counters',workload,'mt1')['metrics'];four=measurement(data,'counters',workload,'mt4')['metrics']
        ref=c['work']['binary_retains']+c['work']['binary_releases'];pins=one['work']['binary_retains']+one['work']['binary_releases']
        worst=max(four['tables'],key=lambda k:four['tables'][k]['wait_ns'])
        line(f"- **{workload}** : MT1 prend {median(data,workload,'mt1')/median(data,workload,'c68'):.2f}× le temps de C68. MT4 accélère MT1 de {median(data,workload,'mt1')/median(data,workload,'mt4'):.2f}×. Les opérations binaires de référence sont {integer(pins)} en MT1 contre {integer(ref)} en C68 ({pins/ref:.2f}×). La plus grande somme d’attente disputée de MT4 concerne `{worst}`.")
    line('\nLe coût par opération du moteur concurrent doit donc être examiné en plus de la répartition. Les profils mettent les fonctions exactes en regard des compteurs ; ils ne décomposent pas causalement tout le ralentissement.\n')
    if all(measurement(data,'counters',w,v)['metrics']['collections']==0 for w in workloads for v in ['mt1','mt4']):
        line('Aucune collection native complète n’a eu lieu dans ces campagnes de compteurs MT1/MT4 : les temps observés sur ces cas ne comprennent donc pas de travail de ce collecteur. Cela ne mesure pas séparément le GC OCaml et ne préjuge pas des cas sous pression mémoire. Les workers ont des CPU proches ; ce constat ne prouve pas que leur travail est entièrement utile.\n')
    line('Pistes ciblées pour la suite, dans ce même document :\n')
    line(('1. Le transfert de références est implémenté ; vérifier le coût des références restantes et des acquisitions non disputées.\n2. Examiner' if data.get('optimization_comparison') else '1. Examiner les retenues/libérations lors des agrandissements du cache : `mt_gen_add` retient les résultats recopiés, puis la génération retirée les libère. Mesurer un transfert de propriété avant de lui attribuer tout l’écart de références.\n2. Examiner')+' le sondage dans `mt_gen_pos`, sa densité et la localité mémoire. Les compteurs de sondage exposés actuellement concernent uniquement la table unique.\n3. Distinguer le coût des verrous non disputés de leurs attentes : MT1 peut payer le premier avec zéro seconde d’attente.\n')
    line('### Mise à jour du couple document/SVG\n')
    line('```sh\npython3 -B bench/c68mt_metrics.py\n# Redessiner à partir des données déjà embarquées dans le SVG :\npython3 -B bench/c68mt_metrics.py --render-only\n```\n')
    line('Les données normalisées sont embarquées dans la balise `metadata` du SVG. Le JSON brut et les copies de compilation restent sous `/tmp`. Les relances remplacent ce même document et ce même SVG ; la partie de notes située hors du bloc généré est conservée.\n')
    line('Les compteurs détaillés du moteur s’activent avec `ROBDD_C68MT_METRICS=1` et sont accessibles via `Robdds.C68MT.stats ()`. Ils sont désactivés par défaut. Les compteurs de contention et de contexte restent disponibles sans cette option. Le profileur à signaux est chargé uniquement pour la campagne CPU ; il ne modifie pas les exécutables et n’est pas lié au moteur.\n')
    return '\n'.join(lines)


def render_svg(data,path):
    workloads=check_data(data);grid_rows=(len(workloads)+1)//2
    work_y=400+220*(grid_rows-1);lock_y=work_y+270+230*(grid_rows-1)
    worker_y=lock_y+235+190*(grid_rows-1);profile_y=worker_y+320+220*(grid_rows-1)
    gc_y=profile_y+50+len(workloads)*400;footer_y=gc_y+56+len(workloads)*33
    comparison=data.get('intern_comparison',data.get('cache_access_comparison',data.get('socket_comparison',data.get('optimization_comparison'))))
    comparison_workloads=comparable_workloads(data,comparison['reference_controls']) if comparison else []
    trials=data.get('optimization_comparison',{}).get('affinity_trials',[])
    affinity_workloads=comparable_workloads(data,trials)
    comparison_y=footer_y+158;affinity_y=comparison_y+(330+280*((len(comparison_workloads)+1)//2-1) if comparison_workloads else 0)
    bottom=footer_y+96
    if comparison_workloads:bottom=comparison_y+250+280*((len(comparison_workloads)+1)//2-1)
    if affinity_workloads:bottom=affinity_y+250+280*((len(affinity_workloads)+1)//2-1)
    height=bottom+180
    svg=SVG(1680,height,'C68MT : tableau de métriques de référence',
        'Document visuel unique : contrôles de performance, travail récursif, contention, activité des workers et profils CPU. Les données sont embarquées dans les métadonnées.')
    svg.parts.insert(3,'<metadata id="c68mt-metrics-data">'+escape(json.dumps(data,ensure_ascii=False,separators=(',',':')),quote=False)+'</metadata>')
    svg.text(30,43,'C68MT · métriques de référence',30,bold=True)
    svg.text(30,78,f"{data['metadata']['recorded_at']} · C68 / MT1 / MT4 · 256 segments · budget natif 2 Gio · délai {data['metadata']['timeout']:g} s",15,GREY)
    svg.text(30,108,'Placement automatique C68MT sur un socket ; compteurs et profils CPU dans des campagnes distinctes.' if data['metadata'].get('placement_policy')=='same_socket' else 'Temps de référence sans compteurs détaillés ; compteurs et échantillonnage dans des campagnes distinctes.',14,GREY)
    svg.text(30,151,'1. Temps écoulé et CPU des contrôles de production',21,bold=True)
    for index,workload in enumerate(workloads):
        x=30+(index%2)*830;offset=(index//2)*220;svg.text(x,186+offset,workload_title(workload),19,bold=True)
        maximum=max(r['wall_seconds'] for r in data['results'] if r['phase']=='control' and r['workload']==workload)*1.1
        for i,(variant,color) in enumerate([('c68',GREY),('mt1',ORANGE),('mt4',BLUE)]):
            y=211+offset+i*54;selected=rows_for(data,'control',workload,variant);samples=[r['wall_seconds'] for r in selected];value=st.median(samples)
            svg.text(x,y+22,variant.upper(),15,color,bold=True)
            left=x+80;width=430
            svg.parts.append(f'<rect x="{left}" y="{y}" width="{width*value/maximum:.2f}" height="29" fill="{color}" opacity=".85"/>')
            svg.line(left+width*min(samples)/maximum,y+14,left+width*max(samples)/maximum,y+14,'#0f172a',2)
            svg.text(x+530,y+21,f'{value:.3f} s',15,color,bold=True)
            svg.text(x+640,y+21,f"CPU {median(data,workload,variant,'cpu_seconds'):.2f} s",13,GREY)
    svg.text(30,work_y,'2. Volume de travail · campagne de compteurs',21,bold=True)
    labels=[('and_calls','Corps AND'),('and_exists_calls','Corps AndExists'),('make_calls','make'),('binary_retains','Retenues binaires'),('binary_releases','Libérations binaires')]
    for index,workload in enumerate(workloads):
        x=30+(index%2)*830;base=work_y+(index//2)*230;svg.text(x,base+36,workload_label(workload),18,bold=True)
        for j,v in enumerate(['c68','mt1','mt4']):svg.text(x+330+j*155,base+36,v.upper(),13,GREY)
        for i,(key,label) in enumerate(labels):
            y=base+72+i*33;svg.text(x,y,label,14)
            for j,v in enumerate(['c68','mt1','mt4']):
                value=measurement(data,'counters',workload,v)['metrics']['work'][key]
                svg.text(x+330+j*155,y,f'{value/1e6:.2f} M',14)
    svg.text(30,lock_y,'3. Attentes aux mutex, par table · MT4 · secondes-thread',21,bold=True)
    for index,workload in enumerate(workloads):
        x=30+(index%2)*830;base=lock_y+(index//2)*190;svg.text(x,base+36,workload_label(workload),18,bold=True);tables=measurement(data,'counters',workload,'mt4')['metrics']['tables']
        maximum=max(max(t['wait_ns'] for t in tables.values()),1)
        for i,key in enumerate(TABLES):
            y=base+58+i*34;v=tables[key]['wait_ns']/1e9;svg.text(x,y+19,key,14)
            svg.parts.append(f'<rect x="{x+160}" y="{y}" width="{390*tables[key]["wait_ns"]/maximum:.2f}" height="24" fill="{BLUE}" opacity=".8"/>')
            svg.text(x+570,y+19,f'{v:.3f} s',14,BLUE)
    svg.text(30,worker_y,'4. CPU des tâches par worker · campagne de compteurs MT4',21,bold=True)
    for index,workload in enumerate(workloads):
        x=30+(index%2)*830;base=worker_y+(index//2)*220;m=measurement(data,'counters',workload,'mt4')['metrics'];placement=m.get('placement');svg.text(x,base+36,workload_label(workload)+(f" · socket {placement['socket_id']}" if placement else ''),18,bold=True)
        maximum=max(w['cpu_seconds'] for w in m['workers'])*1.15
        for i,w in enumerate(m['workers']):
            left=x+80+i*150;h=100*w['cpu_seconds']/maximum
            svg.parts.append(f'<rect x="{left}" y="{base+161-h:.2f}" width="80" height="{h:.2f}" fill="{GREEN}" opacity=".85"/>')
            svg.text(left+40,base+151-h,f"{w['cpu_seconds']:.2f} s",13,GREEN,'middle')
            svg.text(left+40,base+185,'W'+str(w['id'])+(f" · CPU {placement['worker_cpus'][i]}" if placement else ''),13,GREY,'middle')
        join=sum(w['join_wait_ns'] for w in m['workers'])/1e9;pool=sum(w['pool_wait_ns'] for w in m['workers'])/1e9
        svg.text(x,base+217,f'Jonctions : {join:.3f} s-thread · pool : {pool:.3f} s-thread',14,GREY)
    svg.text(30,worker_y+265+220*(grid_rows-1),'Les attentes se chevauchent. Le CPU des tâches inclut les synchronisations actives et les aides ; ce n’est pas du CPU utile garanti.',13,GREY)
    profile_scale=max(25,max(f['percent'] for r in data['results'] if 'profile' in r for f in r['profile']['functions'])*1.1)
    y0=profile_y;svg.text(30,y0,'5. Profil CPU échantillonné · fonctions les plus représentées',21,bold=True)
    for row,workload in enumerate(workloads):
        top=y0+40+row*400;svg.text(30,top,workload_label(workload),18,bold=True)
        for col,variant in enumerate(['c68','mt1','mt4']):
            x=30+col*550;p=measurement(data,'cpu_profile',workload,variant)['profile']
            svg.text(x,top+32,variant.upper()+f" · {integer(p['samples'])} échantillons",15,bold=True)
            for i,f in enumerate(p['functions'][:9]):
                y=top+60+i*29;label=f['function'];label=label if len(label)<=32 else label[:29]+'…'
                svg.text(x,y+15,label,12)
                svg.parts.append(f'<rect x="{x+255}" y="{y}" width="{180*f["percent"]/profile_scale:.2f}" height="18" fill="{BLUE if col==2 else ORANGE if col==1 else GREY}" opacity=".75"/>')
                svg.text(x+460,y+15,f"{f['percent']:.1f} %",12)
            svg.text(x,top+340,f"Périodes coalescées : {integer(p['overruns'])} · tampon saturé : {p['dropped']}",12,GREY)
    top=y0+50+len(workloads)*400;svg.text(30,top,'6. Contextes et GC · campagne de compteurs MT4',21,bold=True)
    for i,workload in enumerate(workloads):
        m=measurement(data,'counters',workload,'mt4')['metrics'];c=m['contexts'][0];y=top+40+i*33
        svg.text(30,y,f"{workload_label(workload)} : AndExists {c['comparisons']} appels / {c['changes']} contextes · nettoyage {c['clear_ns']/1e6:.2f} ms · pause GC {m['pause_seconds']:.3f} s",14)
    svg.text(30,footer_y,'Les profils sont approximatifs et peuvent perturber l’exécution ; seuls les contrôles répétés mesurent les performances.',13,GREY)
    svg.text(30,footer_y+31,'Minuteurs CPU par thread à 250 Hz ; symbolisation différée. Les périodes coalescées sont signalées, pas inventées.',13,GREY)
    svg.text(30,footer_y+63,'Le document associé détaille la calibration, les définitions, les limites et les hypothèses. Données embarquées dans ce SVG.',13,GREY)
    svg.text(30,footer_y+96,'Mise à jour : python3 -B bench/c68mt_metrics.py · document unique : c68mt_metrics.md',12,GREY)
    if comparison_workloads:
        previous={'results':comparison['reference_controls']}
        y0=comparison_y;svg.text(30,y0,'7. Avant / après internement local · médianes de production' if data.get('intern_comparison') else '7. Avant / après hash et alignement · médianes de production' if data.get('cache_access_comparison') else '7. Avant / après le placement automatique · médianes de production' if data.get('socket_comparison') else '7. Avant / après les quatre optimisations · médianes de production',21,bold=True)
        svg.text(30,y0+28,'Barre fine grise : avant internement local · barre épaisse : version actuelle · trois répétitions, même socket' if data.get('intern_comparison') else 'Barre fine grise : avant hash/alignement · barre épaisse : version actuelle · trois répétitions, même socket' if data.get('cache_access_comparison') else 'Barre fine grise : avant placement automatique · barre épaisse : version actuelle · trois répétitions' if data.get('socket_comparison') else 'Barre fine grise : référence avant optimisations · barre épaisse : version actuelle · trois répétitions par configuration',13,GREY)
        for index,workload in enumerate(comparison_workloads):
            x=30+(index%2)*830;base=y0+(index//2)*280;svg.text(x,base+62,workload,18,bold=True)
            maximum=max(median(d,workload,v) for d in [previous,data] for v in ['c68','mt1','mt4'])*1.1
            for i,(variant,color) in enumerate([('c68',GREY),('mt1',ORANGE),('mt4',BLUE)]):
                y=base+85+i*55;before=median(previous,workload,variant);after=median(data,workload,variant)
                svg.text(x,y+23,variant.upper(),14,color,bold=True)
                svg.parts.append(f'<rect x="{x+80}" y="{y}" width="{420*before/maximum:.2f}" height="8" fill="#b6bfcb"/>')
                svg.parts.append(f'<rect x="{x+80}" y="{y+12}" width="{420*after/maximum:.2f}" height="17" fill="{color}"/>')
                svg.text(x+530,y+23,f'{before:.3f} → {after:.3f} s',14,color,bold=True)
    if affinity_workloads:
        trials=data['optimization_comparison']['affinity_trials'];y0=affinity_y
        svg.text(30,y0,'8. Contrôle historique · quatre cœurs physiques imposés par le lanceur',21,bold=True)
        svg.text(30,y0+28,'Affinité CPU 0–3 · trois répétitions alternées · campagne historique distincte des contrôles actuels ci-dessus',13,GREY)
        for index,workload in enumerate(affinity_workloads):
            x=30+(index%2)*830;base=y0+(index//2)*280;svg.text(x,base+62,workload,18,bold=True)
            selected=[r for r in trials if r['workload']==workload and r['stage'] in ['before','batching']]
            maximum=max(r['wall_seconds'] for r in selected)*1.1
            for i,(stage,variant,label,color) in enumerate([('batching','c68','C68',GREY),('before','mt4','MT4 avant',ORANGE),('batching','mt4','MT4 après',BLUE)]):
                rows=[r for r in selected if r['stage']==stage and r['variant']==variant]
                values=[r['wall_seconds'] for r in rows];value=st.median(values);y=base+85+i*55
                svg.text(x,y+23,label,14,color,bold=True);left=x+110
                svg.parts.append(f'<rect x="{left}" y="{y}" width="{390*value/maximum:.2f}" height="29" fill="{color}"/>')
                svg.line(left+390*min(values)/maximum,y+14,left+390*max(values)/maximum,y+14,'#0f172a',2)
                svg.text(x+530,y+23,f'{value:.3f} s',14,color,bold=True)
                svg.text(x+640,y+23,f"CPU {st.median(r['cpu_seconds'] for r in rows):.2f} s",13,GREY)
    path.parent.mkdir(parents=True,exist_ok=True);svg.save(path)


def render(data,document,svg_path):
    check_data(data)
    generated=generated_markdown(data,os.path.relpath(svg_path,document.parent))
    if document.exists():
        old=document.read_text()
        if BEGIN not in old or END not in old:raise ValueError('Refusing to replace a document without generated-block markers')
        before,rest=old.split(BEGIN,1);_,after=rest.split(END,1)
    else:
        before='# C68MT — document de référence des métriques\n\nCe document et son SVG sont les deux supports de suivi. Les relances les mettent à jour au même endroit.\n\n'
        after='\n\n## Notes de travail\n\nCette zone est conservée lors des mises à jour automatiques. Les prochaines analyses et décisions seront ajoutées ici, sans créer de nouveaux rapports.\n'
    render_svg(data,svg_path)
    document.parent.mkdir(parents=True,exist_ok=True)
    document.write_text(before+BEGIN+'\n\n'+generated+'\n'+END+after)


def merge_workloads(previous,current):
    if not previous:return current
    replaced={r['workload'] for r in current['results']}
    kept=[r for r in previous['results'] if r['workload'] not in replaced]
    if kept:
        for name,sha in previous['metadata']['sources'].items():
            if name.startswith('lib/') and current['metadata']['sources'].get(name)!=sha:
                raise ValueError('Engine changed; recollect all workloads before merging: '+name)
    dates={w:previous['metadata'].get('workload_recorded_at',{}).get(w,previous['metadata']['recorded_at'])
           for w in {r['workload'] for r in kept}}
    dates.update({w:current['metadata']['recorded_at'] for w in replaced})
    fields=['recorded_at','sources','host','repeats','timeout','memory_mib','native_budget','segments','placement_policy','cache_access_policy']
    settings={w:previous['metadata'].get('workload_metadata',{}).get(w,{key:previous['metadata'][key] for key in fields if key in previous['metadata']})
              for w in {r['workload'] for r in kept}}
    settings.update({w:{key:current['metadata'][key] for key in fields if key in current['metadata']} for w in replaced})
    current['results']=kept+current['results'];current['metadata']['workload_recorded_at']=dates
    current['metadata']['workload_metadata']=settings
    for name in ['optimization_comparison','socket_comparison','cache_access_comparison','intern_comparison']:
        if name in previous:current[name]=previous[name]
    if 'intern_comparison' not in current and any('local_interned' in r.get('metrics',{}) for r in current['results']):
        current['intern_comparison']=dict(reference_controls=[r for r in previous['results'] if r['phase']=='control'],
                                        reference_metadata=previous['metadata'])
        if 'cache_access_comparison' in current:
            current['cache_access_comparison'].setdefault('after_controls',[r for r in previous['results'] if r['phase']=='control'])
    check_data(current);return current


def main():
    parser=argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--repeats',type=int,default=3)
    parser.add_argument('--timeout',type=float,default=45)
    parser.add_argument('--workloads',nargs='+',choices=WORKLOADS,default=WORKLOADS)
    parser.add_argument('--document',type=Path,default=ROOT/'bench/c68mt_metrics.md')
    parser.add_argument('--svg',type=Path,default=ROOT/'bench/c68mt_metrics.svg')
    parser.add_argument('--raw',type=Path,default=Path('/tmp/c68mt-metrics.json'))
    parser.add_argument('--render-only',action='store_true')
    parser.add_argument('--from-raw',type=Path,help='Render an existing temporary JSON capture')
    args=parser.parse_args()
    if args.repeats<1 or args.timeout<=0:parser.error('positive repeats and timeout required')
    args.raw.parent.mkdir(parents=True,exist_ok=True)
    if args.from_raw:
        data=json.loads(args.from_raw.read_text())
    elif args.render_only:
        element=ET.parse(args.svg).find('{http://www.w3.org/2000/svg}metadata')
        if element is None or not element.text:raise ValueError('Missing embedded metrics')
        data=json.loads(element.text)
    else:
        previous=None
        if args.svg.exists():
            element=ET.parse(args.svg).find('{http://www.w3.org/2000/svg}metadata')
            if element is not None and element.text:previous=json.loads(element.text)
        subprocess.run(['dune','build','@all'],cwd=ROOT,check=True)
        data=collect(args)
        data=merge_workloads(previous,data)
        args.raw.write_text(json.dumps(data,indent=2)+'\n')
    render(data,args.document,args.svg)

if __name__=='__main__':main()
