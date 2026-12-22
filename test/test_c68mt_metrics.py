"""Validate the persistent metrics pair and the per-thread CPU sampler."""
import copy
import importlib.util
import json
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
import unittest
import xml.etree.ElementTree as ET
sys.dont_write_bytecode=True
TOOL=Path(sys.argv[1]).resolve() if len(sys.argv)>1 else Path(__file__).resolve().parents[1]/'bench/c68mt_metrics.py'
sys.path.insert(0,str(TOOL.parent))
spec=importlib.util.spec_from_file_location('metrics_tool',TOOL);metrics=importlib.util.module_from_spec(spec);spec.loader.exec_module(metrics)
SVG=TOOL.with_suffix('.svg')


def data():
    return json.loads(ET.parse(SVG).find('{http://www.w3.org/2000/svg}metadata').text)


class MetricsTest(unittest.TestCase):
    def test_source_hashes_cover_native_fragments(self):
        sources=metrics.source_hashes()
        for name in ['common/backend.h','c68/representation.inc',
                     'c68mt/runtime/scheduler.inc','c68mt/exact.inc','ocaml/runtime.inc']:
            self.assertIn('lib/robdd/c/'+name,sources)
        self.assertIn('bench/c/c68mt_cpu_sampler.h',sources)

    def test_instrumented_backends_compile(self):
        with tempfile.TemporaryDirectory() as folder:
            tree=Path(folder)
            native=tree/'lib/robdd/c'
            shutil.copytree(metrics.ROOT/'lib/robdd/c',native,copy_function=shutil.copyfile)
            shutil.copyfile(metrics.ROOT/'lib/robdd/dune',tree/'lib/robdd/dune')
            metrics.instrument(tree)
            for backend in ['c68/backend_68.c','c68mt/backend_68mt.c']:
                subprocess.run(['cc','-std=gnu11','-pthread','-O0','-I'+str(native),
                                '-c',str(native/backend),'-o',str(tree/'probe.o')],
                               check=True,capture_output=True,text=True)

    def test_local_intern_counter_schema_and_legacy_decode(self):
        for version in [1,2,3,4,5]:
            w,s=2,1
            caches=5 if version==5 else 4 if version==4 else 3
            details=16+s*(16+9*caches)+w*2+6
            length=details+2+s*3*(1+caches)+(w+1)*13+4*(caches-1)+(3+w if version>=2 else 0)+(w if version>=3 else 0)+(5*(caches-1)+6 if version==5 else 0)
            raw=[0]*length;raw[13:15]=[w,s];raw[details:details+2]=[version,1]
            raw[18]=7 # total insertions
            if version>=3:
                intern=length-(5*(caches-1)+6 if version==5 else 0)-w
                raw[intern:intern+w]=[2,3]
            decoded=metrics.decode_metrics(dict(engine='c68mt',raw=raw))
            self.assertEqual(len(decoded['caches']),caches)
            self.assertEqual('and_exists_flip' in decoded['tables'],version>=4)
            if version>=3:
                self.assertEqual(decoded['local_interned'],5)
                self.assertEqual([x['local_interned'] for x in decoded['workers']],[2,3])
                raw[intern+w-1]=6
                with self.assertRaises(AssertionError):metrics.decode_metrics(dict(engine='c68mt',raw=raw))
            else:self.assertNotIn('local_interned',decoded)

    def test_connect4_command_matches_requested_board(self):
        command=metrics.workload_command(Path('/build'),'P4_5x4',4)
        self.assertEqual(command[0],Path('/build/bin/main.exe'))
        for flag,value in [('--width','5'),('--height','4'),('--align','4'),('--implementation','c68mt'),('--workers','4'),('--segments','256')]:
            self.assertEqual(command[command.index(flag)+1],value)
        self.assertIn('--gravity',command);self.assertNotIn('--max-plies',command)

    def test_connect4_signature_includes_late_plies_and_initial_outcome(self):
        from c68mt_benchmark import connect4_signature
        lines=['Couches (affichées du pli le plus profond vers le pli 0) :']
        lines += [f'{ply:5d} 1 2 3 4' for ply in range(20,-1,-1)]
        lines += ['NEGAMAX totals','Résultat depuis la position initiale (plateau vide) : victoire.']
        signature=connect4_signature(lines)
        self.assertEqual([row[0] for row in signature['layers']],list(range(20,-1,-1)))
        self.assertIn('victoire',signature['initial_result'])
        self.assertIsNone(connect4_signature(lines[:-1]))
        self.assertIsNone(connect4_signature([line for line in lines if not line.startswith('   10 ')]))

    def test_connect4_capture_complete(self):
        capture=data();rows=[r for r in capture['results'] if r['workload']=='P4_5x4']
        if not rows:self.skipTest('Connect4 not yet in this capture')
        self.assertEqual(len(rows),18)
        for row in rows:self.assertEqual([layer[0] for layer in row['signature']['layers']],list(range(20,-1,-1)))

    def test_incremental_merge_preserves_existing_workloads(self):
        previous=data();current=copy.deepcopy(previous)
        current['results']=[r for r in current['results'] if r['workload']=='KBNvK']
        merged=metrics.merge_workloads(previous,current)
        self.assertEqual(len(merged['results']),len(previous['results']))
        for workload in metrics.check_data(previous):
            if workload!='KBNvK':
                self.assertEqual([r for r in merged['results'] if r['workload']==workload],
                                 [r for r in previous['results'] if r['workload']==workload])
        # The embedded historical capture uses the former source paths.
        bad=copy.deepcopy(previous);bad['metadata']['sources']['lib/robdd/c/robdd_68mt.c']='changed'
        replacement=copy.deepcopy(previous);replacement['results']=[r for r in replacement['results'] if r['workload']=='KBNvK']
        with self.assertRaises(ValueError):metrics.merge_workloads(bad,replacement)
        changed_mask=copy.deepcopy(replacement)
        changed_mask['metadata']['host']['affinity']=[9999]
        with self.assertRaisesRegex(ValueError,'CPU mask'):
            metrics.merge_workloads(previous,changed_mask)

    def test_collection_command_reproduces_cpu_mask(self):
        capture=data();meta=capture['metadata']
        command=metrics.collection_command(meta,'P4_5x4').split()
        mask=meta.get('host',{}).get('affinity')
        if mask:self.assertEqual(command[:3],['taskset','-c',','.join(map(str,mask))])
        self.assertEqual(command[command.index('--timeout')+1],f"{meta['timeout']:g}")
        self.assertEqual(command[-2:],['--workloads','P4_5x4'])

    def test_svg_chart_coordinates_stay_inside_canvas(self):
        root=ET.parse(SVG).getroot();width=float(root.get('width'));height=float(root.get('height'))
        for item in root.iter():
            if item.tag.endswith('}text'):
                self.assertGreaterEqual(float(item.get('x')),0);self.assertLessEqual(float(item.get('x')),width)
                self.assertGreaterEqual(float(item.get('y')),0);self.assertLessEqual(float(item.get('y')),height)
            if item.tag.endswith('}rect') and item.get('x') is not None:
                self.assertLessEqual(float(item.get('x'))+float(item.get('width')),width+0.02)
                self.assertLessEqual(float(item.get('y'))+float(item.get('height')),height+0.02)

    def test_embedded_capture_consistent(self):
        capture=data();self.assertTrue(metrics.check_data(capture))
        for row in capture['results']:
            if 'profile' in row:
                p=row['profile'];self.assertEqual(p['error'],0);self.assertGreater(p['samples'],0)
                self.assertTrue(all(t['error']==0 for t in p['threads']))
                self.assertLessEqual(sum(f['percent'] for f in p['functions']),100.00001)
            if 'metrics' in row and row['metrics']['engine']=='c68mt':
                m=row['metrics']
                self.assertEqual(m['node_bytes'],32)
                if m.get('layout'):
                    layout=m['layout'];self.assertEqual(layout['entry_bytes'],40)
                    self.assertEqual(layout['key_bytes'],24);self.assertEqual(layout['hash_prefix_bytes'],16)
                    self.assertEqual(layout['alignment'],64);self.assertEqual(layout['locks_aligned'],1)
                    self.assertEqual(layout['cache_bytes']%layout['alignment'],0)
                    self.assertEqual(layout['shard_bytes']%layout['alignment'],0)
                if m.get('placement'):
                    placement=m['placement'];cpus=placement['worker_cpus']
                    self.assertGreaterEqual(placement['socket_id'],0)
                    self.assertGreaterEqual(placement['logical_cpus'],placement['physical_cores'])
                    self.assertGreater(placement['physical_cores'],0)
                    self.assertEqual(len(cpus),len(m['workers']))
                    self.assertEqual(len(set(cpus)),min(len(cpus),placement['logical_cpus']))
                    self.assertTrue(all(cpu>=0 for cpu in cpus))
                for cache in m['caches']:self.assertEqual(cache['bytes']%40,0)
                for activity in [m['caller'],*m['workers']]:
                    work=activity['work'];self.assertLessEqual(work['preflight_hits'],work['preflight_lookups'])
                    self.assertLessEqual(work['preflight_lookups'],work['preflight_calls'])

    def test_updates_preserve_notes_and_embedded_data(self):
        capture=data()
        with tempfile.TemporaryDirectory() as folder:
            document=Path(folder)/'metrics.md';svg=Path(folder)/'metrics.svg'
            metrics.render(capture,document,svg)
            note='\nUser analysis: preserve this exact note.\n';document.write_text(document.read_text()+note)
            metrics.render(capture,document,svg)
            self.assertTrue(document.read_text().endswith(note))
            embedded=json.loads(ET.parse(svg).find('{http://www.w3.org/2000/svg}metadata').text)
            self.assertEqual(embedded,capture)
            before=document.read_bytes()
            bad=copy.deepcopy(capture);bad['results'][1]['signature']='different result'
            with self.assertRaises(ValueError):metrics.render(bad,document,svg)
            self.assertEqual(document.read_bytes(),before)

    def test_render_excludes_old_campaigns(self):
        capture=data();current=copy.deepcopy(capture)
        old_keys=['optimization_comparison','socket_comparison','cache_access_comparison','intern_comparison']
        for key in old_keys:capture[key]={'reference_controls':[dict(signature='obsolete measurement')]}
        with tempfile.TemporaryDirectory() as folder:
            document=Path(folder)/'metrics.md';svg=Path(folder)/'metrics.svg'
            metrics.render(capture,document,svg)
            embedded=json.loads(ET.parse(svg).find('{http://www.w3.org/2000/svg}metadata').text)
            self.assertEqual(embedded,current)
            self.assertNotIn('Historique',document.read_text())
            self.assertNotIn('Avant / après',svg.read_text())

    def test_merge_does_not_restore_old_campaigns(self):
        previous=data();current=copy.deepcopy(previous)
        for key in ['optimization_comparison','socket_comparison','cache_access_comparison','intern_comparison']:
            previous[key]={'reference_controls':previous['results']}
        current['results']=[r for r in current['results'] if r['workload']=='KBNvK']
        merged=metrics.merge_workloads(previous,current)
        self.assertEqual(len(merged['results']),len(previous['results']))
        self.assertFalse(any(key.endswith('_comparison') for key in merged))

    def test_incomplete_runs_are_visible_but_excluded_from_medians(self):
        capture=data();before=metrics.median(capture,'P4_5x4','mt1')
        failed=copy.deepcopy(metrics.rows_for(capture,'control','P4_5x4','mt1')[0])
        failed.update(status='timeout',wall_seconds=1,signature='incomplete',timeout_seconds=1)
        capture.setdefault('incomplete_runs',[]).append(failed)
        self.assertEqual(metrics.median(capture,'P4_5x4','mt1'),before)
        rendered=metrics.generated_markdown(capture,'metrics.svg')
        self.assertIn('timeout',rendered)
        self.assertIn('exclues des médianes',rendered)

    @unittest.skipUnless(sys.platform=='linux' and shutil.which('cc'),'Linux CPU timers and C compiler required')
    def test_sampler_targets_each_thread(self):
        source=r'''
#include "c68mt_cpu_sampler.h"
#include <assert.h>
static _Atomic int ready;
static __attribute__((noinline)) void hot(void) {
  struct timespec start,now; clock_gettime(CLOCK_THREAD_CPUTIME_ID,&start);
  volatile uint64_t value=1;
  do {
    for(unsigned i=0;i<100000;i++) value=value*6364136223846793005ULL+1;
    clock_gettime(CLOCK_THREAD_CPUTIME_ID,&now);
  } while((now.tv_sec-start.tv_sec)*1000000000LL+now.tv_nsec-start.tv_nsec<120000000);
}
static void *worker(void *arg) {
  (void)arg;cpu_sample_start(1);hot();atomic_store(&ready,1);
  for(;;) { struct timespec delay={.tv_nsec=100000};nanosleep(&delay,NULL); }
  return NULL;
}
int main(void) {
  cpu_sample_start(0);pthread_t thread;assert(!pthread_create(&thread,NULL,worker,NULL));hot();
  while(!atomic_load(&ready)) { struct timespec delay={.tv_nsec=100000};nanosleep(&delay,NULL); }
  cpu_sample_dump();fflush(stdout);_Exit(0);
}
'''
        with tempfile.TemporaryDirectory() as folder:
            c=Path(folder)/'sample.c';binary=Path(folder)/'sample';c.write_text(source)
            subprocess.run(['cc','-std=gnu11','-pthread','-O1','-g','-I'+str(TOOL.parent/'c'),str(c),'-ldl','-lrt','-o',str(binary)],check=True,capture_output=True)
            result=subprocess.run([str(binary)],env={**os.environ,'ROBDD_C68_CPU_PROFILE':'1'},check=True,capture_output=True,text=True,timeout=10)
            profile=json.loads(result.stdout.split(' ',1)[1]);self.assertEqual(profile['error'],0)
            self.assertEqual({t['id'] for t in profile['threads']},{0,1})
            self.assertTrue(all(t['samples']>0 and t['error']==0 and t['dropped']==0 for t in profile['threads']))
            resolved=metrics.symbolize(profile)
            self.assertTrue(any(f['function'].startswith('hot') for f in resolved['functions']))
            self.assertAlmostEqual(sum(f['percent'] for f in resolved['functions']),100,places=4)


    @unittest.skipUnless(sys.platform=='linux' and shutil.which('cc'),'Linux CPU timers and C compiler required')
    def test_preload_profiles_terminated_thread(self):
        # The workload includes no sampler hooks. The worker exits before dump,
        # so its final CPU clock must have been saved by the preload trampoline.
        source=r'''
#define _POSIX_C_SOURCE 200809L
#include <pthread.h>
#include <stdint.h>
#include <time.h>
#include <assert.h>
static __attribute__((noinline)) void hot(void) {
  struct timespec start,now; clock_gettime(CLOCK_THREAD_CPUTIME_ID,&start);
  volatile uint64_t value=1;
  do {
    for(unsigned i=0;i<100000;i++) value=value*6364136223846793005ULL+1;
    clock_gettime(CLOCK_THREAD_CPUTIME_ID,&now);
  } while((now.tv_sec-start.tv_sec)*1000000000LL+now.tv_nsec-start.tv_nsec<120000000);
}
static void *worker(void *arg) {(void)arg;hot();return NULL;}
int main(void) {pthread_t t;assert(!pthread_create(&t,NULL,worker,NULL));hot();assert(!pthread_join(t,NULL));return 0;}
'''
        with tempfile.TemporaryDirectory() as folder:
            folder=Path(folder);c=folder/'sample.c';binary=folder/'sample';c.write_text(source)
            subprocess.run(['cc','-std=gnu11','-pthread','-O1','-g',str(c),'-o',str(binary)],check=True,capture_output=True)
            library=metrics.build_sampler(folder)
            result=subprocess.run([str(binary)],env={**os.environ,'ROBDD_C68_CPU_PROFILE':'1','LD_PRELOAD':str(library)},check=True,capture_output=True,text=True,timeout=10)
            profile=json.loads(result.stdout.split(' ',1)[1]);self.assertEqual(profile['error'],0)
            self.assertEqual({t['id'] for t in profile['threads']},{0,1})
            for thread in profile['threads']:
                self.assertEqual(thread['error'],0);self.assertGreater(thread['samples'],0)
                self.assertGreaterEqual(thread['cpu_seconds'],0.12)
            resolved=metrics.symbolize(profile)
            self.assertTrue(any(f['function'].startswith('hot') for f in resolved['functions']))


if __name__=='__main__':unittest.main(argv=[sys.argv[0]])
