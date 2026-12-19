import io,json,pathlib,sys,tarfile,tempfile,unittest,subprocess,os,hashlib
if 'MCC_SCRIPT_DIR' in os.environ:
 os.environ['MCC_SCRIPT_DIR']=str(pathlib.Path(os.environ['MCC_SCRIPT_DIR']).resolve())
sys.path.insert(0,str(pathlib.Path(sys.argv.pop(1)).resolve()))
import mcc_data as data
import mcc_sweep as sweep
import mcc_prepare as prepare
import mcc_ltl as ltl
import mcc_benchkit as bk
import mcc_import as importer
import mcc_run as worker
import xml.etree.ElementTree as ET
from unittest import mock
import itertools,contextlib,types
EXE=str(pathlib.Path(sys.argv.pop(1)).resolve())
FIXTURE=str(pathlib.Path(sys.argv.pop(1)).resolve())
class Pipeline(unittest.TestCase):
 def archive(self,root,name,type=tarfile.REGTYPE,content=b'ok'):
  p=root/'input.tar.gz'
  with tarfile.open(p,'w:gz') as tar:
   entry=tarfile.TarInfo(name);entry.type=type;entry.size=len(content) if type==tarfile.REGTYPE else 0;entry.linkname='/outside'
   tar.addfile(entry,io.BytesIO(content) if entry.size else None)
  return p
 def test_extraction(self):
  for name,kind in [('../escape',tarfile.REGTYPE),('/absolute',tarfile.REGTYPE),('link',tarfile.SYMTYPE),('hard',tarfile.LNKTYPE)]:
   with tempfile.TemporaryDirectory() as d:
    root=pathlib.Path(d)
    with self.assertRaises(ValueError): data.extract(self.archive(root,name,kind),root/'dest',[100,10])
  with tempfile.TemporaryDirectory() as d:
   root=pathlib.Path(d);archive=self.archive(root,'file')
   with self.assertRaises(ValueError):data.extract(archive,root/'out',[1,10])
 def test_nested_resume(self):
  old=data.ROOT
  with tempfile.TemporaryDirectory() as d:
   try:
    root=pathlib.Path(d);inner=self.archive(root,'instance/model.pnml',content=pathlib.Path(FIXTURE).read_bytes())
    data.ROOT=root/'data';(data.ROOT/'archives').mkdir(parents=True)
    outer=data.ROOT/'archives/INPUTS-2026.tar.gz'
    with tarfile.open(outer,'w:gz') as t:t.add(inner,arcname='INPUTS-2026/instance.tgz')
    data.fetch(2026,100000,20);receipt=data.ROOT/'corpus/2026/receipt.json';before=receipt.read_bytes();data.fetch(2026,100000,20);self.assertEqual(before,receipt.read_bytes())
    model=receipt.parent/'instance/instance/model.pnml'
    self.assertTrue(model.exists());data.index(2026);data.index(2026)
    model.write_text(model.read_text()+'<!-- changed -->')
    with self.assertRaises(ValueError):data.index(2026)
    with open(outer,'ab') as f:f.write(b'changed')
    with self.assertRaises(ValueError):data.fetch(2026,100000,20)
   finally:data.ROOT=old
 def test_selection(self):
  self.assertIsNone(sweep.rank({'status':'TIMEOUT'}));self.assertIsNone(sweep.rank({'status':'SOLVED','reference_disagreement':True}))
  self.assertGreater(len(list(sweep.grid())),len(sweep.coarse_profiles()))
  self.assertEqual(sweep.duration('2h'),7200)
  self.assertEqual(bk.render({'status':'UNSUPPORTED'},'StateSpace'),['DO_NOT_COMPETE'])
 def entry(self,id,family,places=2,transitions=1):
  return dict(id=id,family=family,places=places,transitions=transitions,bytes=10,kind='pt',error=None,edition=2026,model=id+'.pnml',properties=[])
 def test_sweep_fair_rounds(self):
  entries=[self.entry('ARM','AlphabetFirst',87,33676),self.entry('small','LastFamily',4,1),self.entry('small-2','LastFamily',5,2),self.entry('middle','Middle',10,10)]
  grid=list(sweep.grid());self.assertEqual(grid[0],sweep.BASELINE)
  self.assertEqual(len({json.dumps(o,sort_keys=True) for o in grid}),len(grid))
  planned=list(itertools.islice(sweep.trials(entries),100))
  first=planned[:len(sweep.coarse_profiles())]
  self.assertTrue(all(e['id']=='small' and exam=='StateSpace' for e,exam,_ in first))
  self.assertEqual([options for _,_,options in first],sweep.coarse_profiles())
  self.assertEqual([planned[index*len(first)][0]['id'] for index in range(3)],['small','middle','ARM'])
  self.assertTrue(any(e['id']=='small-2' for e,_,_ in planned))
  self.assertTrue(any(exam=='ReachabilityDeadlock' for _,exam,_ in planned))
  self.assertTrue(any(options['strategy']=='chaining' for _,_,options in planned))
  keys=[sweep.trial_key(e,exam,options) for e,exam,options in planned];self.assertEqual(len(keys),len(set(keys)))
  self.assertTrue(sweep.options_for(entries[0],[dict(sweep.BASELINE,encoding='one-hot')]))
  large=self.entry('large','Large',1000,10)
  large['preparation']={'layouts':{'binary':{'layout':{'required_variables':'20'},'relation_layout':{'required_variables':'300'}},'one-hot':{'layout':{'required_variables':'300'},'relation_layout':{'required_variables':'600'}},'nupn':{'admissible':False}}}
  admitted=list(itertools.islice(sweep.trials([large]),10));self.assertTrue(admitted)
  self.assertTrue(all(o['encoding']!='nupn' for _,_,o in admitted))
  self.assertTrue(sweep.options_for(large,[dict(sweep.BASELINE,encoding='one-hot')]))
  large['preparation']['layouts']['binary']['layout']['required_variables']='300'
  self.assertTrue(sweep.options_for(large,[sweep.BASELINE]))
  large['preparation']['layouts']['binary']={'status':'TIMEOUT'}
  self.assertTrue(list(itertools.islice(sweep.trials([large]),1)))
  single=[self.entry('only','f')];self.assertEqual(len(list(sweep.trials(single))),6*len(grid))
 def test_sweep_exam_filter(self):
  entry=self.entry('only','f')
  entry['properties']=[{'path':'corpus/only/only/CTLCardinality.xml'}]
  selected=('OneSafe','CTLCardinality')
  planned=list(sweep.trials([entry],selected))
  self.assertTrue(planned)
  self.assertEqual({exam for _,exam,_ in planned},set(selected))
  self.assertEqual(len(planned),len(selected)*len(sweep.options_for(entry,list(sweep.grid()))))
  coverage=list(sweep.trials([entry],selected,exam_first=True))
  self.assertEqual([exam for _,exam,_ in coverage[:len(selected)]],list(selected))
  self.assertEqual({json.dumps(options,sort_keys=True) for _,_,options in coverage[:len(selected)]},
                   {json.dumps(coverage[0][2],sort_keys=True)})
 def test_sweep_instance_manifest(self):
  entries=[self.entry('first','A'),self.entry('second','B'),self.entry('wrong-kind','C')]
  entries[2]['kind']='colored'
  with tempfile.TemporaryDirectory() as directory:
   manifest=pathlib.Path(directory,'instances.txt')
   manifest.write_text('# targeted follow-up\nsecond\n\nfirst # keep catalogue ordering\n')
   selected,ids=sweep.filter_instances(entries,manifest)
   self.assertEqual(ids,['second','first'])
   self.assertEqual([entry['id'] for entry in selected],['first','second'])
   for text in ['first\nfirst\n','missing\n','wrong-kind\n',' # empty\n']:
    manifest.write_text(text)
    with self.subTest(text=text),self.assertRaises(ValueError):sweep.filter_instances(entries,manifest)
 def test_unbounded_producer_keeps_bound_history(self):
  with tempfile.TemporaryDirectory() as directory:
   root=pathlib.Path(directory);model=root/'unbounded.pnml'
   model.write_text("<pnml xmlns='http://www.pnml.org/version-2009/grammar/pnml'><net id='n' type='http://www.pnml.org/version-2009/grammar/ptnet'><page id='page'><place id='p'/><transition id='add'/><arc id='a' source='add' target='p'/></page></net></pnml>")
   run_dir=root/'run'
   result=worker.run(EXE,[str(model),'--exam','StateSpace','--workers','1','--timeout','0.4'],run_dir=run_dir)
   self.assertEqual(result['status'],'SOLVED')
   self.assertFalse(result['result']['state_space_finite'])
   self.assertIsNone(result['result'].get('states'))
   self.assertTrue(result.get('bound_history'))
   self.assertEqual(json.loads((run_dir/'bound-history.json').read_text()),result['bound_history'])
 def controlled_worker(self, root, body, timeout=1):
  executable=root/'worker.py'
  config={'exam':'StateSpace','timeout':timeout,'memory':'128MiB'}
  executable.write_text('#!/usr/bin/env python3\nimport sys,json,os,pathlib,time\n'
   +f'config={config!r}\n'
   +'if "--inspect-config" in sys.argv:\n print(json.dumps(dict(status="CONFIG",config=config)));sys.exit()\n'
   +body)
  executable.chmod(0o755)
  return str(executable)
 def test_timeout_preserves_checkpoint_history(self):
  with tempfile.TemporaryDirectory() as directory:
   root=pathlib.Path(directory)
   history=[{'place':'p','previous':'1','required':'2'}]
   executable=self.controlled_worker(root,
    'root=pathlib.Path(os.environ["MCC_RUN_DIR"])\n'
    +f'(root/"bound-history.json").write_text(json.dumps({history!r}))\n'
    +'(root/"partial-result.json").write_text(json.dumps(dict(model_sha256="controlled",properties_sha256=None,config=config,result=dict(states="16"))))\n'
    +'time.sleep(30)\n',timeout=.4)
   result=worker.run(executable,[],run_dir=root/'run')
   self.assertEqual(result['status'],'TIMEOUT')
   self.assertEqual(result['bound_history'],history)
   self.assertTrue(result['partial'])
   self.assertEqual(result['result'],{'states':'16'})
 def test_loader_failures_and_timeout_priority(self):
  messages=[('error while loading shared libraries: libc.so.6: failed to map segment from shared object','OUT_OF_MEMORY'),
            ('error while loading shared libraries: missing.so: cannot open shared object file: No such file or directory','INTERNAL_ERROR'),
            ('unexplained exit','INTERNAL_ERROR')]
  with tempfile.TemporaryDirectory() as directory:
   root=pathlib.Path(directory)
   for index,(message,status) in enumerate(messages):
    with self.subTest(message=message):
     executable=self.controlled_worker(root,f'print({message!r},file=sys.stderr)\nsys.exit(127)\n')
     result=worker.run(executable,[],run_dir=root/str(index))
     self.assertEqual(result['status'],status)
   executable=self.controlled_worker(root,'print("Fatal error: out of memory",file=sys.stderr,flush=True)\ntime.sleep(30)\n',timeout=.2)
   self.assertEqual(worker.run(executable,[],run_dir=root/'timeout')['status'],'TIMEOUT')
 def test_source_manifest_tracks_native_fragments(self):
  with tempfile.TemporaryDirectory() as directory:
   root=pathlib.Path(directory)
   engine=root/'lib/robdd/c/c68/engine.inc';engine.parent.mkdir(parents=True)
   engine.write_text('first version')
   executable=self.controlled_worker(root,'print(json.dumps(dict(status="SOLVED",result={})))\n')
   with contextlib.chdir(root):
    first=worker.run(executable,[],run_dir=root/'first')
    manifest=json.loads((root/'first/source-manifest.json').read_text())
    self.assertEqual(manifest['lib/robdd/c/c68/engine.inc'],hashlib.sha256(engine.read_bytes()).hexdigest())
    engine.write_text('second version')
    second=worker.run(executable,[],run_dir=root/'second')
   self.assertNotEqual(first['source_sha256'],second['source_sha256'])
 def test_worker_memory_environment(self):
  with tempfile.TemporaryDirectory() as directory:
   root=pathlib.Path(directory)
   executable=self.controlled_worker(root,'print(json.dumps(dict(status="SOLVED",result=dict(cgroup=os.environ.get("MCC_MEMORY_CGROUP")))))\n')
   with mock.patch.dict(os.environ,{'MCC_MEMORY_CGROUP':'/inherited/shared'}):
    result=worker.run(executable,[],run_dir=root/'local')
   self.assertIsNone(result['result']['cgroup'])
   group=root/'dedicated';group.mkdir()
   (group/'memory.events').write_text('oom_kill 0\n')
   (group/'memory.peak').write_text('1')
   result=worker.run(executable,[],run_dir=root/'isolated',cgroup=group)
   self.assertEqual(result['result']['cgroup'],str(group))
   self.assertTrue((group/'cgroup.procs').read_text().strip().isdigit())
   (group/'memory.events').write_text('oom_kill 1\n')
   self.assertEqual(worker.run(executable,[],run_dir=root/'oom',cgroup=group)['status'],'OUT_OF_MEMORY')
 def test_adaptive_fireability_uses_verified_witnesses(self):
  with tempfile.TemporaryDirectory() as directory:
   root=pathlib.Path(directory)
   model=root/'model.pnml'
   model.write_text("""<pnml><net id="n" type="http://www.pnml.org/version-2009/grammar/ptnet">
    <page id="page"><place id="p"/><transition id="add"/><transition id="ready"/>
    <arc id="grow" source="add" target="p"/>
    <arc id="need" source="p" target="ready"><inscription><text>2</text></inscription></arc>
    <arc id="keep" source="ready" target="p"><inscription><text>2</text></inscription></arc>
    </page></net></pnml>""")
   properties=root/'properties.xml'
   ready='<is-fireable><transition>ready</transition></is-fireable>'
   add='<is-fireable><transition>add</transition></is-fireable>'
   properties.write_text(f"""<property-set>
    <property><id>can_add</id><formula><exists-path><finally>{add}</finally></exists-path></formula></property>
    <property><id>can_get_ready</id><formula><exists-path><finally>{ready}</finally></exists-path></formula></property>
    <property><id>never_ready</id><formula><all-paths><globally><negation>{ready}</negation></globally></all-paths></formula></property>
    </property-set>""")
   args=[
    EXE,'--child',str(model),'--exam','ReachabilityFireability',
    '--properties',str(properties),'--auto-strat','--workers','1','--timeout','10'
   ]
   result=json.loads(subprocess.check_output([*args,'--reduction','none']))['result']
   self.assertTrue(result['bound_history'])
   self.assertFalse(result['reachability_complete'])
   self.assertIsNone(result['states'])
   self.assertEqual(result['verdicts'],{'can_add':True,'can_get_ready':True,'never_ready':False})
   self.assertEqual(result['initial_witnesses'],[{'id':'can_add','verdict':True,'transitions':[]}])
   self.assertEqual(result['proof'],{'kind':'verified_fireability_witnesses','witnesses':[
    {'id':'can_add','verdict':True,'transitions':[]},
    {'id':'can_get_ready','verdict':True,'transitions':['add','add']},
    {'id':'never_ready','verdict':False,'transitions':['add','add']}
   ]})
   early=json.loads(subprocess.check_output(args))['result']
   self.assertEqual(early['verdicts'],result['verdicts'])
   self.assertEqual(early['implementation'],'reachability_coverability_witnesses')
   self.assertEqual(early['coverability_witnesses'],result['proof']['witnesses'][1:])
   properties.write_text(f"""<property-set>
    <property><id>together</id><formula><exists-path><finally>
    <conjunction>{ready}{ready}</conjunction>
    </finally></exists-path></formula></property>
   </property-set>""")
   early=json.loads(subprocess.check_output(args))['result']
   self.assertEqual(early['coverability_witnesses'],[
    {'id':'together','verdict':True,'transitions':['add','add']}
   ])
 def test_initial_cardinality_witnesses(self):
  with tempfile.TemporaryDirectory() as directory:
   properties=pathlib.Path(directory,'properties.xml')
   positive='<integer-le><integer-constant>1</integer-constant><tokens-count><place>q</place></tokens-count></integer-le>'
   properties.write_text(f"""<property-set>
    <property><id>after_one_firing</id><formula><negation><exists-path><finally>{positive}</finally></exists-path></negation></formula></property>
    <property><id>at_initial</id><formula><all-paths><globally>{positive}</globally></all-paths></formula></property>
    <property><id>remaining</id><formula><exists-path><finally><false/></finally></exists-path></formula></property>
   </property-set>""")
   args=[EXE,'--child',FIXTURE,'--exam','ReachabilityCardinality','--properties',str(properties),'--workers','1']
   env=dict(os.environ,MCC_RUN_DIR=directory)
   result=json.loads(subprocess.check_output(args,env=env))['result']
   baseline=json.loads(subprocess.check_output(args+['--diagnostics','true']))['result']
   self.assertEqual(result['verdicts'],baseline['verdicts'])
   self.assertEqual(result['verdicts'],{'after_one_firing':False,'at_initial':False,'remaining':False})
   self.assertEqual(result['initial_witnesses'],[
    {'id':'after_one_firing','verdict':False,'transitions':['go']},
    {'id':'at_initial','verdict':False,'transitions':[]}
   ])
   self.assertEqual(result['certified_verdicts'],{'remaining':False})
   checkpoint=json.loads(pathlib.Path(directory,'partial-result.json').read_text())
   self.assertEqual(checkpoint['result']['verdicts'],result['verdicts'])
 def test_certified_cardinality_with_an_uncertified_place(self):
  with tempfile.TemporaryDirectory() as directory:
   tree=ET.parse(FIXTURE)
   page=tree.find('.//{*}page')
   page.extend(ET.fromstring(
    '<extra><place id="r"/><place id="unbounded"/><place id="sealed"/><transition id="finish"/>'
    '<transition id="grow"/><arc id="finish_in" source="q" target="finish"/>'
    '<arc id="finish_out" source="finish" target="r"/>'
    '<transition id="blocked"/><arc id="blocked_in" source="sealed" target="blocked"/>'
    '<arc id="blocked_out" source="blocked" target="r"/>'
    '<arc id="grow_out" source="grow" target="unbounded"/></extra>'))
   model=pathlib.Path(directory,'model.pnml')
   tree.write(model)
   properties=pathlib.Path(directory,'properties.xml')
   properties.write_text("""<property-set>
     <property><id>pending</id><formula><exists-path><finally><integer-le>
       <integer-constant>1</integer-constant><tokens-count><place>r</place><place>sealed</place></tokens-count>
     </integer-le></finally></exists-path></formula></property>
     <property><id>certified</id><formula><all-paths><globally><integer-le>
       <tokens-count><place>p</place><place>q</place><place>r</place></tokens-count>
       <integer-constant>1</integer-constant>
     </integer-le></globally></all-paths></formula></property>
     <property><id>empty</id><formula><exists-path><finally><integer-le>
       <integer-constant>1</integer-constant><tokens-count><place>sealed</place></tokens-count>
     </integer-le></finally></exists-path></formula></property>
   </property-set>""")
   env=dict(os.environ,MCC_RUN_DIR=directory)
   args=[EXE,'--child',str(model),'--exam','ReachabilityCardinality','--properties',str(properties),
         '--workers','1']
   result=json.loads(subprocess.check_output(args,env=env))['result']
   self.assertEqual(result['verdicts'],{'pending':True,'certified':True,'empty':False})
   self.assertEqual(result['certified_verdicts'],{'certified':True,'empty':False})
   self.assertEqual(result['reachability_feedback'],{'constant_places':1,'dead_transitions':1})
   self.assertEqual(result['initial_witnesses'],[])
   checkpoint=json.loads(pathlib.Path(directory,'partial-result.json').read_text())
   # Progress prepends each verdict when it is first published.
   self.assertEqual(list(checkpoint['result']['verdicts']),['pending','empty','certified'])
 def test_sweep_pruning_requires_proof(self):
  options=dict(sweep.BASELINE,encoding='nupn')
  reason=sweep.nupn_failure({'status':'UNSUPPORTED','message':'NUPN unit safety needs a stronger invariant certificate'},options)
  self.assertEqual(reason,'encoding:nupn')
  state={'pruned':{'i':{reason:'trial-proof'}}};entry=self.entry('i','f')
  self.assertTrue(sweep.pruned(state,entry,options));self.assertFalse(sweep.pruned(state,entry,sweep.BASELINE))
  self.assertIsNone(sweep.nupn_failure({'status':'TIMEOUT'},options))
  self.assertIsNone(sweep.nupn_failure({'status':'BOUND_EXCEEDED'},options))
  self.assertIsNone(sweep.rank({'status':'SOLVED','isolation':'rlimit-as'}))
 def test_reuse_requires_exact_cgroup_evidence_and_binary(self):
  import hashlib
  with tempfile.TemporaryDirectory() as tmp:
   root=pathlib.Path(tmp);runs=root/'runs';runs.mkdir();campaign=runs/'old';campaign.mkdir()
   exe=root/'mcc.exe';exe.write_bytes(b'exact solver')
   (campaign/'mcc.exe').write_bytes(exe.read_bytes())
   model=root/'model.pnml';model.write_text('<pnml/>');model_sha=hashlib.sha256(model.read_bytes()).hexdigest()
   entry=dict(id='tiny',sha256=model_sha,properties=[])
   opts=dict(sweep.BASELINE)
   key=sweep.reuse_key(entry,'StateSpace',opts);old_key='tiny:StateSpace:'+json.dumps(opts,sort_keys=True)
   folder=sweep.trial_path(campaign,old_key);folder.mkdir()
   (campaign/'campaign.json').write_text(json.dumps({'completed':[old_key]}))
   result=dict(status='SOLVED',isolation='cgroup-v2',model_sha256=model_sha,properties_sha256=None,
    config={**opts,'exam':'StateSpace','bound':'auto','reduction':'structural','diagnostics':'false','workers':4,'memory':'16GiB','timeout':30.0},result={'states':'2'})
   (folder/'result.json').write_text(json.dumps(result))
   with mock.patch.object(sweep,'ROOT',root):
    cache=sweep.reusable_trials([entry],exe,runs/'new')
    self.assertIn(key,cache)
    result['isolation']='rlimit-as';(folder/'result.json').write_text(json.dumps(result))
    self.assertNotIn(key,sweep.reusable_trials([entry],exe,runs/'new'))
    result['isolation']='cgroup-v2';(folder/'result.json').write_text(json.dumps(result))
    (campaign/'mcc.exe').write_bytes(b'other solver')
    self.assertNotIn(key,sweep.reusable_trials([entry],exe,runs/'new'))
 def test_sweep_incremental_selection_and_resume(self):
  # Unit-level controller/worker doubles; no claim of real cgroup isolation.
  with tempfile.TemporaryDirectory() as directory:
   root=pathlib.Path(directory);data_root=root/'data';data_root.mkdir();group_root=root/'groups';group_root.mkdir()
   entries=[self.entry('small','Z'),self.entry('other','A',3,2)]
   (data_root/'catalogue.json').write_text(json.dumps({'instances':entries}));(data_root/'converters.json').write_text('{}')
   for e in entries:
    path=data_root/'strategies/2026'/ (e['id']+'.yaml');path.parent.mkdir(parents=True,exist_ok=True)
    path.write_text(json.dumps({'instance':e['id'],'exams':{exam:{'state':'untested','options':None,'evidence':[]} for exam in sweep.exams(e)}}))
   def read_yaml(command,**kwargs):return pathlib.Path(command[-1]).read_text()
   calls=[]
   def worker(command,**kwargs):
    run_dir=pathlib.Path(command[command.index('--run-dir')+1]);run_dir.mkdir(parents=True,exist_ok=True)
    args=command[command.index('--')+1:];opts=dict(zip(args[1::2],args[2::2]));calls.append((args[0],opts['--exam'],opts['--strategy'],opts['--group']))
    config={key[2:]:value for key,value in opts.items()}
    result=dict(status='SOLVED',config=config,result={'states':'2','verdicts':{}},isolation='cgroup-v2',elapsed_seconds=0.01,peak_rss_kib=1,cpu_seconds=0.01,run_id=str(run_dir),code_revision='unit-test',source_sha256='unit-test',model_sha256='model',properties_sha256=None)
    (run_dir/'result.json').write_text(json.dumps(result));return types.SimpleNamespace(stdout=json.dumps(result))
   def clock():
    ticks=itertools.count();return lambda:next(ticks)/10
   def run(budget):
    argv=['mcc_sweep.py','--executable',EXE,'--budget',budget,'--campaign','test']
    output=io.StringIO()
    with mock.patch.object(sweep,'ROOT',data_root),mock.patch.object(sweep,'cgroup_root',return_value=group_root),mock.patch.object(sweep,'configure_group'),mock.patch.object(sweep.subprocess,'check_output',side_effect=read_yaml),mock.patch.object(sweep.subprocess,'run',side_effect=worker),mock.patch.object(sweep.time,'monotonic',side_effect=clock()),mock.patch.object(sys,'argv',argv),contextlib.redirect_stdout(output):
     self.assertEqual(sweep.main(),0)
    return json.loads(output.getvalue())
   summary=run('1s');self.assertNotIn('completed',summary);self.assertGreaterEqual(summary['completed_count'],2);self.assertGreaterEqual(summary['selected_sections'],1)
   before=list(calls)
   # Simulate a crash after committing the result and before publishing YAML.
   yaml=data_root/'strategies/2026/small.yaml';config=json.loads(yaml.read_text());config['exams']['StateSpace']={'state':'untested','options':None,'evidence':[]};yaml.write_text(json.dumps(config))
   resumed=run('2s');self.assertGreater(resumed['completed_count'],summary['completed_count'])
   self.assertFalse(set(before)&set(calls[len(before):]))
   self.assertEqual(json.loads(yaml.read_text())['exams']['StateSpace']['state'],'selected')
   # A faster result from a different campaign must not win this selection.
   foreign=data_root/'runs/foreign/trial';foreign.mkdir(parents=True);r=json.loads(next((data_root/'runs/test').glob('trial-*/result.json')).read_text());r['elapsed_seconds']=0.00001;r['run_id']=str(foreign);(foreign/'result.json').write_text(json.dumps(r))
   config=json.loads(yaml.read_text());config['exams']['StateSpace']['evidence'].append(str(foreign));yaml.write_text(json.dumps(config))
   with mock.patch.object(sweep,'ROOT',data_root),mock.patch.object(sweep.subprocess,'check_output',side_effect=read_yaml):sweep.select_section(entries[0],'StateSpace',data_root/'runs/test',EXE)
   self.assertNotEqual(json.loads(yaml.read_text())['exams']['StateSpace']['selected_run'],str(foreign))
 def test_colored_upper_bounds_engines(self):
  from copy import deepcopy
  source=pathlib.Path(FIXTURE).with_name('colored-bindings.pnml')
  tree=ET.parse(source)
  page=tree.find('.//{*}page')
  left=page.find('{*}place[@id="left"]')
  right=page.find('{*}place[@id="right"]')
  for original,name in ((left,'ready'),(right,'done')):
   node=deepcopy(original)
   node.set('id',name)
   page.append(node)
  declarations=tree.find('.//{*}declarations')
  variable=deepcopy(declarations.find('{*}variabledecl'))
  variable.set('id','w')
  variable.set('name','w')
  declarations.append(variable)
  ET.SubElement(page,'transition',id='service')
  original_arc=page.find('{*}arc[@id="go_in"]')
  for id,source_id,target_id,v in (
      ('r0','right','service','v'),('r1','service','right','v'),
      ('r2','ready','service','w'),('r3','service','done','w')):
   arc=deepcopy(original_arc)
   arc.attrib.update(id=id,source=source_id,target=target_id)
   arc.find('.//{*}variable').set('refvariable',v)
   page.append(arc)
  with tempfile.TemporaryDirectory() as work:
   root=pathlib.Path(work)
   model=root/'model.pnml'
   properties=root/'UpperBounds.xml'
   tree.write(model)
   properties.write_text(
    '<property-set><property><id>done</id><formula><place-bound>'
    '<place>done</place></place-bound></formula></property></property-set>')
   with contextlib.chdir(pathlib.Path(FIXTURE).parents[2]):
    outputs={}
    for mode in ('unfold','factored-unfold','parametric'):
     args=[EXE,'--child',str(model),'--exam','UpperBounds','--properties',str(properties),
           '--colored-engine',mode,'--workers','1']
     outputs[mode]=json.loads(subprocess.check_output(args))['result']
     self.assertEqual(outputs[mode]['verdicts'],{'done':'1'})
   self.assertEqual(outputs['parametric']['implementation'],'colored_parametric_robdd')
   self.assertEqual(outputs['unfold']['conversion']['kind'],'native_colored_pnml')
   conversion=outputs['factored-unfold']['conversion']
   self.assertEqual(conversion['kind'],'factored_colored_pnml')
   self.assertEqual(conversion['factorized_events'],[
     {'event':'service','variables':1,'original':4,'emitted':2}])
   ghost=deepcopy(right)
   ghost.set('id','ghost')
   page.append(ghost)
   disabled=ET.SubElement(page,'transition',id='disabled')
   condition=ET.SubElement(disabled,'condition')
   condition.append(ET.fromstring(
    '<structure><equality><subterm><useroperator declaration="red"/></subterm>'
    '<subterm><useroperator declaration="blue"/></subterm></equality></structure>'))
   output=deepcopy(original_arc)
   output.attrib.update(id='unreachable',source='disabled',target='ghost')
   operand=output.find('.//{*}variable')
   operand.tag='useroperator'
   operand.attrib.clear()
   operand.set('declaration','red')
   page.append(output)
   tree.write(model)
   properties.write_text(
    '<property-set><property><id>done</id><formula><place-bound>'
    '<place>done</place></place-bound></formula></property><property><id>ghost</id>'
    '<formula><place-bound><place>ghost</place></place-bound></formula></property></property-set>')
   with contextlib.chdir(pathlib.Path(FIXTURE).parents[2]):
    args=[EXE,'--child',str(model),'--exam','UpperBounds','--properties',str(properties),
          '--auto-strat','--workers','1']
    result=json.loads(subprocess.check_output(args,env={**os.environ,'MCC_RUN_DIR':work}))['result']
   self.assertEqual(result['verdicts'],{'done':'1','ghost':'0'})
   fallback=json.loads((root/'colored-fallback.json').read_text())
   self.assertEqual(fallback['certified_bounds'],1)
   self.assertIn('ghost',fallback['colored_fallback'])
 def test_colored_mapping_validation(self):
  source=ET.fromstring('<net><page><place id="p"/><transition id="t"/></page></net>')
  pt=ET.fromstring('<net><page><place id="p_red"/><place id="p_blue"/><transition id="red"/><transition id="blue"/></page></net>')
  valid='<toolspecific><places><place id="p"><name>p_red</name><name>p_blue</name></place></places><transitions><transition id="t"><name>red</name><name>blue</name></transition></transitions></toolspecific>'
  maps=importer.validate_maps(source,pt,ET.fromstring(valid),complete=True)
  self.assertEqual(maps['transitions']['t'],['red','blue'])
  variants=[valid.replace('<name>blue</name>',''),valid.replace('<name>blue</name>','<name>red</name>'),valid.replace('<name>blue</name>','<name>missing</name>'),valid.replace('<transition id="t">','<transition id="unknown">'),valid.replace('<transitions>','<transitions/><transitions>')]
  for invalid in variants:
   with self.subTest(mapping=invalid),self.assertRaises(importer.Unsupported):importer.validate_maps(source,pt,ET.fromstring(invalid),complete=True)
  missing=ET.fromstring('<net><page><place id="p"/><transition id="t"/><transition id="omitted"/></page></net>')
  with self.assertRaises(importer.Unsupported):importer.validate_maps(missing,pt,ET.fromstring(valid),complete=True)
  # Empty quantifier domains have their mathematical identities; explicitly
  # mapped transitions without bindings are not quasi-live or live.
  empty=ET.fromstring('<net><page/></net>')
  for exam,expected in [('OneSafe','true'),('StableMarking','false'),('QuasiLiveness','true'),('Liveness','true')]:
   formula=importer.generic_property(exam,{'places':{},'transitions':{}},empty).getroot().find('property/formula')[0]
   self.assertEqual(formula.tag,expected)
  explicit_empty=ET.fromstring('<toolspecific><places><place id="p"/></places><transitions><transition id="t"/></transitions></toolspecific>')
  self.assertEqual(importer.validate_maps(source,empty,explicit_empty,complete=True)['transitions']['t'],[])
  # StableMarking initial totals must remain exact beyond machine integers.
  big=ET.fromstring('<net><page><place id="a"><initialMarking><text>9223372036854775808</text></initialMarking></place><place id="b"><initialMarking><text>1</text></initialMarking></place></page></net>')
  query=importer.generic_property('StableMarking',{'places':{'p':['a','b']},'transitions':{}},big)
  self.assertEqual([n.text for n in query.getroot().iter('integer-constant')],['9223372036854775809']*2)
 def test_shared_memory_quotient_import(self):
  source=pathlib.Path(FIXTURE).with_name('shared-memory-col.pnml')
  with tempfile.TemporaryDirectory() as directory:
   root=pathlib.Path(directory)
   model=root/'renamed.pnml'
   properties=root/'LTLCardinality.xml'
   output=root/'converted'
   output.mkdir()
   tree=ET.parse(source)
   renamed={n.get('id'):f'v{i}' for i,n in enumerate(tree.getroot().iter()) if n.get('id')}
   for element in tree.getroot().iter():
    for key in ('id','source','target','declaration','refvariable'):
     if element.get(key) in renamed:element.set(key,renamed[element.get(key)])
   tree.write(model,encoding='utf-8')
   formula=('<property-set><property><id>total</id><formula><all-paths><globally><integer-le>'
            f'<tokens-count><place>{renamed["Memory"]}</place><place>{renamed["Ext_Bus"]}</place></tokens-count>'
            '<integer-constant>6</integer-constant></integer-le></globally></all-paths></formula>'
            '</property></property-set>')
   properties.write_text(formula)
   native=(EXE,str(16*1024**3),'30')
   with contextlib.chdir(source.parents[2]):
    result=importer.convert(model,properties,'LTLCardinality',output,native)
    self.assertEqual(result['conversion']['kind'],'shared_memory_quotient')
    self.assertEqual(result['conversion']['processors'],5)
    rewritten=ET.parse(result['properties']).findall('.//tokens-count/place')
    self.assertEqual([p.text for p in rewritten],['memory_base','free','free'])
    quotient=json.loads(subprocess.check_output(
        [EXE,'--child',result['model'],'--exam','StateSpace','--strategy','explicit','--diagnostics','true']))['result']
    self.assertEqual((quotient['states'],quotient['deadlocks']),('51','0'))
    # The quotient is for observations by sums. Full-state counting and
    # fireability atoms must use the regular importer.
    result=importer.convert(model,None,'StateSpace',output,native)
    self.assertEqual(result['conversion']['kind'],'native_colored_pnml')
    transition=tree.find('.//{*}transition').get('id')
    properties.write_text('<property-set><property><formula><is-fireable>'
                          f'<transition>{transition}</transition>'
                          '</is-fireable></formula></property></property-set>')
    result=importer.convert(model,properties,'LTLCardinality',output,native)
    self.assertEqual(result['conversion']['kind'],'native_colored_pnml')
    expected=json.loads((output/'mapping.json').read_text())['transitions'][transition]
    rewritten=ET.parse(result['properties']).findall('.//is-fireable/transition')
    self.assertEqual([t.text for t in rewritten],expected)
    properties.write_text(formula)
    different_guard=tree.find('.//{*}inequality')
    different_guard.tag=different_guard.tag.replace('inequality','equality')
    tree.write(model,encoding='utf-8')
    result=importer.convert(model,properties,'LTLCardinality',output,native)
    self.assertEqual(result['conversion']['kind'],'native_colored_pnml')
 def test_hoa(self):
  aut=ltl.hoa('''HOA: v1
States: 2
Start: 1
AP: 1 "p0"
Acceptance: 1 Inf(0)
--BODY--
State: 0 {0}
[t] 0
State: 1
[0] 0
[!0] 1
--END--''')
  self.assertTrue(ltl.accepting_cycle([[0]],aut,[{'p0':True}]))
  self.assertFalse(ltl.accepting_cycle([[0]],aut,[{'p0':False}]))
  # No accepting cycle: a branching DAG, including cross edges between siblings.
  dag=(0,{1},{0:[(('constant',True),1),(('constant',True),2)],1:[],2:[(('constant',True),1)]})
  self.assertFalse(ltl.accepting_cycle([[0]],dag,[{}]))
 def test_ltl_reuses_identical_atomic_predicates(self):
  node=ET.fromstring('''<conjunction>
   <is-fireable><transition>go</transition></is-fireable>
   <finally><is-fireable><transition>go</transition></is-fireable></finally>
   <true/>
  </conjunction>''')
  atoms=[]
  self.assertEqual(ltl.translate(node,atoms),'(p0 & F(p0) & 1)')
  self.assertEqual([ltl.atomic(atom) for atom in atoms],[('fireable',['go'])])
 def test_cli(self):
  def run(*args):
   p=subprocess.run([EXE,'--child',FIXTURE,*args],capture_output=True,text=True);return json.loads(p.stdout)
  solved=run('--workers','1')
  self.assertEqual(solved['result']['states'],'2')
  self.assertIsNone(solved['result']['nodes_source'])
  self.assertIsNone(solved['result']['nodes'])
  solved=run('--workers','1','--diagnostics','true')
  self.assertEqual(solved['result']['nodes_source'],'count_nodes')
  self.assertIsInstance(solved['result']['nodes'],int)
  self.assertGreaterEqual(solved['result']['timings']['count_nodes'],0)
  counting=solved['result']['counting']
  self.assertEqual(set(counting),{'states','state_space_metrics'})
  self.assertAlmostEqual(sum(counting.values()),solved['result']['timings']['count_exact'],places=6)
  stages=solved['result']['preparation']
  self.assertTrue({'reduction','ordering','layout','fields','domain','initial','events','grouping'}.issubset(stages))
  self.assertTrue(all(value>=0 for value in stages.values()))
  self.assertLessEqual(sum(stages.values()),solved['result']['timings']['prepare']+.001)
  self.assertEqual(run('--bound','0','--workers','1')['status'],'BOUND_EXCEEDED')
  self.assertEqual(run('--encoding','nupn')['status'],'UNSUPPORTED')
  self.assertEqual(run('--timeout','inf')['status'],'INVALID_INPUT')
  with tempfile.TemporaryDirectory() as d:
   config=pathlib.Path(d,'config.yaml');config.write_text('workers: 1\nstrategy: hierarchical-closure\nbound: 0\n')
   result=run('--config',str(config),'--bound','1');self.assertEqual(result['result']['states'],'2');self.assertEqual(result['config']['strategy'],'hierarchical-closure')
   config.write_text(json.dumps({'exams':{'StateSpace':{'model_sha256':'wrong','options':{'workers':1}}}}))
   self.assertEqual(run('--config',str(config))['status'],'INVALID_INPUT')
 def test_onesafe_certified_bounds(self):
  args=[EXE,'--child',FIXTURE,'--exam','OneSafe','--workers','1']
  certified=json.loads(subprocess.check_output(args))['result']
  self.assertEqual(certified['verdicts'],{'OneSafe':True})
  self.assertEqual(certified['proof']['kind'],'certified_place_bounds')
  self.assertFalse(certified['reachability_complete'])
  self.assertIsNone(certified['states'])
  full=json.loads(subprocess.check_output(args+['--diagnostics','true']))['result']
  self.assertTrue(full['reachability_complete'])
  self.assertEqual(full['states'],'2')
  self.assertEqual(full['verdicts'],certified['verdicts'])
  with tempfile.TemporaryDirectory() as directory:
   model=pathlib.Path(directory,'unsafe.pnml')
   model.write_text("<pnml><net id='n' type='http://www.pnml.org/version-2009/grammar/ptnet'>"
                    "<page id='page'><place id='p'/><place id='q'><initialMarking><text>1</text>"
                    "</initialMarking></place><transition id='t'/><arc id='a' source='q' target='t'/>"
                    "<arc id='b' source='t' target='p'><inscription><text>2</text></inscription></arc>"
                    "</page></net></pnml>")
   args[2]=str(model)
   unsafe=json.loads(subprocess.check_output(args))['result']
   self.assertEqual(unsafe['verdicts'],{'OneSafe':False})
   self.assertEqual(unsafe['proof']['kind'],'backward_coverability')
   capped=subprocess.run(args+['--bound','1'],capture_output=True,text=True)
   self.assertEqual(json.loads(capped.stdout)['status'],'BOUND_EXCEEDED')
 def test_onesafe_initial_counterexample(self):
  with tempfile.TemporaryDirectory() as directory:
   model=pathlib.Path(directory,'initial.pnml')
   ptnet=("<net id='n' type='http://www.pnml.org/version-2009/grammar/ptnet'>"
          "<page id='page'><place id='stock'><initialMarking><text>10</text></initialMarking>"
          "</place><transition id='drain'/><arc id='read' source='stock' target='drain'/></page></net>")
   colored=("<net id='n' type='http://www.pnml.org/version-2009/grammar/symmetricnet'>"
            "<declaration><structure><declarations><namedsort id='C'><finiteenumeration>"
            "<feconstant id='red'/><feconstant id='blue'/></finiteenumeration></namedsort>"
            "</declarations></structure></declaration><page id='page'><place id='stock'>"
            "<type><structure><usersort declaration='C'/></structure></type>"
            "<hlinitialMarking><structure><all><usersort declaration='C'/></all></structure>"
            "</hlinitialMarking></place></page></net>")
   for source,count in ((ptnet,'10'),(colored,'2')):
    with self.subTest(tokens=count):
     model.write_text('<pnml>'+source+'</pnml>')
     args=[str(model),'--exam','OneSafe','--workers','1']
     cwd=pathlib.Path(EXE).parents[1]
     def run(*options):
      return json.loads(subprocess.check_output([EXE,'--child',*args,*options],cwd=cwd))
     result=run()
     self.assertEqual(result['status'],'SOLVED')
     value=result['result']
     self.assertEqual(value['verdicts'],{'OneSafe':False})
     self.assertEqual(value['proof'],{'kind':'initial_unsafe_marking','place':'stock','tokens':count})
     self.assertIsNone(value['states'])
     self.assertFalse(value['reachability_complete'])
     self.assertEqual(bk.render(result,'OneSafe'),
                      ['FORMULA OneSafe FALSE TECHNIQUES EXPLICIT SEQUENTIAL_PROCESSING'])
     automatic=run('--auto-strat')['result']
     report=json.loads(subprocess.check_output([EXE,'--inspect-auto-strat',*args]))
     self.assertEqual(report['auto_strategy_history'],automatic['auto_strategy_history'])
     self.assertEqual(report['proof'],value['proof'])
     full=run('--diagnostics','true')['result']
     self.assertTrue(full['reachability_complete'])
     self.assertEqual(full['verdicts'],value['verdicts'])
   model.write_text('<pnml>'+ptnet+'</pnml>')
   capped=subprocess.run([EXE,'--child',str(model),'--exam','OneSafe','--bound','1'],
                         capture_output=True,text=True)
   self.assertEqual(json.loads(capped.stdout)['status'],'BOUND_EXCEEDED')
 def test_stable_marking_witnesses(self):
  args=[EXE,'--child',FIXTURE,'--exam','StableMarking','--auto-strat','--workers','1']
  early=json.loads(subprocess.check_output(args))['result']
  self.assertEqual(early['verdicts'],{'StableMarking':False})
  self.assertEqual(early['proof']['kind'],'stable_marking_unit_transfers')
  self.assertEqual(len(early['proof']['witnesses']),2)
  self.assertFalse(early['reachability_complete'])
  full=json.loads(subprocess.check_output(args+['--diagnostics','true']))['result']
  self.assertTrue(full['reachability_complete'])
  self.assertEqual(full['verdicts'],early['verdicts'])
  self.assertEqual(full['symbolic_total']['symbolic_preimages'],
                   full['exploration']['symbolic_preimages'])
  with tempfile.TemporaryDirectory() as directory:
   tree=ET.parse(FIXTURE)
   page=tree.find('.//{*}page')
   page.append(ET.fromstring(
    '<place id="stock"><initialMarking><text>1</text></initialMarking></place>'))
   model=pathlib.Path(directory,'model.pnml')
   args[2]=str(model)
   tree.write(model)
   stable=json.loads(subprocess.check_output(args))['result']
   self.assertEqual(stable['verdicts'],{'StableMarking':True})
   self.assertEqual(stable['proof']['stable_place'],'stock')
   page.extend(ET.fromstring(
    '<extra><transition id="collect"/><arc id="collect_in" source="q" target="collect"/>'
    '<arc id="collect_out" source="collect" target="stock"/></extra>'))
   tree.write(model)
   early=json.loads(subprocess.check_output(args))['result']
   full=json.loads(subprocess.check_output(args+['--diagnostics','true']))['result']
   self.assertEqual(early['verdicts'],{'StableMarking':False})
   self.assertEqual(early['verdicts'],full['verdicts'])
   self.assertIn({'place':'stock','from':'q','arrival':'collect'},early['proof']['witnesses'])
   self.assertEqual(full['symbolic_total']['symbolic_preimages'],
                    full['exploration']['symbolic_preimages'])
 def test_certified_deadlock_cover(self):
  args=[EXE,'--child',FIXTURE,'--exam','ReachabilityDeadlock','--auto-strat','--workers','1']
  early=json.loads(subprocess.check_output(args))['result']
  self.assertEqual(early['verdicts'],{'deadlock':False})
  self.assertIn('proof',early)
  self.assertEqual(early['deadlocks'],'0')
  self.assertFalse(early['reachability_complete'])
  full=json.loads(subprocess.check_output(args+['--diagnostics','true']))['result']
  self.assertEqual(full['verdicts'],early['verdicts'])
  self.assertTrue(full['reachability_complete'])

  with tempfile.TemporaryDirectory() as directory:
   model=pathlib.Path(directory,'deadlock.pnml')
   args[2]=str(model)
   fixture=pathlib.Path(FIXTURE).read_text()
   two='<inscription><text>2</text></inscription>'
   weighted=fixture.replace('<arc id="b" source="go" target="q"/>',
                            f'<arc id="b" source="go" target="q">{two}</arc>')
   weighted=weighted.replace('<arc id="c" source="q" target="back"/>',
                             f'<arc id="c" source="q" target="back">{two}</arc>')
   model.write_text(weighted)
   result=json.loads(subprocess.check_output(args))['result']
   self.assertEqual(result['verdicts'],{'deadlock':False})
   self.assertIn('proof',result)
   self.assertFalse(result['reachability_complete'])

   # The return guard now requires both places of a conserved one-token sum.
   blocked=fixture.replace('</page>',
                           '<arc id="extra-in" source="p" target="back"/>'
                           '<arc id="extra-out" source="back" target="p"/></page>')
   model.write_text(blocked)
   result=json.loads(subprocess.check_output(args))['result']
   self.assertEqual(result['verdicts'],{'deadlock':True})
   self.assertIn('proof',result)
   self.assertFalse(result['reachability_complete'])
   self.assertIsNone(result['states'])
   self.assertIsNone(result.get('deadlocks'))
   self.assertEqual(result['trace']['transitions'],['go'])
   self.assertEqual(result['trace']['markings'],[['1','0'],['0','1']])
   full=json.loads(subprocess.check_output(args+['--diagnostics','true']))['result']
   self.assertTrue(full['reachability_complete'])
   self.assertEqual(full['verdicts'],result['verdicts'])
   self.assertEqual(full['trace'],result['trace'])

   # A path ending in a sink is outside the unit marked graph fast path.
   chain=fixture.replace('id="q"/>', 'id="q"/><place id="sink"/>')
   chain=chain.replace('id="d" source="back" target="p"', 'id="d" source="back" target="sink"')
   model.write_text(chain)
   result=json.loads(subprocess.check_output(args))['result']
   self.assertEqual(result['verdicts'],{'deadlock':True})
   self.assertFalse(result['reachability_complete'])
   self.assertEqual(result['trace']['transitions'],['go','back'])
   self.assertEqual(result['trace']['markings'],[['1','0','0'],['0','1','0'],['0','0','1']])
   self.assertIn('proof',result)

   # An explicit encoding cap still rejects a firing that exceeds it.
   model.write_text(weighted)
   capped=subprocess.run(args+['--bound','1'],capture_output=True,text=True)
   self.assertEqual(json.loads(capped.stdout)['status'],'BOUND_EXCEEDED')
 def test_paired_transfer_ring(self):
  def ring(markings, *, stronger_guard=False, successors=None):
   doc=ET.Element('pnml')
   net=ET.SubElement(doc,'net',id='test',type='http://www.pnml.org/version-2009/grammar/ptnet')
   page=ET.SubElement(net,'page',id='page')
   m=len(markings)
   rings=[(f'z{i}',f'a{i}',f'q{i}') for i in range(m)]
   for i in reversed(range(m)):
    a,b=markings[i]
    for place,tokens in zip(rings[i],(a,b,a)):
     node=ET.SubElement(page,'place',id=place)
     ET.SubElement(ET.SubElement(node,'initialMarking'),'text').text=str(tokens)
   arcs=0
   def transition(tid,pre,post):
    nonlocal arcs
    ET.SubElement(page,'transition',id=tid)
    for source,target,weight in ([(p,tid,w) for p,w in pre]+[(tid,p,w) for p,w in post]):
     arcs+=1
     arc=ET.SubElement(page,'arc',id=f'edge-{arcs}',source=source,target=target)
     ET.SubElement(ET.SubElement(arc,'inscription'),'text').text=str(weight)
   for i in reversed(range(m)):
    a,b,copy=rings[i]
    destination=rings[successors[i] if successors is not None else (i+1)%m]
    transition(f'move{i}',[(p,1) for p in rings[i]],[(p,1) for p in destination])
    guard=4 if stronger_guard and i==0 else 3
    transition(f'down{i}',[(copy,1),(a,guard)],[(b,1),(a,guard-1)])
    transition(f'up{i}',[(b,1),(a,1)],[(copy,1),(a,2)])
   return ET.tostring(doc,encoding='unicode')

  with tempfile.TemporaryDirectory() as directory:
   path=pathlib.Path(directory,'renamed-ring.pnml')
   args=[EXE,'--child',str(path),'--exam','StateSpace','--workers','1']
   def compare(markings,selected,**kwargs):
    path.write_text(ring(markings,**kwargs))
    automatic=json.loads(subprocess.check_output(args+['--auto-strat']))['result']
    explicit=json.loads(subprocess.check_output(args+['--strategy','explicit']))['result']
    for metric in ('states','transitions','max_token_per_marking','max_token_in_place'):
     self.assertEqual(automatic[metric],explicit[metric])
    return automatic

   compare([(1,1),(1,1)],True)
   compare([(1,1)]*4,True)
   counts=compare([(1,5),(2,4),(1,3)],True)
   self.assertTrue(counts['reachability_complete'])
   self.assertIsNone(counts['nodes'])
   choice=counts['auto_strategy']
   for command in ('--analyze','--inspect-auto-strat'):
    report=json.loads(subprocess.check_output([EXE,command,str(path),'--auto-strat','--workers','1']))
    described=(report['auto_strategy'] if command=='--analyze'
               else report['auto_strategy_history'][-1])
    self.assertEqual(described['options'],choice['options'])
    self.assertEqual(described['reason'],choice['reason'])
   diagnostic=json.loads(subprocess.check_output(args+['--auto-strat','--diagnostics','true']))['result']
   self.assertNotEqual(diagnostic['implementation'],'combinatorial')
   self.assertEqual(diagnostic['states'],counts['states'])
   capped=subprocess.run(args+['--auto-strat','--bound','1'],capture_output=True,text=True)
   self.assertEqual(json.loads(capped.stdout)['status'],'BOUND_EXCEEDED')

   compare([(1,3)]*3,False,stronger_guard=True)
   compare([(1,1)]*4,False,successors=[1,0,3,2])
   compare([(1,2)]*3,False)

 def test_auto_strategy_cli(self):
  analyzed=json.loads(subprocess.check_output([EXE,'--analyze',FIXTURE,'--auto-strat','--workers','1']))
  solved=json.loads(subprocess.check_output([EXE,'--child',FIXTURE,'--auto-strat','--workers','1']))
  choice=solved['result']['auto_strategy']
  self.assertEqual(choice['options'],analyzed['auto_strategy']['options'])
  self.assertEqual(choice['reason'],analyzed['auto_strategy']['reason'])
  self.assertEqual(choice['options']['strategy'],'bfs-frontier')
  self.assertEqual(choice['options']['temporaries'],'shared')
  self.assertEqual(solved['result']['states'],'2')
 def test_colored_parametric_liveness(self):
  with tempfile.TemporaryDirectory() as directory:
   source=pathlib.Path(FIXTURE).with_name('colored-bindings.pnml')
   model=pathlib.Path(directory,'model.pnml')
   tree=ET.parse(source)
   back=tree.find(".//{*}transition[@id='back']")
   back.append(ET.fromstring(
    '<condition><structure><equality><subterm><variable refvariable="v"/></subterm>'
    '<subterm><useroperator declaration="red"/></subterm></equality></structure></condition>'))
   def solve(expected):
    tree.write(model)
    args=[EXE,'--child',str(model),'--exam','Liveness','--workers','1']
    result=json.loads(subprocess.check_output([*args,'--auto-strat']))['result']
    unfolded=json.loads(subprocess.check_output(args))['result']
    self.assertEqual(result['verdicts'],unfolded['verdicts'])
    self.assertEqual(result['verdicts'],{'Liveness':expected})
   solve(True)
   back.find('{*}condition/{*}structure/{*}equality/{*}subterm/{*}useroperator').set('declaration','blue')
   solve(False)
   left=back.find('{*}condition/{*}structure/{*}equality/{*}subterm/{*}variable')
   left.tag='useroperator';left.attrib.clear();left.set('declaration','red')
   solve(False)  # Syntactically impossible red = blue guard.
   page=tree.find('.//{*}page')
   for node in list(page):
    if node.tag.rsplit('}',1)[-1] in ('transition','arc'):page.remove(node)
   solve(True)  # Empty conjunction over original transitions.
 def test_symbolic_upper_bounds_with_auto_strategy(self):
  with tempfile.TemporaryDirectory() as directory:
   path=pathlib.Path(directory,'UpperBounds.xml')
   path.write_text("<property-set>"
                   "<property><id>total</id><formula><place-bound><place>p</place><place>q</place>"
                   "</place-bound></formula></property>"
                   "<property><id>weighted</id><formula><place-bound><place>p</place><place>p</place>"
                   "<place>q</place></place-bound></formula></property></property-set>")
   args=[EXE,'--child',FIXTURE,'--exam','UpperBounds','--properties',str(path),'--workers','1']
   manual=json.loads(subprocess.check_output(args+['--reduction','none']))['result']
   automatic=json.loads(subprocess.check_output(args+['--auto-strat']))['result']
   self.assertFalse(automatic['reachability_complete'])
   self.assertEqual(automatic['proof']['kind'],'certified_bounds_with_firing_witnesses')
   self.assertEqual(automatic['verdicts'],manual['verdicts'])
   self.assertEqual(automatic['verdicts'],{'total':'1','weighted':'2'})
 def test_ctl_nested_invariant_with_reachable_deadlock(self):
  with tempfile.TemporaryDirectory() as directory:
   tree=ET.parse(FIXTURE)
   page=tree.find('.//{*}page')
   for element in list(page):
    if 'back' in (element.get('id'),element.get('source'),element.get('target')):
     page.remove(element)
   model=pathlib.Path(directory,'deadlock.pnml')
   tree.write(model)
   properties=pathlib.Path(directory,'CTLCardinality.xml')
   properties.write_text(
    '<property-set><property><id>nested</id><formula><all-paths><globally>'
    '<exists-path><globally><exists-path><globally><exists-path><next><true/>'
    '</next></exists-path></globally></exists-path></globally></exists-path>'
    '</globally></all-paths></formula></property></property-set>')
   args=[EXE,'--child',str(model),'--exam','CTLCardinality','--properties',str(properties),
         '--workers','1','--auto-strat']
   result=json.loads(subprocess.check_output(args))['result']
   self.assertEqual(result['verdicts'],{'nested':False})
   self.assertIs(result['reachability_complete'],False)
   cycle=json.loads(subprocess.check_output([EXE,'--child',FIXTURE,*args[3:]]))['result']
   self.assertEqual(cycle['verdicts'],{'nested':True})
 def test_state_space_counts_only_state_space_requests(self):
  state=json.loads(subprocess.check_output(
   [EXE,'--child',FIXTURE,'--exam','StateSpace','--workers','1'],text=True))['result']
  self.assertEqual({key:state[key] for key in ('states','transitions','max_token_per_marking','max_token_in_place')},
                   {'states':'2','transitions':'2','max_token_per_marking':'1','max_token_in_place':'1'})
  with tempfile.TemporaryDirectory() as directory:
   properties=pathlib.Path(directory,'ReachabilityCardinality.xml')
   properties.write_text(
    '<property-set><property><id>reachable</id><formula><exists-path><finally><true/>'
    '</finally></exists-path></formula></property></property-set>')
   result=json.loads(subprocess.check_output(
    [EXE,'--child',FIXTURE,'--exam','ReachabilityCardinality','--properties',str(properties),
     '--workers','1'],text=True))['result']
   self.assertEqual(result['verdicts'],{'reachable':True})
   self.assertIsNone(result['states'])
   self.assertIsNone(result['nodes'])
   self.assertIsNone(result['counting'])
   self.assertEqual(result['timings']['count_exact'],0.)
 def test_preparation(self):
  result=json.loads(subprocess.check_output([EXE,'--analyze',FIXTURE],text=True))
  self.assertEqual(result['status'],'PREPARED')
  self.assertEqual(result['layouts']['binary']['variables_after'],'1')
  self.assertTrue(result['layouts']['binary']['admissible'])
  self.assertFalse(result['layouts']['nupn']['admissible'])
  solved=json.loads(subprocess.check_output([EXE,'--child',FIXTURE,'--workers','1'],text=True))
  with tempfile.TemporaryDirectory() as directory:
   yaml=pathlib.Path(directory,'saved.yaml');yaml.write_text(json.dumps(solved['config']))
   replay=json.loads(subprocess.check_output([EXE,'--child',FIXTURE,'--config',str(yaml)],text=True))
   self.assertEqual(replay['result']['states'],solved['result']['states'])
   self.assertEqual(replay['config']['bound'],'auto')
 def test_preparation_resume_and_identity(self):
  with tempfile.TemporaryDirectory() as directory:
   root=pathlib.Path(directory);report=root/'preparation.json'
   entry=self.entry('large','Large',1000,2);entry['sha256']='model'
   (root/'catalogue.json').write_text(json.dumps({'instances':[entry]}))
   value={'status':'PREPARED','model_sha256':'model','layouts':{'binary':{'variables_after':'12','admissible':True}}}
   argv=['mcc_prepare.py','--executable',EXE,'--report',str(report)]
   with mock.patch.object(prepare,'ROOT',root),mock.patch.object(prepare.subprocess,'run',return_value=types.SimpleNamespace(stdout=json.dumps(value))),mock.patch.object(sys,'argv',argv),contextlib.redirect_stdout(io.StringIO()):
    self.assertEqual(prepare.main(),0)
    before=report.read_bytes();self.assertEqual(prepare.main(),0);self.assertEqual(report.read_bytes(),before)
    with mock.patch.object(sys,'argv',argv+['--bound','2']):
     with self.assertRaises(ValueError):prepare.main()
    (root/'catalogue.json').write_text('{}')
    with self.assertRaises(ValueError):prepare.main()
 def test_new_engines_and_night_budget(self):
  for workers in ['1','2','4']:
   for strategy in ['chaining','delta-worklist','block-closure','hierarchical-closure']:
    result=json.loads(subprocess.check_output([EXE,'--child',FIXTURE,'--workers',workers,'--strategy',strategy,'--diagnostics','true'],text=True))
    self.assertEqual(result['status'],'SOLVED')
    self.assertEqual(result['result']['states'],'2')
    self.assertEqual(result['result']['variables'],1)
    self.assertTrue(result['result']['native_solve']['detailed_metrics_enabled'])
  old=subprocess.run([EXE,'--child',FIXTURE,'--strategy','saturation'],capture_output=True,text=True)
  self.assertEqual(json.loads(old.stdout)['status'],'UNSUPPORTED')
  with tempfile.TemporaryDirectory() as directory:
   root=pathlib.Path(directory);(root/'catalogue.json').write_text(json.dumps({'instances':[self.entry('small','F')]}))
   for budget in ['8h','12h']:
    output=io.StringIO()
    argv=['mcc_sweep.py','--executable',EXE,'--budget',budget,'--plan','9']
    with mock.patch.object(sweep,'ROOT',root),mock.patch.object(sys,'argv',argv),contextlib.redirect_stdout(output):
     self.assertEqual(sweep.main(),0)
    plan=json.loads(output.getvalue())
    self.assertEqual([row['options']['strategy'] for row in plan['plan'][:6]],
                     ['bfs-frontier','chaining','delta-worklist','block-closure','bfs-reached','hierarchical-closure'])
 def test_campaign_lock(self):
  import fcntl
  with tempfile.TemporaryDirectory() as directory:
   root=pathlib.Path(directory);(root/'catalogue.json').write_text('{"instances":[]}')
   campaign=root/'runs/locked';campaign.mkdir(parents=True)
   with (campaign/'campaign.lock').open('a') as held:
    fcntl.flock(held,fcntl.LOCK_EX|fcntl.LOCK_NB)
    argv=['mcc_sweep.py','--executable',EXE,'--campaign','locked','--budget','8h']
    with mock.patch.object(sweep,'ROOT',root),mock.patch.object(sys,'argv',argv):
     with self.assertRaisesRegex(RuntimeError,'already running'):sweep.main()
   self.assertFalse((campaign/'campaign.json').exists())
 def test_prepare_retry_and_snapshot(self):
  with tempfile.TemporaryDirectory() as directory:
   root=pathlib.Path(directory);exe=root/'solver';exe.write_bytes(b'first-version')
   entry=self.entry('model','F');entry['sha256']='model-sha'
   (root/'catalogue.json').write_text(json.dumps({'instances':[entry]}))
   report=root/'preparation.json';argv=['mcc_prepare.py','--executable',str(exe),'--report',str(report)]
   outputs=[types.SimpleNamespace(stdout='{"status":"TIMEOUT"}'),types.SimpleNamespace(stdout='{"status":"PREPARED","layouts":{"binary":{"admissible":true}}}')]
   with mock.patch.object(prepare,'ROOT',root),mock.patch.object(prepare.subprocess,'run',side_effect=outputs) as worker,mock.patch.object(sys,'argv',argv),contextlib.redirect_stdout(io.StringIO()):
    prepare.main();prepare.main();self.assertEqual(worker.call_count,1)
    with mock.patch.object(sys,'argv',argv+['--retry-incomplete']):prepare.main()
    self.assertEqual(worker.call_count,2)
    snapshot=pathlib.Path(json.loads(report.read_text())['executable_snapshot'])
    self.assertEqual(snapshot.read_bytes(),b'first-version')
    self.assertEqual(worker.call_args.args[0][0],str(snapshot.resolve()))
    exe.write_bytes(b'second-version')
    with self.assertRaises(ValueError):prepare.main()
    self.assertEqual(snapshot.read_bytes(),b'first-version')
 def test_uncertified_initial_floor_cli(self):
  with tempfile.TemporaryDirectory() as directory:
   model=pathlib.Path(directory,'stock.pnml')
   model.write_text("<pnml><net id='n' type='http://www.pnml.org/version-2009/grammar/ptnet'><page id='page'>"
                    "<place id='stock'><initialMarking><text>3</text></initialMarking></place><place id='empty'/>"
                    "<transition id='drain'/><transition id='empty-drain'/><transition id='grow'/>"
                    "<arc id='a' source='stock' target='drain'/><arc id='b' source='empty' target='empty-drain'/>"
                    "<arc id='c' source='stock' target='grow'><inscription><text>4</text></inscription></arc>"
                    "<arc id='d' source='grow' target='stock'><inscription><text>5</text></inscription></arc>"
                    "</page></net></pnml>")
   for strategy in ['bfs-frontier','explicit']:
    result=json.loads(subprocess.check_output([EXE,'--child',str(model),'--workers','1','--strategy',strategy],text=True))
    self.assertEqual(result['status'],'SOLVED');self.assertEqual(result['result']['states'],'4')
    self.assertEqual(result['result']['max_token_per_marking'],'3')
    self.assertEqual(result['result']['max_token_in_place'],'3')
    rejected=subprocess.run([EXE,'--child',str(model),'--workers','1','--strategy',strategy,'--bound','1'],capture_output=True,text=True)
    self.assertEqual(json.loads(rejected.stdout)['status'],'BOUND_EXCEEDED')
   prepared=json.loads(subprocess.check_output([EXE,'--analyze',str(model)],text=True))['layouts']['binary']
   bounds={b['place']:b for b in prepared['bounds']}
   self.assertEqual(bounds['stock']['bound'],'3');self.assertEqual(bounds['empty']['bound'],'0')
   self.assertFalse(bounds['stock']['certificate']);self.assertTrue(bounds['stock']['initial_floor'])
 def test_automatic_backend_selection(self):
  with tempfile.TemporaryDirectory() as directory:
   model=pathlib.Path(directory,'wide.pnml')
   places=[]; transitions=[]
   for i in range(130):
    places.append(f"<place id='p{i}'><initialMarking><text>3</text></initialMarking></place>")
    if i>=128:
     transitions.append(f"<transition id='t{i}'/><arc id='a{i}' source='p{i}' target='t{i}'/>")
    else:
     transitions.append(f"<transition id='t{i}'/>"
                        f"<arc id='a{i}' source='p{i}' target='t{i}'><inscription><text>4</text></inscription></arc>"
                        f"<arc id='b{i}' source='t{i}' target='p{i}'><inscription><text>3</text></inscription></arc>")
   model.write_text("<pnml><net id='n' type='http://www.pnml.org/version-2009/grammar/ptnet'><page id='page'>"
                    +''.join(places+transitions)+"</page></net></pnml>")
   args=[EXE,'--child',str(model),'--workers','1','--event-groups','component','--requests-ast','false']
   rejected=subprocess.run(args+['--implementation','table'],capture_output=True,text=True)
   self.assertEqual(json.loads(rejected.stdout)['status'],'INVALID_INPUT')
   table=json.loads(subprocess.check_output(args))
   self.assertEqual(table['status'],'SOLVED')
   self.assertEqual(table['result']['implementation'],'c68mt')
   self.assertEqual(table['result']['variables'],264)
   self.assertEqual(table['result']['states'],'16')
   self.assertEqual([table['result'][key] for key in ('states','transitions','max_token_per_marking','max_token_in_place')],['16','24','390','3'])
   self.assertIsNone(table['result']['deadlocks'])
   self.assertIsNotNone(table['result']['native_stats'])
   shared=['--temporaries','shared']
   compact=json.loads(subprocess.check_output(args+shared))
   self.assertEqual(compact['result']['variables'],262)
   self.assertEqual(compact['result']['states'],table['result']['states'])
   self.assertEqual(compact['result']['deadlocks'],table['result']['deadlocks'])
   checked=json.loads(subprocess.check_output([EXE,'--analyze',str(model)]+shared))['layouts']['binary']
   self.assertTrue(checked['admissible'])
   self.assertTrue(checked['layout']['shared_temporaries'])
   self.assertEqual(checked['layout']['required_variables'],'262')
   self.assertEqual(checked['layout']['implementation'],'c68mt')
   native=json.loads(subprocess.check_output([EXE,'--child',FIXTURE,'--workers','1']))
   self.assertEqual(native['result']['implementation'],'c68mt')
   borderline=pathlib.Path(directory,'borderline.pnml')
   borderline.write_text(model.read_text().replace('<text>3</text></initialMarking>',
                                                     '<text>1</text></initialMarking>',6))
   at_limit=json.loads(subprocess.check_output([EXE,'--child',str(borderline),'--workers','1','--requests-ast','false']+shared))
   self.assertLessEqual(at_limit['result']['variables'],256)
   self.assertEqual(at_limit['result']['states'],'16')
   self.assertEqual(at_limit['result']['max_token_per_marking'],'378')
   borderline_plan=json.loads(subprocess.check_output([EXE,'--analyze',str(borderline)]+shared))['layouts']['binary']
   self.assertEqual(borderline_plan['layout']['required_variables'],'256')
   self.assertEqual(borderline_plan['layout']['implementation'],'c68mt')
   properties=pathlib.Path(directory,'properties.xml')
   properties.write_text("<property-set><property><id>successor-can-drain</id><formula>"
                         "<exists-path><next><is-fireable><transition>t129</transition></is-fireable>"
                         "</next></exists-path></formula></property></property-set>")
   ctl=json.loads(subprocess.check_output(args+shared+['--exam','CTLFireability','--properties',str(properties)]))
   self.assertEqual(ctl['result']['verdicts'],{'successor-can-drain': True})
 def test_workers_are_independent_of_cwd(self):
  env=dict(os.environ);env.pop('MCC_SCRIPT_DIR',None)
  root=pathlib.Path(FIXTURE).parents[2]
  with tempfile.TemporaryDirectory() as directory:
   for cwd in (root,pathlib.Path(directory)):
    for child in ([],['--child']):
     with self.subTest(cwd=cwd,child=child):
      result=json.loads(subprocess.check_output([EXE,*child,FIXTURE,'--workers','1'],cwd=cwd,env=env))
      self.assertEqual(result['status'],'SOLVED')
      self.assertEqual([result['result'][key] for key in ('states','transitions','max_token_per_marking','max_token_in_place')],['2','2','1','1'])
    colored=str(pathlib.Path(FIXTURE).with_name('colored-bindings.pnml'))
    result=json.loads(subprocess.check_output([EXE,'--child',colored,'--exam','Liveness','--workers','1'],cwd=cwd,env=env))
    self.assertEqual(result['result']['verdicts'],{'Liveness':True})
   env['MCC_SCRIPT_DIR']=str(root/'scripts')
   result=json.loads(subprocess.check_output([EXE,'--child',colored,'--exam','Liveness','--workers','1'],cwd=directory,env=env))
   self.assertEqual(result['result']['verdicts'],{'Liveness':True})
 def test_frozen_service_binary_finds_helpers(self):
  import shutil
  env=dict(os.environ)
  env.pop('MCC_SCRIPT_DIR',None)
  env.pop('MCC_NATIVE_WORKER',None)
  scripts=pathlib.Path(data.__file__).resolve().parent
  colored=str(pathlib.Path(FIXTURE).with_name('colored-bindings.pnml'))
  with tempfile.TemporaryDirectory() as directory:
   root=pathlib.Path(directory)
   binary=root/'mcc.exe'
   shutil.copy2(EXE,binary)
   properties=root/'UpperBounds.xml'
   properties.write_text('<property-set><property><id>left</id><formula><place-bound>'
                         '<place>left</place></place-bound></formula></property></property-set>')
   group=root/'group';group.mkdir()
   args=[sys.executable,'-B',str(scripts/'mcc_bench_worker.py'),str(group),
         str(min(os.sched_getaffinity(0))),str(binary),'--child',colored,
         '--exam','UpperBounds','--properties',str(properties),'--colored-engine','unfold','--workers','1']
   result=json.loads(subprocess.check_output(args,cwd=root,env=env))
   self.assertEqual(result['status'],'SOLVED')
   self.assertEqual(result['result']['verdicts'],{'left':'1'})
   conversion=result['result']['conversion']
   self.assertEqual(conversion['kind'],'native_colored_pnml')
   self.assertEqual(conversion['binary_sha256'],hashlib.sha256(binary.read_bytes()).hexdigest())
   env['MCC_SCRIPT_DIR']=str(root/'missing')
   failed=subprocess.run(args,cwd=root,env=env,capture_output=True,text=True)
   diagnostic=json.loads(failed.stdout)
   self.assertEqual(diagnostic['status'],'INTERNAL_ERROR')
   self.assertIn('MCC helper script not found:',diagnostic['message'])
   self.assertIn('mcc_import.py',diagnostic['message'])
 def test_supervision(self):
  root=pathlib.Path(EXE).parents[1]
  result=subprocess.run([EXE,FIXTURE,'--workers','1','--timeout','0.000001'],cwd=root,capture_output=True,text=True)
  self.assertEqual(json.loads(result.stdout)['status'],'TIMEOUT')
  result=subprocess.run([EXE,FIXTURE,'--workers','1','--memory','16MiB'],cwd=root,capture_output=True,text=True)
  self.assertEqual(json.loads(result.stdout)['status'],'OUT_OF_MEMORY')
if __name__=='__main__':unittest.main()
