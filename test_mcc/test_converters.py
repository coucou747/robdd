"""Optional real pinned-converter integration; run from the repository root."""
import json,os,pathlib,subprocess,tempfile,unittest,sys
sys.path.insert(0,str(pathlib.Path("scripts").resolve()))
import mcc_import,mcc_ltl
EXE=str(pathlib.Path('_build/default/bin/mcc.exe').resolve())
class Converters(unittest.TestCase):
 def run_model(self,model,*args,workers=1):
  proc=subprocess.run([EXE,str(model),'--workers',str(workers),*args],capture_output=True,text=True)
  result=json.loads(proc.stdout);self.assertEqual(result['status'],'SOLVED',result);return result['result']
 def test_colored(self):
  r=self.run_model('data_mcc/fixtures/colored.pnml','--exam','ReachabilityFireability','--properties','data_mcc/fixtures/colored-properties.xml')
  self.assertEqual(r['states'],'10');self.assertEqual(r['deadlocks'],'4');self.assertEqual(r['verdicts'],{'can-vote':True,'always-vote':False});self.assertEqual(r['conversion']['kind'],'native_colored_pnml')
 def test_colored_generic_exams(self):
  expectations={
   'colored':{'OneSafe':False,'StableMarking':False,'QuasiLiveness':True,'Liveness':False},
   'colored-bindings':{'OneSafe':True,'StableMarking':False,'QuasiLiveness':True,'Liveness':True},
   'colored-redistribution':{'OneSafe':True,'StableMarking':True,'QuasiLiveness':True,'Liveness':True}}
  for fixture,exams in expectations.items():
   source=pathlib.Path('data_mcc/fixtures')/(fixture+'.pnml')
   for exam,expected in exams.items():
    with self.subTest(fixture=fixture,exam=exam):
     result=self.run_model(source,'--exam',exam)
     self.assertEqual(result['verdicts'],{exam:expected})
     self.assertEqual(result['conversion']['generic_exam'],exam)
     self.assertTrue(result['conversion']['properties_sha256'])
     if exam=='StableMarking':
      self.assertEqual(result['reachability_complete'],expected)
      if not expected:
       self.assertEqual(result['proof']['kind'],'stable_marking_witnesses')
  # Applying each generic query directly to the unfolded net gives different
  # answers. These assertions catch accidental loss of the colored grouping.
  contrasts={'colored':{'OneSafe':True},'colored-bindings':{'QuasiLiveness':False,'Liveness':False,'StableMarking':True},'colored-redistribution':{'StableMarking':False}}
  for fixture,exams in contrasts.items():
   with tempfile.TemporaryDirectory() as folder:
    converted=mcc_import.convert('data_mcc/fixtures/'+fixture+'.pnml',None,'OneSafe',folder)
    for exam,expected in exams.items():
     with self.subTest(unfolded=fixture,exam=exam):
      self.assertEqual(self.run_model(converted['model'],'--exam',exam)['verdicts'],{exam:expected})
 def test_ltl(self):
  r=self.run_model('data_mcc/fixtures/cycle.pnml','--exam','LTLFireability','--properties','data_mcc/fixtures/cycle-ltl.xml')
  self.assertEqual(r['verdicts'],{'repeated':True,'deadlock':False,'next':True})
  self.assertEqual(r['ltl']['product'],'symbolic')
  self.assertFalse(r['ltl']['terminal_cycles_only'])
  self.assertEqual(set(r['ltl']['counterexamples']),{'deadlock'})
  witness=r['ltl']['counterexamples']['deadlock']
  marking='p'
  visited=[]
  for step in witness['steps']:
   visited.append((marking,step['automaton_source']))
   self.assertEqual(step['transition'],'go' if marking=='p' else 'back')
   marking='q' if marking=='p' else 'p'
  self.assertEqual((marking,witness['steps'][-1]['automaton_target']),visited[witness['loop_start']])
  with tempfile.TemporaryDirectory() as d:
   model=pathlib.Path(d,'model.pnml');model.write_text("<pnml><net id='n' type='http://www.pnml.org/version-2009/grammar/ptnet'><page id='page'><place id='p'/></page></net></pnml>")
   properties=pathlib.Path(d,'properties.xml');properties.write_text('''<property-set>
<property><id>next</id><formula><all-paths><next><true/></next></all-paths></formula></property>
<property><id>not-next</id><formula><all-paths><globally><negation><next><true/></next></negation></globally></all-paths></formula></property>
<property><id>globally</id><formula><all-paths><globally><true/></globally></all-paths></formula></property>
</property-set>''')
   r=self.run_model(model,'--exam','LTLCardinality','--properties',str(properties))
   self.assertEqual(r['verdicts'],{'next':True,'not-next':False,'globally':True})
   self.assertTrue(r['ltl']['terminal_cycles_only'])
   stutter=r['ltl']['counterexamples']['not-next']
   self.assertTrue(stutter['steps'])
   self.assertTrue(all(step['transition'] is None for step in stutter['steps']))
   self.assertEqual(stutter['steps'][stutter['loop_start']]['automaton_source'],
                    stutter['steps'][-1]['automaton_target'])

 def test_parallel_spot_compilation(self):
  properties='data_mcc/fixtures/cycle-ltl.xml'
  expected=mcc_ltl.compile_properties(properties)
  stream=[]
  mcc_ltl.compile_properties(properties,emit=stream.append,workers=3)
  self.assertEqual(stream[0],{'converter':expected['converter']})
  ordered=sorted(stream[1:],key=lambda row:row['index'])
  self.assertEqual([row['automaton'] for row in ordered],expected['automata'])
  result=self.run_model('data_mcc/fixtures/cycle.pnml','--exam','LTLFireability',
                        '--properties',properties,workers=4)
  self.assertEqual(list(result['verdicts'].items()),
                   [('repeated',True),('deadlock',False),('next',True)])

 def test_ltl_ranked_prefix_and_wide_backend(self):
  with tempfile.TemporaryDirectory() as d:
   model=pathlib.Path(d,'model.pnml')
   additional=''.join(f"<place id='unused{i}'/>" for i in range(130))
   model.write_text("<pnml><net id='n' type='http://www.pnml.org/version-2009/grammar/ptnet'><page id='page'>"
                    "<place id='p'><initialMarking><text>1</text></initialMarking></place>"
                    f"{additional}<transition id='go'/><arc id='a' source='p' target='go'/></page></net></pnml>")
   properties=pathlib.Path(d,'properties.xml')
   properties.write_text('''<property-set>
<property><id>now</id><formula><all-paths><is-fireable><transition>go</transition></is-fireable></all-paths></formula></property>
<property><id>next</id><formula><all-paths><next><is-fireable><transition>go</transition></is-fireable></next></all-paths></formula></property>
<property><id>eventually</id><formula><all-paths><finally><deadlock/></finally></all-paths></formula></property>
</property-set>''')
   r=self.run_model(model,'--exam','LTLFireability','--properties',str(properties),'--reduction','none')
   self.assertEqual(r['implementation'],'c68mt')
   self.assertGreater(r['ltl']['required_variables'],256)
   self.assertEqual(r['verdicts'],{'now':True,'next':False,'eventually':True})
   self.assertTrue(r['ltl']['terminal_cycles_only'])
   path=r['ltl']['counterexamples']['next']
   self.assertEqual(path['steps'][0]['transition'],'go')
   self.assertTrue(all(step['transition'] is None for step in path['steps'][1:]))
   self.assertGreater(path['loop_start'],0)

 def test_ltl_accepting_sink_reachability(self):
  with tempfile.TemporaryDirectory() as d:
   properties=pathlib.Path(d,'properties.xml')
   properties.write_text('''<property-set>
<property><id>go-always</id><formula><all-paths><globally><is-fireable><transition>go</transition></is-fireable></globally></all-paths></formula></property>
<property><id>some-always</id><formula><all-paths><globally><is-fireable><transition>go</transition><transition>back</transition></is-fireable></globally></all-paths></formula></property>
</property-set>''')
   args=[EXE,'--child','data_mcc/fixtures/cycle.pnml','--workers','1',
         '--exam','LTLFireability','--properties',str(properties)]
   env={**os.environ,'MCC_RUN_DIR':d,'MCC_PROFILE_LTL':'1','MCC_LTL_ACCEPTING_SINK':'1'}
   result=json.loads(subprocess.check_output(args,env=env))['result']
   self.assertEqual(result['verdicts'],{'go-always':False,'some-always':True})
   profile=json.loads(pathlib.Path(d,'ltl-profile.json').read_text())
   self.assertEqual(profile['completed'][0]['method'],'accepting_sink')
   self.assertGreater(profile['completed'][0]['forward_rounds'],0)
   self.assertEqual(profile['completed'][0]['fixpoint_iterations'],0)
   path=result['ltl']['counterexamples']['go-always']
   state='p'
   visited=[]
   for step in path['steps']:
    self.assertEqual(step['transition'],'go' if state=='p' else 'back')
    visited.append((state,step['automaton_source']))
    state='q' if state=='p' else 'p'
   self.assertEqual((state,path['steps'][-1]['automaton_target']),visited[path['loop_start']])
   env['MCC_LTL_ACCEPTING_SINK']='0'
   fallback=json.loads(subprocess.check_output(args,env=env))['result']
   self.assertEqual(fallback['verdicts'],result['verdicts'])
if __name__=='__main__':
 if not os.environ.get('MCC_SPOT'):raise SystemExit('set MCC_SPOT to the pinned binary')
 unittest.main()
