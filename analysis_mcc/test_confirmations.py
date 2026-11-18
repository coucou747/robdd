"""Controller tests use explicit worker/cgroup doubles, never real measurement claims."""
import contextlib
import copy
import io
import json
import pathlib
import tempfile
import unittest
from unittest import mock

import run_confirmations as runner


class ConfirmationTests(unittest.TestCase):
    def fixture(self, root):
        data=root/'data';data.mkdir();model=data/'model.pnml';model.write_text('<pnml/>')
        entry=dict(id='tiny',kind='pt',model='model.pnml',sha256=runner.sha(model),properties=[])
        (data/'catalogue.json').write_text(json.dumps({'instances':[entry]}))
        exe=root/'solver';exe.write_bytes(b'test-executable')
        plan=root/'plan.json';items=[]
        for repeat in range(1,4):
            for role in ['baseline','alternative']:
                items.append(dict(instance='tiny',exam='StateSpace',profile='chaining',role=role,repeat=repeat,
                                  options={'strategy':'bfs-frontier' if role=='baseline' else 'chaining','bound':'auto'},
                                  prior_run=str(root/'missing.json'),timeout_seconds=30))
        plan.write_text(json.dumps({'source_campaign':'old','repeated_comparisons':items}))
        return data,model,exe,plan,entry

    def workers(self, calls, fail=False):
        def run(executable,args,run_dir,cgroup):
            calls.append(str(run_dir));result=dict(status='SOLVED',isolation='cgroup-v2',elapsed_seconds=1.,
                cpu_seconds=.5,peak_rss_kib=100,command=[executable,'--child']+args,
                result={'states':'4','deadlocks':'1','verdicts':{},'timings':{'solve':.5}})
            if fail and '--strategy' in args and args[args.index('--strategy')+1]=='chaining':
                result['result']['states']='5'
            runner.atomic(pathlib.Path(run_dir)/'result.json',result)
            return result
        return run

    def execute_fake(self, root, data, exe, plan, calls, **kwargs):
        group=root/'cgroups';group.mkdir(exist_ok=True)
        with mock.patch.object(runner,'cgroup_root',return_value=group),mock.patch.object(runner,'configure_group'),\
             mock.patch.object(runner,'run_worker',side_effect=self.workers(calls,kwargs.pop('fail',False))),\
             contextlib.redirect_stdout(io.StringIO()):
            return runner.execute(plan,exe,'confirmation',kwargs.pop('budget',1000),data_root=data,project=root,**kwargs)

    def test_dry_run_has_no_campaign_or_worker(self):
        with tempfile.TemporaryDirectory() as folder:
            root=pathlib.Path(folder);data,model,exe,plan,entry=self.fixture(root)
            with mock.patch.object(runner,'run_worker') as worker:
                result=runner.execute(plan,exe,'confirmation',1000,data_root=data,project=root,dry_run=True)
            self.assertEqual(result['trials'],6);worker.assert_not_called();self.assertFalse((data/'runs').exists())

    def test_completed_trials_not_repeated(self):
        with tempfile.TemporaryDirectory() as folder:
            root=pathlib.Path(folder);data,model,exe,plan,entry=self.fixture(root);calls=[]
            result=self.execute_fake(root,data,exe,plan,calls)
            self.assertEqual(result['status'],'completed');self.assertEqual(len(calls),6)
            again=self.execute_fake(root,data,exe,plan,calls)
            self.assertEqual(len(calls),6);self.assertEqual(again['completed_count'],6)
            summary=json.loads((data/'runs/confirmation/summary.json').read_text())
            self.assertTrue(summary['cases'][0]['complete_comparison'])
            self.assertEqual(summary['cases'][0]['roles']['baseline']['wall_seconds']['n'],3)
            self.assertEqual((data/'runs/confirmation/mcc.exe').read_bytes(),exe.read_bytes())

    def test_resume_committed_orphan_without_rerun(self):
        with tempfile.TemporaryDirectory() as folder:
            root=pathlib.Path(folder);data,model,exe,plan,entry=self.fixture(root);calls=[]
            self.execute_fake(root,data,exe,plan,calls)
            path=data/'runs/confirmation/campaign.json';state=json.loads(path.read_text())
            state['completed'].pop();state['status']='running';runner.atomic(path,state)
            result=self.execute_fake(root,data,exe,plan,calls)
            self.assertEqual(result['completed_count'],6);self.assertEqual(len(calls),6)

    def test_changed_code_and_data_refused(self):
        with tempfile.TemporaryDirectory() as folder:
            root=pathlib.Path(folder);data,model,exe,plan,entry=self.fixture(root);calls=[]
            self.execute_fake(root,data,exe,plan,calls)
            exe.write_bytes(b'changed')
            with self.assertRaisesRegex(ValueError,'code changed'):
                self.execute_fake(root,data,exe,plan,calls)
            exe.write_bytes(b'test-executable');model.write_text('changed')
            with self.assertRaisesRegex(ValueError,'digest mismatch'):
                self.execute_fake(root,data,exe,plan,calls)

    def test_cgroup_failure_is_not_a_measurement(self):
        with tempfile.TemporaryDirectory() as folder:
            root=pathlib.Path(folder);data,model,exe,plan,entry=self.fixture(root)
            with mock.patch.object(runner,'cgroup_root',side_effect=OSError('read-only')),\
                 mock.patch.object(runner,'run_worker') as worker:
                result=runner.execute(plan,exe,'confirmation',1000,data_root=data,project=root)
            worker.assert_not_called();self.assertEqual(result['status'],'INTERNAL_ERROR')
            self.assertEqual(result['completed_count'],0)

    def test_no_shortened_tail_trial(self):
        with tempfile.TemporaryDirectory() as folder:
            root=pathlib.Path(folder);data,model,exe,plan,entry=self.fixture(root);calls=[]
            result=self.execute_fake(root,data,exe,plan,calls,budget=29)
            self.assertEqual(calls,[]);self.assertEqual(result['status'],'budget_exhausted')

    def test_disagreement_is_retained_and_not_ranked(self):
        with tempfile.TemporaryDirectory() as folder:
            root=pathlib.Path(folder);data,model,exe,plan,entry=self.fixture(root);calls=[]
            result=self.execute_fake(root,data,exe,plan,calls,fail=True)
            self.assertEqual(result['status'],'INTERNAL_ERROR')
            summary=json.loads((data/'runs/confirmation/summary.json').read_text())
            self.assertFalse(summary['cases'][0]['solved_results_consistent'])
            self.assertIsNone(summary['cases'][0]['median_wall_speedup'])
        result=runner.check_historical({'status':'SOLVED','result':{'states':'5','deadlocks':'1','verdicts':{}}},
                                       {'states':'4','deadlocks':'1','verdicts':{}})
        self.assertEqual(result['status'],'INTERNAL_ERROR');self.assertTrue(result['confirmation_disagreement'])

    def test_unbalanced_or_varying_repetitions_rejected(self):
        with tempfile.TemporaryDirectory() as folder:
            root=pathlib.Path(folder);data,model,exe,plan,entry=self.fixture(root)
            value=json.loads(plan.read_text())
            other=copy.deepcopy(value);other['repeated_comparisons'].pop()
            with self.assertRaisesRegex(ValueError,'unbalanced'):
                runner.resolve_trials(other,{'tiny':entry},data)
            other=copy.deepcopy(value);other['repeated_comparisons'][0]['options']['bound']='2'
            with self.assertRaisesRegex(ValueError,'changed between repetitions'):
                runner.resolve_trials(other,{'tiny':entry},data)

    def test_existing_campaign_cannot_be_overwritten(self):
        with tempfile.TemporaryDirectory() as folder:
            root=pathlib.Path(folder);data,model,exe,plan,entry=self.fixture(root)
            directory=data/'runs/old';directory.mkdir(parents=True)
            original=b'{"status":"budget_exhausted","completed":[]}'
            (directory/'campaign.json').write_bytes(original)
            with self.assertRaisesRegex(ValueError,'preserve the source'):
                runner.execute(plan,exe,'old',1000,data_root=data,project=root)
            self.assertEqual((directory/'campaign.json').read_bytes(),original)

    def test_timeout_rescue_is_not_a_fake_speedup(self):
        with tempfile.TemporaryDirectory() as folder:
            root=pathlib.Path(folder);data,model,exe,plan,entry=self.fixture(root)
            items=runner.resolve_trials(json.loads(plan.read_text()),{'tiny':entry},data)
            completed=[];directory=data/'runs/confirmation'
            for item in items:
                baseline=item['trial']['role']=='baseline'
                result=dict(status='TIMEOUT' if baseline else 'SOLVED',isolation='cgroup-v2',elapsed_seconds=30 if baseline else 1,
                            result={'states':'4','deadlocks':'1','verdicts':{},'timings':{'solve':.5}})
                runner.atomic(directory/('trial-'+item['key'])/'result.json',result);completed.append(item['key'])
            case=runner.summarize(items,directory,completed)['cases'][0]
            self.assertTrue(case['confirmed_rescue']);self.assertFalse(case['complete_comparison'])
            self.assertIsNone(case['median_wall_speedup'])

    def test_campaign_lock_prevents_a_second_controller(self):
        import fcntl
        with tempfile.TemporaryDirectory() as folder:
            root=pathlib.Path(folder);data,model,exe,plan,entry=self.fixture(root)
            directory=data/'runs/confirmation';directory.mkdir(parents=True)
            with (directory/'campaign.lock').open('a') as held:
                fcntl.flock(held,fcntl.LOCK_EX|fcntl.LOCK_NB)
                with self.assertRaisesRegex(RuntimeError,'already running'):
                    runner.execute(plan,exe,'confirmation',1000,data_root=data,project=root)
            self.assertFalse((directory/'campaign.json').exists())


if __name__=='__main__':
    unittest.main()
