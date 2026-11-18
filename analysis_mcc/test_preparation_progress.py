"""Timeout diagnostics are tested with a small fake worker, never a solver verdict."""
import json
import pathlib
import sys
import tempfile
import textwrap
import unittest

sys.path.insert(0,str(pathlib.Path(__file__).resolve().parents[1]/'scripts'))
from mcc_run import run


class PreparationProgress(unittest.TestCase):
    def worker(self,root,corrupt=False):
        script=root/'worker.py'
        script.write_text('#!'+sys.executable+'\n'+textwrap.dedent('''
            import json,os,pathlib,sys,time
            if '--inspect-config' in sys.argv:
                print(json.dumps({'status':'CONFIG','config':{'timeout':.3,'memory':'1GiB'}}))
            else:
                folder=pathlib.Path(os.environ['MCC_RUN_DIR'])
                content='broken' if CORRUPT else json.dumps({'phase':'prepare','step':'events','elapsed_seconds':.01})
                (folder/'progress.json.tmp').write_text(content)
                os.replace(folder/'progress.json.tmp',folder/'progress.json')
                time.sleep(5)
        ''').replace('CORRUPT',repr(corrupt)))
        script.chmod(0o755)
        return script

    def test_killed_worker_keeps_last_phase_without_a_result(self):
        with tempfile.TemporaryDirectory() as folder:
            root=pathlib.Path(folder)
            result=run(str(self.worker(root)),['model.pnml'],run_dir=root/'run')
            self.assertEqual(result['status'],'TIMEOUT')
            self.assertEqual(result['last_progress']['phase'],'prepare')
            self.assertEqual(result['last_progress']['step'],'events')
            self.assertNotIn('result',result)

    def test_broken_checkpoint_never_establishes_a_verdict(self):
        with tempfile.TemporaryDirectory() as folder:
            root=pathlib.Path(folder)
            result=run(str(self.worker(root,corrupt=True)),['model.pnml'],run_dir=root/'run')
            self.assertEqual(result['status'],'TIMEOUT')
            self.assertNotIn('last_progress',result)
            self.assertNotIn('result',result)


if __name__=='__main__':unittest.main()
