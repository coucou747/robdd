import os
import pathlib
import subprocess
import sys
import tempfile
import unittest
from unittest import mock

import benchmark_preparation as benchmark


class BenchmarkInterruption(unittest.TestCase):
    def test_interrupt_kills_and_reaps_the_worker(self):
        with tempfile.TemporaryDirectory() as directory:
            root=pathlib.Path(directory);exe=root/'worker'
            exe.write_text('#!'+sys.executable+'\nimport time\ntime.sleep(60)\n');exe.chmod(0o755)
            children=[];spawn=subprocess.Popen;wait=os.wait4
            def start(*args,**kwargs):
                child=spawn(*args,**kwargs);children.append(child);return child
            calls=0
            def interrupted(*args):
                nonlocal calls
                calls+=1
                if calls==1:raise KeyboardInterrupt()
                return wait(*args)
            with mock.patch.object(benchmark.subprocess,'Popen',side_effect=start),mock.patch.object(benchmark.os,'wait4',side_effect=interrupted):
                with self.assertRaises(KeyboardInterrupt):benchmark.run(exe,[],root/'run',60)
            self.assertIsNotNone(children[0].returncode)
            with self.assertRaises(ChildProcessError):os.waitpid(children[0].pid,os.WNOHANG)


if __name__=='__main__':unittest.main()
