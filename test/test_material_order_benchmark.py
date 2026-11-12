import importlib.util
import json
from pathlib import Path
import sys
import tempfile
import unittest
from unittest.mock import patch
import xml.etree.ElementTree as ET

sys.dont_write_bytecode = True
SCRIPT, MONITOR = sys.argv[1:3]
sys.argv = sys.argv[:1]
sys.path.insert(0, str(Path(SCRIPT).resolve().parent))
spec = importlib.util.spec_from_file_location('material_order_benchmark', SCRIPT)
benchmark = importlib.util.module_from_spec(spec)
spec.loader.exec_module(benchmark)


def row(seconds):
    counts = dict(valid=1, win=0, lose=0, draw=1, mate=0, stalemate=0)
    return dict(name='KvK', generation_seconds=seconds, white=counts, black=counts, iterations=1)


def run(order, seconds, status='ok'):
    return dict(order=order, seconds=seconds, status=status, peak_rss_kib=1024,
                results=[row(seconds)], counts_verified=True)


class OrderBenchTest(unittest.TestCase):
    def test_medians_and_partial_results(self):
        runs = [run('interleaved', 1), run('interleaved', 3), run('interleaved', 2),
                run('separated', 5, 'timeout')]
        summary = benchmark.summarize(runs)
        self.assertEqual(summary['interleaved']['median_seconds'], 2)
        self.assertEqual(summary['separated']['completed'], 0)
        self.assertNotIn('median_seconds', summary['separated'])
        self.assertEqual(summary['separated']['materials']['KvK'], 5)
        with tempfile.TemporaryDirectory() as directory:
            output = Path(directory) / 'orders.svg'
            benchmark.render(dict(summary=summary, runs=runs), output)
            text = ' '.join(ET.parse(output).getroot().itertext())
            self.assertIn('non terminé', text)
            self.assertIn('timeout', text)

    def test_runner_forwarding_environment_and_timeout(self):
        with tempfile.TemporaryDirectory() as directory:
            worker = Path(directory) / 'worker'
            worker.write_text('#!' + sys.executable + '\nimport os, sys\n'
                              'assert sys.argv[1:] == ["--max-pieces", "3", "--variable-order", "separated", "--canonicalization", "none", "--copies", "2"]\n'
                              'assert os.environ["ROBDD_C68_AND_CACHE_LIMIT"] == "7"\n'
                              'assert "ROBDD_PROFILE" not in os.environ\n'
                              'print(' + repr(json.dumps(row(1))) + ', flush=True)\n')
            worker.chmod(0o755)
            with patch.object(benchmark.material, 'validate') as validate:
                result = benchmark.run_one(worker, MONITOR, 'separated', 5, 128, 7, {})
                self.assertEqual(result['status'], 'ok')
                validate.assert_called_once_with([row(1)], {}, 3)
            worker.write_text(worker.read_text() + 'import time\ntime.sleep(10)\n')
            result = benchmark.run_one(worker, MONITOR, 'separated', 1, 128, 7, {})
            self.assertEqual(result['status'], 'timeout')
            self.assertEqual(result['results'], [row(1)])


if __name__ == '__main__':
    unittest.main()
