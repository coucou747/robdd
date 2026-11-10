import importlib.util
import json
import subprocess
import xml.etree.ElementTree as ET
from pathlib import Path
import sys
import tempfile
import unittest

sys.dont_write_bytecode = True
BENCHMARK, MONITOR = sys.argv[1:3]
sys.argv = sys.argv[:1]
spec = importlib.util.spec_from_file_location("king_rook_benchmark", BENCHMARK)
benchmark = importlib.util.module_from_spec(spec)
spec.loader.exec_module(benchmark)


class BenchmarkTest(unittest.TestCase):
    def test_success_error_and_timeout(self):
        with tempfile.TemporaryDirectory() as directory:
            worker = Path(directory) / "worker"
            worker.write_text("""#!/usr/bin/env python3
import sys, time
if sys.argv[1] == 'slow':
    time.sleep(2)
elif sys.argv[1] == 'bad':
    raise SystemExit(3)
else:
    print('BENCH_COUNTS 175168 3612 201700 25856')
""")
            worker.chmod(0o755)
            ok = benchmark.run_one(str(worker), MONITOR, "c68", 2, 128)
            self.assertEqual(ok["status"], "ok")
            self.assertEqual(ok["counts"], benchmark.EXPECTED_COUNTS)
            self.assertEqual(benchmark.run_one(str(worker), MONITOR, "bad", 2, 128)["status"], "error")
            self.assertEqual(benchmark.run_one(str(worker), MONITOR, "slow", 0.1, 128)["status"], "timeout")


    def test_svg_and_render_command(self):
        data = {"metadata": {"timeout_seconds": 30, "memory_limit_mib": 1536,
                              "cpu": "CPU & test", "ocaml": "5.4"},
                "results": [
                    {"backend": "c68", "status": "ok", "seconds": 16.98, "peak_rss_kib": 145860},
                    {"backend": "c67", "status": "timeout", "seconds": 30.01, "peak_rss_kib": 1024},
                ]}
        with tempfile.TemporaryDirectory() as directory:
            source = Path(directory) / "results.json"
            output = Path(directory) / "results.svg"
            source.write_text(json.dumps(data), encoding="utf-8")
            subprocess.run([sys.executable, BENCHMARK, "--render", str(source), str(output)], check=True)
            root = ET.parse(output).getroot()
            texts = " ".join(root.itertext())
            self.assertIn("c68", texts)
            self.assertIn("c67", texts)
            self.assertIn("16.98 s", texts)
            self.assertIn("≥ 30 s · limite", texts)
            self.assertIn("1.0 Mio *", texts)
            self.assertIn("CPU & test", texts)


if __name__ == "__main__":
    unittest.main()
