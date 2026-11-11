import importlib.util
import json
import subprocess
import sys
import tempfile
import unittest
import xml.etree.ElementTree as ET
from pathlib import Path

sys.dont_write_bytecode = True
BENCHMARK, ROOK_BENCHMARK, MONITOR = sys.argv[1:4]
sys.argv = sys.argv[:1]
sys.path.insert(0, str(Path(ROOK_BENCHMARK).parent))
spec = importlib.util.spec_from_file_location("king_bishop_knight_benchmark", BENCHMARK)
benchmark = importlib.util.module_from_spec(spec)
spec.loader.exec_module(benchmark)


class BenchmarkTest(unittest.TestCase):
    def test_partial_counts_and_svg(self):
        with tempfile.TemporaryDirectory() as directory:
            worker = Path(directory) / "worker"
            worker.write_text("""#!/usr/bin/env python3
print('BENCH_LAYER black 0 464')
print('BENCH_LAYER white 1 1840')
print('BENCH_LAYER black 2 312')
print('BENCH_LAYER white 3 1200')
print('BENCH_LAYER black 4 296')
print('BENCH_LAYER white 5 3216')
print('BENCH_COMPLETE false')
print('BENCH_COUNTS 6256 -1 1072 -1')
""")
            worker.chmod(0o755)
            r = benchmark.run_one(str(worker), MONITOR, "c68", 2, 128, 5)
            self.assertEqual(r["status"], "ok")
            self.assertFalse(r["complete"])
            self.assertTrue(r["winning_counts_are_lower_bounds"])
            self.assertIsNone(r["counts"]["white_to_move_drawn"])
            self.assertEqual(r["layers"][-1]["positions"], 3216)
            svg = Path(directory) / "test.svg"
            benchmark.render_svg({"results": [r], "metadata": {"title": "Fou & cavalier",
                "subtitle": "5 demi-coups", "timeout_seconds": 2, "memory_limit_mib": 128}}, svg)
            text = " ".join(ET.parse(svg).getroot().itertext())
            self.assertIn("Fou & cavalier", text)
            self.assertIn("c68", text)

    def test_disagreement_between_backends_is_reported(self):
        with tempfile.TemporaryDirectory() as directory:
            worker = Path(directory) / "worker"
            worker.write_text("""#!/usr/bin/env python3
import sys
black = 312 if sys.argv[1] == 'c68' else 313
print('BENCH_LAYER black 0 464')
print('BENCH_LAYER white 1 1840')
print('BENCH_LAYER black 2', black)
print('BENCH_COMPLETE false')
print('BENCH_COUNTS 1840 -1', 464 + black, '-1')
""")
            worker.chmod(0o755)
            output = Path(directory) / "result.json"
            process = subprocess.run([sys.executable, BENCHMARK, str(worker), MONITOR,
                str(output), "--max-plies", "2", "--timeout", "2", "--memory-mib", "128",
                "--backends", "c68", "c64"], capture_output=True, text=True)
            self.assertNotEqual(process.returncode, 0)
            results = json.loads(output.read_text())["results"]
            self.assertEqual([r["status"] for r in results], ["ok", "mismatch"])
            self.assertTrue(output.with_suffix(".svg").exists())

    def test_summarize_partial_log(self):
        with tempfile.TemporaryDirectory() as directory:
            log = Path(directory) / "worker.log"
            output = Path(directory) / "analysis.json"
            log.write_text("BENCH_LAYER black 0 464\nBENCH_LAYER white 1 1840\n")
            benchmark.summarize_log(log, output)
            data = json.loads(output.read_text())
            self.assertFalse(data["complete"])
            self.assertIsNone(data["totals_present_only"])
            self.assertEqual(data["layers"][-1]["positions"], 1840)
            log.write_text("BENCH_LAYER white 1 1841\n")
            with self.assertRaises(ValueError):
                benchmark.summarize_log(log, output)

    def test_summarize_complete_log(self):
        with tempfile.TemporaryDirectory() as directory:
            log = Path(directory) / "worker.log"
            output = Path(directory) / "analysis.json"
            lines = [f"BENCH_LAYER white {2*i+1} {n}" for i, n in enumerate(benchmark.OEIS_WHITE)]
            lines += ["BENCH_LAYER white 67 0", "BENCH_COMPLETE true",
                      "BENCH_COUNTS 10822184 53320 11188168 2472416"]
            log.write_text("\n".join(lines) + "\n")
            benchmark.summarize_log(log, output)
            data = json.loads(output.read_text())
            self.assertTrue(data["complete"])
            self.assertEqual(data["totals_present_only"]["white_to_move_drawn"], 53320)

    def test_wrong_oeis_value_fails(self):
        with tempfile.TemporaryDirectory() as directory:
            worker = Path(directory) / "worker"
            worker.write_text("#!/bin/sh\nprintf 'BENCH_LAYER white 1 1\\nBENCH_COMPLETE false\\nBENCH_COUNTS 1 -1 0 -1\\n'\n")
            worker.chmod(0o755)
            r = benchmark.run_one(str(worker), MONITOR, "c68", 2, 128, 1)
            self.assertEqual(r["status"], "mismatch")


if __name__ == "__main__":
    unittest.main()
