"""Qualification and SVG rendering, without running expensive solvers."""
import importlib.util
import json
from pathlib import Path
import sys
import tempfile
import unittest

source = Path(sys.argv.pop(1)).resolve()
sys.path.insert(0, str(source.parent))
spec = importlib.util.spec_from_file_location('canonical_benchmark', source)
bench = importlib.util.module_from_spec(spec)
spec.loader.exec_module(bench)

class Summary(unittest.TestCase):
    def test_complete_trials_required(self):
        data = {'metadata': {'samples': 3}, 'runs': [
            {'configuration': 'filter', 'status': 'ok', 'seconds': s, 'peak_rss_kib': 2048}
            for s in (9., 3.)]}
        self.assertFalse(bench.summaries(data)['filter']['qualified'])
        data['runs'].append({'configuration': 'filter', 'status': 'timeout', 'seconds': 600., 'peak_rss_kib': 4000})
        self.assertFalse(bench.summaries(data)['filter']['qualified'])
        data['runs'][-1]['status'] = 'ok'
        result = bench.summaries(data)['filter']
        self.assertTrue(result['qualified'])
        self.assertEqual(result['median_seconds'], 9.)

    def test_smoke_run_cannot_choose_a_default(self):
        data = {'metadata': {'samples': 1}, 'runs': [
            {'configuration': 'filter', 'status': 'ok', 'seconds': 1., 'peak_rss_kib': 1024}]}
        self.assertFalse(bench.summaries(data)['filter']['qualified'])

    def test_timeout_is_visible(self):
        data = {'metadata': {'samples': 3, 'game': 'chess', 'timeout_seconds': 600, 'memory_limit_mib': 8192},
                'runs': [{'configuration': 'transition', 'status': 'timeout', 'seconds': 600., 'peak_rss_kib': 1024}],
                'selected_default': 'none'}
        data['summary'] = bench.summaries(data)
        with tempfile.TemporaryDirectory() as directory:
            svg = Path(directory) / 'plot.svg'
            bench.render(data, svg)
            self.assertIn('timeout après 600.0 s', svg.read_text())
            self.assertIn('Défaut retenu : none', svg.read_text())

unittest.main()
