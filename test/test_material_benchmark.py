import copy
import importlib.util
import json
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest
import xml.etree.ElementTree as ET

sys.dont_write_bytecode = True
SCRIPT, WORKER, REFERENCE = map(str, sys.argv[1:4])
sys.argv = sys.argv[:1]
spec = importlib.util.spec_from_file_location('material_benchmark', SCRIPT)
benchmark = importlib.util.module_from_spec(spec)
spec.loader.exec_module(benchmark)


class TablesTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.reference = json.loads(Path(REFERENCE).read_text())
        # Vrai solveur C68 ; les attentes viennent du recensement indépendant.
        result = subprocess.run([str(Path(WORKER).resolve())], check=True, capture_output=True,
                                text=True, timeout=900)
        cls.rows = [json.loads(line) for line in result.stdout.splitlines()]

    def test_known_censuses_and_color_symmetry(self):
        benchmark.validate(self.rows, self.reference)
        tables = {row['name']: row for row in self.rows}
        self.assertEqual(tables['KvK']['white']['draw'], 3612)
        self.assertEqual(tables['KQvK']['white']['win'], 144508)
        self.assertEqual(tables['KQvK']['black']['lose'], 200896)
        self.assertEqual(tables['KRvK']['black']['draw'], 22244)
        self.assertEqual(tables['KQvK']['black']['mate'], 364)
        self.assertEqual(tables['KRvK']['black']['mate'], 216)
        self.assertEqual(tables['KPvK']['white']['win'] + tables['KPvK']['black']['lose'], 222564)
        self.assertEqual(tables['KPvK']['white']['draw'] + tables['KPvK']['black']['draw'], 108788)
        for piece in 'BN':
            for side in ('white', 'black'):
                values = tables['K' + piece + 'vK'][side]
                self.assertEqual(values['win'] + values['lose'], 0)
                self.assertEqual(values['draw'], values['valid'])

    def test_bad_counts_times_and_missing_tables_are_rejected(self):
        for mutation in ('counts', 'partition', 'missing', 'duplicate', 'nan', 'identity'):
            rows = copy.deepcopy(self.rows)
            if mutation == 'counts':
                rows[0]['white']['draw'] -= 1
                rows[0]['white']['win'] += 1  # Partition conservée, référence fausse.
            elif mutation == 'partition':
                rows[0]['white']['draw'] -= 1
            elif mutation == 'missing':
                rows.pop()
            elif mutation == 'duplicate':
                rows.append(rows[0])
            elif mutation == 'nan':
                rows[0]['generation_seconds'] = float('nan')
            else:
                rows[0]['piece_color'] = 'white'
            with self.subTest(mutation=mutation), self.assertRaises(ValueError):
                benchmark.validate(rows, self.reference)

    def test_cli_and_svg(self):
        with tempfile.TemporaryDirectory() as directory:
            directory = Path(directory)
            # Le collecteur est testé sans relancer une seconde fois les tables.
            worker = directory / 'worker'
            worker.write_text('#!' + sys.executable + '\nprint(' + repr('\n'.join(json.dumps(r) for r in self.rows)) + ')\n')
            worker.chmod(0o755)
            output, svg = directory / 'tables.json', directory / 'tables.svg'
            subprocess.run([sys.executable, SCRIPT, str(worker), str(output), '--svg', str(svg),
                            '--reference', REFERENCE], check=True, capture_output=True, text=True)
            data = json.loads(output.read_text())
            self.assertEqual(data['metadata']['backend'], 'c68')
            self.assertEqual(len(data['results']), 11)
            root = ET.parse(svg).getroot()
            texts = ' '.join(root.itertext())
            for word in ('C68', 'Trait blanc', 'Trait noir', 'Gagnantes', 'Perdantes', 'Nulles'):
                self.assertIn(word, texts)
            for row in self.rows:
                self.assertIn(row['name'], texts)
                self.assertIn(f"{row['generation_seconds']:.3f} s", texts)
                for side in ('white', 'black'):
                    for key in ('win', 'lose', 'draw'):
                        self.assertIn(f"{row[side][key]:,}".replace(',', ' '), texts)
            rendered = directory / 'rendered.svg'
            subprocess.run([sys.executable, SCRIPT, '--render', str(output), str(rendered),
                            '--reference', REFERENCE], check=True)
            self.assertEqual(svg.read_text(), rendered.read_text())
            worker.write_text('#!' + sys.executable + '\nraise SystemExit(3)\n')
            failed = subprocess.run([sys.executable, SCRIPT, str(worker), str(directory / 'bad.json'),
                                     '--reference', REFERENCE], capture_output=True)
            self.assertNotEqual(failed.returncode, 0)
            self.assertFalse((directory / 'bad.json').exists())


if __name__ == '__main__':
    unittest.main()
