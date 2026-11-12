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

    def test_two_piece_worker_and_invalid_arguments(self):
        worker = str(Path(WORKER).resolve())
        result = subprocess.run([worker, '--max-pieces', '2'], check=True,
                                capture_output=True, text=True, timeout=30)
        rows = [json.loads(line) for line in result.stdout.splitlines()]
        benchmark.validate(rows, self.reference, 2)
        self.assertEqual([r['name'] for r in rows], ['KvK'])
        for invalid in ('1', '21', 'x'):
            result = subprocess.run([worker, '--max-pieces', invalid], capture_output=True)
            self.assertNotEqual(result.returncode, 0)

    def test_canonical_capacity_and_copy_validation(self):
        worker = str(Path(WORKER).resolve())
        for flags in (['--max-pieces','14','--canonicalization','transition'],
                      ['--max-pieces','2','--canonicalization','filter','--copies','2'],
                      ['--max-pieces','2','--copies','4']):
            result = subprocess.run([worker,*flags],capture_output=True,text=True,timeout=10)
            self.assertEqual(result.returncode,2,result.stderr)

    def test_four_piece_collector_and_validation(self):
        existing = {r['name']: r for r in self.rows}
        rows = []
        for name in sorted(benchmark.expected_materials(4)):
            if name in existing:
                rows.append(existing[name])
            else:
                # Fixtures for the collector, not externally verified chess counts.
                counts = dict(valid=10, win=0, lose=0, draw=10, mate=0, stalemate=0)
                rows.append(dict(name=name, piece='multiple', piece_color='mixed',
                                 generation_seconds=0.01, count_seconds=0.001,
                                 iterations=1, white=counts.copy(), black=counts.copy()))
        self.assertEqual(len(rows), 66)
        self.assertIn('KBBvK', {r['name'] for r in rows})
        self.assertIn('KBvKQ', {r['name'] for r in rows})
        benchmark.validate(rows, self.reference, 4)
        bad = copy.deepcopy(rows)
        next(r for r in bad if r['name'] == 'KBvKQ')['white']['valid'] += 1
        with self.assertRaises(ValueError):
            benchmark.validate(bad, self.reference, 4)
        with self.assertRaises(ValueError):
            benchmark.validate(rows[:-1], self.reference, 4)
        with tempfile.TemporaryDirectory() as directory:
            directory = Path(directory)
            worker = directory / 'worker'
            worker.write_text('#!' + sys.executable + '\nimport sys\n'
                              'assert sys.argv[1:] == ["--max-pieces", "4", "--variable-order", "interleaved"]\n'
                              'print(' + repr('\n'.join(json.dumps(r) for r in rows)) + ')\n')
            worker.chmod(0o755)
            output, svg = directory / 'tables.json', directory / 'tables.svg'
            subprocess.run([sys.executable, SCRIPT, str(worker), str(output),
                            '--max-pieces', '4', '--reference', REFERENCE], check=True)
            data = json.loads(output.read_text())
            self.assertEqual(data['metadata']['max_pieces'], 4)
            self.assertEqual(len(data['results']), 66)
            self.assertIn('4 pièces', ' '.join(ET.parse(svg).getroot().itertext()))
            rendered = directory / 'rendered.svg'
            subprocess.run([sys.executable, SCRIPT, '--render', str(output), str(rendered),
                            '--reference', REFERENCE], check=True)
            self.assertEqual(svg.read_text(), rendered.read_text())

    def test_separated_order_option(self):
        with tempfile.TemporaryDirectory() as directory:
            directory = Path(directory)
            worker = directory / 'worker'
            worker.write_text('#!' + sys.executable + '\nimport sys\n'
                              'assert sys.argv[1:] == ["--max-pieces", "3", "--variable-order", "separated"]\n'
                              'print(' + repr('\n'.join(json.dumps(r) for r in self.rows)) + ')\n')
            worker.chmod(0o755)
            output = directory / 'separated.json'
            subprocess.run([sys.executable, SCRIPT, str(worker), str(output),
                            '--variable-order', 'separated', '--reference', REFERENCE], check=True)
            data = json.loads(output.read_text())
            self.assertEqual(data['metadata']['variable_order'], 'separated')
            self.assertIn('copies séparées', output.with_suffix('.svg').read_text())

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
