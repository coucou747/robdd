import subprocess
import sys
import unittest

CLI=sys.argv[1]
sys.argv=sys.argv[:1]


class CliTest(unittest.TestCase):
    def run_cli(self, *arguments):
        return subprocess.run([CLI, *arguments], capture_output=True, text=True, timeout=600)

    def test_legacy_rook_arguments_and_one_ply_mate(self):
        result=self.run_cli('--white-king','c7','--black-king','a8','--rook','b1','--turn','white')
        self.assertEqual(result.returncode,0,result.stderr)
        self.assertIn('mat forcé en 1 demi-coups, victoire des Blancs',result.stdout)
        self.assertIn('Tour blanche b1-a1',result.stdout)
        line=result.stdout.split('Ligne principale :\n')[1].splitlines()
        self.assertEqual(len(line),1)

    def test_black_promotion_and_optimal_line(self):
        result=self.run_cli('--white-king','a1','--black-king','c3','--black-pawn','c2','--turn','black')
        self.assertEqual(result.returncode,0,result.stderr)
        self.assertIn('victoire des Noirs',result.stdout)
        line=result.stdout.split('Ligne principale :\n')[1].splitlines()
        self.assertTrue(any('=Dame' in move or '=Tour' in move for move in line))
        heading=next(line for line in result.stdout.splitlines() if line.startswith('Résultat :'))
        plies=int(heading.split('en ')[1].split()[0])
        self.assertEqual(len(line),plies)
        self.assertNotIn('Répétition',result.stdout)

    def test_bare_kings_and_invalid_inputs(self):
        result=self.run_cli('--white-king','a1','--black-king','h8','--turn','white')
        self.assertEqual(result.returncode,0,result.stderr)
        self.assertIn('partie nulle',result.stdout)
        self.assertIn('Meilleurs coups :\n  aucun',result.stdout)
        for extra in (['--queen','h8'],['--rook','a2','--rook','a2'],['--pawn','b8'],
                      ['--en-passant','f6'],['--knight','z9']):
            with self.subTest(extra=extra):
                result=self.run_cli('--white-king','a1','--black-king','h8','--turn','white',*extra)
                self.assertEqual(result.returncode,2)
                self.assertNotIn('Résultat :',result.stdout)


if __name__=='__main__':
    unittest.main()
