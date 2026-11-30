"""Encoding selection, native indexing, initial assignment and existing modes."""
import re
import subprocess
import sys

binary = sys.argv[1]
common = ['--width', '3', '--height', '2', '--align', '3', '--gravity']

def run(*args, check=True):
    return subprocess.run([binary, *args], capture_output=True, text=True, check=check, timeout=20)

def signature(stdout):
    rows = [tuple(map(int, line.split())) for line in stdout.splitlines()
            if re.fullmatch(r'\s*\d+(?:\s+\d+){4}\s*', line)]
    assert rows
    totals = next(line for line in stdout.splitlines() if line.startswith('NEGAMAX '))
    winner = next(line for line in stdout.splitlines() if line.startswith('Résultat depuis'))
    return rows, totals, winner

for encoding in ('bock', 'bock-columns'):
    bad = run('--encoding', encoding, '--implementation', 'c68', check=False)
    assert bad.returncode == 2 and 'nécessite --gravity' in bad.stderr
    assert not bad.stdout
reference_output = run(*common, '--implementation', 'c68').stdout
reference = signature(reference_output)
assert 'la partie est nulle avec un jeu optimal.' in reference_output
for backend in ('plain', 'complemented', 'table', 'c', 'c64', 'c65', 'c66', 'c67', 'c68', 'c68-noalloc', 'c68mt'):
    for encoding in ('bock', 'bock-columns'):
        for tables in ([], ['--col-tables']):
            assert signature(run(*common, '--encoding', encoding, '--implementation', backend, *tables).stdout) == reference, (backend, encoding, tables)
for strategy in ('none', 'transition', 'project', 'filter'):
    for encoding in ('classic', 'bock', 'bock-columns'):
        for copies in ([2, 3] if strategy == 'none' else [3]):
            for tables in ([], ['--col-tables']):
                assert signature(run(*common, '--encoding', encoding, '--implementation', 'c68',
                           '--canonicalization', strategy, '--copies', str(copies), *tables).stdout) == reference
# Classic retains floating-piece rules and all spatial symmetries.
for backend in ('table', 'c68', 'c68mt'):
    args = ['--width', '2', '--height', '2', '--align', '2', '--implementation', backend]
    baseline = signature(run(*args).stdout)
    for strategy in ('none', 'transition', 'project', 'filter'):
        assert signature(run(*args, '--col-tables', '--canonicalization', strategy).stdout) == baseline
for encoding in ('classic', 'bock', 'bock-columns'):
    for tables in ([], ['--col-tables']):
        perft = run(*common, '--encoding', encoding, '--implementation', 'c68', '--perft', *tables).stdout
        rows = [line.split()[:2] for line in perft.splitlines() if line.split() and line.split()[0].isdigit()]
        assert rows == [[str(i), str(n)] for i, n in enumerate([1, 3, 9, 21, 33, 30, 18])]
        profile = run(*common, '--encoding', encoding, '--implementation', 'c68', '--profile', *tables).stdout
        assert all(phase in profile for phase in ('construction', 'exploration avant négamax', 'négamax'))

# Diagnostics describe the actual partition; only solution sets are merged.
partitioned = run(*common, '--implementation', 'c68mt', '--encoding', 'bock-columns', '--col-tables').stdout
assert '3 relations, une par colonne' in partitioned
assert len(re.findall(r'^  Colonne \d+ : \d+ transitions ; \d+ nœuds$', partitioned, re.M)) == 3
assert '(état courant vers suivant)' not in partitioned
assert len(re.findall(r'^Nœuds du pli \d+ :', partitioned, re.M)) == 7
assert 'Nœuds NEGAMAX' in partitioned
assert 'Temps par opération ROBDD' in partitioned
for operation in ('AND', 'OR', 'AndExistsFlip', 'count', 'count_nodes'):
    assert re.search(r'^\s*'+operation+r'\s+\d+\s+\d+\.\d+\s+\d+\.\d+%', partitioned, re.M)
