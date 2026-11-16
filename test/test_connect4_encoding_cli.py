"""Encoding selection, native indexing, initial assignment and existing modes."""
import subprocess
import sys

binary = sys.argv[1]
common = ['--width', '3', '--height', '2', '--align', '3', '--gravity']

def run(*args, check=True):
    return subprocess.run([binary, *args], capture_output=True, text=True, check=check, timeout=20)

for encoding in ('bock', 'bock-columns'):
    bad = run('--encoding', encoding, '--implementation', 'c68', check=False)
    assert bad.returncode == 2 and 'nécessite --gravity' in bad.stderr
    assert not bad.stdout
reference = run(*common, '--implementation', 'c68').stdout
assert 'la partie est nulle avec un jeu optimal.' in reference
for backend in ('plain', 'complemented', 'table', 'c', 'c64', 'c65', 'c66', 'c67', 'c68', 'c68-noalloc', 'c68mt'):
    for encoding in ('bock', 'bock-columns'):
        assert run(*common, '--encoding', encoding, '--implementation', backend).stdout == reference, (backend, encoding)
for strategy in ('none', 'transition', 'project', 'filter'):
    for encoding in ('classic', 'bock', 'bock-columns'):
        for copies in ([2, 3] if strategy == 'none' else [3]):
            assert run(*common, '--encoding', encoding, '--implementation', 'c68',
                       '--canonicalization', strategy, '--copies', str(copies)).stdout == reference
for encoding in ('classic', 'bock', 'bock-columns'):
    perft = run(*common, '--encoding', encoding, '--implementation', 'c68', '--perft').stdout
    rows = [line.split()[:2] for line in perft.splitlines() if line.split() and line.split()[0].isdigit()]
    assert rows == [[str(i), str(n)] for i, n in enumerate([1, 3, 9, 21, 33, 30, 18])]
    profile = run(*common, '--encoding', encoding, '--implementation', 'c68', '--profile').stdout
    assert all(phase in profile for phase in ('construction', 'exploration avant négamax', 'négamax'))
