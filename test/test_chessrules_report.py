"""Short CLI/report check, including agreement between C68 and C68MT."""
import pathlib
import re
import subprocess
import sys
import tempfile

exe = str(pathlib.Path(sys.argv[1]).resolve())
representative = '--representative' in sys.argv[2:]
selected = ['MIN-01', 'MIN-02']
if representative:
    selected += ['KPK-01', 'KPK-02', 'KPK-06', 'KPK-09', 'KPK-M05', 'KQK-01', 'KRK-01']
listed = subprocess.check_output([exe, '--list-rules'], text=True)
assert len(listed.splitlines()) == 33
assert 'KPK-M05' in listed and 'KRKB-01' in listed
with tempfile.TemporaryDirectory() as directory:
    counts = []
    for backend in [None, 'c68', 'c68mt']:
        output = pathlib.Path(directory) / f'{backend}.md'
        run = subprocess.run([exe, *[arg for rule in selected for arg in ['--rule', rule]],
                              *(['--implementation', backend] if backend else []), '--workers', '2',
                              '--output', str(output)], capture_output=True, text=True)
        assert run.returncode == 0, run.stderr
        report = output.read_text()
        assert f'Paramètres : `{backend or "c68mt"}`, workers=2, segments=256, canonisation=none.' in report
        assert '| Matériel | W/D/L (s) | DTM (s) | Cumul (s) |' in report
        assert '| Règle | Couleur | Trait | Domaine | Statut | Vérification (s) | Détail |' in report
        rows = re.findall(r'^\| ([A-Z0-9-]+) \| (Blancs|Noirs) \| (Blancs|Noirs) \| (\d+) \| (valide|contre-exemple) \| ([\d.]+) \|', report, re.M)
        assert len(rows) == (30 if representative else 8)
        assert all(int(row[3]) > 0 and float(row[5]) >= 0 for row in rows)
        assert 'en attente' not in report and 'Erreur technique' not in report
        if representative:
            for plies in [19, 20, 31, 32]:
                assert f'Maximum exhaustif : {plies} demi-coups' in report
            blocks = re.findall(r'```chess\n([^`\n]+)\n```', report)
            assert blocks
            for fen in blocks:
                assert len(fen.split()) == 6 and fen.endswith(' - - 0 1')
                assert len(fen.split()[0].split('/')) == 8
            assert 'Destination du même coup' in report
        assert not output.with_suffix('.md.tmp').exists()
        counts.append([row[:5] for row in rows])
    assert counts[0] == counts[1] == counts[2]
    invalid = subprocess.run([exe, '--rule', 'unknown'], capture_output=True)
    assert invalid.returncode == 2
print('CLI, atomic report and backend agreement passed')
