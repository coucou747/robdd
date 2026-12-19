#!/usr/bin/env python3
"""Six sequential runs; invoke only after release compilation and verification.

Usage: python3 bench/connect4_symbolic_benchmark.py BINARY RSS_MONITOR OUTPUT_PREFIX
No builds, warmups or repetitions are performed by this script.
"""
import datetime
import hashlib
import html
import json
import os
from pathlib import Path
import platform
import subprocess
import sys
import tempfile

METHODS = ('rename', 'swap', 'alternating')
PHASES = ('construction', 'exploration', 'negamax', 'normalisation', 'validation', 'diagnostics')
COLORS = ('#64748b', '#2563eb', '#16a34a', '#f59e0b', '#9333ea', '#e11d48')


def parse(stdout):
    phases = [json.loads(line.split(' ', 1)[1]) for line in stdout.splitlines()
              if line.startswith('SYMBOLIC_PHASE ')]
    solutions = [json.loads(line.split(' ', 1)[1]) for line in stdout.splitlines()
                 if line.startswith('SYMBOLIC_RESULT ')]
    return phases, solutions[-1] if solutions else None


def signature(solution):
    return {'layers': sorted((r['ply'], r['counts']) for r in solution['layers']),
            'negamax': solution['negamax'], 'initial': solution['initial']}


def save(data, prefix):
    complete = [r for r in data['results'] if r['status'] == 'ok']
    reference = signature(complete[0]['solution']) if complete else None
    for r in complete:
        r['matches_reference'] = signature(r['solution']) == reference
    data['verification'] = {
        'expected_runs': 6, 'complete_runs': len(complete),
        'all_runs_complete': len(complete) == 6,
        'complete_results_equal': all(r['matches_reference'] for r in complete) if complete else None,
        'comparison': 'every layer count row, three negamax totals, initial result',
    }
    prefix.with_suffix('.json').write_text(json.dumps(data, ensure_ascii=False, indent=2)+'\n')
    def fmt(value):
        return '—' if value is None else f'{value:.3f}'
    lines = ['# Puissance 4 : méthodes symboliques', '',
             f'![Temps par phase]({prefix.with_suffix(".svg").name})', '',
             '5×4, alignement 4, gravité, `bock-columns`, C68MT, deux copies, aucune canonisation. '
             'Quatre workers, 256 segments, CPU 8–11, budget natif 2 Gio, plafond virtuel 4 Gio, '
             'délai mural de 90 s par processus. Une seule mesure par configuration, sans échauffement.', '',
             'Dans le graphique, **« mono » et « colonnes »** indiquent comment sont regroupés les coups légaux dans les relations de transition. Une relation de transition décrit les couples de plateaux « avant un coup / après ce coup » autorisés pour un joueur.\n\n- **Mono** signifie *monolithique* : une seule relation ROBDD par joueur regroupe les coups possibles dans toutes les colonnes. Cela correspond à l’absence de `--col-tables`, donc à `False` dans la colonne « Colonnes » du tableau.\n- **Colonnes** signifie que `--col-tables` est activé : une relation ROBDD par colonne et par joueur décrit les coups joués dans cette colonne. Sur ce plateau de largeur 5, cela donne cinq relations par joueur. Chaque relation décrit le plateau entier, y compris les cases qui restent inchangées. Le solveur calcule les successeurs ou les prédécesseurs avec chaque relation séparément, élimine les variables devenues inutiles, puis réunit les ensembles obtenus par un OU. Ce mode correspond à `True` dans le tableau.\n\nCe choix est indépendant de l’encodage `bock-columns`, qui fixe l’ordre des variables du plateau et reste identique dans les six mesures.', '',
             'Les **copies 0 et 1** sont deux jeux de variables ROBDD permettant de décrire deux plateaux dans une même relation de transition : le plateau avant un coup et le plateau après ce coup. Elles ne désignent pas les deux joueurs. Un même plateau peut être représenté avec l’un ou l’autre jeu de variables.\n\nLes trois méthodes diffèrent par la façon de gérer ces variables pendant les calculs :\n\n- **`rename`** : chaque couche de positions est stockée avec les variables de la copie 0. Pour calculer les successeurs ou les prédécesseurs, le solveur transfère temporairement un ensemble d’une copie à l’autre en renommant ses variables. Ce renommage préserve l’ordre relatif des variables présentes dans l’ensemble ; c’est le sens de « renommage ordonné ».\n- **`swap`** : les couches restent également en copie 0 et les transferts ont lieu aux mêmes endroits que dans `rename`. La primitive utilisée échange simultanément chaque variable de la copie 0 avec sa correspondante de la copie 1 : indices `0↔1`, `2↔3`, etc. Sur un ensemble qui utilise une seule copie, cet échange réalise le transfert voulu.\n- **`alternating`** : le solveur laisse les positions dans la copie produite par le calcul : copie 0 au pli 0, copie 1 au pli 1, copie 0 au pli 2, etc. Un pli correspond à un coup joué. Il prépare les deux orientations des relations de transition avant l’exploration, puis choisit celle qui convient à chaque pli. L’exploration et le négamax n’ont ainsi aucun transfert de variables à effectuer. À la fin, une phase de normalisation ramène les résultats en copie 0 pour leur restitution.\n\nPour `alternating`, préparer une relation avec les copies échangées signifie, par exemple, passer de « avant le coup en copie 1, après le coup en copie 0 » à « avant le coup en copie 0, après le coup en copie 1 ». Le coup légal représenté et le joueur qui le joue restent identiques. Le terme « transition inverse » désigne ici cet échange des copies ; il ne signifie pas que l’on annule un coup.', '',
             'La fusion des résultats par colonne utilise maintenant `disj` : après un `AndExists` par colonne, le solveur réunit tous les résultats en un seul appel à `multi_and` sur leurs compléments (loi de De Morgan), puis complémente le résultat. Il n’effectue plus un pli de OU binaires. La [campagne précédente avec fusion successive](connect4_symbolic_before_multi_and/connect4_symbolic.md) est conservée séparément ; les chiffres ci-dessous proviennent de la nouvelle campagne.', '',
             '| Méthode | Colonnes | Statut | Construction | Exploration | Négamax | Moteur¹ | Normalisation | Validation | Diagnostics | Processus | CPU cumulé | RSS Mio |',
             '|---|---|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|']
    for r in data['results']:
        phase = {p['phase']: p['wall_seconds'] for p in r['phases']}
        engine = sum(phase[p] for p in ('exploration', 'negamax')) if all(p in phase for p in ('exploration', 'negamax')) else None
        r['engine_seconds'] = engine
        lines.append('| '+ ' | '.join([r['method'], str(r['col_tables']), r['status'],
            *(fmt(phase.get(p)) for p in PHASES[:3]), fmt(engine),
            *(fmt(phase.get(p)) for p in PHASES[3:]), fmt(r['elapsed_seconds']),
            fmt(r['cpu_seconds']), f"{r['peak_rss_kib']/1024:.1f}"])+' |')
    lines += ['', 'Durées en secondes. ¹ Moteur = exploration + négamax. Construction inclut la préparation '
              'des relations échangées ; la normalisation restitue les ensembles en copie 0. '
              'Validation et diagnostics sont exécutés après les phases moteur. Aucun comptage de '
              'possibilités, `count_nodes` ou affichage intermédiaire ne figure dans ces phases.', '',
              f"Vérification : {len(complete)}/6 exécutions complètes. " +
              ('Toutes les lignes de couches, totaux négamax et résultats initiaux concordent.'
               if complete and data['verification']['complete_results_equal'] else
               'DIVERGENCE entre résultats complets.' if complete else 'Aucun résultat complet à comparer.'), '']
    for partition in (False, True):
        group = [r for r in complete if r['col_tables'] == partition]
        baseline = next((r for r in group if r['method'] == 'rename'), None)
        if baseline:
            for r in group:
                if r is baseline:
                    continue
                gain = baseline['engine_seconds']/r['engine_seconds']
                base_full = sum(p['wall_seconds'] for p in baseline['phases'])
                full = sum(p['wall_seconds'] for p in r['phases'])
                lines += [f"Avec col_tables={partition}, `{r['method']}` : rapport des temps moteur rename/méthode "
                          f"{gain:.3f}× ; temps des six phases {full:.3f} s contre {base_full:.3f} s pour rename.", '']
    lines += ['Une mesure unique ne permet aucune conclusion statistique sur les faibles écarts. '
              'Toute exécution incomplète est signalée et exclue des rapports de temps.', '',
              f'Les appels et temps ROBDD par phase, commandes, limites, version de compilation et sorties brutes '
              f'sont conservés dans le [JSON]({prefix.with_suffix(".json").name}).', '',
              f"Compilation : `{data['metadata']['build_command']}` ; SHA-256 du binaire : "
              f"`{data['metadata']['binary_sha256']}`.", '',
              f"Date UTC : {data['metadata']['date_utc']}. Temps, CPU cumulé et pic RSS : wait4 via rss_monitor.", '',
              '[Journal de vérification préalable](connect4_symbolic_verification.log) : compilation release, '
              'comparaison avec l’oracle, tests du solveur et contrôle des appels de fusion groupée. '
              'Le journal de la campagne précédente conserve les vérifications natives et les deux '
              'échecs préexistants des tests d’échecs.']
    max_time = max([sum(p['wall_seconds'] for p in r['phases']) for r in data['results']]+[1])
    svg = ['<svg xmlns="http://www.w3.org/2000/svg" width="1060" height="400" viewBox="0 0 1060 400">',
           '<rect width="1060" height="400" fill="white"/><g font-family="sans-serif" fill="#172033">',
           '<text x="20" y="30" font-size="20">5×4 · bock-columns · fusion multi_and · temps par phase (s)</text>']
    for i, (phase, color) in enumerate(zip(PHASES, COLORS)):
        x = 20+i*170
        svg += [f'<rect x="{x}" y="48" width="12" height="12" fill="{color}"/>',
                f'<text x="{x+17}" y="59" font-size="12">{phase}</text>']
    for i, r in enumerate(data['results']):
        y = 98+i*45
        svg += [f'<text x="20" y="{y+16}" font-size="14">{html.escape(r["method"])} · {"colonnes" if r["col_tables"] else "mono"}</text>']
        x = 210
        phase = {p['phase']: p['wall_seconds'] for p in r['phases']}
        for name, color in zip(PHASES, COLORS):
            width = 620*phase.get(name, 0)/max_time
            svg += [f'<rect x="{x:.2f}" y="{y}" width="{width:.2f}" height="24" fill="{color}"><title>{name}: {phase.get(name,0):.6f} s</title></rect>']
            x += width
        svg += [f'<text x="850" y="{y+16}" font-size="12">{r["elapsed_seconds"]:.3f} s · {r["status"]}</text>']
    svg += ['<text x="20" y="390" font-size="12">Une mesure par configuration ; le temps processus inclut le démarrage et la restitution.</text></g></svg>']
    svg_text='\n'.join(svg)+'\n'
    prefix.with_suffix('.svg').write_text(svg_text)
    # A content-based filename prevents an older preview image being reused
    # when a new campaign updates the report at the same document path.
    image_name=f'{prefix.name}-{hashlib.sha256(svg_text.encode()).hexdigest()[:12]}.svg'
    prefix.with_name(image_name).write_text(svg_text)
    markdown='\n'.join(lines)+'\n'
    markdown=markdown.replace(f']({prefix.with_suffix(".svg").name})', f']({image_name})', 1)
    prefix.with_suffix('.md').write_text(markdown)
    # Save again after derived engine figures have been recorded.
    prefix.with_suffix('.json').write_text(json.dumps(data, ensure_ascii=False, indent=2)+'\n')


def main():
    binary, monitor, prefix = (Path(x).resolve() for x in sys.argv[1:4])
    if not set(range(8, 12)) <= os.sched_getaffinity(0):
        raise SystemExit('CPU 8–11 indisponibles')
    data = {'metadata': {
        'date_utc': datetime.datetime.now(datetime.timezone.utc).isoformat(),
        'platform': platform.platform(),
        'ocaml': subprocess.check_output(['ocamlc', '-version'], text=True).strip(),
        'git_head': subprocess.check_output(['git', 'rev-parse', 'HEAD'], text=True).strip(),
        'git_diff': subprocess.check_output(['git', 'diff'], text=True),
        'build_command': 'dune build --profile release -j 1 bin/main.exe bench/rss_monitor.exe test/test_connect4_encoding.exe test/test_solver.exe test/test_swap_adjacent.exe',
        'dune': subprocess.check_output(['dune', '--version'], text=True).strip(),
        'cc': subprocess.check_output(['cc', '--version'], text=True).splitlines()[0],
        'source_sha256': {str(p): hashlib.sha256(p.read_bytes()).hexdigest()
                          for root in ('lib', 'bin') for p in sorted(Path(root).rglob('*'))
                          if p.suffix in ('.ml', '.mli', '.c', '.h', '.inc')},
        'binary_sha256': hashlib.sha256(binary.read_bytes()).hexdigest()},
        'configuration': {'methods': METHODS, 'col_tables': [False, True], 'width': 5,
            'height': 4, 'align': 4, 'gravity': True, 'encoding': 'bock-columns', 'backend': 'c68mt',
            'copies': 2, 'canonicalization': 'none', 'workers': 4, 'segments': 256,
            'cpus': [8,9,10,11], 'timeout_seconds': 90, 'native_memory_bytes': 2**31,
            'virtual_memory_bytes': 2**32, 'runs_per_configuration': 1, 'warmups': 0},
        'results': []}
    env = {**os.environ, 'ROBDD_C68MT_MEMORY_LIMIT': str(2**31)}
    for col_tables in (False, True):
        for method in METHODS:
            args = ['taskset', '-c', '8-11', str(binary), '--width', '5', '--height', '4',
                    '--align', '4', '--gravity', '--encoding', 'bock-columns', '--implementation', 'c68mt',
                    '--copies', '2', '--canonicalization', 'none', '--workers', '4', '--segments', '256',
                    '--symbolic-method', method, '--symbolic-benchmark'] + (['--col-tables'] if col_tables else [])
            print(f'Mesure {method}, col_tables={col_tables}', flush=True)
            with tempfile.TemporaryFile() as out, tempfile.TemporaryFile() as err:
                measurement = subprocess.run([str(monitor), '--exec-cpu', '90', str(2**32),
                    str(out.fileno()), str(err.fileno()), *args], pass_fds=(out.fileno(), err.fileno()),
                    capture_output=True, text=True, env=env, check=True)
                code, timeout, rss, wall, cpu = measurement.stdout.split()
                out.seek(0); stdout = out.read().decode(errors='replace')
                err.seek(0); stderr = err.read().decode(errors='replace')
            phases, solution = parse(stdout)
            status = ('timeout' if int(timeout) else 'error' if int(code) else 'ok'
                      if solution and len(solution['layers']) == 21 and len(phases) == 6 else 'incomplete')
            data['results'].append({'method': method, 'col_tables': col_tables, 'status': status,
                'exit_code': int(code), 'elapsed_seconds': float(wall), 'cpu_seconds': float(cpu),
                'peak_rss_kib': int(rss), 'command': args, 'phases': phases, 'solution': solution,
                'stdout': stdout, 'stderr': stderr})
            save(data, prefix)
            print(f'  {status}, {wall} s ; rapport sauvegardé', flush=True)


if __name__ == '__main__':
    main()
