#!/usr/bin/env python3
"""Six sequential bounded runs, no warmup/repetition. Finish builds/tests first.

Persist all artifacts after each run.
"""
import datetime
import html
import json
import os
from pathlib import Path
import platform
import re
import subprocess
import sys
import tempfile
import time


CPUS = (8, 9, 10, 11)
ENCODINGS = ('classic', 'bock', 'bock-columns')
BACKENDS = ('c68', 'c68mt')


def cpu_snapshot():
    ticks = os.sysconf('SC_CLK_TCK')
    result = {}
    for line in Path('/proc/stat').read_text().splitlines():
        fields = line.split()
        if fields and fields[0] in {f'cpu{cpu}' for cpu in CPUS}:
            # guest/guest_nice are already included in user/nice.
            values = list(map(int, fields[1:9]))
            result[fields[0]] = {
                'total_seconds': sum(values) / ticks,
                'busy_seconds': (sum(values) - values[3] - values[4]) / ticks,
                'steal_seconds': values[7] / ticks,
            }
    return result


def cpu_delta(before, after):
    return {cpu: {name: after[cpu][name] - value for name, value in counters.items()}
            for cpu, counters in before.items()}


def parse(stdout):
    rows = [list(map(int, match.groups())) for match in re.finditer(
        r'^\s*(\d+)\s+(\d+)\s+(\d+)\s+(\d+)\s+(\d+)\s*$', stdout, re.M)]
    totals = re.search(r'NEGAMAX.*won:\s*(\d+) lost:\s*(\d+) draw:\s*(\d+)', stdout)
    winner = next((line for line in stdout.splitlines() if line.startswith('Résultat depuis')), None)
    return {'layers': rows, 'negamax': list(map(int, totals.groups())) if totals else None,
            'initial_result': winner}


def save(data, prefix):
    complete = [r for r in data['results'] if r['status'] == 'ok']
    reference = complete[0]['solution'] if complete else None
    expected_runs = len(data['configuration'].get('encodings', ('classic', 'bock'))) * len(
        data['configuration'].get('backends', BACKENDS))
    data['verification'] = {
        'expected_runs': expected_runs,
        'complete_runs': len(complete),
        'all_runs_complete': len(complete) == expected_runs,
        'complete_results_equal': all(r['solution'] == reference for r in complete) if complete else None,
        'comparison': 'every layer row, all three negamax totals, and initial result',
    }
    prefix.with_suffix('.json').write_text(json.dumps(data, ensure_ascii=False, indent=2)+'\n')
    lines = ['# Puissance 4 : Classic, Böck Morton et Böck par colonnes', '',
             f'![Comparaison de Classic, Böck Morton et Böck par colonnes]({prefix.with_suffix(".svg").name})', '',
             '5×4, alignement 4, gravité. Une exécution par configuration, sans échauffement.', '',
             '`classic` utilise deux bits par case et l’ordre Morton ; `bock` utilise un bit par case '
             'et un bit supplémentaire par colonne, avec l’ordre Morton ; `bock-columns` utilise les '
             'mêmes bits que `bock`, ordonnés par colonne, puis par hauteur, sentinelle comprise.', '',
             'Deux copies entrelacées, aucune canonisation ; 256 segments pour C68MT, '
             'quatre workers. C68 est séquentiel et ne possède pas de réglage de segmentation. '
             'Chaque commande reçoit `--segments 256`. Affinité CPU 8–11, budget natif 2 Gio, '
             'plafond virtuel 4 Gio, délai mural 90 s par processus.', '',
             '| Encodage | Backend | Variables état / total | Statut | Temps (s) | CPU cumulé (s) | Pic RSS (Mio) |',
             '|---|---|---:|---|---:|---:|---:|']
    for r in data['results']:
        lines.append(f"| {r['encoding']} | {r['backend']} | {r['state_variables']} / {r['variables']} | "
                     f"{r['status']} | {r['elapsed_seconds']:.3f} | {r['cpu_seconds']:.3f} | {r['peak_rss_kib']/1024:.1f} |")
    lines += ['', f"Vérification : {len(complete)} exécutions complètes sur {expected_runs}. "
              + ('Toutes les lignes de couches, les trois totaux négamax et le résultat initial sont identiques.'
                 if complete and data['verification']['complete_results_equal'] else
                 'Des différences de résultats sont présentes.' if complete else
                 'Aucun résultat complet à comparer.'), '',
              'Les sorties complètes, les erreurs, les commandes et les compteurs CPU sont conservés '
              f'dans le [JSON]({prefix.with_suffix(".json").name}). '
              'Une mesure unique ne permet aucune conclusion statistique sur les écarts faibles.', '']
    if len(complete) != expected_runs:
        lines += ['Les exécutions incomplètes ne permettent pas de comparer leurs résultats finaux.', '']
    if reference:
        lines += ['Totaux négamax W/D/L (premier joueur, positions non terminales) : '
                  f"{reference['negamax'][0]} / {reference['negamax'][2]} / {reference['negamax'][1]}.",
                  '', reference['initial_result'], '',
                  '| Pli | Non terminales | Gagnées dernier coup | Gagnées adversaire | Nulles |',
                  '|---:|---:|---:|---:|---:|']
        lines += ['| '+' | '.join(map(str, row))+' |' for row in reference['layers']]
    if data['metadata'].get('background_activity'):
        lines += ['', 'Limite de mesure : '+data['metadata']['background_activity']]
    if data['metadata'].get('campaign_conditions'):
        lines += ['', 'Conditions de campagne : '+data['metadata']['campaign_conditions']]
    if data['metadata'].get('supersedes'):
        lines += ['', '[Campagne précédente, conservée pour traçabilité]('
                  + data['metadata']['supersedes'] + ').']
    baseline = data['metadata'].get('idle_cpu_sample')
    if baseline:
        lines += ['', 'Activité des CPU 8–11 avant la campagne (observation de deux secondes, '
                  'sans calcul du solveur) : '+', '.join(
                      f'{cpu} : {100 * counters["busy_seconds"] / counters["total_seconds"]:.1f} %'
                      for cpu, counters in baseline.items() if counters['total_seconds'] > 0)+'. '
                  'Les compteurs CPU par exécution figurent dans le JSON. '
                  'Cette observation ne garantit pas une machine exclusivement réservée.']
    lines += ['', f"Machine : {data['metadata']['platform']}. CPU : {data['metadata']['cpu']}.",
              f"Date UTC : {data['metadata']['date_utc']}. Temps et RSS : wait4 via rss_monitor."]
    prefix.with_suffix('.md').write_text('\n'.join(lines)+'\n')
    svg_height = 140 + 65 * len(data['results'])
    svg = [f'<svg xmlns="http://www.w3.org/2000/svg" width="1000" height="{svg_height}" viewBox="0 0 1000 {svg_height}">',
           f'<rect width="1000" height="{svg_height}" fill="#fff"/>',
           '<g font-family="sans-serif" fill="#172033">',
           '<text x="24" y="30" font-size="20">Puissance 4 · 5×4 · gravité · alignement 4</text>',
           '<text x="24" y="55" font-size="13">Une mesure par configuration · plafond 90 s · barres : temps mural</text>']
    for i, r in enumerate(data['results']):
        y = 90+i*65
        svg += [f'<text x="24" y="{y}" font-size="14">{html.escape(r["encoding"]+" / "+r["backend"])}</text>',
                f'<rect x="250" y="{y-16}" width="{500*min(r["elapsed_seconds"],90)/90:.2f}" height="24" fill="{"#2563eb" if r["status"]=="ok" else "#c2410c"}"/>',
                f'<text x="770" y="{y}" font-size="13">{r["elapsed_seconds"]:.2f} s · {r["status"]}</text>',
                f'<text x="250" y="{y+26}" font-size="12">CPU {r["cpu_seconds"]:.2f} s · RSS {r["peak_rss_kib"]/1024:.1f} Mio · {r["variables"]} variables</text>']
    svg += [f'<text x="24" y="{svg_height-20}" font-size="12">Les écarts faibles exigent plusieurs mesures pour conclure.</text>', '</g></svg>']
    prefix.with_suffix('.svg').write_text('\n'.join(svg)+'\n')


def main():
    binary, monitor, output = map(lambda x: Path(x).resolve(), sys.argv[1:4])
    if not set(range(8, 12)) <= os.sched_getaffinity(0):
        raise SystemExit('CPU 8–11 indisponibles')
    data = {'metadata': {'date_utc': datetime.datetime.now(datetime.timezone.utc).isoformat(),
                         'platform': platform.platform(),
                         'cpu': next((x.split(':',1)[1].strip() for x in Path('/proc/cpuinfo').read_text().splitlines() if x.startswith('model name')), ''),
                         'ocaml': subprocess.check_output(['ocamlc', '-version'], text=True).strip()},
            'configuration': {'width': 5, 'height': 4, 'aligned': 4, 'gravity': True,
                              'copies': 2, 'canonicalization': 'none', 'workers': 4,
                              'segments': 256, 'cpus': [8,9,10,11], 'timeout_seconds': 90,
                              'native_memory_bytes': 2**31, 'virtual_memory_bytes': 2**32,
                              'encodings': ENCODINGS, 'backends': BACKENDS,
                              'runs_per_configuration': 1, 'warmups': 0}, 'results': []}
    # Observe the machine at rest; this does not run or warm up the solver.
    idle_before = cpu_snapshot()
    time.sleep(2)
    data['metadata']['idle_cpu_sample'] = cpu_delta(idle_before, cpu_snapshot())
    data['metadata']['load_average_before'] = os.getloadavg()
    env = {**os.environ, 'ROBDD_C68_MEMORY_LIMIT': str(2**31), 'ROBDD_C68MT_MEMORY_LIMIT': str(2**31)}
    for backend in BACKENDS:
        for encoding in ENCODINGS:
            args = ['taskset', '-c', '8-11', str(binary), '--width', '5', '--height', '4',
                    '--align', '4', '--gravity', '--encoding', encoding, '--implementation', backend,
                    '--copies', '2', '--canonicalization', 'none', '--workers', '4', '--segments', '256']
            print(f'Mesure {backend}/{encoding}', flush=True)
            cpu_before = cpu_snapshot()
            with tempfile.TemporaryFile() as out, tempfile.TemporaryFile() as err:
                measurement = subprocess.run([str(monitor), '--exec-cpu', '90', str(2**32),
                                              str(out.fileno()), str(err.fileno()), *args],
                                             pass_fds=(out.fileno(), err.fileno()), capture_output=True, text=True, env=env, check=True)
                code, timeout, rss, wall, cpu = measurement.stdout.split()
                out.seek(0); stdout = out.read().decode(errors='replace')
                err.seek(0); stderr = err.read().decode(errors='replace')
            solution = parse(stdout)
            status = 'timeout' if int(timeout) else 'error' if int(code) else 'ok' if solution['initial_result'] and len(solution['layers']) == 21 and solution['negamax'] else 'incomplete'
            result = {'backend': backend, 'encoding': encoding, 'status': status, 'exit_code': int(code),
                      'elapsed_seconds': float(wall), 'cpu_seconds': float(cpu), 'peak_rss_kib': int(rss),
                      'state_variables': 40 if encoding=='classic' else 25, 'variables': 80 if encoding=='classic' else 50,
                      'command': args, 'solution': solution, 'stdout': stdout, 'stderr': stderr}
            result['host_cpu_counters'] = cpu_delta(cpu_before, cpu_snapshot())
            result['load_average_after'] = os.getloadavg()
            data['results'].append(result)
            save(data, output)
            print(f"  {status}, {wall} s, CPU {cpu} s, RSS {rss} Kio (rapport sauvegardé)", flush=True)


if __name__ == '__main__':
    main()
