#!/usr/bin/env python3
"""Mesure et compare les ordres entrelacé et adapté aux symétries."""
import argparse
from datetime import datetime, timezone
import json
from pathlib import Path
import platform
import subprocess
import sys
import tempfile

import canonical_order_benchmark as single


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--worker', default='_build/default/bench/material_worker.exe')
    parser.add_argument('--monitor', default='_build/default/bench/rss_monitor.exe')
    parser.add_argument('--reference', default='bench/canonical-chess.json')
    parser.add_argument('--material-reference', default='bench/material_reference.json')
    parser.add_argument('--reuse-coordinates', help='Réutiliser un JSON coordinates déjà mesuré')
    parser.add_argument('--output', default='bench/canonical-chess-orders.json')
    parser.add_argument('--samples', type=int, default=3)
    parser.add_argument('--timeout', type=int, default=600)
    parser.add_argument('--memory-mib', type=int, default=8192)
    args = parser.parse_args()
    if min(args.samples, args.timeout, args.memory_mib) < 1:
        parser.error('limites positives requises')
    output = Path(args.output)
    with tempfile.TemporaryDirectory(prefix='canonical-chess-orders-') as temp:
        files = {}
        if args.reuse_coordinates:
            coordinate_file = Path(args.reuse_coordinates)
            coordinates = json.loads(coordinate_file.read_text())
            if coordinates['metadata'].get('variable_order') != 'coordinates':
                parser.error('--reuse-coordinates ne contient pas cet ordre')
            files['coordinates'] = coordinates
        else:
            files['coordinates'] = None
        interleaved_path = Path(temp) / 'interleaved.json'
        command = [sys.executable, str(Path(__file__).with_name('canonical_order_benchmark.py')),
                   '--worker', args.worker, '--monitor', args.monitor, '--reference', args.reference,
                   '--material-reference', args.material_reference,
                   '--output', str(interleaved_path), '--variable-order', 'interleaved',
                   '--samples', str(args.samples), '--timeout', str(args.timeout),
                   '--memory-mib', str(args.memory_mib)]
        subprocess.run(command, check=True)
        files['interleaved'] = json.loads(interleaved_path.read_text())
        if files['coordinates'] is None:
            coordinates_path = Path(temp) / 'coordinates.json'
            command[command.index('interleaved')] = 'coordinates'
            command[command.index(str(interleaved_path))] = str(coordinates_path)
            subprocess.run(command, check=True)
            files['coordinates'] = json.loads(coordinates_path.read_text())
    configs = single.CONFIGS
    runs = files['interleaved']['runs'] + files['coordinates']['runs']
    summary = {key: {order: files[order].get('summary', {}).get(key, {'attempted': 0, 'completed': 0,
                'qualified': False}) for order in ('interleaved', 'coordinates')} for key, _, _ in configs}
    data = {'metadata': {'game': 'chess', 'orders': ['interleaved', 'coordinates'],
                         'date_utc': datetime.now(timezone.utc).isoformat(), 'platform': platform.platform(),
                         'samples_requested': args.samples, 'timeout_seconds': args.timeout,
                         'memory_limit_mib': args.memory_mib, 'profiling': False,
                         'reference_classifications': args.reference},
            'summary': summary, 'runs': runs}
    output.write_text(json.dumps(data, ensure_ascii=False, indent=2) + '\n')
    render(data, output.with_suffix('.svg'))


def render(data, output):
    labels = {'none3': 'Sans canonisation · 3 copies',
              'transition': 'Transition canonique', 'project': 'Projection puis C',
              'filter': 'Projection puis IsCanonical'}
    summary = data['summary']
    values = [s['median_seconds'] for row in summary.values() for s in row.values()
              if 'median_seconds' in s]
    maximum = max(values or [1])
    scale = 580 / maximum
    parts = ['<svg xmlns="http://www.w3.org/2000/svg" width="1500" height="690" role="img" aria-labelledby="title">',
             '<title id="title">Ordres de variables pour les symétries d’échecs</title>',
             '<rect width="100%" height="100%" fill="#f8fafc"/><g font-family="sans-serif" fill="#0f172a">',
             '<text x="24" y="36" font-size="25">Ordre adapté aux symétries · finales jusqu’à 3 pièces · C68</text>',
             '<text x="24" y="64" font-size="14">Gris : entrelacé · bleu : bits x/y entrelacés · comptes vérifiés · profilage désactivé</text>']
    y = 104
    for key, _, _ in single.CONFIGS:
        parts.append(f'<text x="24" y="{y+20}" font-size="17">{labels[key]}</text>')
        for offset, order, label, color in ((0, 'interleaved', 'actuel', '#64748b'),
                                            (30, 'coordinates', 'coordonnées', '#2563eb')):
            stats = summary[key][order]
            yy = y + offset
            parts.append(f'<text x="350" y="{yy+15}" font-size="12">{label}</text>')
            if 'median_seconds' in stats:
                seconds = stats['median_seconds']
                width = seconds * scale
                memory = stats['median_peak_rss_kib'] / 1024
                samples = f"{stats['completed']}/{data['metadata']['samples_requested']}"
                parts.extend([f'<rect x="430" y="{yy}" width="{width:.2f}" height="20" fill="{color}"/>',
                              f'<text x="{440+width:.2f}" y="{yy+15}" font-size="13">{seconds:.2f} s · {memory:.0f} Mio · {samples} essais</text>'])
            elif stats.get('attempted'):
                failed = next(r for r in data['runs'] if r['configuration'] == key and
                              r['variable_order'] == order and r['status'] != 'ok')
                parts.append(f'<text x="430" y="{yy+15}" fill="#be123c" font-size="13">{failed["status"]} après {failed["seconds"]:.1f} s · {failed["peak_rss_kib"]/1024:.0f} Mio</text>')
            else:
                parts.append(f'<text x="430" y="{yy+15}" fill="#be123c" font-size="13">aucun résultat</text>')
        y += 128
    parts += ['<text x="24" y="645" font-size="12">Trois processus neufs par configuration ; une panne arrête les répétitions de cette configuration.</text>', '</g></svg>']
    Path(output).write_text('\n'.join(parts) + '\n')


if __name__ == '__main__':
    main()
