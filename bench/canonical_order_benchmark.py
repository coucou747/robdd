#!/usr/bin/env python3
"""Compare l'ordre historique à un ordre qui rapproche les bits transformés."""
import argparse
from datetime import datetime, timezone
from html import escape
import json
from pathlib import Path
import platform
import statistics

import canonical_benchmark as canonical

CONFIGS = [('none3', 'none', 3), ('transition', 'transition', 3),
           ('project', 'project', 3), ('filter', 'filter', 3)]
LABELS = {'none3': 'Sans canonisation · 3 copies',
          'transition': 'Transition canonique',
          'project': 'Projection puis C',
          'filter': 'Projection puis IsCanonical'}


def render(data, output):
    reference = data['reference']['summary']
    order_summary = data.get('summary', {})
    times = [v['median_seconds'] for v in reference.values() if 'median_seconds' in v]
    times += [v['median_seconds'] for v in order_summary.values() if 'median_seconds' in v]
    maximum = max(times or [1])
    scale = 580 / maximum
    parts = ['<svg xmlns="http://www.w3.org/2000/svg" width="1500" height="690" role="img" aria-labelledby="title">',
             '<title id="title">Ordres de variables pour les symétries d’échecs</title>',
             '<rect width="100%" height="100%" fill="#f8fafc"/><g font-family="sans-serif" fill="#0f172a">',
             '<text x="24" y="36" font-size="25">Ordre adapté aux symétries · finales jusqu’à 3 pièces · C68</text>',
             '<text x="24" y="64" font-size="14">Gris : entrelacé (benchmark canonique, médiane de 3) · bleu : bits x/y entrelacés (mesures de cet essai)</text>']
    y = 104
    for key, _, _ in CONFIGS:
        old = reference[key]
        new = order_summary.get(key, {})
        parts.append(f'<text x="24" y="{y+20}" font-size="17">{escape(LABELS[key])}</text>')
        for offset, label, stats, color in ((0, 'actuel', old, '#64748b'),
                                            (30, 'coordonnées', new, '#2563eb')):
            yy = y + offset
            if 'median_seconds' in stats:
                seconds = stats['median_seconds']
                width = seconds * scale
                memory = stats['median_peak_rss_kib'] / 1024
                samples = stats.get('completed', stats.get('attempted', 0))
                parts.extend([f'<text x="350" y="{yy+15}" font-size="12">{label}</text>',
                              f'<rect x="430" y="{yy}" width="{width:.2f}" height="20" fill="{color}"/>',
                              f'<text x="{440+width:.2f}" y="{yy+15}" font-size="13">{seconds:.2f} s · {memory:.0f} Mio · {samples} essais</text>'])
            elif stats.get('attempted', 0):
                status = stats.get('status', 'non qualifié')
                seconds = stats.get('seconds', 0)
                memory = stats.get('peak_rss_kib', 0) / 1024
                parts.append(f'<text x="350" y="{yy+15}" font-size="12">{label}</text>')
                parts.append(f'<text x="430" y="{yy+15}" fill="#be123c" font-size="13">{escape(status)} après {seconds:.1f} s · {memory:.0f} Mio</text>')
            else:
                parts.append(f'<text x="350" y="{yy+15}" font-size="12">{label}</text>')
                parts.append(f'<text x="430" y="{yy+15}" fill="#be123c" font-size="13">aucun essai complet</text>')
        y += 128
    parts += ['<text x="24" y="645" font-size="12">Comptes physiques vérifiés contre canonical-chess.json ; les essais interrompus ne sont pas des temps complets.</text>', '</g></svg>']
    Path(output).write_text('\n'.join(parts) + '\n')


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--worker', default='_build/default/bench/material_worker.exe')
    parser.add_argument('--monitor', default='_build/default/bench/rss_monitor.exe')
    parser.add_argument('--reference', default='bench/canonical-chess.json')
    parser.add_argument('--material-reference', default='bench/material_reference.json')
    parser.add_argument('--output', default='bench/canonical-chess-orders.json')
    parser.add_argument('--variable-order', choices=('interleaved', 'coordinates'), default='coordinates')
    parser.add_argument('--samples', type=int, default=3)
    parser.add_argument('--timeout', type=int, default=600)
    parser.add_argument('--memory-mib', type=int, default=8192)
    args = parser.parse_args()
    if min(args.samples, args.timeout, args.memory_mib) < 1:
        parser.error('limites positives requises')
    reference = json.loads(Path(args.reference).read_text())
    reference_signatures = {}
    for key, _, _ in CONFIGS:
        source = next((r for r in reference['runs'] if r['configuration'] == key and r['status'] == 'ok'), None)
        if source is None:
            parser.error(f'aucune référence complète pour {key}')
        reference_signatures[key] = canonical.signature(source, 'chess')
    variable_order = args.variable_order
    data = {'metadata': {'game': 'chess', 'variable_order': variable_order,
                         'date_utc': datetime.now(timezone.utc).isoformat(),
                         'platform': platform.platform(), 'samples_requested': args.samples,
                         'timeout_seconds': args.timeout, 'memory_limit_mib': args.memory_mib,
                         'profiling': False},
            'reference': {'file': args.reference, 'summary': reference['summary']}, 'runs': []}
    failed = set()
    for sample in range(args.samples):
        order = CONFIGS if sample % 2 == 0 else list(reversed(CONFIGS))
        for key, strategy, copies in order:
            if key in failed:
                continue
            print(f'{variable_order} {key} {sample+1}/{args.samples}…', flush=True)
            opts = argparse.Namespace(game='chess', worker=args.worker, monitor=args.monitor,
                                      timeout=args.timeout, memory_mib=args.memory_mib,
                                      reference=args.material_reference, variable_order=variable_order)
            run = canonical.run(opts, key, strategy, copies)
            run['configuration'] = key
            run['variable_order'] = variable_order
            run['sample'] = sample + 1
            signature = canonical.signature(run, 'chess')
            expected = reference_signatures[key]
            if run['status'] == 'ok':
                if signature != expected:
                    raise ValueError(f'classification différente pour {key}')
                run['counts_verified'] = True
            else:
                failed.add(key)
                if any(expected.get(name) != result for name, result in signature.items()):
                    raise ValueError(f'comptes partiels différents pour {key}')
                run['counts_verified'] = True
            data['runs'].append(run)
            completed = [r for r in data['runs'] if r['configuration'] == key and r['status'] == 'ok']
            stats = {'attempted': len([r for r in data['runs'] if r['configuration'] == key]),
                     'completed': len(completed), 'qualified': len(completed) == args.samples}
            if completed:
                stats.update(median_seconds=statistics.median(r['seconds'] for r in completed),
                             median_peak_rss_kib=statistics.median(r['peak_rss_kib'] for r in completed))
            else:
                stats.update(status=run['status'], seconds=run['seconds'], peak_rss_kib=run['peak_rss_kib'])
            data.setdefault('summary', {})[key] = stats
            Path(args.output).write_text(json.dumps(data, ensure_ascii=False, indent=2) + '\n')
            render(data, Path(args.output).with_suffix('.svg'))
            print(f"  {run['status']} : {run['seconds']:.3f} s, {run['peak_rss_kib']/1024:.1f} Mio", flush=True)


if __name__ == '__main__':
    main()
