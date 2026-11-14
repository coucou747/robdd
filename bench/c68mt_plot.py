#!/usr/bin/env python3
"""Render saved C68MT measurements as SVG, without dependencies or new runs."""
import argparse
from html import escape
import json
import math
from pathlib import Path
import statistics

BLUE = '#2563eb'
GREY = '#475569'
ORANGE = '#b45309'
GREEN = '#166534'
OPERATIONS = [('and', 'AND'), ('multi_and', 'Multi-AND'), ('and_exists', 'AndExists')]


class SVG:
    def __init__(self, width, height, title, description):
        self.parts = [f'<svg xmlns="http://www.w3.org/2000/svg" width="{width}" height="{height}" '
                      f'viewBox="0 0 {width} {height}" role="img" aria-labelledby="title desc">',
                      f'<title id="title">{escape(title)}</title>', f'<desc id="desc">{escape(description)}</desc>',
                      '<style>text{font-family:DejaVu Sans,Arial,sans-serif;fill:#0f172a} '
                      '.muted{fill:#475569}.blue{fill:#2563eb}.label{font-size:12px}</style>',
                      '<defs><pattern id="timeout" width="9" height="9" patternUnits="userSpaceOnUse">'
                      '<rect width="9" height="9" fill="#fffbeb"/>'
                      '<path d="M-2 2L2-2M0 9L9 0M7 11L11 7" stroke="#fcd9a3" stroke-width="1"/>'
                      '</pattern></defs>',
                      f'<rect width="{width}" height="{height}" fill="white"/>']

    def text(self, x, y, text, size=12, color=None, anchor='start', bold=False):
        self.parts.append(f'<text x="{x:.2f}" y="{y:.2f}" font-size="{size}" '
                          f'text-anchor="{anchor}"' + (f' style="fill:{color}"' if color else '') +
                          (' font-weight="700"' if bold else '') + f'>{escape(str(text))}</text>')

    def line(self, x1, y1, x2, y2, color='#e2e8f0', width=1, dashed=False):
        self.parts.append(f'<line x1="{x1:.2f}" y1="{y1:.2f}" x2="{x2:.2f}" y2="{y2:.2f}" '
                          f'stroke="{color}" stroke-width="{width}"' +
                          (' stroke-dasharray="6 4"' if dashed else '') + '/>')

    def save(self, path):
        path.write_text('\n'.join([*self.parts, '</svg>', '']), encoding='utf-8')


def number(value):
    if 0 < abs(value) < .1:
        return f'{value:.3g}'
    return f'{value:.0f}' if abs(value) >= 100 else f'{value:.2f}'.rstrip('0').rstrip('.')


def native_plot(data, path, source='mesures fournies'):
    rows = data['results']
    if any(row['status'] != 'ok' for row in rows):
        raise ValueError('Native charts require successful, verified measurements')
    workers = sorted({row['workers'] for row in rows if row['workers']})
    if 1 not in workers or len(workers) < 2:
        raise ValueError('At least MT 1 and another worker count are required')
    svg = SVG(1440, 1430, 'C68MT : temps, accélération, CPU et mémoire',
              'C68 en pointillés ; C68MT à 1, 2, 4, 8 et 16 travailleurs. Médianes et étendue des essais, '
              f'maximum pour le pic RSS. Source : {source}.')
    svg.text(35, 40, 'C68MT · calcul parallèle et coût des ressources', 26, bold=True)
    meta = data['metadata']
    svg.text(35, 70, f"Graphes : largeur {meta['width']}, profondeur {meta['depth']} · "
             f"{meta['segments']} segments · {meta['repeats']} processus/config. · indice maximal {meta['depth']-1}", 14, GREY)
    svg.line(35, 99, 65, 99, BLUE, 2)
    svg.text(75, 104, 'C68MT', 13)
    svg.line(200, 99, 235, 99, GREY, 2, True)
    svg.text(245, 104, 'C68 séquentiel', 13)
    svg.parts.append('<rect x="425" y="90" width="30" height="15" fill="#2563eb" opacity=".13"/>')
    svg.text(465, 104, 'Étendue min–max', 13)
    for col, (operation, label) in enumerate(OPERATIONS):
        groups = {n: [r for r in rows if r['workload'] == operation and r['workers'] == n]
                  for n in [0, *workers]}
        if any(not group for group in groups.values()):
            raise ValueError(f'Missing measurements for {operation}')
        if len({r['signature'] for group in groups.values() for r in group}) != 1:
            raise ValueError(f'Results differ for {operation}')
        baseline = statistics.median(r['native']['seconds'] for r in groups[1])
        metrics = [
            ('Temps natif (s) · plus bas est meilleur', lambda r: r['native']['seconds'], statistics.median),
            ('Accélération / MT 1 (×) · plus haut est meilleur', lambda r: baseline / r['native']['seconds'], statistics.median),
            ('CPU du processus (s)', lambda r: r['cpu_seconds'], statistics.median),
            ('Pic RSS maximal (Mio)', lambda r: r['peak_rss_kib'] / 1024, max),
        ]
        left = 85 + col * 465
        svg.text(left + 162, 140, label, 19, anchor='middle', bold=True)
        for row, (ylabel, metric, aggregate) in enumerate(metrics):
            top, height, width = 185 + row * 295, 185, 330
            samples = [[metric(r) for r in groups[n]] for n in workers]
            values = [aggregate(sample) for sample in samples]
            reference = aggregate([metric(r) for r in groups[0]])
            maximum = max(reference, max(max(sample) for sample in samples)) * 1.18
            x = lambda n: left + width * math.log2(n / workers[0]) / math.log2(workers[-1] / workers[0])
            y = lambda value: top + height * (1 - value / maximum)
            svg.text(left - 35, top - 18, ylabel, 12, GREY)
            for tick in range(5):
                value = maximum * tick / 4
                svg.line(left, y(value), left + width, y(value))
                svg.text(left - 9, y(value) + 4, number(value), 11, GREY, 'end')
            svg.line(left, top, left, top + height, '#cbd5e1')
            svg.line(left, top + height, left + width, top + height, '#cbd5e1')
            polygon = [(x(n), y(min(sample))) for n, sample in zip(workers, samples)]
            polygon += [(x(n), y(max(sample))) for n, sample in reversed(list(zip(workers, samples)))]
            points = ' '.join(f'{px:.2f},{py:.2f}' for px, py in polygon)
            svg.parts.append(f'<polygon points="{points}" fill="{BLUE}" opacity=".13"/>')
            svg.line(left, y(reference), left + width, y(reference), GREY, 1.5, True)
            if row == 1:
                svg.line(left, y(1), left + width, y(1), '#94a3b8', 1)
            for index, (n, value) in enumerate(zip(workers, values)):
                if index:
                    svg.line(x(workers[index-1]), y(values[index-1]), x(n), y(value), BLUE, 2.2)
                svg.parts.append(f'<circle cx="{x(n):.2f}" cy="{y(value):.2f}" r="4" fill="{BLUE}"/>')
                svg.text(x(n), top + height + 21, n, 12, GREY, 'middle')
            if row == 1:
                svg.text(x(workers[-1]) - 3, y(values[-1]) - 12, f'×{values[-1]:.2f}',
                         13, BLUE, 'end', True)
            if row == 3:
                svg.text(left + width / 2, top + height + 45, 'Travailleurs configurés (échelle log₂)', 12, GREY, 'middle')
    if data['metadata'].get('dispatch_policy'):
        note = ('AND/AndExists : calcul dans l’appelant (indice maximal ≤ 30). ' if meta['depth']-1 <= 30 else
                'AND/AndExists : découpage autorisé pour les variables > 30. ')
        svg.text(35, 1333, note + 'Multi-AND : lots répartis sur tous les travailleurs.', 12, GREY)
    svg.text(35, 1358, 'Temps natif : opérations + comptage, construction exclue. CPU et RSS : processus entier.', 13, GREY)
    svg.text(35, 1383, 'Courbes : médianes, sauf RSS (maximum). Référence de l’accélération : temps médian MT 1.', 13, GREY)
    svg.text(35, 1408, f'Source : {source} · résultats vérifiés contre C68.', 12, GREY)
    svg.save(path)


def multi_plot(data, path, source='mesures fournies'):
    rows = data['results']
    if any(r['status'] != 'ok' for r in rows):
        raise ValueError('Long-list multi-AND chart requires successful measurements')
    workers = sorted({r['workers'] for r in rows if r['workers']})
    groups = {n: [r for r in rows if r['workers'] == n] for n in [0, *workers]}
    if len({r['signature'] for r in rows}) != 1:
        raise ValueError('Long-list multi-AND results differ')
    operands=data['metadata'].get('operands', 4)
    svg = SVG(1440, 590, f'C68MT : multi-AND de {operands} opérandes',
              f'Lots initiaux sur tous les travailleurs. Source : {source}.')
    svg.text(35, 42, f'Multi-AND · {operands} opérandes, lots sur tous les travailleurs', 25, bold=True)
    meta = data['metadata']
    svg.text(35, 75, f"Largeur {meta['width']}, profondeur {meta['depth']} · "
             f"{meta['repeats']} processus/configuration · indice maximal {meta['depth']-1}", 14, GREY)
    svg.line(35, 104, 65, 104, BLUE, 2); svg.text(75, 109, 'C68MT', 13)
    svg.line(200, 104, 235, 104, GREY, 2, True); svg.text(245, 109, 'C68 séquentiel', 13)
    metrics = [('Temps natif (s)', lambda r: r['native']['seconds'], statistics.median),
               ('CPU du processus (s)', lambda r: r['cpu_seconds'], statistics.median),
               ('Pic RSS maximal (Mio)', lambda r: r['peak_rss_kib']/1024, max)]
    for col, (label, metric, aggregate) in enumerate(metrics):
        left, top, width, height = 85 + col*465, 175, 330, 230
        samples = [[metric(r) for r in groups[n]] for n in workers]
        center = [aggregate(sample) for sample in samples]
        reference = aggregate([metric(r) for r in groups[0]])
        maximum = max(reference, max(max(sample) for sample in samples))*1.18
        x = lambda n: left + width*math.log2(n/workers[0])/math.log2(workers[-1]/workers[0])
        y = lambda v: top + height*(1-v/maximum)
        svg.text(left, top-20, label, 15, GREY, bold=True)
        for tick in range(5):
            value = maximum*tick/4
            svg.line(left,y(value),left+width,y(value))
            svg.text(left-9,y(value)+4,number(value),11,GREY,'end')
        polygon = [(x(n), y(min(sample))) for n,sample in zip(workers,samples)]
        polygon += [(x(n), y(max(sample))) for n,sample in reversed(list(zip(workers,samples)))]
        points = ' '.join(f'{px:.2f},{py:.2f}' for px,py in polygon)
        svg.parts.append(f'<polygon points="{points}" fill="{BLUE}" opacity=".13"/>')
        svg.line(left,y(reference),left+width,y(reference),GREY,1.5,True)
        for i,(n,value) in enumerate(zip(workers,center)):
            if i: svg.line(x(workers[i-1]),y(center[i-1]),x(n),y(value),BLUE,2.2)
            svg.parts.append(f'<circle cx="{x(n):.2f}" cy="{y(value):.2f}" r="4" fill="{BLUE}"/>')
            svg.text(x(n),top+height+22,n,12,GREY,'middle')
        svg.text(left+width/2,top+height+48,'Travailleurs configurés (échelle log₂)',12,GREY,'middle')
    one = statistics.median(r['native']['seconds'] for r in groups[1])
    last = statistics.median(r['native']['seconds'] for r in groups[workers[-1]])
    best = min(workers, key=lambda n: statistics.median(r['native']['seconds'] for r in groups[n]))
    best_time = statistics.median(r['native']['seconds'] for r in groups[best])
    svg.text(35, 500, f'Meilleur temps médian : MT {best} (×{one/best_time:.2f} / MT 1). '
             f'À {workers[-1]} : ×{one/last:.2f}. Les 32 opérandes fournissent au moins deux opérandes par lot initial.', 13, GREY)
    svg.text(35, 528, 'Les AND restent locaux (indice maximal ≤ 30) ; le parallélisme vient exclusivement du multi-AND.', 13, GREY)
    svg.text(35, 556, f'Médianes et étendue min–max, sauf RSS (maximum). Source : {source}.', 12, GREY)
    svg.save(path)


def games_plot(data, path, source='mesures fournies'):
    rows = data['results']
    configurations = sorted({r['workers'] for r in rows if r['workers'] not in (1, 2)})
    workloads = [('KQvK', 'KQvK'), ('KRvK', 'KRvK'),
                 ('KBNvK', 'KBNvK · point fixe' if data['metadata']['max_plies'] is None else f"KBNvK · horizon {data['metadata']['max_plies']}"),
                 ('connect4', 'Puissance 4 · 6×5')]
    present={r['workload'] for r in rows}
    workloads=[item for item in workloads if item[0] in present]
    svg = SVG(1440, 680, 'C68MT : résultats et timeouts des charges de jeu',
              'Les calculs terminés et identiques à C68 sont en vert. Les dépassements de temps sont '
              f'hachurés et indiquent seulement une borne inférieure. Source : {source}.')
    svg.text(35, 42, 'C68MT · validation des charges de jeu sous limite de temps', 25, bold=True)
    limit = data['metadata']['timeout']
    svg.text(35, 75, f"{limit:g} s par processus · une mesure par configuration · "
             f"{data['metadata']['memory_mib'] / 1024:g} Gio d’espace virtuel maximal · CPU cumulé du processus", 14, GREY)
    stride = 1130 / len(configurations)
    cell_width = stride - 12
    for i, n in enumerate(configurations):
        svg.text(245 + i * stride + cell_width / 2, 127, 'C68' if not n else f'MT {n}', 15, anchor='middle', bold=True)
    for row, (workload, label) in enumerate(workloads):
        top = 150 + row * 105
        svg.text(230, top + 46, label, 15, GREY, 'end')
        for col, n in enumerate(configurations):
            matches = [r for r in rows if r['workload'] == workload and r['workers'] == n]
            if len(matches) != 1:
                raise ValueError('Game matrix requires one measurement per cell')
            result = matches[0]
            ok, timeout = result['status'] == 'ok', result['status'] == 'timeout'
            color = GREEN if ok else ORANGE if timeout else '#b91c1c'
            fill = '#f0fdf4' if ok else 'url(#timeout)' if timeout else '#fef2f2'
            left = 245 + col * stride
            svg.parts.append(f'<rect x="{left}" y="{top}" width="{cell_width:.2f}" height="85" rx="5" '
                             f'fill="{fill}" stroke="{color}" stroke-opacity=".35"/>')
            if ok:
                first = f"{result['wall_seconds']:.2f} s"
                second = f"RSS {result['peak_rss_kib'] / 1024:.0f} Mio"
            elif timeout:
                first, second = f'> {limit:g} s', 'non terminé'
            else:
                first, second = ('mémoire épuisée' if result['status'] == 'memory' else result['status']), 'non validé'
            svg.text(left + cell_width / 2, top + 27, first, 16, color, 'middle', True)
            svg.text(left + cell_width / 2, top + 50, second, 13, color, 'middle')
            svg.text(left + cell_width / 2, top + 72, f"CPU {result['cpu_seconds']:.1f} s", 12, color, 'middle')
    svg.text(35, 608, 'Vert : terminé, identique à C68. Orange hachuré : timeout. Rouge : échec ; résultat complet non validé.', 14, GREY)
    svg.text(35, 635, 'KBNvK : seules les couches à l’horizon indiqué sont comparées. Un timeout ne mesure pas le temps final.', 13, GREY)
    svg.text(35, 661, f'Source : {source}', 12, GREY)
    svg.save(path)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--input', type=Path, required=True, help='JSON produced by c68mt_benchmark.py')
    parser.add_argument('--output', type=Path, required=True, help='SVG output path')
    parser.add_argument('--kind', choices=['native', 'multi', 'games'], required=True,
                        help='games requires one repetition per configuration')
    args = parser.parse_args()
    data=json.loads(args.input.read_text())
    args.output.parent.mkdir(parents=True,exist_ok=True)
    plot={'native':native_plot,'multi':multi_plot,'games':games_plot}[args.kind]
    plot(data,args.output,args.input.name)


if __name__ == '__main__':
    main()
