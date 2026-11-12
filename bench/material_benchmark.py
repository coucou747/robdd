#!/usr/bin/env python3
"""Tables de finales C68 : nombre de pièces configurable, deux rois inclus."""
import argparse
from collections import Counter
from datetime import datetime, timezone
from html import escape
from itertools import combinations_with_replacement
import json
import math
from pathlib import Path
import platform
import subprocess


def max_pieces_argument(value):
    try:
        number = int(value)
    except ValueError:
        raise argparse.ArgumentTypeError("--max-pieces requiert un entier")
    if not 2 <= number <= 20:
        raise argparse.ArgumentTypeError("--max-pieces doit être compris entre 2 et 20 (capacité C68)")
    return number


def expected_materials(max_pieces):
    types = [(color, piece) for color in ("white", "black") for piece in "BNRQP"]
    names = set()
    for count in range(max_pieces - 1):
        for extras in combinations_with_replacement(types, count):
            names.add("K" + "".join(p for c, p in extras if c == "white") + "vK" +
                      "".join(p for c, p in extras if c == "black"))
    return names


def validate(results, reference, max_pieces=3):
    if not isinstance(max_pieces, int) or not 2 <= max_pieces <= 20:
        raise ValueError("Nombre maximal de pièces invalide")
    expected = expected_materials(max_pieces)
    if Counter(row["name"] for row in results) != Counter(expected):
        raise ValueError(f"{len(expected)} matériels distincts requis pour {max_pieces} pièces")
    for row in results:
        name, piece, color = row["name"], row["piece"], row["piece_color"]
        white, black = name.split("v")
        extras = [("white", p) for p in white[1:]] + [("black", p) for p in black[1:]]
        expected_piece, expected_color = (("none", "none") if not extras else
                                          (extras[0][1], extras[0][0]) if len(extras) == 1 else
                                          ("multiple", "mixed"))
        if (piece, color) != (expected_piece, expected_color):
            raise ValueError(f"Identité incohérente : {name}")
        for key in ("generation_seconds", "count_seconds"):
            if not math.isfinite(row[key]) or row[key] < 0:
                raise ValueError(f"Durée invalide : {name}")
        if not isinstance(row["iterations"], int) or row["iterations"] < 1:
            raise ValueError(f"Point fixe invalide : {name}")
        for side in ("white", "black"):
            values = row[side]
            if any(not isinstance(values[k], int) or values[k] < 0
                   for k in ("valid", "win", "lose", "draw", "mate", "stalemate")):
                raise ValueError(f"Comptes invalides : {name}/{side}")
            if values["win"] + values["lose"] + values["draw"] != values["valid"]:
                raise ValueError(f"Partition invalide : {name}/{side}")
            if values["mate"] > values["lose"] or values["stalemate"] > values["draw"]:
                raise ValueError(f"Terminaux invalides : {name}/{side}")
            known = (reference["kings"] if piece == "none" else
                     reference["pieces"][piece]["strong" if side == color else "weak"]
                     if len(extras) == 1 else {})
            for key, expected_value in known.items():
                if values[key] != expected_value:
                    raise ValueError(f"Référence {name}/{side}/{key} : {values[key]} ≠ {expected_value}")
        if piece == "P":
            strong, weak = row[color], row["black" if color == "white" else "white"]
            known = reference["pieces"]["P"]["both_turns"]
            if strong["win"] + weak["lose"] != known["strong_wins"] or strong["draw"] + weak["draw"] != known["draws"]:
                raise ValueError(f"Référence KPK incorrecte : {name}")
    # Réflexion de l'échiquier et échange des couleurs : mêmes classifications.
    by_name = {row["name"]: row for row in results}
    for name, row in by_name.items():
        white, black = name.split("v")
        reflected = by_name[black + "v" + white]
        if row["white"] != reflected["black"] or row["black"] != reflected["white"]:
            raise ValueError(f"Symétrie des couleurs incorrecte : {name}")


def render(data, output):
    rows = data["results"]
    max_pieces = data["metadata"]["max_pieces"]
    order = {'separated': 'copies séparées', 'coordinates': 'coordonnées x/y entrelacées'}.get(
        data["metadata"].get("variable_order"), 'copies entrelacées')
    height = 210 + 64 * len(rows)
    maximum = max((r["generation_seconds"] for r in rows), default=1) or 1
    parts = [f'<svg xmlns="http://www.w3.org/2000/svg" width="1500" height="{height}" viewBox="0 0 1500 {height}" role="img" aria-labelledby="title desc">',
             f'<title id="title">Tables de finales jusqu’à {max_pieces} pièces — C68</title>',
             '<desc id="desc">Temps de génération et comptes gagnants, perdants et nuls pour chaque trait. Valeurs relatives au joueur au trait.</desc>',
             '<rect width="100%" height="100%" fill="#f8fafc"/>',
             '<g font-family="sans-serif" fill="#0f172a">',
             f'<text x="24" y="36" font-size="25">Finales jusqu’à {max_pieces} pièces · ROBDD C68</text>',
             f'<text x="24" y="62" font-size="13">{escape(data["metadata"]["date_utc"])} · {escape(data["metadata"]["platform"])} · {order}</text>',
             '<text x="24" y="88" font-size="13">Échiquier 8 × 8 · pièces présentes · sans réduction par symétrie · valeurs relatives au joueur au trait</text>',
             '<text x="24" y="120" font-size="14">Matériel</text>',
             '<text x="150" y="120" font-size="14">Génération propre (s)</text>',
             '<text x="770" y="120" text-anchor="middle" font-size="17">Trait blanc</text>',
             '<text x="1220" y="120" text-anchor="middle" font-size="17">Trait noir</text>']
    columns = [(650, "Gagnantes", "#15803d"), (800, "Perdantes", "#be123c"), (950, "Nulles", "#475569"),
               (1100, "Gagnantes", "#15803d"), (1250, "Perdantes", "#be123c"), (1400, "Nulles", "#475569")]
    for x, label, color in columns:
        parts.append(f'<text x="{x}" y="145" text-anchor="end" fill="{color}" font-size="13">{label}</text>')
    for i, row in enumerate(rows):
        y = 160 + i * 64
        width = 300 * row["generation_seconds"] / maximum
        parts += [f'<rect x="12" y="{y}" width="1476" height="60" rx="5" fill="{"#fff" if i % 2 == 0 else "#e2e8f0"}"/>',
                  f'<text x="24" y="{y+35}" font-size="17">{escape(row["name"])}</text>',
                  f'<rect x="150" y="{y+15}" width="{width:.2f}" height="30" rx="3" fill="#2563eb"/>',
                  f'<text x="{160+width:.2f}" y="{y+35}" font-size="14">{row["generation_seconds"]:.3f} s</text>']
        for j, side in enumerate(("white", "black")):
            for k, key in enumerate(("win", "lose", "draw")):
                x, _, color = columns[j*3+k]
                count = f'{row[side][key]:,}'.replace(',', ' ')
                parts.append(f'<text x="{x}" y="{y+35}" text-anchor="end" fill="{color}" font-size="17">{count}</text>')
    y = height - 27
    parts += [f'<text x="24" y="{y}" font-size="12">Dépendances déjà résolues ; comptage chronométré séparément dans le JSON. Une mesure par matériel ; tables conservées en mémoire.</text>', '</g></svg>']
    Path(output).write_text('\n'.join(parts) + '\n', encoding='utf-8')


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('worker', nargs='?')
    parser.add_argument('output', nargs='?')
    parser.add_argument('--svg')
    parser.add_argument('--max-pieces', type=max_pieces_argument, default=3,
                        help='Nombre maximal de pièces, deux rois inclus (défaut : 3)')
    parser.add_argument('--variable-order', choices=('interleaved', 'separated', 'coordinates'), default='interleaved',
                        help='Ordre : copies entrelacées (défaut), séparées ou bits x/y entrelacés')
    parser.add_argument('--canonicalization', choices=('auto','none','transition','project','filter'),default='auto')
    parser.add_argument('--copies',type=int,choices=(2,3))
    parser.add_argument('--timeout', type=float, help='Délai maximal en secondes (sans limite par défaut)')
    parser.add_argument('--reference', required=True)
    parser.add_argument('--render', nargs=2, metavar=('JSON', 'SVG'))
    args = parser.parse_args()
    if args.timeout is not None and (not math.isfinite(args.timeout) or args.timeout <= 0):
        parser.error('--timeout doit être strictement positif et fini')
    reference = json.loads(Path(args.reference).read_text())
    if args.render:
        data = json.loads(Path(args.render[0]).read_text())
        if data['metadata']['backend'] != 'c68':
            raise ValueError('Ce graphique requiert C68')
        validate(data['results'], reference, data['metadata']['max_pieces'])
        render(data, args.render[1])
        return
    if not args.worker or not args.output:
        parser.error('WORKER et SORTIE.json requis')
    command=[str(Path(args.worker).resolve()), "--max-pieces", str(args.max_pieces), "--variable-order", args.variable_order]
    if args.canonicalization!='auto':command+=['--canonicalization',args.canonicalization]
    if args.copies is not None:command+=['--copies',str(args.copies)]
    process = subprocess.run(command,
                             stdout=subprocess.PIPE, text=True, check=True, timeout=args.timeout)
    results = [json.loads(line) for line in process.stdout.splitlines() if line.strip()]
    validate(results, reference, args.max_pieces)
    data = {'metadata': {'backend': 'c68', 'date_utc': datetime.now(timezone.utc).isoformat(timespec='seconds'),
                         'platform': platform.platform(), 'max_pieces': args.max_pieces, 'variable_order': args.variable_order,
                         'canonicalization':results[0].get('canonicalization',args.canonicalization),
                         'copies':results[0].get('copies',args.copies), 'samples_per_material': 1,
                         'timing': 'Génération propre après résolution des dépendances ; comptage séparé.',
                         'reference_sources': reference['sources']}, 'results': results}
    Path(args.output).write_text(json.dumps(data, ensure_ascii=False, indent=2) + '\n', encoding='utf-8')
    render(data, args.svg or str(Path(args.output).with_suffix('.svg')))


if __name__ == '__main__':
    main()
