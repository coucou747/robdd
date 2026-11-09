#!/usr/bin/env python3
"""Mesure chaque implémentation dans un processus isolé et produit un SVG."""
import datetime
from html import escape
import json
import os
from pathlib import Path
import platform
import subprocess
import sys

from measure import run_one

try:
    import matplotlib
    matplotlib.use("Agg")
    import matplotlib.pyplot as plt
    from matplotlib.patches import Patch
except ImportError as exc:
    matplotlib = None
    plt = None

IMPLEMENTATIONS = ["plain", "complemented", "table", "c", "c64", "c66", "c67", "c68"]
LABELS = ["OCaml · graphe classique", "OCaml · liens complémentés", "OCaml · tables 64 bits", "C · simple", "C · 64", "C · 66", "C · 67", "C · 68"]
LABELS_BY_IMPLEMENTATION = dict(zip(
    ["plain", "complemented", "table", "c", "c64", "c66", "c67", "c68"], LABELS))
LABELS_BY_IMPLEMENTATION["c68-noalloc"] = "C68 · pool NOMALLOC"
TIMEOUT_SECONDS = 60
MEMORY_BYTES = 2 * 1024**3
PROBLEMS = {
    "queens": ("Huit reines", 92),
    "rooks": ("Huit tours", 40320),
    "knights": ("Huit cavaliers", 379978716),
}


def cpu_name():
    try:
        with open("/proc/cpuinfo", encoding="utf-8") as f:
            for line in f:
                if line.startswith("model name"):
                    return line.split(":", 1)[1].strip()
    except OSError:
        pass
    return platform.processor() or platform.machine()


def make_plot(results, metadata, path):
    if plt is None:
        return make_svg(results, metadata, path)
    plt.rcParams.update({"font.family": "DejaVu Sans", "svg.fonttype": "none"})
    fig, (ax_time, ax_rss, ax_calls) = plt.subplots(1, 3, figsize=(18, 7.3), sharey=True)
    fig.subplots_adjust(left=.18, right=.985, top=.84, bottom=.25, wspace=.48)
    fig.patch.set_facecolor("#f8fafc")
    timeout = metadata["timeout_seconds"]
    peak_mib = [result["peak_rss_kib"] / 1024 for result in results]
    max_rss = max(peak_mib, default=1) or 1
    calls = [result.get("c_calls") for result in results]
    max_calls = max((count or 0 for count in calls), default=1) or 1
    for i, result in enumerate(results):
        status = result["status"]
        color = "#2563eb" if i < 3 else "#0f766e"
        edge, hatch = color, None
        if status == "timeout":
            time_value, time_label = timeout, f"≥ {timeout} s · limite"
            color, edge, hatch = "#e2e8f0", "#64748b", "///"
        elif status in ("error", "memory"):
            time_value = result["seconds"]
            time_label = f"{'mémoire insuffisante' if status == 'memory' else 'erreur'} · {time_value:.2f} s"
            color, edge = ("#fbbf24", "#b45309") if status == "memory" else ("#fca5a5", "#dc2626")
        else:
            time_value, time_label = result["seconds"], f"{result['seconds']:.2f} s"
        ax_time.barh(i, time_value, color=color, edgecolor=edge, hatch=hatch, height=.62)
        ax_time.text(time_value + timeout * .015, i, time_label, va="center", fontsize=9, color="#1e293b")
        rss = peak_mib[i]
        ax_rss.barh(i, rss, color=color, edgecolor=edge, hatch=hatch, height=.62)
        marker = " *" if status != "ok" else ""
        ax_rss.text(rss + max_rss * .015, i, f"{rss:.1f} Mio{marker}", va="center", fontsize=9, color="#1e293b")
        call_count = calls[i]
        ax_calls.barh(i, call_count or 0, color=color, edgecolor=edge, hatch=hatch, height=.62)
        call_label = "n.d." if call_count is None else f"{call_count:,}".replace(",", " ")
        if result.get("c_calls_scope") == "construction":
            call_label += " *"
        ax_calls.text((call_count or 0) + max_calls * .015, i, call_label,
                      va="center", fontsize=9, color="#1e293b")
    labels = [LABELS_BY_IMPLEMENTATION.get(r["implementation"], r["implementation"]) for r in results]
    ax_time.set_yticks(range(len(labels)), labels, fontsize=9)
    ax_time.invert_yaxis()
    ax_rss.tick_params(axis="y", labelleft=False)
    ax_calls.tick_params(axis="y", labelleft=False)
    ax_time.set_xlim(0, timeout * 1.55)
    ax_rss.set_xlim(0, max_rss * 1.38)
    ax_calls.set_xlim(0, max_calls * 1.4)
    ax_time.set_title("Temps mural", loc="left", fontsize=12, fontweight="bold", color="#334155", pad=12)
    ax_rss.set_title("Pic de mémoire résidente (RSS)", loc="left", fontsize=12, fontweight="bold", color="#334155", pad=12)
    ax_calls.set_title("Appels OCaml → C", loc="left", fontsize=12, fontweight="bold", color="#334155", pad=12)
    ax_time.set_xlabel("Secondes", color="#334155", labelpad=8)
    ax_rss.set_xlabel("Mio", color="#334155", labelpad=8)
    ax_calls.set_xlabel("Appels", color="#334155", labelpad=8)
    for ax in (ax_time, ax_rss, ax_calls):
        ax.set_facecolor("#f8fafc")
        ax.set_axisbelow(True)
        ax.xaxis.grid(True, color="#cbd5e1", alpha=.7)
        ax.yaxis.grid(False)
        ax.tick_params(axis="both", length=0, colors="#334155", pad=7)
        for spine in ax.spines.values():
            spine.set_visible(False)
    fig.suptitle(f"{metadata.get('problem_label', 'Huit reines')} : construction et dénombrement", x=.20, y=.95,
                 ha="left", fontsize=17, fontweight="bold", color="#0f172a")
    handles = [Patch(color="#2563eb", label="OCaml"), Patch(color="#0f766e", label="C via OCaml"),
               Patch(facecolor="#e2e8f0", edgecolor="#64748b", hatch="///", label="Temps dépassé")]
    if any(result["status"] == "memory" for result in results):
        handles.append(Patch(facecolor="#fbbf24", edgecolor="#b45309", label="Mémoire insuffisante"))
    if any(result["status"] == "error" for result in results):
        handles.append(Patch(facecolor="#fca5a5", edgecolor="#dc2626", label="Erreur"))
    fig.legend(handles=handles, loc="upper left", bbox_to_anchor=(.20, .16),
               frameon=False, ncol=len(handles), fontsize=9)
    fig.text(.20, .09, "* Exécution interrompue : mémoire observée jusqu'à l'arrêt.", fontsize=9, color="#475569")
    memory_gib = metadata["memory_limit_bytes"] / 1024**3
    fig.text(.20, .045, f"{metadata['cpu']}  ·  OCaml {metadata['ocaml']}  ·  1 mesure / version  ·  limite : {memory_gib:g} Gio d'espace virtuel",
             fontsize=8, color="#64748b")
    fig.savefig(path, format="svg", bbox_inches="tight", facecolor=fig.get_facecolor())
    plt.close(fig)
    svg = Path(path)
    svg.write_text("\n".join(line.rstrip() for line in svg.read_text(encoding="utf-8").splitlines()) + "\n", encoding="utf-8")


def make_svg(results, metadata, path):
    """Rendu SVG sans dépendances externes, pour Python standard uniquement."""
    width, height = 1650, 650
    labels = [LABELS_BY_IMPLEMENTATION.get(r["implementation"], r["implementation"]) for r in results]
    timeout = metadata["timeout_seconds"]
    rss_values = [r["peak_rss_kib"] / 1024 for r in results]
    max_rss = max(rss_values, default=1) or 1
    calls_values = [r.get("c_calls") for r in results]
    max_calls = max((count or 0 for count in calls_values), default=1) or 1
    x0, time_width, rss_x0, rss_width, calls_x0, calls_width = 190, 300, 585, 360, 1060, 440
    top, row_step = 110, 42
    body = [
        f'<svg xmlns="http://www.w3.org/2000/svg" width="{width}" height="{height}" viewBox="0 0 {width} {height}">',
        '<rect width="100%" height="100%" fill="#f8fafc"/>',
        '<g font-family="DejaVu Sans,Arial,sans-serif" fill="#0f172a">',
        f'<text x="190" y="38" font-size="21" font-weight="bold">{escape(metadata.get("problem_label", "Benchmark"))} : construction et dénombrement</text>',
        '<text x="190" y="78" font-size="15" font-weight="bold" fill="#334155">Temps mural</text>',
        '<text x="585" y="78" font-size="15" font-weight="bold" fill="#334155">Pic RSS (Mio)</text>',
        '<text x="1060" y="78" font-size="15" font-weight="bold" fill="#334155">Appels OCaml → C</text>',
    ]
    tick_step = 5 if timeout <= 30 else 10
    for tick in range(0, int(timeout * 1.55) + 1, tick_step):
        x = x0 + time_width * tick / (timeout * 1.55)
        body += [f'<line x1="{x:.1f}" y1="92" x2="{x:.1f}" y2="{top + row_step * len(results):.1f}" stroke="#cbd5e1"/>',
                 f'<text x="{x:.1f}" y="{top + row_step * len(results) + 20}" text-anchor="middle" font-size="11" fill="#334155">{tick}</text>']
    for tick in range(0, 6):
        value = max_rss * 1.25 * tick / 5
        x = rss_x0 + rss_width * tick / 5
        body += [f'<line x1="{x:.1f}" y1="92" x2="{x:.1f}" y2="{top + row_step * len(results):.1f}" stroke="#cbd5e1"/>',
                 f'<text x="{x:.1f}" y="{top + row_step * len(results) + 20}" text-anchor="middle" font-size="11" fill="#334155">{value:.0f}</text>']
        calls = max_calls * 1.2 * tick / 5
        calls_x = calls_x0 + calls_width * tick / 5
        body += [f'<line x1="{calls_x:.1f}" y1="92" x2="{calls_x:.1f}" y2="{top + row_step * len(results):.1f}" stroke="#cbd5e1"/>',
                 f'<text x="{calls_x:.1f}" y="{top + row_step * len(results) + 20}" text-anchor="middle" font-size="11" fill="#334155">{calls:.0f}</text>']
    time_scale = time_width / (timeout * 1.55)
    rss_scale = rss_width / (max_rss * 1.25)
    calls_scale = calls_width / (max_calls * 1.2)
    for i, (label, result, rss, call_count) in enumerate(zip(labels, results, rss_values, calls_values)):
        y = top + i * row_step
        status = result["status"]
        fill = "#2563eb" if i < 3 else "#0f766e"
        if status == "timeout":
            fill = "url(#timeout)"
            time_value, time_label = timeout, f"≥ {timeout} s · limite"
        elif status in ("error", "memory"):
            fill = "#fbbf24" if status == "memory" else "#fca5a5"
            time_value = result["seconds"] or 0
            time_label = f"{'mémoire insuffisante' if status == 'memory' else 'erreur'} · {time_value:.2f} s"
        else:
            time_value, time_label = result["seconds"], f"{result['seconds']:.2f} s"
        call_label = "n.d." if call_count is None else f"{call_count:,}".replace(",", " ")
        if result.get("c_calls_scope") == "construction":
            call_label += " *"
        body += [f'<text x="178" y="{y+5}" text-anchor="end" font-size="12" fill="#334155">{escape(label)}</text>',
                 f'<rect x="{x0}" y="{y-12}" width="{max(1,time_value*time_scale):.1f}" height="25" rx="2" fill="{fill}" stroke="#64748b"/>',
                 f'<text x="{x0+time_value*time_scale+6:.1f}" y="{y+5}" font-size="11">{escape(time_label)}</text>',
                 f'<rect x="{rss_x0}" y="{y-12}" width="{max(1,rss*rss_scale):.1f}" height="25" rx="2" fill="{fill}" stroke="#64748b"/>',
                 f'<text x="{rss_x0+rss*rss_scale+6:.1f}" y="{y+5}" font-size="11">{rss:.1f} Mio{" *" if status != "ok" else ""}</text>',
                 f'<rect x="{calls_x0}" y="{y-12}" width="{max(1,(call_count or 0)*calls_scale):.1f}" height="25" rx="2" fill="{fill}" stroke="#64748b"/>',
                 f'<text x="{calls_x0+(call_count or 0)*calls_scale+6:.1f}" y="{y+5}" font-size="11">{call_label}</text>']
    body += [f'<text x="{x0+time_width/2}" y="{top+row_step*len(results)+43}" text-anchor="middle" font-size="12" fill="#334155">Secondes</text>',
             f'<text x="{rss_x0+rss_width/2}" y="{top+row_step*len(results)+43}" text-anchor="middle" font-size="12" fill="#334155">Mio</text>',
             f'<text x="{calls_x0+calls_width/2}" y="{top+row_step*len(results)+43}" text-anchor="middle" font-size="12" fill="#334155">Appels OCaml → C</text>',
             '<rect x="190" y="555" width="15" height="15" fill="#2563eb"/><text x="211" y="568" font-size="11">OCaml</text>',
             '<rect x="280" y="555" width="15" height="15" fill="#0f766e"/><text x="301" y="568" font-size="11">C via OCaml</text>',
             '<rect x="410" y="555" width="15" height="15" fill="url(#timeout)" stroke="#64748b"/><text x="431" y="568" font-size="11">Temps dépassé</text>',
             '<text x="190" y="600" font-size="11" fill="#475569">* Exécution interrompue : mémoire observée jusqu\'à l\'arrêt.</text>',
             '<text x="680" y="600" font-size="11" fill="#475569">n.d. Worker interrompu avant lecture du compteur.</text>',
             f'<text x="190" y="630" font-size="10" fill="#64748b">{escape(metadata["cpu"])} · OCaml {escape(metadata["ocaml"])} · 1 mesure/version · limite : {metadata["memory_limit_bytes"] / 1024**3:g} Gio d\'espace virtuel</text>',
             '</g>', '<defs><pattern id="timeout" width="8" height="8" patternTransform="rotate(45)" patternUnits="userSpaceOnUse"><rect width="8" height="8" fill="#e2e8f0"/><line x1="0" y1="0" x2="0" y2="8" stroke="#64748b" stroke-width="2"/></pattern></defs>', '</svg>']
    with open(path, "w", encoding="utf-8") as output:
        output.write("\n".join(body) + "\n")


def main():
    if len(sys.argv) == 4 and sys.argv[1] == "--render":
        with open(sys.argv[3], encoding="utf-8") as f:
            saved = json.load(f)
        make_plot(saved["results"], saved["metadata"], sys.argv[2])
        return
    if len(sys.argv) != 6 or sys.argv[3] not in PROBLEMS:
        raise SystemExit("Usage : plot.py WORKER SUPERVISEUR {queens|rooks|knights} SORTIE.svg SORTIE.json")
    worker, monitor, problem, svg, data = sys.argv[1:]
    problem_label, expected = PROBLEMS[problem]
    worker, monitor = os.path.abspath(worker), os.path.abspath(monitor)
    try:
        ocaml = subprocess.run(["ocamlc", "-version"], capture_output=True, text=True, check=True).stdout.strip()
    except (OSError, subprocess.CalledProcessError):
        ocaml = "inconnu"
    metadata = {"date_utc": datetime.datetime.now(datetime.timezone.utc).isoformat(timespec="seconds"),
                "cpu": cpu_name(), "platform": platform.platform(), "ocaml": ocaml,
                "timeout_seconds": TIMEOUT_SECONDS, "memory_limit_bytes": MEMORY_BYTES,
                "samples_per_implementation": 1, "problem": problem, "problem_label": problem_label,
                "solutions_expected": expected,
                "measurement": "temps mural du worker, construction du ROBDD et comptage",
                "memory_measurement": "pic RSS du worker par wait4 depuis un superviseur léger, en Kio",
                "c_call_measurement": "appels des stubs OCaml vers C, hors lecture du compteur et callbacks"}
    results = []
    for name in IMPLEMENTATIONS:
        print(f"Mesure de {name} (limite : {TIMEOUT_SECONDS} s)…", flush=True)
        item = run_one(monitor, worker, name, TIMEOUT_SECONDS, MEMORY_BYTES, expected=expected, problem=problem)
        results.append(item)
        calls = "n.d." if item.get("c_calls") is None else f"{item['c_calls']:,}".replace(",", " ")
        if item.get("c_calls_scope") == "construction": calls += " (construction)"
        print(f"  {item['status']} : {item.get('seconds')} s, RSS {item['peak_rss_kib'] / 1024:.1f} Mio, {calls} appels C", flush=True)
    with open(data, "w", encoding="utf-8") as f:
        json.dump({"metadata": metadata, "results": results}, f, indent=2, ensure_ascii=False)
        f.write("\n")
    make_plot(results, metadata, svg)
    print(f"Graphique : {svg}\nDonnées : {data}")


if __name__ == "__main__":
    main()
