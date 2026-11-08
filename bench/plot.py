#!/usr/bin/env python3
"""Mesure chaque implémentation dans un processus isolé et produit un SVG."""
import datetime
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
    raise SystemExit("Matplotlib est nécessaire : python3 -m pip install -r bench/requirements.txt") from exc

IMPLEMENTATIONS = ["plain", "complemented", "table", "c", "c64", "c65", "c66", "c67", "c68"]
LABELS = ["OCaml · graphe classique", "OCaml · liens complémentés", "OCaml · tables 64 bits", "C · simple", "C · 64", "C · 65", "C · 66", "C · 67", "C · 68"]
TIMEOUT_SECONDS = 20
MEMORY_BYTES = 2 * 1024**3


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
    plt.rcParams.update({"font.family": "DejaVu Sans", "svg.fonttype": "none"})
    fig, (ax_time, ax_rss) = plt.subplots(1, 2, figsize=(15, 7.3), sharey=True)
    fig.subplots_adjust(left=.20, right=.97, top=.84, bottom=.25, wspace=.42)
    fig.patch.set_facecolor("#f8fafc")
    timeout = metadata["timeout_seconds"]
    peak_mib = [result["peak_rss_kib"] / 1024 for result in results]
    max_rss = max(peak_mib, default=1) or 1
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
    ax_time.set_yticks(range(len(LABELS)), LABELS, fontsize=9)
    ax_time.invert_yaxis()
    ax_rss.tick_params(axis="y", labelleft=False)
    ax_time.set_xlim(0, timeout * 1.55)
    ax_rss.set_xlim(0, max_rss * 1.38)
    ax_time.set_title("Temps mural", loc="left", fontsize=12, fontweight="bold", color="#334155", pad=12)
    ax_rss.set_title("Pic de mémoire résidente (RSS)", loc="left", fontsize=12, fontweight="bold", color="#334155", pad=12)
    ax_time.set_xlabel("Secondes", color="#334155", labelpad=8)
    ax_rss.set_xlabel("Mio", color="#334155", labelpad=8)
    for ax in (ax_time, ax_rss):
        ax.set_facecolor("#f8fafc")
        ax.set_axisbelow(True)
        ax.xaxis.grid(True, color="#cbd5e1", alpha=.7)
        ax.yaxis.grid(False)
        ax.tick_params(axis="both", length=0, colors="#334155", pad=7)
        for spine in ax.spines.values():
            spine.set_visible(False)
    fig.suptitle("Huit reines : construction et dénombrement", x=.20, y=.95,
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
    fig.text(.20, .045, f"{metadata['cpu']}  ·  OCaml {metadata['ocaml']}  ·  1 mesure / version  ·  limite : 2 Gio d'espace virtuel",
             fontsize=8, color="#64748b")
    fig.savefig(path, format="svg", bbox_inches="tight", facecolor=fig.get_facecolor())
    plt.close(fig)
    svg = Path(path)
    svg.write_text("\n".join(line.rstrip() for line in svg.read_text(encoding="utf-8").splitlines()) + "\n", encoding="utf-8")


def main():
    if len(sys.argv) == 4 and sys.argv[1] == "--render":
        with open(sys.argv[3], encoding="utf-8") as f:
            saved = json.load(f)
        make_plot(saved["results"], saved["metadata"], sys.argv[2])
        return
    if len(sys.argv) != 5:
        raise SystemExit("Usage : plot.py WORKER SUPERVISEUR SORTIE.svg SORTIE.json")
    worker, monitor, svg, data = sys.argv[1:]
    worker, monitor = os.path.abspath(worker), os.path.abspath(monitor)
    try:
        ocaml = subprocess.run(["ocamlc", "-version"], capture_output=True, text=True, check=True).stdout.strip()
    except (OSError, subprocess.CalledProcessError):
        ocaml = "inconnu"
    metadata = {"date_utc": datetime.datetime.now(datetime.timezone.utc).isoformat(timespec="seconds"),
                "cpu": cpu_name(), "platform": platform.platform(), "ocaml": ocaml,
                "timeout_seconds": TIMEOUT_SECONDS, "memory_limit_bytes": MEMORY_BYTES,
                "samples_per_implementation": 1, "solutions_expected": 92,
                "measurement": "temps mural du worker, construction du ROBDD et comptage",
                "memory_measurement": "pic RSS du worker par wait4 depuis un superviseur léger, en Kio"}
    results = []
    for name in IMPLEMENTATIONS:
        print(f"Mesure de {name} (limite : {TIMEOUT_SECONDS} s)…", flush=True)
        item = run_one(monitor, worker, name, TIMEOUT_SECONDS, MEMORY_BYTES)
        results.append(item)
        print(f"  {item['status']} : {item.get('seconds')} s, RSS {item['peak_rss_kib'] / 1024:.1f} Mio", flush=True)
    with open(data, "w", encoding="utf-8") as f:
        json.dump({"metadata": metadata, "results": results}, f, indent=2, ensure_ascii=False)
        f.write("\n")
    make_plot(results, metadata, svg)
    print(f"Graphique : {svg}\nDonnées : {data}")


if __name__ == "__main__":
    main()
