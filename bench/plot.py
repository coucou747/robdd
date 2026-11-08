#!/usr/bin/env python3
"""Mesure chaque implémentation dans un processus isolé et produit un SVG."""
import datetime
import json
import os
import platform
import resource
import subprocess
import sys
import time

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


def limit_memory():
    resource.setrlimit(resource.RLIMIT_AS, (MEMORY_BYTES, MEMORY_BYTES))


def run_one(worker, name):
    started = time.monotonic()
    try:
        result = subprocess.run([worker, name], capture_output=True, text=True,
                                timeout=TIMEOUT_SECONDS, preexec_fn=limit_memory)
    except subprocess.TimeoutExpired:
        return {"implementation": name, "status": "timeout", "seconds": None}
    elapsed = time.monotonic() - started
    if result.returncode == 0 and "BENCH_RESULT 92" in result.stdout.splitlines():
        return {"implementation": name, "status": "ok", "seconds": round(elapsed, 4), "solutions": 92}
    message = result.stderr.lower()
    status = "memory" if "out of memory" in message or "out_of_memory" in message else "error"
    return {"implementation": name, "status": status, "seconds": round(elapsed, 4),
            "exit_code": result.returncode, "stdout": result.stdout[-2000:], "stderr": result.stderr[-2000:]}


def make_plot(results, metadata, path):
    plt.rcParams.update({"font.family": "DejaVu Sans", "svg.fonttype": "none"})
    fig, ax = plt.subplots(figsize=(10.5, 6.7))
    fig.subplots_adjust(left=.28, right=.96, top=.90, bottom=.25)
    fig.patch.set_facecolor("#f8fafc")
    ax.set_facecolor("#f8fafc")
    for i, result in enumerate(results):
        status = result["status"]
        color = "#2563eb" if i < 3 else "#0f766e"
        if status == "timeout":
            ax.barh(i, TIMEOUT_SECONDS, color="#e2e8f0", edgecolor="#64748b", hatch="///", height=.62)
            label = f"≥ {TIMEOUT_SECONDS} s · limite"
            position = TIMEOUT_SECONDS
        elif status in ("error", "memory"):
            position = result["seconds"]
            color = "#fbbf24" if status == "memory" else "#fca5a5"
            edge = "#b45309" if status == "memory" else "#dc2626"
            ax.barh(i, position, color=color, edgecolor=edge, height=.62)
            label = f"{'mémoire insuffisante' if status == 'memory' else 'erreur'} · {position:.2f} s"
        else:
            position = result["seconds"]
            ax.barh(i, position, color=color, height=.62)
            label = f"{position:.2f} s"
        ax.text(position + .3, i, label, va="center", fontsize=10, color="#1e293b")
    ax.set_yticks(range(len(LABELS)), LABELS, fontsize=10)
    ax.invert_yaxis()
    ax.set_xlim(0, TIMEOUT_SECONDS * 1.36)
    ax.set_xlabel("Temps écoulé (secondes) · plus court est meilleur", color="#334155", labelpad=10)
    ax.set_axisbelow(True)
    ax.xaxis.grid(True, color="#cbd5e1", alpha=.7)
    ax.yaxis.grid(False)
    ax.tick_params(axis="both", length=0, colors="#334155", pad=8)
    for spine in ax.spines.values():
        spine.set_visible(False)
    ax.set_title("Huit reines : construction et dénombrement", loc="left", pad=18,
                 fontsize=17, fontweight="bold", color="#0f172a")
    handles = [Patch(color="#2563eb", label="OCaml"), Patch(color="#0f766e", label="C via OCaml"),
               Patch(facecolor="#e2e8f0", edgecolor="#64748b", hatch="///", label="Temps dépassé")]
    if any(result["status"] == "memory" for result in results):
        handles.append(Patch(facecolor="#fbbf24", edgecolor="#b45309", label="Mémoire insuffisante"))
    ax.legend(handles=handles, loc="upper right", bbox_to_anchor=(1, -.17),
              frameon=False, ncol=len(handles), fontsize=8)
    fig.text(.28, .025, f"{metadata['cpu']}  ·  OCaml {metadata['ocaml']}  ·  1 mesure / version  ·  2 Gio / processus",
             fontsize=8, color="#64748b")
    fig.savefig(path, format="svg", bbox_inches="tight", facecolor=fig.get_facecolor())
    plt.close(fig)


def main():
    if len(sys.argv) == 4 and sys.argv[1] == "--render":
        with open(sys.argv[3], encoding="utf-8") as f:
            saved = json.load(f)
        make_plot(saved["results"], saved["metadata"], sys.argv[2])
        return
    if len(sys.argv) != 4:
        raise SystemExit("Usage : plot.py WORKER SORTIE.svg SORTIE.json")
    worker, svg, data = sys.argv[1:]
    worker = os.path.abspath(worker)
    try:
        ocaml = subprocess.run(["ocamlc", "-version"], capture_output=True, text=True, check=True).stdout.strip()
    except (OSError, subprocess.CalledProcessError):
        ocaml = "inconnu"
    metadata = {"date_utc": datetime.datetime.now(datetime.timezone.utc).isoformat(timespec="seconds"),
                "cpu": cpu_name(), "platform": platform.platform(), "ocaml": ocaml,
                "timeout_seconds": TIMEOUT_SECONDS, "memory_limit_bytes": MEMORY_BYTES,
                "samples_per_implementation": 1, "solutions_expected": 92,
                "measurement": "temps mural du processus, construction du ROBDD et comptage"}
    results = []
    for name in IMPLEMENTATIONS:
        print(f"Mesure de {name} (limite : {TIMEOUT_SECONDS} s)…", flush=True)
        item = run_one(worker, name)
        results.append(item)
        print(f"  {item['status']} : {item.get('seconds')} s", flush=True)
    with open(data, "w", encoding="utf-8") as f:
        json.dump({"metadata": metadata, "results": results}, f, indent=2, ensure_ascii=False)
        f.write("\n")
    make_plot(results, metadata, svg)
    print(f"Graphique : {svg}\nDonnées : {data}")


if __name__ == "__main__":
    main()
