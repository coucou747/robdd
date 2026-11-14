#!/usr/bin/env python3
"""Mesure le classement roi-tour contre roi, sans extraction de variantes."""
import argparse
from html import escape
import json
import os
import platform
import signal
import subprocess
import tempfile
import sys
from pathlib import Path

EXPECTED_COUNTS = {"white_to_move_winning": 175168, "white_to_move_drawn": 3612,
                   "black_to_move_winning": 201700, "black_to_move_drawn": 25856}

BACKENDS = ["plain", "complemented", "table", "c", "c64", "c65", "c66", "c67", "c68", "c68-noalloc"]


def cpu_name():
    try:
        for line in Path("/proc/cpuinfo").read_text(encoding="utf-8").splitlines():
            if line.startswith("model name"):
                return line.split(":", 1)[1].strip()
    except OSError:
        pass
    return platform.processor() or "unknown"


def rss_kib(raw):
    if sys.platform.startswith("linux"):
        return raw
    if sys.platform == "darwin":
        return (raw + 1023) // 1024
    raise RuntimeError("Mesure RSS prise en charge sous Linux et macOS uniquement")


def run_one(worker, monitor, backend, timeout, memory_mib, workers=4, segments=256):
    with tempfile.TemporaryFile() as out, tempfile.TemporaryFile() as err:
        process = subprocess.Popen(
            [monitor, "--exec", str(timeout), str(memory_mib * 1024 * 1024),
             str(out.fileno()), str(err.fileno()), worker, backend] +
            (["--workers", str(workers), "--segments", str(segments)] if backend == "c68mt" else []),
            stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True,
            pass_fds=(out.fileno(), err.fileno()), start_new_session=True)
        try:
            report, monitor_error = process.communicate(timeout=timeout + 10)
        except BaseException:
            try:
                os.killpg(process.pid, signal.SIGKILL)
            except ProcessLookupError:
                pass
            process.communicate()
            raise
        if process.returncode != 0:
            raise RuntimeError(f"Échec du superviseur RSS : {monitor_error.strip()}")
        exit_code, timed_out, raw_rss, seconds = report.split()
        out.seek(0)
        stdout = out.read().decode("utf-8", errors="replace")
        err.seek(0)
        stderr = err.read().decode("utf-8", errors="replace")
        result = {"backend": backend, "seconds": round(float(seconds), 3),
                  "peak_rss_kib": rss_kib(int(raw_rss)), "exit_code": int(exit_code)}
        lines = [line for line in stdout.splitlines() if line.startswith("BENCH_COUNTS ")]
        if int(timed_out):
            result["status"] = "timeout"
        elif int(exit_code) != 0:
            result["status"] = "memory" if any(word in stderr.lower() for word in
                ("out of memory", "out_of_memory", "allocation failure")) else "error"
            result["stderr"] = stderr[-2000:]
        elif len(lines) != 1:
            result.update(status="error", stderr="Résultat manquant ou multiple", stdout=stdout[-2000:])
        else:
            try:
                ww, wd, bw, bd = map(int, lines[0].split()[1:])
                result.update(status="ok", counts={"white_to_move_winning": ww, "white_to_move_drawn": wd,
                                                     "black_to_move_winning": bw, "black_to_move_drawn": bd})
            except ValueError:
                result.update(status="error", stderr="Résultat invalide", stdout=stdout[-2000:])
        return result


def render_svg(data, path):
    """Deux mesures par backend ; le RSS d'un processus arrêté est partiel."""
    results, metadata = data["results"], data["metadata"]
    timeout = float(metadata["timeout_seconds"])
    max_time = max([timeout] + [float(r.get("seconds") or 0) for r in results]) or 1
    max_rss = max([float(r.get("peak_rss_kib") or 0) / 1024 for r in results] + [1])
    left, time_width, rss_left, rss_width = 215, 355, 760, 310
    top, step = 160, 45
    grid_bottom = top + max(0, len(results) - 1) * step + 25
    height = grid_bottom + 125
    body = [
        f'<svg xmlns="http://www.w3.org/2000/svg" width="1230" height="{height}" viewBox="0 0 1230 {height}">',
        '<title>Benchmark ROBDD : roi et tour contre roi</title>',
        '<desc>Temps de classification et pic de mémoire par backend. Les limites de temps et les mesures de mémoire partielles sont indiquées.</desc>',
        '<defs><pattern id="timeout" width="8" height="8" patternTransform="rotate(45)" patternUnits="userSpaceOnUse"><rect width="8" height="8" fill="#e2e8f0"/><line x1="0" y1="0" x2="0" y2="8" stroke="#64748b" stroke-width="2"/></pattern></defs>',
        '<rect width="100%" height="100%" fill="#f8fafc"/>',
        '<g font-family="DejaVu Sans,Arial,sans-serif" fill="#0f172a">',
        f'<text x="45" y="42" font-size="23" font-weight="bold">{escape(str(metadata.get("title", "Roi et tour contre roi · classement ROBDD")))}</text>',
        f'<text x="45" y="72" font-size="14" fill="#475569">{escape(str(metadata.get("subtitle", "Construction et comptage, sans extraction de variante ni couches de distance")))}</text>',
        f'<text x="{left}" y="121" font-size="16" font-weight="bold">Temps mural (s)</text>',
        f'<text x="{rss_left}" y="121" font-size="16" font-weight="bold">Pic RSS (Mio)</text>',
    ]
    for i in range(5):
        fraction = i / 4
        for x, width, value in ((left, time_width, max_time), (rss_left, rss_width, max_rss)):
            tick_x = x + fraction * width
            body.append(f'<line x1="{tick_x:.1f}" y1="135" x2="{tick_x:.1f}" y2="{grid_bottom}" stroke="#cbd5e1"/>')
            body.append(f'<text x="{tick_x:.1f}" y="{grid_bottom + 20}" text-anchor="middle" font-size="11" fill="#64748b">{fraction * value:.0f}</text>')
    for i, result in enumerate(results):
        y = top + i * step
        name = escape(str(result["backend"]))
        status = result["status"]
        color = "#2563eb" if result["backend"] in ("plain", "complemented", "table") else "#0f766e"
        if status == "timeout":
            fill, label = "url(#timeout)", f"≥ {timeout:g} s · limite"
            time_value = timeout
        elif status != "ok":
            fill, label = "#fca5a5", f"{status} · {float(result.get('seconds') or 0):.2f} s"
            time_value = float(result.get("seconds") or 0)
        else:
            fill = color
            time_value = float(result["seconds"])
            label = f"{time_value:.2f} s"
        rss = float(result.get("peak_rss_kib") or 0) / 1024
        time_end, rss_end = left + time_width * time_value / max_time, rss_left + rss_width * rss / max_rss
        marker = " *" if status != "ok" else ""
        body.extend([
            f'<text x="{left - 18}" y="{y + 5}" text-anchor="end" font-size="14" fill="#334155">{name}</text>',
            f'<rect x="{left}" y="{y - 13}" width="{max(0, time_end - left):.1f}" height="26" rx="3" fill="{fill}"/>',
            f'<text x="{time_end + 8:.1f}" y="{y + 5}" font-size="12">{escape(label)}</text>',
            f'<rect x="{rss_left}" y="{y - 13}" width="{max(0, rss_end - rss_left):.1f}" height="26" rx="3" fill="{fill}"/>',
            f'<text x="{rss_end + 8:.1f}" y="{y + 5}" font-size="12">{rss:.1f} Mio{marker}</text>',
        ])
    cpu = escape(str(metadata.get("cpu", "inconnu")))
    ocaml = escape(str(metadata.get("ocaml", "inconnu")))
    memory = float(metadata["memory_limit_mib"])
    body.extend([
        f'<text x="45" y="{grid_bottom + 56}" font-size="12" fill="#475569">* Exécution interrompue : pic RSS observé jusqu’à l’arrêt.</text>',
        f'<text x="45" y="{grid_bottom + 80}" font-size="11" fill="#64748b">{cpu} · OCaml {ocaml} · 1 mesure / backend · limite : {memory:g} Mio d’espace virtuel</text>',
        '</g></svg>',
    ])
    Path(path).write_text("\n".join(body) + "\n", encoding="utf-8")


def main():
    if len(sys.argv) == 4 and sys.argv[1] == "--render":
        data = json.loads(Path(sys.argv[2]).read_text(encoding="utf-8"))
        render_svg(data, sys.argv[3])
        return
    parser = argparse.ArgumentParser(description=__doc__, epilog="Pour redessiner sans relancer : --render MESURES.json GRAPHIQUE.svg")
    parser.add_argument("worker", help="Exécutable king_rook_worker")
    parser.add_argument("monitor", help="Exécutable rss_monitor")
    parser.add_argument("output", help="Fichier JSON des mesures")
    parser.add_argument("--svg", help="Fichier SVG (par défaut : même nom que le JSON)")
    parser.add_argument("--timeout", type=float, default=30, help="Secondes par backend")
    parser.add_argument("--memory-mib", type=int, default=1536, help="Limite d'espace virtuel par backend")
    parser.add_argument("--backends", nargs="+", choices=BACKENDS + ["c68mt"], default=BACKENDS)
    parser.add_argument("--workers", type=int, default=4)
    parser.add_argument("--segments", type=int, default=256)
    args = parser.parse_args()
    if args.timeout <= 0 or args.memory_mib <= 0:
        parser.error("Les limites doivent être positives")
    worker, monitor = os.path.abspath(args.worker), os.path.abspath(args.monitor)
    results = []
    for backend in args.backends:
        print(f"Mesure de {backend}…", flush=True)
        result = run_one(worker, monitor, backend, args.timeout, args.memory_mib, args.workers, args.segments)
        if result["status"] == "ok" and result["counts"] != EXPECTED_COUNTS:
            result["status"] = "mismatch"
        results.append(result)
        print(f"  {result['status']} : {result['seconds']:.3f} s, "
              f"RSS {result['peak_rss_kib']/1024:.1f} Mio", flush=True)
    data = {"metadata": {"problem": "roi et tour contre roi, traits distincts, tour capturée incluse",
                          "platform": platform.platform(), "cpu": cpu_name(),
                          "ocaml": subprocess.run(["ocamlc", "-version"], capture_output=True,
                                                  text=True, check=True).stdout.strip(),
                          "timeout_seconds": args.timeout,
                          "memory_limit_mib": args.memory_mib, "samples_per_backend": 1},
            "results": results}
    Path(args.output).write_text(json.dumps(data, indent=2, ensure_ascii=False) + "\n", encoding="utf-8")
    svg = args.svg or str(Path(args.output).with_suffix(".svg"))
    render_svg(data, svg)
    print(f"Résultats : {args.output} ; graphique : {svg}", flush=True)
    if not any(r["status"] == "ok" for r in results) or any(
            r["status"] in ("error", "mismatch") for r in results):
        raise SystemExit(1)


if __name__ == "__main__":
    main()
