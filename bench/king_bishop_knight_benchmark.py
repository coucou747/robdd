#!/usr/bin/env python3
"""Mesure le classement symbolique roi-fou-cavalier contre roi."""
import argparse
import json
import os
import platform
import signal
import subprocess
import sys
import tempfile
from pathlib import Path
sys.dont_write_bytecode = True
from king_rook_benchmark import BACKENDS, cpu_name, rss_kib, render_svg

# https://oeis.org/A274683 — positions, sans symétrie, avec les Blancs au trait.
OEIS_WHITE = [1840, 1200, 3216, 15960, 39752, 45192, 48396, 40408, 42720,
              56240, 95208, 142084, 189592, 190296, 139684, 118004, 114200,
              119780, 127480, 216552, 350136, 484868, 576832, 584456,
              729040, 949808, 1278384, 1531500, 1434268, 859400, 261004,
              33580, 1104]


def run_one(worker, monitor, backend, timeout, memory_mib, max_plies, workers=4, segments=256):
    with tempfile.TemporaryFile() as out, tempfile.TemporaryFile() as err:
        args = [worker, backend] + ([] if max_plies is None else ["--max-plies", str(max_plies)])
        if backend == "c68mt":
            args += ["--workers", str(workers), "--segments", str(segments)]
        process = subprocess.Popen(
            [monitor, "--exec", str(timeout), str(memory_mib * 1024 * 1024),
             str(out.fileno()), str(err.fileno()), *args], stdout=subprocess.PIPE,
            stderr=subprocess.PIPE, text=True, pass_fds=(out.fileno(), err.fileno()), start_new_session=True)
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
                  "peak_rss_kib": rss_kib(int(raw_rss)), "exit_code": int(exit_code), "layers": []}
        try:
            for line in stdout.splitlines():
                parts = line.split()
                if parts and parts[0] == "BENCH_LAYER" and len(parts) == 4:
                    result["layers"].append({"turn": parts[1], "plies": int(parts[2]), "positions": int(parts[3])})
                elif parts and parts[0] == "BENCH_COMPLETE" and len(parts) == 2:
                    result["complete"] = parts[1] == "true"
                elif parts and parts[0] == "BENCH_COUNTS" and len(parts) == 5:
                    ww, wd, bw, bd = map(int, parts[1:])
                    result["counts"] = {"white_to_move_winning": ww,
                        "white_to_move_drawn": None if wd < 0 else wd,
                        "black_to_move_winning": bw, "black_to_move_drawn": None if bd < 0 else bd}
        except ValueError:
            result.update(status="error", stderr="Sortie non numérique", stdout=stdout[-2000:])
            return result
        if int(timed_out):
            result["status"] = "timeout"
        elif int(exit_code) != 0:
            result["status"] = "memory" if any(word in stderr.lower() for word in
                ("out of memory", "out_of_memory", "allocation failure")) else "error"
            result["stderr"] = stderr[-2000:]
        elif "counts" not in result or "complete" not in result:
            result.update(status="error", stderr="Résultat manquant", stdout=stdout[-2000:])
        else:
            result["status"] = "ok"
        for layer in result["layers"]:
            if layer["turn"] == "white" and layer["plies"] % 2 == 1:
                index = (layer["plies"] - 1) // 2
                expected = OEIS_WHITE[index] if index < len(OEIS_WHITE) else 0
                if layer["positions"] != expected:
                    result.update(status="mismatch", stderr=f"OEIS à {layer['plies']} demi-coups : attendu {expected}")
                    break
            if layer["turn"] == "black" and layer["plies"] == 0 and layer["positions"] != 464:
                result.update(status="mismatch", stderr="Mats initiaux : attendu 464")
                break
        if "complete" in result:
            result["winning_counts_are_lower_bounds"] = not result["complete"]
        if result["status"] == "ok":
            last_plies = max((layer["plies"] for layer in result["layers"]), default=-1)
            if not result["complete"] and (max_plies is None or last_plies != max_plies):
                result.update(status="error", stderr="Profondeur de calcul incomplète")
            if result["complete"]:
                expected = {"white_to_move_winning": 10822184, "white_to_move_drawn": 53320,
                            "black_to_move_winning": 11188168, "black_to_move_drawn": 2472416}
                if result["counts"] != expected:
                    result.update(status="mismatch", stderr="Totaux KBNK différents de la référence")
        return result


def summarize_log(path, output):
    """Conserve uniquement les couches terminées d'un calcul C68."""
    lines = Path(path).read_text(encoding="utf-8").splitlines()
    layers = []
    complete = False
    totals = None
    for line in lines:
        parts = line.split()
        if len(parts) == 4 and parts[0] == "BENCH_LAYER":
            turn, plies, positions = parts[1], int(parts[2]), int(parts[3])
            if turn not in ("white", "black"):
                raise ValueError("Trait inconnu")
            if turn == "white":
                idx = (plies - 1) // 2
                expected = OEIS_WHITE[idx] if 0 <= idx < len(OEIS_WHITE) else 0
                if plies % 2 != 1 or positions != expected:
                    raise ValueError(f"La couche {plies} diffère de l'OEIS")
            layers.append({"turn": turn, "plies": plies, "positions": positions})
        elif len(parts) == 2 and parts[0] == "BENCH_COMPLETE":
            complete = parts[1] == "true"
        elif len(parts) == 5 and parts[0] == "BENCH_COUNTS":
            ww, wd, bw, bd = map(int, parts[1:])
            totals = {"white_to_move_winning": ww, "white_to_move_drawn": None if wd < 0 else wd,
                      "black_to_move_winning": bw, "black_to_move_drawn": None if bd < 0 else bd}
    if not layers:
        raise ValueError("Aucune couche terminée dans le journal")
    if complete:
        expected = {"white_to_move_winning": 10822184, "white_to_move_drawn": 53320,
                    "black_to_move_winning": 11188168, "black_to_move_drawn": 2472416}
        white = [layer["positions"] for layer in layers if layer["turn"] == "white"]
        if totals != expected or white[:len(OEIS_WHITE)] != OEIS_WHITE:
            raise ValueError("Le point fixe diffère des références de tables de finales")
    result = {"complete": complete, "backend": "c68", "state_bits": 26,
              "knight_and_bishop_present_for_mates": True,
              "reference_white": "https://oeis.org/A274683",
              "reference_note": "Les couches blanches calculées ont été comparées à la source.",
              "note": ("Point fixe atteint." if complete else
                       "Un instantané incomplet ne détermine pas le total des nulles."),
              "layers": layers, "totals_present_only": totals if complete else None}
    Path(output).write_text(json.dumps(result, ensure_ascii=False, indent=2) + "\n", encoding="utf-8")


def main():
    if len(sys.argv) == 4 and sys.argv[1] == "--summarize":
        summarize_log(sys.argv[2], sys.argv[3])
        return
    if len(sys.argv) == 4 and sys.argv[1] == "--render":
        render_svg(json.loads(Path(sys.argv[2]).read_text(encoding="utf-8")), sys.argv[3])
        return
    parser = argparse.ArgumentParser(description=__doc__, epilog="--render MESURES.json GRAPHIQUE.svg ou --summarize JOURNAL ANALYSE.json")
    parser.add_argument("worker")
    parser.add_argument("monitor")
    parser.add_argument("output")
    parser.add_argument("--svg")
    parser.add_argument("--timeout", type=float, default=45)
    parser.add_argument("--memory-mib", type=int, default=3072)
    parser.add_argument("--max-plies", type=int, default=5)
    parser.add_argument("--full", action="store_true", help="Poursuivre jusqu'au point fixe")
    parser.add_argument("--backends", nargs="+", choices=BACKENDS + ["c68mt"], default=BACKENDS)
    parser.add_argument("--workers", type=int, default=4)
    parser.add_argument("--segments", type=int, default=256)
    args = parser.parse_args()
    if args.timeout <= 0 or args.memory_mib <= 0 or args.max_plies < 0:
        parser.error("Les limites doivent être positives")
    max_plies = None if args.full else args.max_plies
    results = []
    reference = None
    for backend in args.backends:
        print(f"Mesure de {backend}…", flush=True)
        result = run_one(os.path.abspath(args.worker), os.path.abspath(args.monitor), backend,
                         args.timeout, args.memory_mib, max_plies, args.workers, args.segments)
        if result["status"] == "ok":
            signature = (result["complete"], result["counts"], result["layers"])
            if reference is None:
                reference = signature
            elif signature != reference:
                result.update(status="mismatch", stderr="Résultat différent des autres backends")
        results.append(result)
        print(f"  {result['status']} : {result['seconds']:.3f} s, RSS {result['peak_rss_kib']/1024:.1f} Mio, "
              f"{len(result['layers'])} couches", flush=True)
    subtitle = ("Point fixe complet" if max_plies is None else f"Jusqu’à {max_plies} demi-coups") + " · positions légales, pièces présentes"
    data = {"metadata": {"problem": "roi-fou-cavalier contre roi", "title": "Roi, fou et cavalier contre roi · ROBDD",
                          "subtitle": subtitle, "platform": platform.platform(), "cpu": cpu_name(),
                          "ocaml": subprocess.run(["ocamlc", "-version"], capture_output=True, text=True, check=True).stdout.strip(),
                          "timeout_seconds": args.timeout, "memory_limit_mib": args.memory_mib,
                          "cpu_affinity": sorted(os.sched_getaffinity(0)) if hasattr(os, "sched_getaffinity") else None,
                          "max_plies": max_plies, "samples_per_backend": 1,
                          "white_layers_source": "https://oeis.org/A274683"}, "results": results}
    Path(args.output).write_text(json.dumps(data, indent=2, ensure_ascii=False) + "\n", encoding="utf-8")
    svg = args.svg or str(Path(args.output).with_suffix(".svg"))
    render_svg(data, svg)
    print(f"Résultats : {args.output} ; graphique : {svg}", flush=True)
    if not any(r["status"] == "ok" for r in results) or any(r["status"] in ("error", "mismatch") for r in results):
        raise SystemExit(1)


if __name__ == "__main__":
    main()
