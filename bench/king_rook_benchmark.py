#!/usr/bin/env python3
"""Mesure le classement roi-tour contre roi, sans extraction de variantes."""
import argparse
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


def run_one(worker, monitor, backend, timeout, memory_mib):
    with tempfile.TemporaryFile() as out, tempfile.TemporaryFile() as err:
        process = subprocess.Popen(
            [monitor, "--exec", str(timeout), str(memory_mib * 1024 * 1024),
             str(out.fileno()), str(err.fileno()), worker, backend],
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


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("worker", help="Exécutable king_rook_worker")
    parser.add_argument("monitor", help="Exécutable rss_monitor")
    parser.add_argument("output", help="Fichier JSON des mesures")
    parser.add_argument("--timeout", type=float, default=30, help="Secondes par backend")
    parser.add_argument("--memory-mib", type=int, default=1536, help="Limite d'espace virtuel par backend")
    parser.add_argument("--backends", nargs="+", choices=BACKENDS, default=BACKENDS)
    args = parser.parse_args()
    if args.timeout <= 0 or args.memory_mib <= 0:
        parser.error("Les limites doivent être positives")
    worker, monitor = os.path.abspath(args.worker), os.path.abspath(args.monitor)
    results = []
    for backend in args.backends:
        print(f"Mesure de {backend}…", flush=True)
        result = run_one(worker, monitor, backend, args.timeout, args.memory_mib)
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
    print(f"Résultats : {args.output}", flush=True)
    if not any(r["status"] == "ok" for r in results) or any(
            r["status"] in ("error", "mismatch") for r in results):
        raise SystemExit(1)


if __name__ == "__main__":
    main()
