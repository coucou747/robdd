#!/usr/bin/env python3
"""Compare les implémentations sur le petit plateau Puissance 4 4x3."""
import json
import os
import platform
from pathlib import Path
import signal
import subprocess
import sys
import tempfile

import plot


WINNER_PREFIX = "Résultat depuis la position initiale"


def run_one(main, monitor, implementation, width, height, align, timeout, memory_bytes):
    args = [main, "--width", str(width), "--height", str(height), "--align", str(align), "--gravity",
            "--implementation", implementation, "--c-stats"]
    with tempfile.TemporaryFile() as out, tempfile.TemporaryFile() as err:
        process = subprocess.Popen(
            [monitor, "--exec", str(timeout), str(memory_bytes),
             str(out.fileno()), str(err.fileno()), *args],
            stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True,
            pass_fds=(out.fileno(), err.fileno()), start_new_session=True)
        try:
            report, monitor_error = process.communicate(timeout=timeout + 10)
        except subprocess.TimeoutExpired as exc:
            try:
                os.killpg(process.pid, signal.SIGKILL)
            except ProcessLookupError:
                pass
            process.communicate()
            raise RuntimeError("Le superviseur RSS n'a pas répondu") from exc
        if process.returncode != 0:
            raise RuntimeError(f"Échec du superviseur RSS : {monitor_error.strip()}")
        exit_code, timed_out, rss_kib, seconds = report.split()
        exit_code, timed_out = int(exit_code), int(timed_out)
        rss_kib, seconds = int(rss_kib), float(seconds)
        out.seek(0)
        stdout = out.read().decode("utf-8", errors="replace")
        err.seek(0)
        stderr = err.read().decode("utf-8", errors="replace")
        winner_line = next((line for line in stdout.splitlines()
                            if line.startswith(WINNER_PREFIX)), None)
        winner = (winner_line.split(") : ", 1)[1] if winner_line and ") : " in winner_line
                  else winner_line) if winner_line else None
        c_calls_line = next((line for line in stdout.splitlines()
                             if line.startswith("BENCH_C_CALLS_TOTAL ")), None)
        c_calls = int(c_calls_line.split()[1]) if c_calls_line else None
        cache_line = next((line for line in stdout.splitlines()
                           if line.startswith("BENCH_C68_CACHE ")), None)
        and_cache = json.loads(cache_line.split(" ", 1)[1]) if cache_line else None
        if timed_out:
            status = "timeout"
        elif exit_code != 0:
            status = "memory" if ("out of memory" in stderr.lower() or
                                  "allocation failure" in stderr.lower()) else "error"
        elif winner is None:
            status = "error"
        else:
            status = "ok"
        return {"implementation": implementation, "status": status,
                "seconds": round(seconds, 4), "peak_rss_kib": rss_kib,
                "winner": winner, "c_calls": c_calls, "exit_code": exit_code,
                "and_cache": and_cache,
                "stderr": stderr[-2000:] if status == "error" else None}


def main():
    if len(sys.argv) < 10:
        raise SystemExit("Usage : connect4_benchmark.py MAIN RSS_MONITOR SORTIE.svg SORTIE.json "
                         "WIDTH HEIGHT ALIGN TIMEOUT MEMORY_BYTES IMPLEMENTATION...")
    main_exe, monitor, svg_path, output_path = map(os.path.abspath, sys.argv[1:5])
    width, height, align, timeout, memory_bytes = map(int, sys.argv[5:10])
    implementations = sys.argv[10:]
    results = []
    for implementation in implementations:
        print(f"Mesure de {implementation}…", flush=True)
        result = run_one(main_exe, monitor, implementation, width, height, align,
                         timeout, memory_bytes)
        results.append(result)
        print(f"  {result['status']} : {result['seconds']} s, "
              f"RSS {result['peak_rss_kib'] / 1024:.1f} Mio, "
              f"{result['c_calls']} appels C, "
              f"résultat : {result['winner'] or 'n.d.'}", flush=True)
    data = {
        "metadata": {
            "problem_label": f"Puissance 4 {width}×{height} · alignement {align} · gravité",
            "cpu": plot.cpu_name(),
            "platform": platform.platform(),
            "ocaml": subprocess.run(["ocamlc", "-version"], capture_output=True,
                                     text=True, check=True).stdout.strip(),
            "timeout_seconds": timeout,
            "memory_limit_bytes": memory_bytes,
            "samples_per_implementation": 1,
        },
        "configuration": {"width": width, "height": height, "align": align, "gravity": True},
        "timeout_seconds": timeout,
        "memory_limit_bytes": memory_bytes,
        "results": results,
    }
    Path(output_path).write_text(json.dumps(data, indent=2, ensure_ascii=False) + "\n",
                                 encoding="utf-8")
    plot.make_plot(results, data["metadata"], svg_path)
    print(f"Graphique enregistré dans {svg_path}\nRésultats enregistrés dans {output_path}")


if __name__ == "__main__":
    main()
