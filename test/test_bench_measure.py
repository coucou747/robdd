#!/usr/bin/env python3
"""Vérifie que le RSS mesuré est propre à chaque processus, même interrompu."""
import importlib.util
from pathlib import Path
import sys
import tempfile

spec = importlib.util.spec_from_file_location("benchmark_measure", sys.argv[1])
measure = importlib.util.module_from_spec(spec)
spec.loader.exec_module(measure)

monitor = str(Path(sys.argv[2]).resolve())
# Le pic mémoire du lanceur ne doit pas contaminer celui du worker.
parent_memory = bytearray(128 * 1024 * 1024)
for i in range(0, len(parent_memory), 4096): parent_memory[i] = 1

with tempfile.TemporaryDirectory() as directory:
    worker = Path(directory) / "worker.py"
    worker.write_text(f'''#!{sys.executable}
import sys
import time
mode = sys.argv[1]
if mode == "large":
    data = bytearray(80 * 1024 * 1024)
    for i in range(0, len(data), 4096): data[i] = 1
elif mode == "timeout":
    data = bytearray(24 * 1024 * 1024)
    for i in range(0, len(data), 4096): data[i] = 1
    time.sleep(5)
elif mode == "memory":
    sys.stderr.write("Fatal error: exception Out of memory\\n")
    sys.exit(2)
print("BENCH_RESULT 92")
''', encoding="utf-8")
    worker.chmod(0o755)
    memory_limit = 512 * 1024**2
    large = measure.run_one(monitor, str(worker), "large", 5, memory_limit)
    small = measure.run_one(monitor, str(worker), "small", 5, memory_limit)
    assert large["status"] == small["status"] == "ok"
    assert small["peak_rss_kib"] < 96 * 1024
    # La deuxième mesure ne doit pas hériter du maximum de la première.
    assert large["peak_rss_kib"] > small["peak_rss_kib"] + 50 * 1024
    wrong = measure.run_one(monitor, str(worker), "small", 5, memory_limit, expected=40320)
    assert wrong["status"] == "error"
    timed = measure.run_one(monitor, str(worker), "timeout", 1, memory_limit)
    assert timed["status"] == "timeout" and timed["seconds"] is None
    assert timed["peak_rss_kib"] >= 20 * 1024
    failed = measure.run_one(monitor, str(worker), "memory", 5, memory_limit)
    assert failed["status"] == "memory" and failed["peak_rss_kib"] > 0
