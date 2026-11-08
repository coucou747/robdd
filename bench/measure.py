"""Mesure chaque worker avec le pic RSS fourni par wait4, indépendamment du GC."""
import os
import signal
import subprocess
import sys
import tempfile


def _rss_kib(raw):
    # Linux fournit des Kio, macOS des octets. Ne pas deviner sur les autres OS.
    if sys.platform.startswith("linux"):
        return raw
    if sys.platform == "darwin":
        return (raw + 1023) // 1024
    raise RuntimeError("Mesure du pic RSS prise en charge sous Linux et macOS uniquement")


def _tail(file, limit=65536):
    file.seek(0, os.SEEK_END)
    size = file.tell()
    file.seek(max(0, size - limit))
    return file.read().decode("utf-8", errors="replace")


def run_one(monitor, worker, name, timeout_seconds, memory_bytes):
    """Le superviseur léger isole la mesure de la mémoire du lanceur Python."""
    with tempfile.TemporaryFile() as out, tempfile.TemporaryFile() as err:
        process = subprocess.Popen(
            [monitor, worker, name, str(timeout_seconds), str(memory_bytes),
             str(out.fileno()), str(err.fileno())],
            stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True,
            pass_fds=(out.fileno(), err.fileno()), start_new_session=True)
        try:
            report, monitor_error = process.communicate(timeout=timeout_seconds + 10)
        except subprocess.TimeoutExpired as exc:
            # Le superviseur ne doit pas laisser un worker orphelin en cas de panne.
            try:
                os.killpg(process.pid, signal.SIGKILL)
            except ProcessLookupError:
                pass
            process.communicate()
            raise RuntimeError("Le superviseur RSS n'a pas répondu") from exc
        except BaseException:
            try:
                os.killpg(process.pid, signal.SIGKILL)
            except ProcessLookupError:
                pass
            process.communicate()
            raise
        if process.returncode != 0:
            raise RuntimeError(f"Échec du superviseur RSS : {monitor_error.strip()}")
        try:
            exit_text, timeout_text, rss_text, elapsed_text = report.split()
            exit_code, timed_out = int(exit_text), int(timeout_text)
            peak_rss_kib, elapsed = _rss_kib(int(rss_text)), float(elapsed_text)
        except (TypeError, ValueError) as exc:
            raise RuntimeError(f"Réponse invalide du superviseur RSS : {report!r}") from exc
        if peak_rss_kib <= 0:
            raise RuntimeError("Le système n'a pas fourni de pic RSS pour le worker")
        stdout, stderr = _tail(out), _tail(err)
        result = {"implementation": name, "peak_rss_kib": peak_rss_kib}
        if timed_out:
            return {**result, "status": "timeout", "seconds": None}
        if exit_code == 0 and "BENCH_RESULT 92" in stdout.splitlines():
            return {**result, "status": "ok", "seconds": round(elapsed, 4), "solutions": 92}
        message = stderr.lower()
        kind = "memory" if "out of memory" in message or "out_of_memory" in message else "error"
        return {**result, "status": kind, "seconds": round(elapsed, 4),
                "exit_code": exit_code, "stdout": stdout[-2000:], "stderr": stderr[-2000:]}
