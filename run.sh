#!/usr/bin/env bash
set -euo pipefail

cd "$(dirname "${BASH_SOURCE[0]}")"

# Arguments par défaut. Des arguments fournis à run.sh les remplacent tous.
if (($# == 0)); then
  set -- --width 7 --height 4 --align 3 --gravity --implementation c68
fi

# Compile en mode release avant de démarrer la mesure. Le temps et la mémoire
# rapportés concernent uniquement le solveur, pas la compilation Dune.
dune build --profile release bin/main.exe

printf 'Lancement : bin/main.exe'
printf ' %q' "$@"
printf '\n\n'

# wait4 récupère le temps et le pic RSS auprès du noyau, sans échantillonnage
# périodique pendant le calcul. Cela fonctionne aussi quand « time » n'existe
# que comme mot-clé intégré à Bash.
exec python3 - _build/default/bin/main.exe "$@" <<'PY'
import os
import signal
import sys
import time

def decimal(value, digits=1):
    return f"{value:.{digits}f}".replace(".", ",")

def human_duration(seconds):
    tenths = round(seconds * 10)
    hours, remainder = divmod(tenths, 36_000)
    minutes, remainder = divmod(remainder, 600)
    whole_seconds, fraction = divmod(remainder, 10)
    tail = f"{whole_seconds},{fraction} s"
    if hours:
        return f"{hours} h {minutes} min {tail}"
    if minutes:
        return f"{minutes} min {tail}"
    return tail

def human_memory(kib):
    size = float(kib) * 1024
    units = ("o", "Kio", "Mio", "Gio", "Tio")
    unit_index = 0
    while size >= 1024 and unit_index < len(units) - 1:
        size /= 1024
        unit_index += 1
    return f"{decimal(size, 2)} {units[unit_index]}"

command = sys.argv[1:]
started = time.monotonic()
pid = os.fork()
if pid == 0:
    try:
        os.execv(command[0], command)
    except OSError as error:
        print(f"run.sh: impossible de lancer {command[0]} : {error}", file=sys.stderr)
        os._exit(127)

_, status, usage = os.wait4(pid, 0)
elapsed = time.monotonic() - started
peak_kib = usage.ru_maxrss
if sys.platform == "darwin":
    peak_kib //= 1024
print(f"\nTemps écoulé : {human_duration(elapsed)}", file=sys.stderr)
print(f"Pic mémoire RSS : {human_memory(peak_kib)}", file=sys.stderr)
if os.WIFEXITED(status):
    raise SystemExit(os.WEXITSTATUS(status))
if os.WIFSIGNALED(status):
    raise SystemExit(128 + os.WTERMSIG(status))
raise SystemExit(1)
PY
