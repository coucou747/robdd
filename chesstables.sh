#!/usr/bin/env bash
set -euo pipefail

cd "$(dirname "${BASH_SOURCE[0]}")"

# Accepte aussi la forme courte : ./chesstables.sh 4
if (($# > 0)) && [[ "$1" != -* ]]; then
  requested_max_pieces="$1"
  shift
  set -- --max-pieces "$requested_max_pieces" "$@"
fi
if (($# == 1)) && [[ "$1" == --help || "$1" == -h ]]; then
  exec python3 bench/material_benchmark.py --help
fi

dune build --profile release bench/material_worker.exe
exec python3 bench/material_benchmark.py _build/default/bench/material_worker.exe \
  bench/material.json --svg bench/material.svg \
  --reference bench/material_reference.json "$@"
