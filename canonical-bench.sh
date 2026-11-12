#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "${BASH_SOURCE[0]}")"
dune build --profile release bench/material_worker.exe bench/rss_monitor.exe bin/main.exe
python3 bench/canonical_benchmark.py --game chess \
  --worker _build/default/bench/material_worker.exe --monitor _build/default/bench/rss_monitor.exe \
  --output bench/canonical-chess.json "$@"
python3 bench/canonical_order_pair.py \
  --worker _build/default/bench/material_worker.exe --monitor _build/default/bench/rss_monitor.exe \
  --reference bench/canonical-chess.json --output bench/canonical-chess-orders.json "$@"
python3 bench/canonical_benchmark.py --game connect4 \
  --worker _build/default/bin/main.exe --monitor _build/default/bench/rss_monitor.exe \
  --output bench/canonical-connect4.json "$@"
