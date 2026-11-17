#!/bin/sh
# Local MCC 2026 adapter; no registration or submission.
set -eu
mcc_source=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
exec python3 "$mcc_source/scripts/mcc_benchkit.py" --repository "$mcc_source"
