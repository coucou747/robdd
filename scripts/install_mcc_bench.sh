#!/usr/bin/env bash
set -euo pipefail

repo=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")/.." && pwd -P)
state="${XDG_STATE_HOME:-$HOME/.local/state}/mcc-bench"
units="${XDG_CONFIG_HOME:-$HOME/.config}/systemd/user"
cd -- "$repo"

manager=(systemctl --user)
if ! "${manager[@]}" show-environment >/dev/null 2>&1; then
    manager+=("--machine=$(id -un)@.host")
    if ! "${manager[@]}" show-environment >/dev/null; then
        echo 'mcc-bench requires access to your systemd user manager.' >&2
        exit 1
    fi
fi
if [[ ! -f data_mcc/corpus/2026/receipt.json ]]; then
    /usr/bin/python3 -B scripts/mcc_data.py fetch --edition 2026
fi
/usr/bin/python3 -B scripts/mcc_bench.py --state "$state" --prepare

uid=$(id -u)
if [[ $(loginctl show-user "$uid" --property=Linger --value) != yes ]]; then
    loginctl enable-linger "$uid"
fi

mkdir -p -- "$units"
unit=$(mktemp "$units/.mcc-bench.XXXXXX")
trap 'rm -f -- "$unit"' EXIT
/usr/bin/python3 -B - "$repo/scripts/mcc_bench.py" "$state" > "$unit" <<'PY'
import sys

def quote(value):
    return '"' + (value.replace('\\', '\\\\').replace('"', '\\"')
                  .replace('%', '%%').replace('$', '$$')
                  .replace('\n', '\\n').replace('\r', '\\r')) + '"'

print(f"""[Unit]
Description=MCC 2026 continuous benchmarks

[Service]
Type=exec
ExecStart=/usr/bin/python3 -B {quote(sys.argv[1])} --state {quote(sys.argv[2])}
Delegate=memory
DelegateSubgroup=supervisor
KillMode=mixed
TimeoutStopSec=60s
Restart=on-failure
RestartSec=10s
UMask=0077

[Install]
WantedBy=default.target""")
PY
chmod 644 "$unit"
mv -f -- "$unit" "$units/mcc-bench.service"
"${manager[@]}" daemon-reload
"${manager[@]}" enable mcc-bench.service
"${manager[@]}" restart mcc-bench.service

/usr/bin/python3 -B - <<'PY'
import time
from http.client import HTTPConnection

url = 'http://127.0.0.1:8765'
for attempt in range(30):
    connection = HTTPConnection('127.0.0.1', 8765, timeout=1)
    try:
        connection.request('GET', '/api/v1/summary')
        if connection.getresponse().status == 200:
            break
    except OSError:
        pass
    finally:
        connection.close()
    time.sleep(1)
else:
    raise SystemExit('mcc-bench did not become ready. See journalctl --user -u mcc-bench.service')
print(url)
PY
