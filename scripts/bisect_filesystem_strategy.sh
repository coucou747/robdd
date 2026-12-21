#!/bin/bash
# Bisect the strategy decision, not a timing threshold or a solved verdict.
set -uo pipefail
if [[ ${1:-} == probe ]]; then
  fixture=$2
  logs=$3
  revision=$(git rev-parse HEAD)
  mkdir -p "$logs"
  if ! opam exec -- dune build bisect_probe/selection.exe > "$logs/$revision-build.log" 2>&1; then
    exit 125
  fi
  opam exec -- _build/default/bisect_probe/selection.exe \
    "$fixture/model.pnml" "$fixture/properties.xml" \
    > "$logs/$revision.json" 2> "$logs/$revision-stderr.log"
  result=$?
  printf '%s selection-status=%s\n' "$revision" "$result"
  case $result in 0|1) exit "$result";; *) exit 125;; esac
fi
set -e
script=$(realpath "$0")
project=$(git -C "$(dirname "$script")" rev-parse --show-toplevel)
work=${1:-$(mktemp -d /tmp/filesystem-strategy-bisect.XXXXXX)}
good=${2:-fba79a8}
bad=${3:-HEAD}
fixture=$project/test_mcc/fixtures/filesystem_ltl12
mkdir -p "$work"
work=$(realpath "$work")
opam switch show
git clone --shared --no-checkout "$project" "$work/repo"
git -C "$work/repo" checkout --detach "$bad"
mkdir "$work/repo/bisect_probe"
cp "$project/test_mcc/support/filesystem_strategy_probe.ml" "$work/repo/bisect_probe/selection.ml"
cat > "$work/repo/bisect_probe/dune" <<'DUNE'
(executable (name selection) (modules selection) (libraries lib_mcc unix yojson))
DUNE
cd "$work/repo"
good=$(git rev-parse "$good")
bad=$(git rev-parse "$bad")
logs=$work/results
set +e
bash "$script" probe "$fixture" "$logs"
status=$?
set -e
if [[ $status != 1 ]]; then
  echo 'The new endpoint does not select on-the-fly; refusing this bracket.' >&2
  exit 2
fi
git checkout --detach "$good"
set +e
bash "$script" probe "$fixture" "$logs"
status=$?
set -e
if [[ $status != 0 ]]; then
  echo 'The old endpoint does not select forward-reachable; refusing this bracket.' >&2
  exit 2
fi
git bisect start --term-new=on-the-fly --term-old=forward-reachable "$bad" "$good"
git bisect run bash "$script" probe "$fixture" "$logs" | tee "$work/bisect-output.log"
git bisect log > "$work/bisect.log"
printf 'Strategy bisect results: %s\n' "$work"
