#!/usr/bin/env bash
# Unit test for manual-check.sh over a small stand-in checkout. Run via `task test-scripts`.
set -euo pipefail

here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT
cd "$work"
mkdir -p src core/src runtime/src web/content/docs
echo 'version:       1.2.3' > ecluse.cabal
echo 'line = "could not read the queue: " <> reason' > core/src/Log.hs
page=web/content/docs/log-messages.md
start=web/content/docs/try.md

fail=0
# $1 name, $2 expected exit, $3 expected output.
check() {
  local out status=0
  out="$(bash "$here/manual-check.sh" 2>&1)" || status=$?
  if [[ "$status" != "$2" || "$out" != *"$3"* ]]; then
    printf 'FAIL %s: exit %s, output: %s\n' "$1" "$status" "$out" >&2
    fail=1
  fi
}

row() { printf '| The line contains | Meaning | Action |\n| --- | --- | --- |\n| %s | A fault. | Check `x`. |\n' "$1"; }

row '`could not read the queue: `' > "$page"
echo 'ghcr.io/alexadewit/ecluse:1.2.3 proxy' > "$start"
check "a page that matches the source passes" 0 ""

row '`could not read the queue: ` with `no longer written`' > "$page"
check "a message that the source lost fails" 1 "no source writes this message: no longer written"

echo 'no table' > "$page"
check "a page with no messages fails" 1 "no log message found"

row '`could not read the queue: `' > "$page"
echo 'ghcr.io/alexadewit/ecluse:1.2.2 proxy' > "$start"
check "an old image tag fails" 1 "$start:1:alexadewit/ecluse:1.2.2: this image tag is not version 1.2.3"

[[ "$fail" == 0 ]] && echo "manual-check: all cases passed"
exit "$fail"
