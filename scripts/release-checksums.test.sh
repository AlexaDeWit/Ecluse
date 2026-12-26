#!/usr/bin/env bash
# Deterministic unit test for release-checksums.sh. Run via `task test-scripts`.
set -euo pipefail

here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
script="$here/release-checksums.sh"
work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT
cd "$work"

lines=""
for arch in amd64 arm64; do
  mkdir -p "artifacts/image-$arch" "artifacts/sbom-$arch"
  echo "image $arch" >"artifacts/image-$arch/image-$arch.tar"
  echo "sbom $arch" >"artifacts/sbom-$arch/ecluse.spdx.json"
  lines+="$(bash "$script" write "$arch" "artifacts/image-$arch/image-$arch.tar" "artifacts/sbom-$arch/ecluse.spdx.json")"$'\n'
done

fail=0
# $1 name, $2 expected exit, $3 the checksums, $4 the expected exit of `form` when it differs.
check() {
  local rc=0 form=0
  CHECKSUMS="$3" bash "$script" check artifacts >out 2>&1 || rc=$?
  CHECKSUMS="$3" bash "$script" form >>out 2>&1 || form=$?
  if [ "$rc" = "$2" ] && [ "$form" = "${4:-$2}" ]; then printf 'ok   - %s\n' "$1"; else printf 'FAIL - %s (exit %s)\n' "$1" "$rc" && cat out && fail=1; fi
}

check "the built files pass" 0 "$lines"
check "no checksums at all fail" 1 ""
check "a missing line fails" 1 "$(tail -n +2 <<<"$lines")"
check "one architecture twice and the other never fails" 1 "$(for _ in 1 2; do head -n 2 <<<"$lines"; done)"
check "an extra line fails" 1 "$lines$(head -n 1 <<<"$lines" | sed 's/image-amd64/other/g')"
check "a line of anything else fails" 1 "${lines}something else"
check "a line that is no checksum fails" 1 "${lines/image-amd64\/image/image-amd64\/x}"
echo replaced >artifacts/image-arm64/image-arm64.tar
check "a replaced image fails" 1 "$lines" 0
echo "image arm64" >artifacts/image-arm64/image-arm64.tar
echo replaced >artifacts/sbom-amd64/ecluse.spdx.json
check "a replaced SBOM fails" 1 "$lines" 0
rm artifacts/sbom-amd64/ecluse.spdx.json
check "a missing file fails" 1 "$lines" 0
if bash "$script" write amd64 missing artifacts/sbom-arm64/ecluse.spdx.json >out 2>&1; then
  echo "FAIL - the build stops when it has no file to sum" && fail=1
else
  echo "ok   - the build stops when it has no file to sum"
fi

exit "$fail"
