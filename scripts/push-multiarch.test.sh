#!/usr/bin/env bash
# Deterministic unit test for push-multiarch.sh. Stub `skopeo` and `regctl` on PATH stand in for
# the assembly and the registry, so no network is needed. Run via `task test-scripts`.
set -euo pipefail

here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT
mkdir "$work/bin"
printf '#!/usr/bin/env bash\n' > "$work/bin/skopeo"
cat > "$work/bin/regctl" <<'STUB'
#!/usr/bin/env bash
case "$1 $2 $3" in
  "image config "*) printf '%s' "${3##*:}" ;;
  "manifest get ocidir:"*) printf '%s' "$TEST_INDEX" ;;
  "manifest head ocidir:"*) printf '%s' "$TEST_BUILT" ;;
  "manifest head "*) printf '%s' "$TEST_PUBLISHED" ;;
  "image copy "*) printf '%s\n' "$4" >> "$TEST_WORK/pushes" ;;
esac
STUB
chmod +x "$work/bin/skopeo" "$work/bin/regctl"

digest() { printf 'sha256:%064d' "$1"; }
index() {
  printf '{"manifests":[{"digest":"%s","platform":{"os":"linux","architecture":"amd64"}},{"digest":"%s","platform":{"os":"linux","architecture":"arm64"}}]}' "$1" "$2"
}

fail=0
# $1 built index digest, $2 published index digest, $3 index document. Leaves stdout in out.
push() {
  : > "$work/pushes"
  PATH="$work/bin:$PATH" TEST_WORK="$work" TEST_BUILT="$1" TEST_PUBLISHED="$2" TEST_INDEX="$3" \
    bash "$here/push-multiarch.sh" registry.test/ecluse 1.2.3 amd64.tar arm64.tar > "$work/out" 2> "$work/err"
}

printf 'index-digest=%s\namd64-digest=%s\narm64-digest=%s\n' "$(digest 1)" "$(digest 2)" "$(digest 3)" > "$work/expected"
if push "$(digest 1)" "$(digest 1)" "$(index "$(digest 2)" "$(digest 3)")" && cmp -s "$work/out" "$work/expected" &&
  [ "$(cat "$work/pushes")" = registry.test/ecluse:1.2.3 ]; then
  echo "ok   - prints the assembled digests once the tag resolves to the index"
else
  echo "FAIL - a matching push" && cat "$work/out" "$work/err"
  fail=1
fi

if push "$(digest 1)" "$(digest 9)" "$(index "$(digest 2)" "$(digest 3)")" || [ -s "$work/out" ]; then
  echo "FAIL - a tag that resolves to another index still printed digests" && cat "$work/out"
  fail=1
else
  echo "ok   - prints no digest when the tag resolves to another index"
fi

if push "$(digest 1)" "$(digest 1)" "$(index "$(digest 2)" null)" || [ -s "$work/out" ] || [ -s "$work/pushes" ]; then
  echo "FAIL - an unreadable platform digest reached the push" && cat "$work/out" "$work/pushes"
  fail=1
else
  echo "ok   - pushes nothing when a platform digest is unreadable"
fi

exit "$fail"
