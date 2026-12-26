#!/usr/bin/env bash
# Deterministic unit test for how init-release.sh treats the vulnerability findings. A scratch
# repository stands in for origin, and stub `gh` and `task` commands answer for GitHub and the
# cabal version, so nothing is tagged or pushed. Run via `task test-scripts`.
set -euo pipefail

here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT
mkdir -p "$work/bin" "$work/scripts" "$work/owner"
cp "$here/init-release.sh" "$here/release-version.sh" "$work/scripts/"
printf '#!/usr/bin/env bash\necho completed/success\n' >"$work/bin/gh"
printf '#!/usr/bin/env bash\necho 9.9.9\n' >"$work/bin/task"
# shellcheck disable=SC2016 # expanded by the stub, not here
printf '#!/usr/bin/env bash\necho "findings for $1"\nexit "$TEST_FINDINGS_RC"\n' >"$work/scripts/release-findings.sh"
chmod +x "$work/bin/gh" "$work/bin/task"

git init --quiet --bare --initial-branch=main "$work/owner/repo.git"
git clone --quiet "$work/owner/repo.git" "$work/clone" 2>/dev/null
cd "$work/clone"
git checkout --quiet -B main
git -c user.name=test -c user.email=test@example.invalid -c commit.gpgsign=false \
  commit --quiet --allow-empty -m "test: first"
git push --quiet origin main

fail=0
# $1 name, $2 findings exit, $3 DRY_RUN, $4 expected exit, $5 expected output
check() {
  local rc=0
  PATH="$work/bin:$PATH" TEST_FINDINGS_RC="$2" DRY_RUN="$3" \
    bash "$work/scripts/init-release.sh" v9.9.9 >"$work/out" 2>&1 </dev/null || rc=$?
  if [ "$rc" = "$4" ] && grep -qF -- "$5" "$work/out" && [ -z "$(git tag)" ]; then
    printf 'ok   - %s\n' "$1"
  else
    printf 'FAIL - %s (exit %s)\n' "$1" "$rc" && cat "$work/out"
    fail=1
  fi
}

check "a rehearsal shows the findings and passes" 3 1 0 "findings for $work/owner/repo"
check "a rehearsal with nothing to decide passes" 0 1 0 "nothing created or pushed"
check "a rehearsal refuses when the scans are unreadable" 1 1 1 "could not read the vulnerability scans"
check "a run with no terminal creates no tag" 3 "" 1 "refusing to run without a terminal"

git push --quiet origin main:refs/tags/main
check "a tag named main on origin stops a rehearsal" 0 1 1 "origin has a tag named 'main'"

exit "$fail"
