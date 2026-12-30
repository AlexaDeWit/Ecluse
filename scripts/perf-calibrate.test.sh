#!/usr/bin/env bash
# Deterministic unit test for perf-calibrate.sh. A stub `gh` on PATH writes each run's record and
# observations, so no network or build is needed. Run via `task test-scripts`.
set -euo pipefail

here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
script="$here/perf-calibrate.sh"

work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT
mkdir -p "$work/bin" "$work/repo/acceptance"
# A run's figures follow its ID: 1<n> ran on processor A, 2<n> on processor B, and 30 names no figures.
cat > "$work/bin/gh" <<'STUB'
#!/usr/bin/env bash
# gh run view <id> --json jobs   |   gh run download <id> --pattern <glob> --dir <dir>
id="$3"
case "$1 $2" in
  "run view") printf '{"jobs": [{"name": "Other", "url": "no"}, {"name": "Allocation budgets (committed captures)", "url": "https://example.test/%s"}]}\n' "$id" ;;
  "run download")
    dir="$7/perf-allocation-report-ARM64-sha$id"
    mkdir -p "$dir"
    case "$id" in 1*) processor=A ;; *) processor=B ;; esac
    if [ "$id" = 30 ]; then
      printf '{"conditions": {}, "observations": [{"id": "npm/react/full", "outcome": "passed"}]}\n' > "$dir/perf-allocation-observations.json"
    else
      printf '{"conditions": {"processor": "%s"}, "observations": [{"id": "npm/@babel/core/full", "outcome": "passed", "allocatedBytes": %s000, "milliseconds": %s.5}]}\n' "$processor" "$id" "$id" > "$dir/perf-allocation-observations.json"
    fi ;;
  *) exit 1 ;;
esac
STUB
chmod +x "$work/bin/gh"
export PATH="$work/bin:$PATH"
fail=0

reset_files() {
  printf '{"_note": "n", "calibration": {"commit": "old", "runs": ["old"], "sourcesByEcosystem": {}, "marginPercent": 1}, "allocatedBytes": {"npm": {"gone": {"full": 1}}}}\n' > "$work/repo/acceptance/criteria.json"
  printf '{"marginPercent": 25, "processors": {"B": {"runs": ["old"], "milliseconds": {}}}}\n' > "$work/repo/acceptance/times.json"
}

expect_exit() {
  local name="$1" want="$2" got=0
  shift 2
  reset_files
  (cd "$work/repo" && bash "$script" "$@" > /dev/null 2>&1) || got=$?
  [ "$got" -eq "$want" ] || { echo "FAIL: $name: exited $got, not $want" >&2; fail=1; }
}

expect_json() {
  local name="$1" file="$2" filter="$3" want="$4" got
  got="$(jq -c "$filter" "$work/repo/acceptance/$file")"
  [ "$got" = "$want" ] || { echo "FAIL: $name: $got, not $want" >&2; fail=1; }
}

expect_exit "no runs" 2
expect_exit "a run that is not an ID" 2 11,abc
expect_exit "an empty run" 2 11,,12
expect_exit "a run named twice" 2 11,11
expect_exit "a run without figures" 5 30
expect_json "a refused run changes nothing" criteria.json .calibration.commit '"old"'

# Three runs on A and one on B: the first run gives the allocation, A its median, and B stays.
expect_exit "a calibration" 0 12,11,21,13
expect_json "allocation" criteria.json .allocatedBytes '{"npm":{"@babel/core":{"full":12000}}}'
expect_json "allocation source" criteria.json .calibration '{"commit":"sha12","runs":["https://example.test/12"],"marginPercent":1}'
expect_json "median time" times.json '.processors.A' '{"runs":["https://example.test/12","https://example.test/11","https://example.test/13"],"milliseconds":{"npm":{"@babel/core":{"full":12.5}}}}'
expect_json "too few runs" times.json '.processors.B.runs' '["old"]'

[ "$fail" -eq 0 ] && echo "perf-calibrate.sh: all cases passed"
exit "$fail"
