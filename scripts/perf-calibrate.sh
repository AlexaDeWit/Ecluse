#!/usr/bin/env bash
# Write the allocation budgets and the reference times of the performance-acceptance captures run
# from the allocation job of CI runs. For each run, saves its job's URL with `gh run view` and
# downloads its arm64 perf-allocation-report artifact, whose observations name each leg's figures.
#   perf-calibrate.sh <run-id>[,<run-id>...]
# acceptance/criteria.json takes every allocation figure from the first run. acceptance/times.json
# takes each leg's median time per processor, for each processor at least three of the runs were on,
# and keeps its other references. The downloads stay in a new directory under
# scratchpad/perf-calibrate/ for review. Needs gh and jq, from the dev shell.
set -euo pipefail

usage() {
  echo "usage: perf-calibrate.sh <run-id>[,<run-id>...]" >&2
  exit 2
}

[ "$#" -eq 1 ] || usage
IFS=, read -r -a runs <<< "$1"
[ "${#runs[@]}" -ge 1 ] || usage
for id in "${runs[@]}"; do
  case "$id" in '' | *[!0-9]*) usage ;; esac
done
[ "$(printf '%s\n' "${runs[@]}" | sort -u | wc -l)" -eq "${#runs[@]}" ] || usage

prefix="perf-allocation-report-ARM64-"
mkdir -p scratchpad/perf-calibrate
work="$(mktemp -d scratchpad/perf-calibrate/runs.XXXXXX)"
for id in "${runs[@]}"; do
  mkdir "$work/$id"
  gh run view "$id" --json jobs > "$work/$id/run.json"
  gh run download "$id" --pattern "$prefix*" --dir "$work/$id"
  artifacts=("$work/$id/$prefix"*)
  if [ "${#artifacts[@]}" -ne 1 ] || [ ! -f "${artifacts[0]}/perf-allocation-observations.json" ]; then
    echo "perf-calibrate.sh: run $id holds no single arm64 allocation report" >&2
    exit 1
  fi
  # The artifact's name ends in the commit the job checked out.
  jq --arg commit "${artifacts[0]##*"$prefix"}" --slurpfile run "$work/$id/run.json" '
    { commit: $commit,
      url: ([$run[0].jobs[] | select(.name | startswith("Allocation budgets")) | .url] | first // error("the run has no allocation job")),
      processor: (.conditions.processor // ""),
      legs: [.observations[] | {id, allocatedBytes: (.allocatedBytes // error("no figure for \(.id)")), milliseconds}] }
  ' "${artifacts[0]}/perf-allocation-observations.json" > "$work/$id/legs.json"
  cat "$work/$id/legs.json" >> "$work/legs.json"
done
echo "perf-calibrate.sh: the runs' records and artifacts are in $work" >&2

# A leg's ID is <ecosystem>/<package>/<leg>, and an npm package name can hold a slash.
# shellcheck disable=SC2016 # jq reads these variables, not the shell.
tree='def tree(figure): reduce .[] as $leg ({}; ($leg.id / "/") as $path | setpath([$path[0], ($path[1:-1] | join("/")), $path[-1]]; $leg | figure));'

jq --slurpfile runs "$work/legs.json" "$tree"'
  $runs[0] as $run
  | .calibration.commit = $run.commit
  | .calibration.runs = [$run.url]
  | del(.calibration.sourcesByEcosystem)
  | .allocatedBytes = ($run.legs | tree(.allocatedBytes))
' acceptance/criteria.json > "$work/criteria.json"

jq --slurpfile runs "$work/legs.json" "$tree"'
  reduce ($runs | group_by(.processor)[] | select(length >= 3 and .[0].processor != "")) as $same (.;
    .processors[$same[0].processor] = {
      runs: ($same | map(.url)),
      milliseconds: ($same[0].legs | tree(.id as $id | [$same[].legs[] | select(.id == $id) | .milliseconds] | sort | .[(length - 1) / 2 | floor]))
    })
' acceptance/times.json > "$work/times.json"

mv "$work/criteria.json" acceptance/criteria.json
mv "$work/times.json" acceptance/times.json
jq -rs 'group_by(.processor)[] | "\(.[0].processor | if . == "" then "an unnamed processor" else . end): \(length) run(s), \(if length >= 3 and .[0].processor != "" then "reference written" else "reference unchanged" end)"' "$work/legs.json"
