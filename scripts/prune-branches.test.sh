#!/usr/bin/env bash
# Deterministic unit test for prune-branches.sh. A stub `gh` answers from a file and a bare git
# repository stands in for GitHub, so the deletes are real and no network is needed.
# Run via `task test-scripts`.
# shellcheck disable=SC2016 # The single quotes hold jq programs and a branch name to leave alone.
set -euo pipefail

here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT
mkdir "$work/bin"
# Answers as the REST API does, from {branches, pulls, pushes}. BREAK names the query to fail
# after a partial answer, LOOSE the pull request filter (head or base) to ignore, and MOVE a branch
# that takes a push once it has been judged. HOLLOW names the query to answer without a list: with
# {}, or with nothing at all when HOLLOW_BODY is empty.
cat >"$work/bin/gh" <<'STUB'
#!/usr/bin/env bash
set -euo pipefail
[ "$1 $2 $3" = "api -X GET" ] || { echo "unexpected: $*" >&2 && exit 1; }
path="${4#repos/owner/repo/}" filter="${*: -1}" paginate=no head="" base="" ref="" state=open
shift 4
while [ $# -gt 0 ]; do
  case "$1" in
    --paginate) paginate=yes ;;
    -f) case "$2" in head=* | base=* | ref=* | state=*) declare "${2%%=*}=${2#*=}" ;; esac && shift ;;
    --jq) shift ;;
  esac
  shift
done
query_name="$path${head:+:head}${base:+:base}"
if [ "${HOLLOW:-}" = "$query_name" ]; then
  [ -z "${HOLLOW_BODY-}" ] || jq -c "$filter" <<<"$HOLLOW_BODY"
  exit 0
fi
case "${LOOSE:-}" in
  head) [ -z "$head" ] || head="" ;;
  base) [ -z "$base" ] || { base="" && state=all; } ;;
esac
[ "$path" = activity ] || [ "$paginate" = yes ] || { echo "$path is not paginated" >&2 && exit 1; }
case "$path" in
  branches) query='.branches' ;;
  pulls) query='[.pulls[] | select(($head == "" or $head == "owner:" + .head.ref)
    and ($base == "" or $base == .base.ref) and ($state == "all" or .state == $state))]' ;;
  activity) query='[.pushes[] | select(.ref == $ref)]' ;;
  *) exit 1 ;;
esac
jq -c --arg head "$head" --arg base "$base" --arg ref "$ref" --arg state "$state" "$query" "$WORLD" | jq -c "$filter"
if [ "$path" = activity ] && [ "$ref" = "refs/heads/${MOVE:-}" ]; then
  git -C "$SEED" push -q --force "$GITHUB_SERVER_URL/owner/repo.git" "main~1:$ref"
fi
[ "${BREAK:-}" != "$query_name" ]
STUB
chmod +x "$work/bin/gh"

export WORLD="$work/world.json" SEED="$work/seed" GITHUB_SERVER_URL="file://$work/host"
export GIT_CONFIG_GLOBAL=/dev/null GIT_CONFIG_SYSTEM=/dev/null
remote="$work/host/owner/repo.git"
git init -q --bare "$remote"
git init -q -b main "$SEED"
cd "$SEED"
commit() {
  git -C "$SEED" -c user.name=test -c user.email=test@example.com commit -q --allow-empty -m "$1"
  git -C "$SEED" rev-parse HEAD
}
edit() { jq "$@" "$WORLD" >"$work/next" && mv "$work/next" "$WORLD"; }
# $1 name, $2 days since its last push, $3 protected.
branch() {
  local sha
  sha="$(commit "$1")"
  git -C "$SEED" push -q --force "$remote" "HEAD:refs/heads/$1"
  edit --arg name "$1" --arg sha "$sha" --argjson days "${2:-1}" --argjson protected "${3:-false}" '
    .branches += [{$name, commit: {$sha}, $protected}]
    | .pushes += [{ref: "refs/heads/\($name)", after: $sha, timestamp: (now - $days * 86400 | todate)}]'
}
# $1 number, $2 branch, $3 open|closed|merged, $4 base, $5 head commit, $6 head repository.
pull() {
  local sha="${5:-$(git -C "$remote" rev-parse "refs/heads/$2")}"
  edit --argjson number "$1" --arg ref "$2" --arg state "$3" --arg base "${4:-main}" --arg sha "$sha" --argjson repo "${6:-1}" '
    .pulls += [{$number, state: (if $state == "open" then "open" else "closed" end),
      merged_at: (if $state == "merged" then "2026-01-01T00:00:00Z" else null end),
      head: {$ref, $sha, repo: {id: $repo}}, base: {ref: $base, repo: {id: 1}}}]'
}
fresh() {
  git -C "$remote" for-each-ref --format='delete %(refname)' | git -C "$remote" update-ref --stdin
  echo '{"branches": [], "pulls": [], "pushes": []}' >"$WORLD"
  branch main 90 true
}

fail=0
result() { if [ "$1" = 0 ]; then echo "ok   - $2"; else echo "FAIL - $2" && cat "$work/out" && fail=1; fi; }
# $1 expected exit, then variables. The run's output lands in $work/out.
run() {
  local want="$1" rc=0
  shift
  env PATH="$work/bin:$PATH" REPO=owner/repo DELETE_FINISHED_BRANCHES=true GITHUB_STEP_SUMMARY="$work/summary" "$@" \
    bash "$here/prune-branches.sh" >"$work/out" 2>&1 || rc=$?
  [ "$rc" = "$want" ] || result 1 "exits $want, not $rc"
}
# $1 case, $2 branch, $3 verdict, $4 reason. The branch must be gone exactly when it reads deleted.
says() {
  local bad=0 there=yes line
  line="$(grep -F "  $2  ($4" "$work/out")" && [[ "$line" =~ ^$3\ +[0-9a-f]{40}\  ]] || bad=1
  git -C "$remote" show-ref -q --verify "refs/heads/$2" || there=no
  [ "$there" = "$([ "$3" = deleted ] && echo no || echo yes)" ] || bad=1
  result "$bad" "$1"
}

old="$(printf '0%.0s' {1..40})"
fresh
branch fix/merged 1 && pull 10 fix/merged merged
branch fix/moved 90 && pull 11 fix/moved merged main "$old"
branch fix/stacked 90 && pull 12 fix/stacked merged fix/moved
branch fix/reused 90 && pull 13 fix/reused merged && pull 14 fix/reused open
branch fix/retried 90 && pull 15 fix/retried merged main "$old" && pull 16 fix/retried merged
branch fix/base 90 && pull 17 fix/base merged && pull 18 fix/top open fix/base "$old"
branch fix/rejected 90 && pull 19 fix/rejected closed
branch fix/both 90 && pull 20 fix/both closed main "$old" && pull 21 fix/both merged
branch fix/namesake 90 && pull 22 fix/namesake merged main "" 2
branch chore-none 90
branch experiment/old 15
branch probe/old 14
branch check/old 90
branch experiment/new 13
branch experiment/open 90 && pull 23 experiment/open open
branch experiment/rejected 90 && pull 24 experiment/rejected closed
branch experiment/unpushed 90 && edit 'del(.pushes[-1])'
branch experiment/skewed 90 && edit --arg old "$old" '.pushes[-1].after = $old'
branch experiments/old 90
branch keep/paused 90 && pull 25 keep/paused merged
branch renovate/lib 90 && pull 26 renovate/lib merged
branch release/1 90 true && pull 27 release/1 merged
# A legal branch name that a shell must never evaluate.
hostile='experiment/$(touch${IFS}pwned)`id`&base=x'
branch "$hostile" 90

run 0 DELETE_FINISHED_BRANCHES=
says "without the switch a merged branch is only listed" fix/merged "would delete" "#10 merged this commit"
says "and so is an idle experiment" experiment/old "would delete" "throwaway, last pushed 15 days ago"
run 0 DELETE_FINISHED_BRANCHES=yes
says "any other value than true only lists" fix/merged "would delete" "#10"

: >"$work/summary"
run 0
says "a merged branch goes" fix/merged deleted "#10 merged this commit"
says "one that moved since stays" fix/moved undecided "#11 merged, but not this commit into main"
says "one merged into another branch stays" fix/stacked undecided "#12 merged, but not this commit into main"
says "a reused name with an open request stays" fix/reused keep "#14 is open"
says "the request that merged this commit counts, not an older one" fix/retried deleted "#16 merged this commit"
says "the target of an open request stays" fix/base keep "#18 targets it"
says "a request closed without a merge stays" fix/rejected undecided "#19 was closed without a merge"
says "even when a later one merged" fix/both undecided "#20 was closed without a merge"
says "a fork's branch of the same name proves nothing" fix/namesake undecided "no pull request"
says "any other name with no request stays" chore-none undecided "no pull request"
says "experiment/ goes after 14 days" experiment/old deleted "throwaway, last pushed 15 days ago"
says "probe/ goes on day 14" probe/old deleted "throwaway, last pushed 14 days ago"
says "check/ goes" check/old deleted "throwaway, last pushed 90 days ago"
says "a recent experiment stays" experiment/new keep "throwaway, pushed in the last 14 days"
says "an experiment with an open request stays" experiment/open keep "#23 is open"
says "an experiment closed without a merge stays" experiment/rejected undecided "#24 was closed without a merge"
says "an experiment with no known push stays" experiment/unpushed undecided "its last push is unknown"
says "one whose last push is not its commit stays" experiment/skewed undecided "its last push is unknown"
says "a near-miss prefix stays" experiments/old undecided "no pull request"
says "keep/ stays, even merged" keep/paused keep "never pruned"
says "renovate/ stays, even merged" renovate/lib keep "never pruned"
says "a protected branch stays, even merged" release/1 keep "never pruned"
says "main stays" main keep "never pruned"
says "a hostile name is only text" "$hostile" deleted "throwaway, last pushed 90 days ago"
[ ! -e pwned ] && grep -qF "  fix/merged  " "$work/summary" && [ "$(grep -c '^```' "$work/summary")" = 2 ]
result $? "the summary carries the same report"

for query in pulls:head pulls:base activity; do
  fresh
  branch experiment/old 90
  run 1 BREAK="$query"
  says "a failed $query answer keeps the branch and fails the run" experiment/old undecided "GitHub's answer was missing or malformed"
done

fresh
branch fix/merged && pull 10 fix/merged merged && edit '.pulls[0].head.sha = null'
run 0
says "an incomplete request keeps the branch" fix/merged undecided "a pull request came back incomplete"

for query in pulls:head pulls:base activity branches; do
  for body in '{}' ''; do
    fresh
    branch experiment/old 90
    run "$([ "$query" = activity ] && echo 0 || echo 1)" HOLLOW="$query" HOLLOW_BODY="$body"
    git -C "$remote" show-ref -q --verify refs/heads/experiment/old || { result 1 "a $query answer of '$body'" && continue; }
    result 0 "a $query answer of '$body' deletes nothing"
  done
done

fresh
branch fix/merged && pull 10 fix/merged merged && edit '.pulls[0].head.ref = null'
run 0 LOOSE=head
says "a request without its branch name keeps the branch" fix/merged undecided "a pull request came back incomplete"

for repos in '.head.repo = null' '.head.repo = null | .base.repo = null'; do
  for state in open closed merged; do
    fresh
    branch experiment/old 90 && pull 10 experiment/old "$state" && edit ".pulls[0] |= ($repos)"
    run 0
    says "$state, with $repos, keeps the branch" experiment/old undecided "a pull request came back incomplete"
  done
done

fresh
branch fix/base 90 && pull 10 fix/base merged && branch fix/top 90 && pull 11 fix/top open fix/base && edit '.pulls[1].state = null'
run 0 LOOSE=base
says "so does an incomplete request that targets it" fix/base undecided "a pull request came back incomplete"

fresh
branch chore-none 90
branch fix/other 90 && pull 10 fix/other open
for query in head base; do
  run 0 LOOSE="$query"
  says "requests of other branches do not count, should GitHub ignore the $query filter" chore-none undecided "no pull request"
done

fresh
edit '.branches[0].protected = false'
pull 10 main merged release/1
run 0
says "main stays, even unprotected" main keep "never pruned"

fresh
branch experiment/old 90
run 1 MOVE=experiment/old
says "a branch pushed to during the run stays" experiment/old undecided "GitHub refused the delete, or the branch moved"

# $1 case, $2 edit to the world, then variables. The whole run must stop with nothing deleted.
refuses() {
  local name="$1" change="$2" rc=0
  shift 2
  fresh
  branch experiment/old 90
  edit "$change"
  run 1 "$@"
  git -C "$remote" show-ref -q --verify refs/heads/experiment/old && ! grep -q "experiment/old" "$work/out" || rc=1
  result "$rc" "$name"
}
refuses "a failed branch list deletes nothing" . BREAK=branches
refuses "a branch list without main deletes nothing" 'del(.branches[0])'
refuses "an empty branch list deletes nothing" '.branches = []'
refuses "a branch without its protection flag deletes nothing" 'del(.branches[1].protected)'

exit "$fail"
