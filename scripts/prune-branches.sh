#!/usr/bin/env bash
# Delete finished branches, for .github/workflows/branch-cleanup.yml. A branch is finished when
#   - its pull request was merged into main and the branch still sits on that request's last
#     commit. Merges are squashed, so git ancestry never shows this.
#   - it is named experiment/, probe/ or check/, and nothing was pushed to it for 14 days.
# An open pull request from or into a branch keeps it, and so does one closed without a merge.
# main, protected branches, renovate/ and keep/ are never touched. Whatever is left, or in doubt,
# is listed as undecided for a maintainer.
#
# It only lists what it would delete unless DELETE_FINISHED_BRANCHES is "true". Needs REPO
# (owner/name), and to delete, GH_TOKEN with contents: write and any git repository as the working
# directory. Each line carries the full commit, so
#   gh api "repos/$REPO/git/refs" -f ref=refs/heads/<branch> -f sha=<commit>
# restores a deleted branch.
set -euo pipefail

idle_days=14

# Every query names its fields, so an answer of another shape fails the checks below.
api() { gh api -X GET "repos/$REPO/$1" -f per_page=100 "${@:2}"; }

# Takes one branch and the API's answers about it, and prints "<verdict>\t<reason>".
decide="$(cat <<'JQ'
def commit: type == "string" and test("^[0-9a-f]{40}$");
def whole_pr:
  (.number | type) == "number" and (.state | IN("open", "closed")) and (.sha | commit)
  and (.merged | type) == "boolean" and (.same_repo | type) == "boolean"
  and (.head | type) == "string" and (.base | type) == "string";
def verdict($word; $why): "\($word)\t\($why)";

if ($prs + $into | all(whole_pr)) | not then verdict("undecided"; "a pull request came back incomplete")
else
  ($prs | map(select(.same_repo and .head == $branch.name))) as $own
  | ($own | map(select(.state == "open"))) as $open
  | ($into | map(select(.state == "open" and .base == $branch.name))) as $targeting
  | ($own | map(select(.state == "closed" and (.merged | not)))) as $rejected
  | ($own | map(select(.merged))) as $merged
  | ($merged | map(select(.base == "main" and .sha == $branch.sha))) as $landed
  | if ($open | length) > 0 then verdict("keep"; "#\($open[0].number) is open")
    elif ($targeting | length) > 0 then verdict("keep"; "#\($targeting[0].number) targets it")
    elif ($rejected | length) > 0 then verdict("undecided"; "#\($rejected[0].number) was closed without a merge")
    elif ($landed | length) > 0 then verdict("delete"; "#\($landed[0].number) merged this commit")
    elif $branch.name | test("^(experiment|probe|check)/") then
      if $pushes[0].after != $branch.sha then verdict("undecided"; "its last push is unknown")
      else ((now - ($pushes[0].timestamp | fromdateiso8601)) / 86400) as $age
        | if $age >= $idle_days then verdict("delete"; "throwaway, last pushed \($age | floor) days ago")
          else verdict("keep"; "throwaway, pushed in the last \($idle_days) days")
          end
      end
    elif ($merged | length) > 0 then
      verdict("undecided"; "#\($merged[0].number) merged, but not this commit into main")
    else verdict("undecided"; "no pull request")
    end
end
JQ
)"

# Prints one list of pull requests, or fails unless GitHub answered with lists. An empty answer
# must not read as "no pull requests".
pulls() {
  api pulls --paginate "$@" --jq 'if type != "array" then error("not a list") else map({number, state,
    merged: (.merged_at != null), sha: .head.sha, head: .head.ref, base: .base.ref,
    same_repo: ([.head.repo.id, .base.repo.id] | if all then .[0] == .[1] else null end)}) end' |
    jq -cse 'if length > 0 then add else error("no answer") end'
}

# Prints the verdict on one branch, given its row and name, or fails when any answer is missing or
# malformed. Callers test the result, which turns set -e off, so every step needs its &&.
judge() {
  local prs into pushes
  prs="$(pulls -f state=all -f head="${REPO%%/*}:$2")" &&
    into="$(pulls -f state=open -f base="$2")" &&
    pushes="$(api activity -f ref="refs/heads/$2" --jq '.[] | {after, timestamp}')" &&
    jq -rn --argjson branch "$1" --argjson idle_days "$idle_days" --argjson prs "$prs" \
      --argjson into "$into" --argjson pushes "$(jq -s . <<<"$pushes")" "$decide"
}

# Deletes the branch only if it still sits on the commit it was judged on. The server compares.
delete() {
  GIT_TERMINAL_PROMPT=0 git -c credential.helper= -c credential.helper='!gh auth git-credential' \
    push --quiet --force-with-lease="refs/heads/$1:$2" \
    "${GITHUB_SERVER_URL:-https://github.com}/$REPO.git" ":refs/heads/$1"
}

branches="$(api branches --paginate --jq '.[] | {name, sha: .commit.sha, protected}')"
if ! jq -es 'any(.name == "main") and all((.name | type) == "string" and (.name | length) > 0
    and (.sha | type) == "string" and (.sha | test("^[0-9a-f]{40}$"))
    and (.protected | type) == "boolean")' <<<"$branches" >/dev/null; then
  echo "prune: refusing an incomplete branch list, deleting nothing" >&2
  exit 1
fi

failed=0
report=()
mapfile -t rows <<<"$branches"
for row in "${rows[@]}"; do
  name="$(jq -r .name <<<"$row")"
  sha="$(jq -r .sha <<<"$row")"
  # A plain assignment, so a jq that dies stops the run instead of reading as "not spared".
  spared="$(jq '.protected or .name == "main" or (.name | test("^(renovate|keep)/"))' <<<"$row")"
  if [ "$spared" != false ]; then
    verdict=keep reason="never pruned"
  elif answer="$(judge "$row" "$name")" && [[ "$answer" == *$'\t'* ]]; then
    verdict="${answer%%$'\t'*}" reason="${answer#*$'\t'}"
  else
    verdict=undecided reason="GitHub's answer was missing or malformed" failed=1
  fi

  if [ "$verdict" = delete ]; then
    if [ "${DELETE_FINISHED_BRANCHES:-}" != true ]; then
      verdict="would delete"
    else
      # Logged first, so a run that stops midway still names the commit.
      echo "deleting $name at $sha"
      if delete "$name" "$sha"; then
        verdict=deleted
      else
        verdict=undecided reason="GitHub refused the delete, or the branch moved" failed=1
      fi
    fi
  fi
  line="$(printf '%-12s  %s  %s  (%s)' "$verdict" "$sha" "$name" "$reason")"
  echo "$line"
  report+=("$line")
done

# A branch name may hold Markdown, but no line here can close the fence.
if [ -n "${GITHUB_STEP_SUMMARY:-}" ]; then
  {
    echo '```text'
    printf '%s\n' "${report[@]}" | LC_ALL=C sort
    echo '```'
  } >>"$GITHUB_STEP_SUMMARY"
fi
exit "$failed"
