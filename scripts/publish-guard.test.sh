#!/usr/bin/env bash
# Deterministic unit test for publish-guard.sh. A scratch repository stands in for the checkout of
# `main`, with a side branch for a commit nobody merged. Run via `task test-scripts`.
set -euo pipefail

here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT
cd "$work"

commit() {
  git -c user.name=test -c user.email=test@example.invalid -c commit.gpgsign=false \
    commit --quiet --allow-empty -m "$1"
  git rev-parse HEAD
}
git init --quiet --initial-branch=main .
released="$(commit "test: released")"
git checkout --quiet -b side
unmerged="$(commit "test: unmerged")"
git checkout --quiet main
commit "test: later" >/dev/null
git checkout --quiet -b merged
inside="$(commit "test: inside a merged branch")"
git checkout --quiet main
git -c user.name=test -c user.email=test@example.invalid -c commit.gpgsign=false \
  merge --quiet --no-ff -m "test: merge" merged

fail=0
# $1 name, $2 expected exit, $3 expected output, then overrides of a good tag push.
check() {
  local name="$1" want="$2" text="$3" rc=0
  shift 3
  env GITHUB_REPOSITORY=AlexaDeWit/Ecluse GITHUB_EVENT_NAME=push GITHUB_REF=refs/tags/v9.9.9 \
    GITHUB_SHA="$released" GITHUB_WORKFLOW_SHA="$released" IMAGE_TAG=9.9.9 "$@" \
    bash "$here/publish-guard.sh" >out 2>&1 || rc=$?
  if [ "$rc" = "$want" ] && grep -qF -- "$text" out; then
    printf 'ok   - %s\n' "$name"
  else
    printf 'FAIL - %s (exit %s)\n' "$name" "$rc" && cat out
    fail=1
  fi
}

check "a tag on an earlier commit of main passes" 0 "main pointed at $released"
check "a dispatch from main passes" 0 "main pointed at $released" \
  GITHUB_EVENT_NAME=workflow_dispatch GITHUB_REF=refs/heads/main IMAGE_TAG=9.9.9-rc.1
check "a tag on an unmerged commit is refused" 1 "main never pointed at commit $unmerged" \
  GITHUB_SHA="$unmerged" GITHUB_WORKFLOW_SHA="$unmerged"
check "a tag on a commit inside a merged branch is refused" 1 "main never pointed at commit $inside" \
  GITHUB_SHA="$inside" GITHUB_WORKFLOW_SHA="$inside"
check "a workflow file from an unmerged commit is refused" 1 "main never pointed at commit $unmerged" \
  GITHUB_WORKFLOW_SHA="$unmerged"
check "a commit the checkout does not know is refused" 1 "main never pointed at commit" \
  GITHUB_SHA=0123456789012345678901234567890123456789
check "an image tag that differs from the git tag is refused" 1 "not refs/tags/v9.9.8" IMAGE_TAG=9.9.8
check "a branch push is refused" 1 "not refs/tags/v9.9.9" GITHUB_REF=refs/heads/v9.9.9
check "a dispatch from another branch is refused" 1 "not refs/heads/main" \
  GITHUB_EVENT_NAME=workflow_dispatch GITHUB_REF=refs/heads/side
check "a pull request is refused" 1 "cannot publish" GITHUB_EVENT_NAME=pull_request
check "another repository is refused" 1 "signs for AlexaDeWit/Ecluse only" GITHUB_REPOSITORY=other/Ecluse

exit "$fail"
