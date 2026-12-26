#!/usr/bin/env bash
#
# Decide whether publish.yml may sign for the run that called it. The caller's workflow file comes
# from the tagged commit, and any repository can call a public one, so nothing the caller says is
# taken on trust. A run passes when its commit is one that `main` itself has pointed at, because
# `main` moves only by merging a pull request. A merge commit also brings in the commits of its
# branch, which nobody reviewed one by one, so those are refused.
#
# Run by publish.yml from a full checkout of `main`. Reads GitHub's own variables, which describe
# the calling run, and IMAGE_TAG.
#
# Usage: IMAGE_TAG=0.4.0 scripts/publish-guard.sh
set -euo pipefail

die() {
  printf 'publish-guard: %s\n' "$*" >&2
  exit 1
}

[ "${GITHUB_REPOSITORY:?}" = "AlexaDeWit/Ecluse" ] ||
  die "called from $GITHUB_REPOSITORY. This workflow signs for AlexaDeWit/Ecluse only"

case "${GITHUB_EVENT_NAME:?}" in
  push) want="refs/tags/v${IMAGE_TAG:?}" ;;
  workflow_dispatch) want="refs/heads/main" ;;
  *) die "a '$GITHUB_EVENT_NAME' event cannot publish. A release is a tag push, and a rehearsal a dispatch" ;;
esac
[ "${GITHUB_REF:?}" = "$want" ] || die "the run is for $GITHUB_REF, not $want"

on_main() {
  local commit
  commit="$(git rev-parse --quiet --verify "$1^{commit}")" || return 1
  git rev-list --first-parent HEAD | grep -xF "$commit" >/dev/null
}

# The commit that is built, and the one the calling workflow file came from.
for sha in "${GITHUB_SHA:?}" "${GITHUB_WORKFLOW_SHA:?}"; do
  on_main "$sha" ||
    die "main never pointed at commit $sha. Merge it first, then tag the merged commit"
done

printf 'publish-guard: main pointed at %s, called for %s\n' "$GITHUB_SHA" "$GITHUB_REF"
