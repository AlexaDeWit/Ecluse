#!/usr/bin/env bash
# Check what the manual copies from the code: each log message on the look-up page is still in the
# source, and each image tag names the version in ecluse.cabal.
set -euo pipefail

messages=web/content/docs/log-messages.md
bad=0

quoted="$(sed -n 's/^| \(`[^|]*\) | .* | .* |$/\1/p' "$messages" | grep -o '`[^`]*`' | tr -d '`')" || true
[[ -n "$quoted" ]] || { echo "$messages: no log message found in its tables" >&2; exit 1; }
while IFS= read -r message; do
  grep -rqF --include='*.hs' -- "$message" src core/src runtime/src && continue
  echo "$messages: no source writes this message: $message" >&2
  bad=1
done <<< "$quoted"

version="$(sed -n 's/^version:[[:space:]]*//p' ecluse.cabal)"
while IFS= read -r tag; do
  [[ "${tag##*:}" == "$version" ]] && continue
  echo "$tag: this image tag is not version $version from ecluse.cabal" >&2
  bad=1
done < <(grep -rnoE 'alexadewit/ecluse:[0-9]+\.[0-9]+\.[0-9]+' web/content)

exit "$bad"
