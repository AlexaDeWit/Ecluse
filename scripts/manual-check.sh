#!/usr/bin/env bash
# Check what the manual copies from the code: each log message on the look-up page is still in the
# source, and each image tag names the version in ecluse.cabal.
set -euo pipefail

messages=web/content/docs/log-messages.md
bad=0

# Every table row that is not a heading must parse, so a mistyped one cannot escape the check.
row='^| `[^|]*` | [^|]* | [^|]* |$'
unread="$(grep '^ *|' "$messages" | grep -v -e '^| The line contains |' -e '^| --- |' -e "$row")" || true
if [[ -n "$unread" ]]; then
  printf '%s: this row does not start with a quoted message and hold three cells: %s\n' "$messages" "$unread" >&2
  bad=1
fi

quoted="$(grep "$row" "$messages" | cut -d'|' -f2 | grep -o '`[^`]*`' | tr -d '`')" || true
[[ -n "$quoted" ]] || { echo "$messages: no log message found in its tables" >&2; exit 1; }
while IFS= read -r message; do
  # The line must hold a string, so a comment that keeps an old message does not count.
  found="$(grep -rhF --include='*.hs' -- "$message" src core/src runtime/src | grep -v '^ *--')" || true
  [[ "$found" == *'"'* ]] && continue
  echo "$messages: no source writes this message: $message" >&2
  bad=1
done <<< "$quoted"

version="$(sed -n 's/^version:[[:space:]]*//p' ecluse.cabal)"
while IFS= read -r tag; do
  [[ "${tag##*:}" == "$version" ]] && continue
  echo "$tag: this image tag is not version $version from ecluse.cabal" >&2
  bad=1
done < <(grep -rnoE 'alexadewit/ecluse:[A-Za-z0-9._-]*[A-Za-z0-9]' web/content)

exit "$bad"
