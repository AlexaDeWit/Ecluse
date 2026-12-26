#!/usr/bin/env bash
#
# Ask GHCR whether a credential may push the image, without pushing anything. It starts a blob
# upload and cancels it: no tag, no manifest and no bytes reach the package.
#
# publish.yml runs both forms. `refused` checks from `main`, before the approval, that a workflow's
# own token cannot push, which is what stops an edited workflow from publishing. `login` checks the
# token that only the `release` environment holds, and logs in with it. See
# docs/architecture/release-supply-chain.md, "Who can push to the registry".
#
# REGISTRY_USER and REGISTRY_TOKEN are the credential. Neither is ever printed or passed as an
# argument.
#
# Usage: scripts/registry-access.sh refused|login <image>   (such as ghcr.io/alexadewit/ecluse)
set -euo pipefail

mode="${1:-}"
image="${2:-}"
setup='See "Registry access" in runbooks/release.md'

die() {
  printf 'registry-access: %s\n' "$*" >&2
  exit 1
}

case "$mode" in refused | login) ;; *) die "usage: registry-access.sh refused|login <image>" ;; esac
[[ "$image" =~ ^ghcr\.io/[a-z0-9._/-]+$ ]] || die "'$image' is not a ghcr.io image"
path="${image#ghcr.io/}"

if [ -z "${REGISTRY_TOKEN:-}" ]; then
  [ "$mode" = refused ] || die "the \`release\` environment gave no GHCR_TOKEN secret, so nothing was pushed or signed. $setup"
  die "the workflow's own token is missing"
fi
[ -n "${REGISTRY_USER:-}" ] || die "REGISTRY_USER is unset"
[[ "$REGISTRY_TOKEN" =~ ^[A-Za-z0-9_.-]+$ ]] ||
  die "the token holds a character that no GitHub token has, such as a space or a line break. $setup"

work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT

# Prints the HTTP status, or 000 without an answer. curl reads the credential from stdin, which
# keeps it out of the process list.
request() { # $1 a curl config with the credential, then curl arguments
  local config="$1"
  shift
  printf '%s\n' "$config" | curl --config - --silent --show-error --max-time 60 --output "$work/body" --dump-header "$work/head" \
    --write-out '%{http_code}' "$@" || true
}

# $1 the access to ask for. Leaves the session in $work/body.
login() {
  request "user = \"$REGISTRY_USER:$REGISTRY_TOKEN\"" "https://ghcr.io/token?service=ghcr.io&scope=repository:$path:$1"
}
bearer() {
  jq -er '.token | select(type == "string" and test("^[^\"\\\\\\s]+$")) | "header = \"Authorization: Bearer \(.)\""' "$work/body" ||
    die "GHCR's login gave no session"
}

# The credential must be genuine and able to read, or a refused push would prove nothing.
status="$(login pull)"
if [ "$status" = 401 ] || [ "$status" = 403 ]; then
  [ "$mode" = refused ] ||
    die "GHCR rejects GHCR_TOKEN. It has expired, was revoked, was pasted wrongly, or is not a classic" \
      "token with write:packages. Nothing was pushed or signed. See \"Renew the token\" in runbooks/release.md"
  die "GHCR rejects the workflow's own token, which proves nothing about what it may push"
fi
[ "$status" = 200 ] || die "GHCR's login answered $status"
session="$(bearer)"
status="$(request "$session" "https://ghcr.io/v2/$path/tags/list?n=1")"
[ "$status" = 200 ] || die "could not read $image ($status), so what this credential may push is unknown"

status="$(login pull,push)"
if [ "$status" = 200 ]; then
  session="$(bearer)"
  status="$(request "$session" --request POST --header 'Content-Length: 0' "https://ghcr.io/v2/$path/blobs/uploads/")"
fi
case "$status" in
  202)
    location="$(sed -n 's/^[Ll]ocation: *//p' "$work/head" | tr -d '\r' | head -n 1)"
    [[ "$location" == /* ]] && location="https://ghcr.io$location"
    # An upload that is not cancelled expires on its own.
    [[ "$location" != https://ghcr.io/* ]] || request "$session" --request DELETE "$location" >/dev/null 2>&1 || true
    may_push=yes
    ;;
  401 | 403) may_push=no ;;
  *) die "GHCR answered $status when asked for an upload, so what this credential may push is unknown" ;;
esac

if [ "$mode" = refused ]; then
  [ "$may_push" = no ] ||
    die "a workflow of this repository can still push $image, so an edited one could publish without" \
      "approval. Set the package's role for this repository to Read. $setup"
  echo "ok   GHCR refuses a push of $image with the workflow's own token"
  exit 0
fi

[ "$may_push" = yes ] || die "GHCR_TOKEN is valid but may not push $image. Nothing was pushed or signed. $setup"
printf '%s' "$REGISTRY_TOKEN" | docker login ghcr.io --username "$REGISTRY_USER" --password-stdin >"$work/login" 2>&1 ||
  die "docker login failed: $(tail -n 1 "$work/login")"
echo "ok   GHCR_TOKEN may push $image, and this job is logged in with it"
