#!/usr/bin/env bash
# Deterministic unit test for registry-access.sh. Stand-ins for curl and docker play the registry.
# Run via `task test-scripts`.
set -euo pipefail

here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT
cd "$work"
mkdir bin
cat >bin/curl <<'EOF'
#!/usr/bin/env bash
set -euo pipefail
config="$(cat)"
printf '%s\n' "$*" >>"$FAKE/argv"
url="${*: -1}" method=GET
while [ $# -gt 0 ]; do
  case "$1" in --output) body="$2" ;; --dump-header) head="$2" ;; --request) method="$2" ;; esac
  shift
done
: >"$body"
: >"$head"
case "$method $url" in
  "GET https://ghcr.io/token?"*)
    [[ "$config" == 'user = "someone:s3cret"' ]] || { printf 401; exit 0; }
    printf '%s' "${SESSION:-"{\"token\":\"sess\"}"}" >"$body"
    case "$url" in *:pull,push) printf '%s' "$LOGIN_PUSH" ;; *) printf '%s' "$LOGIN" ;; esac
    ;;
  "GET https://ghcr.io/v2/owner/img/tags/list?n=1") [[ "$config" == *"Bearer sess"* ]] && printf '%s' "$READ" ;;
  "POST https://ghcr.io/v2/owner/img/blobs/uploads/")
    printf 'HTTP/2 202\r\nlocation: /v2/owner/img/blobs/upload/7\r\n' >"$head"
    [ "$PUSH" != none ] || exit 7
    printf '%s' "$PUSH"
    ;;
  "DELETE https://ghcr.io/v2/owner/img/blobs/upload/7") echo cancelled >"$FAKE/cancelled" ;;
  *) exit 1 ;;
esac
EOF
cat >bin/docker <<'EOF'
#!/usr/bin/env bash
[ "$*" = "login ghcr.io --username someone --password-stdin" ] && [ "$(cat)" = s3cret ] || exit 1
touch "$FAKE/logged-in"
EOF
chmod +x bin/*

fail=0
# $1 name, $2 mode, $3 expected exit, $4 expected text, then variables.
check() {
  local name="$1" mode="$2" want="$3" text="$4" rc=0 login=no
  shift 4
  rm -rf fake && mkdir fake
  env PATH="$work/bin:$PATH" FAKE="$work/fake" REGISTRY_USER=someone REGISTRY_TOKEN=s3cret LOGIN=200 LOGIN_PUSH=200 READ=200 PUSH=202 "$@" \
    bash "$here/registry-access.sh" "$mode" ghcr.io/owner/img >out 2>&1 || rc=$?
  [ ! -e fake/logged-in ] || login=yes
  if [ "$rc" = "$want" ] && grep -qF -- "$text" out && ! grep -qF s3cret out && ! grep -qsF -e s3cret -e sess fake/argv &&
    [ "$login" = "$([ "$mode$want" = login0 ] && echo yes || echo no)" ]; then
    printf 'ok   - %s\n' "$name"
  else
    printf 'FAIL - %s (exit %s, logged in: %s)\n' "$name" "$rc" "$login" && cat out
    fail=1
  fi
}

check "a token that may push logs in" login 0 "may push ghcr.io/owner/img"
if [ -e fake/cancelled ]; then echo "ok   - and the upload it started is cancelled"; else echo "FAIL - the upload stays open" && fail=1; fi
check "a missing token names the secret" login 1 "gave no GHCR_TOKEN secret" REGISTRY_TOKEN=
check "an expired token is named as one" login 1 "expired, was revoked" LOGIN=403
check "a token that may only read is refused" login 1 "may not push" PUSH=403
check "a workflow token that may not push passes" refused 0 "refuses a push" PUSH=403
check "so does one refused at the login already" refused 0 "refuses a push" LOGIN_PUSH=403
check "a workflow token that may push fails" refused 1 "role for this repository to Read"
check "a rejected workflow token proves nothing" refused 1 "proves nothing" LOGIN=401
check "a workflow token that cannot read proves nothing" refused 1 "is unknown" READ=403 PUSH=403
check "a registry error proves nothing" refused 1 "is unknown" PUSH=500
check "an unknown path proves nothing" refused 1 "is unknown" PUSH=404
check "no answer proves nothing" refused 1 "is unknown" PUSH=none
check "a login error proves nothing" refused 1 "login answered 503" LOGIN=503
check "an odd session is not used" login 1 "gave no session" 'SESSION={"token":"a\" \n"}'
check "a token pasted with a line break is named as such" login 1 "no GitHub token has" REGISTRY_TOKEN=$'s3cret\n'
check "a registry error at the second login proves nothing" refused 1 "is unknown" LOGIN_PUSH=500
check "a missing workflow token fails" refused 1 "own token is missing" REGISTRY_TOKEN=

exit "$fail"
