#!/usr/bin/env bash
# Deterministic unit test for install-check.sh. Stand-ins for Docker, curl and the four clients
# cover its own decisions: what passes, what is tried again, and that the container always goes.
# release-install.yml runs the real thing. Run via `task test-scripts`.
set -euo pipefail

here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT
cd "$work"
mkdir bin

cat >bin/docker <<'EOF'
#!/usr/bin/env bash
echo "$1" >>"$FAKE/docker"
[ "$1" != run ] || echo "$*" >"$FAKE/run"
[ "$1" != logs ] || echo "a line from the proxy"
EOF
cat >bin/curl <<'EOF'
#!/usr/bin/env bash
exit "${NOT_READY:-0}"
EOF
# Fails while $FAKE/<client>.fail holds a number above zero, counting it down. Fails too unless the
# client was pointed at Écluse, Écluse has that mount, and every other address is closed.
cat >bin/client <<'EOF'
#!/usr/bin/env bash
set -euo pipefail
client="$1" address="$2"
left="$(cat "$FAKE/$client.fail" 2>/dev/null || echo 0)"
if [ "$left" -gt 0 ]; then
  echo "$((left - 1))" >"$FAKE/$client.fail"
  echo "$client could not install"
  exit 1
fi
[ "$address" = yes ] || { echo "$client was not pointed at Écluse"; exit 1; }
grep -q "ECLUSE_MOUNTS__${client^^}__ENABLED=true" "$FAKE/run" || { echo "no $client mount"; exit 1; }
for name in http_proxy https_proxy HTTP_PROXY HTTPS_PROXY npm_config_https_proxy; do
  [ "${!name:-}" = http://127.0.0.1:9 ] || { echo "$name leaves the way out open"; exit 1; }
done
[ "$NO_PROXY$no_proxy" = 127.0.0.1127.0.0.1 ] || { echo "Écluse is closed too"; exit 1; }
[ "${EMPTY:-}" != "$client" ]
EOF
cat >bin/npm <<'EOF'
#!/usr/bin/env bash
[[ " $* " == *" --registry=http://127.0.0.1:8080/npm/ "* && " $* " == *" --ignore-scripts "* ]] && at=yes
client npm "${at:-no}" || { [ "${EMPTY:-}" = npm ]; exit; }
mkdir -p node_modules/is-number && echo "{\"version\":\"${NPM_VERSION:-7.0.0}\"}" >node_modules/is-number/package.json
EOF
cat >bin/python3 <<'EOF'
#!/usr/bin/env bash
[[ " $* " == *" --index-url http://127.0.0.1:8080/pypi/simple/ "* ]] && at=yes
client pypi "${at:-no}" || { [ "${EMPTY:-}" = pypi ]; exit; }
mkdir -p site/six-1.17.0.dist-info && echo x | tee site/six.py >site/six-1.17.0.dist-info/METADATA
EOF
cat >bin/cargo <<'EOF'
#!/usr/bin/env bash
grep -qF 'index = "sparse+http://127.0.0.1:8080/cargo/"' "$CARGO_HOME/config.toml" &&
  grep -qF 'replace-with = "ecluse"' "$CARGO_HOME/config.toml" && at=yes
client cargo "${at:-no}" || { [ "${EMPTY:-}" = cargo ]; exit; }
mkdir -p "$CARGO_HOME/registry/src/x/itoa-1.0.15" && touch "$CARGO_HOME/registry/src/x/itoa-1.0.15/Cargo.toml"
EOF
cat >bin/bundle <<'EOF'
#!/usr/bin/env bash
[ "$1" = install ] || exit 0
grep -qxF 'source "http://127.0.0.1:8080/rubygems/"' Gemfile && at=yes
client rubygems "${at:-no}" || { [ "${EMPTY:-}" = rubygems ]; exit; }
mkdir -p vendor/bundle/ruby/9/gems/rack-3.1.8/lib && touch vendor/bundle/ruby/9/gems/rack-3.1.8/lib/rack.rb
EOF
chmod +x bin/*

fail=0
# $1 name, $2 expected exit, $3 expected text, $4 "client count" to fail or "", then variables.
check() {
  local name="$1" want="$2" text="$3" broken="$4" rc=0
  shift 4
  rm -rf fake && mkdir fake
  [ -z "$broken" ] || echo "${broken#* }" >"fake/${broken% *}.fail"
  env PATH="$work/bin:$PATH" FAKE="$work/fake" ECLTEST_BUNDLER_4023=bundle INSTALL_CHECK_RETRY_SECONDS=0 "$@" \
    bash "$here/install-check.sh" image >out 2>&1 || rc=$?
  if [ "$rc" = "$want" ] && grep -qF -- "$text" out && [ "$(tail -n 1 fake/docker)" = rm ]; then
    printf 'ok   - %s\n' "$name"
  else
    printf 'FAIL - %s (exit %s)\n' "$name" "$rc" && cat out
    fail=1
  fi
}

check "four installs pass" 0 "ok      rubygems" ""
check "a registry that fails twice is tried again" 0 "cargo, attempt 2 of 3" "cargo 2"
for client in npm pypi cargo rubygems; do
  check "$client failing three times fails the check" 1 "FAILED  $client" "$client 3"
  check "$client that installs nothing fails the check" 1 "FAILED  $client" "" EMPTY="$client"
done
check "a failure shows what Écluse logged" 1 "a line from the proxy" "pypi 3"
check "a client that installs another version fails" 1 "FAILED  npm" "" NPM_VERSION=7.0.1
check "an image that never becomes ready fails" 1 "did not become ready" "" NOT_READY=22 INSTALL_CHECK_READY_SECONDS=0

exit "$fail"
