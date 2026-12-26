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
[ "$1" != logs ] || echo "a line from the proxy"
EOF
cat >bin/curl <<'EOF'
#!/usr/bin/env bash
exit "${NOT_READY:-0}"
EOF
# Fails while $FAKE/<client>.fail holds a number above zero, counting it down.
cat >bin/client <<'EOF'
#!/usr/bin/env bash
set -euo pipefail
client="$1"
shift
left="$(cat "$FAKE/$client.fail" 2>/dev/null || echo 0)"
if [ "$left" -gt 0 ]; then
  echo "$((left - 1))" >"$FAKE/$client.fail"
  echo "$client could not install"
  exit 1
fi
EOF
cat >bin/npm <<'EOF'
#!/usr/bin/env bash
client npm && mkdir -p node_modules/is-number && echo "{\"version\":\"${NPM_VERSION:-7.0.0}\"}" >node_modules/is-number/package.json
EOF
cat >bin/python3 <<'EOF'
#!/usr/bin/env bash
if [ "$1" = -c ]; then echo 1.17.0; else client pypi; fi
EOF
cat >bin/cargo <<'EOF'
#!/usr/bin/env bash
client cargo && mkdir -p "$CARGO_HOME/registry/src/x/itoa-1.0.15" && touch "$CARGO_HOME/registry/src/x/itoa-1.0.15/Cargo.toml"
EOF
cat >bin/bundle <<'EOF'
#!/usr/bin/env bash
[ "$1" = install ] || exit 0
client rubygems && mkdir -p vendor/bundle/ruby/9/gems/rack-3.1.8/lib && touch vendor/bundle/ruby/9/gems/rack-3.1.8/lib/rack.rb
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
done
check "a failure shows what Écluse logged" 1 "a line from the proxy" "pypi 3"
check "a client that installs another version fails" 1 "FAILED  npm" "" NPM_VERSION=7.0.1

exit "$fail"
