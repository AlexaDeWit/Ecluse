#!/usr/bin/env bash
#
# Install one small package per ecosystem through an Écluse image, from the live public
# registries, with the real clients. release-install.yml runs it on each architecture before a
# release can be approved. The E2E suite covers behaviour against stand-in registries. This
# covers what a stand-in cannot: how the real registries answer today (#1810).
#
# The packages and the settings are the ones in the manual's "Try an install" pages, so a pass
# also shows that those work. Each client checks the digest of what it downloads, and can reach
# nothing but Écluse, so a file address that leaves Écluse fails. Nothing downloaded is run.
#
# Usage: scripts/install-check.sh <image>
# Needs Docker, npm, Python with pip, Cargo and Bundler. The `.#ci` shell has the clients.
set -euo pipefail

image="${1:?usage: install-check.sh <image>}"
port="${INSTALL_CHECK_PORT:-8080}"
base="http://127.0.0.1:$port"
# A registry can fail for a moment. A wrong digest fails every time.
attempts=3
pause="${INSTALL_CHECK_RETRY_SECONDS:-20}"
ready_within="${INSTALL_CHECK_READY_SECONDS:-60}"

work="$(mktemp -d)"
name="ecluse-install-check-$$"
cleanup() {
  docker rm --force "$name" >/dev/null 2>&1 || true
  rm -rf "$work"
}
trap cleanup EXIT

docker run --detach --name "$name" --publish "127.0.0.1:$port:8080" \
  --env ECLUSE_SERVER__PUBLIC_URL="$base" \
  --env ECLUSE_MOUNTS__NPM__ENABLED=true \
  --env ECLUSE_MOUNTS__PYPI__ENABLED=true \
  --env ECLUSE_MOUNTS__CARGO__ENABLED=true \
  --env ECLUSE_MOUNTS__RUBYGEMS__ENABLED=true \
  "$image" proxy >/dev/null

for ((i = 0; ; i++)); do
  if curl --silent --fail --max-time 5 --output /dev/null "$base/readyz"; then break; fi
  if [ "$i" -ge "$ready_within" ]; then
    echo "install-check: the image did not become ready" >&2
    docker logs --tail 100 "$name" >&2 || true
    exit 1
  fi
  sleep 1
done

# Each runs in an empty directory with its own home, so no cached copy stands in for a download.
install_npm() {
  npm install is-number@7.0.0 --registry="$base/npm/" --cache="$PWD/cache" --ignore-scripts --no-audit --no-fund &&
    [ "$(jq -r .version node_modules/is-number/package.json)" = 7.0.0 ]
}
install_pypi() {
  python3 -m pip install --no-cache-dir --disable-pip-version-check --only-binary :all: --target site \
    --index-url "$base/pypi/simple/" six==1.17.0 &&
    [ -s site/six.py ] && [ -s site/six-1.17.0.dist-info/METADATA ]
}
install_cargo() {
  mkdir -p src "$CARGO_HOME"
  printf '[registries.ecluse]\nindex = "sparse+%s/cargo/"\n[source.crates-io]\nreplace-with = "ecluse"\n' \
    "$base" >"$CARGO_HOME/config.toml"
  printf '[package]\nname = "trial"\nversion = "0.0.0"\nedition = "2021"\n[dependencies]\nitoa = "=1.0.15"\n' >Cargo.toml
  : >src/lib.rs
  cargo fetch && compgen -G "$CARGO_HOME/registry/src/*/itoa-1.0.15/Cargo.toml" >/dev/null
}
install_rubygems() {
  printf 'source "%s/rubygems/"\ngem "rack", "3.1.8"\n' "$base" >Gemfile
  "${ECLTEST_BUNDLER_4023:-bundle}" config set --local path vendor/bundle &&
    "${ECLTEST_BUNDLER_4023:-bundle}" install &&
    compgen -G "vendor/bundle/ruby/*/gems/rack-3.1.8/lib/rack.rb" >/dev/null
}

# Every address but Écluse's goes to a proxy that is not there. All four clients follow these.
# npm's own settings come before the shared ones, so they are set too.
nowhere="http://127.0.0.1:9"
closed=(
  http_proxy="$nowhere" https_proxy="$nowhere" HTTP_PROXY="$nowhere" HTTPS_PROXY="$nowhere"
  ALL_PROXY="$nowhere" all_proxy="$nowhere" no_proxy=127.0.0.1 NO_PROXY=127.0.0.1
  npm_config_proxy="$nowhere" npm_config_https_proxy="$nowhere" npm_config_noproxy=127.0.0.1
)

failed=0
for ecosystem in npm pypi cargo rubygems; do
  for ((try = 1; try <= attempts; try++)); do
    dir="$work/$ecosystem-$try"
    mkdir "$dir"
    if (
      cd "$dir"
      export "${closed[@]}" HOME="$dir" CARGO_HOME="$dir/cargo-home" BUNDLE_USER_HOME="$dir/bundle-home" PIP_CONFIG_FILE=/dev/null
      "install_$ecosystem"
    ) >"$dir.log" 2>&1; then
      echo "ok      $ecosystem"
      break
    fi
    echo "--- $ecosystem, attempt $try of $attempts"
    tail -n 40 "$dir.log"
    if [ "$try" = "$attempts" ]; then
      echo "FAILED  $ecosystem"
      failed=1
    else
      sleep "$pause"
    fi
  done
done

if [ "$failed" != 0 ]; then
  echo "--- the last lines from Écluse"
  docker logs --tail 100 "$name" 2>&1 || true
fi
exit "$failed"
