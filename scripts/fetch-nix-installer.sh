#!/usr/bin/env bash
#
# Download the Nix installer that the release jobs run, and refuse any other bytes.
#
# nix-installer-action would otherwise fetch the newest installer, restore it from the unsigned
# Actions cache when it can, and check neither. Its `source-binary` input takes the file this
# script leaves and skips both. No bot bumps this pin: move the version and both digests together.
# See docs/architecture/release-supply-chain.md, "Multi-architecture image".
#
# Prints `path=<file>` to stdout for $GITHUB_OUTPUT.
#
# Usage: scripts/fetch-nix-installer.sh <directory>
set -euo pipefail

version="v3.25.0"
arch="$(uname -m)"
case "$arch" in
  x86_64) sha256="3feff37da1ddc2b08c814706b7e595aca661639a42b96643c7011a08fb3c376c" ;;
  aarch64) sha256="9aefa60fec47b94293e6553331074466afd75080df6d8ec7d897737e7c62376a" ;;
  *)
    echo "fetch-nix-installer: no pinned installer for $arch" >&2
    exit 1
    ;;
esac

file="${1:?usage: fetch-nix-installer.sh <directory>}/nix-installer"
curl --fail --silent --show-error --location --retry 5 --retry-all-errors --output "$file" \
  "https://github.com/DeterminateSystems/nix-installer/releases/download/$version/nix-installer-$arch-linux"
sha256sum --check --status <<<"$sha256  $file" || {
  echo "fetch-nix-installer: the $version installer for $arch does not match its pinned digest" >&2
  rm -f "$file"
  exit 1
}
chmod +x "$file"
echo "path=$file"
