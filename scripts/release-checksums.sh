#!/usr/bin/env bash
#
# Tie the files that publish.yml signs to the job that built them. Artifacts can be replaced by any
# later job of the same run, and release-install.yml runs package clients in one. A job's outputs
# cannot, so release-build.yml puts each file's SHA-256 there and publish.yml compares.
#
# Usage:
#   scripts/release-checksums.sh write <arch> <image-archive> <spdx-sbom>
#       Prints the lines for one architecture, named as `check` finds the files.
#   scripts/release-checksums.sh check <artifacts-dir>
#       Compares the downloaded files with $CHECKSUMS, which must name all four and nothing else.
set -euo pipefail

names() { printf 'image-%s/image-%s.tar\nsbom-%s/ecluse.spdx.json\n' "$1" "$1" "$1"; }

case "${1:-}:$#" in
  write:4)
    mapfile -t name < <(names "$2")
    printf '%s  %s\n%s  %s\n' "$(sha256sum <"$3" | cut -d' ' -f1)" "${name[0]}" \
      "$(sha256sum <"$4" | cut -d' ' -f1)" "${name[1]}"
    ;;
  check:2)
    lines="$(sed '/^[[:space:]]*$/d' <<<"${CHECKSUMS:-}")"
    want="$(for arch in amd64 arm64; do names "$arch"; done | sort)"
    if [ "$(sed -nE 's/^[0-9a-f]{64}  //p' <<<"$lines" | sort)" != "$want" ] || [ "$(wc -l <<<"$lines")" != 4 ]; then
      echo "release-checksums: the build jobs did not give a checksum for each of these files:" >&2
      printf '%s\n' "$want" >&2
      exit 1
    fi
    cd "$2"
    sha256sum --check --strict <<<"$lines" || {
      echo "release-checksums: a file is not the one its build job made, so nothing may be signed" >&2
      exit 1
    }
    ;;
  *)
    echo "usage: release-checksums.sh write <arch> <image-archive> <spdx-sbom> | check <artifacts-dir>" >&2
    exit 2
    ;;
esac
