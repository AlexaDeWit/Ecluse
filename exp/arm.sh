#!/usr/bin/env bash
# Experiment only: turn the tree into one build. exp is main with the pump and read-size knobs.
# send is the same with warp's readiness check before each send undone, the speed to win back.
set -euo pipefail
case "$1" in
  exp) ;;
  send)
    rm -rf exp/warp-3.4.22
    (cd exp && cabal get warp-3.4.22)
    f=exp/warp-3.4.22/Network/Wai/Handler/Warp/Run.hs
    sed -i 's/^killableSendAll s bs = .*/killableSendAll s bs = Sock.sendAll s bs/' "$f"
    grep -n '^killableSendAll s bs = Sock.sendAll s bs$' "$f"
    sed -i 's#^packages: \. vendor/lzma-managed#packages: . vendor/lzma-managed exp/warp-3.4.22#' cabal.project
    ;;
  *) exit 2 ;;
esac
git --no-pager diff --stat
