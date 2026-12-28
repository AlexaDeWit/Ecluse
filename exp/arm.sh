#!/usr/bin/env bash
# Experiment only: turn the tree into one arm's build. new is main. old holds the transport
# libraries #1962 moved at their former versions. send is main with warp's one send wrapper undone.
# pin is main with warp 3.4.20.
set -euo pipefail
case "$1" in
  new) ;;
  old)
    sed -i -E \
      -e 's/any\.warp ==3\.4\.22/any.warp ==3.4.16/' \
      -e 's/any\.http2 ==5\.4\.14/any.http2 ==5.4.9/' \
      -e 's/any\.http-semantics ==0\.4\.2/any.http-semantics ==0.4.1/' \
      -e 's/any\.time-manager ==0\.5\.3/any.time-manager ==0.4.0/' \
      -e 's/any\.network ==3\.2\.17\.0/any.network ==3.2.9.0/' \
      -e 's/any\.recv ==0\.1\.3/any.recv ==0.1.2/' cabal.project.freeze
    ;;
  pin)
    # The last warp before the send wrapper came in, every other library as on main.
    sed -i -E 's/any\.warp ==3\.4\.22/any.warp ==3.4.20/' cabal.project.freeze
    ;;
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
