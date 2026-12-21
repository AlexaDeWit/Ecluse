#!/usr/bin/env bash
# Rank the black-hole waits of measured proxies by the code behind them, one section per proxy, as Markdown.
#   black-hole-stacks.sh DIR   every DIR/*.stacks beside its DIR/*.eventlog, written by a load run with
#                              BENCH_LOAD_PROXY_EVENTLOG_DIR and BENCH_LOAD_PROXY_STACKS
# A stacks file holds samples of the stacks of threads stopped on a black hole and of threads that can
# run. The eventlog names the thread that owned each black hole, so each blocked sample is joined to the
# owner's stack in the same sample, following a chain of owners to its head. A sample stands for one
# sampling interval of one blocked thread, so a share of the samples is a share of the blocked time.
# Needs ghc-events on PATH, or nix to build it from the flake's own nixpkgs. A DIR without stacks files
# prints nothing.
set -euo pipefail

dir="${1:?usage: black-hole-stacks.sh DIR}"
repo="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
shopt -s nullglob
samples=("$dir"/*.stacks)
[ "${#samples[@]}" -gt 0 ] || exit 0
events="$(mktemp)"
trap 'rm -f "$events"' EXIT

if command -v ghc-events > /dev/null; then
  show() { ghc-events show "$1"; }
else
  ghc_events="$(nix build --no-link --print-out-paths --inputs-from "$repo" nixpkgs#haskellPackages.ghc-events)/bin/ghc-events"
  show() { "$ghc_events" show "$1"; }
fi

cat <<'HEAD'
### Black-hole waits by code

**Waiting** is the code on top of a thread stopped on a black hole, and **evaluating** is the code on top
of the thread at the head of its chain of owners: the one evaluating the shared value, with its state
letter (R can run, M blocked on an MVar or I/O, T on STM, F in a foreign call, X on an exception, Q otherwise). Frames are
`module.binding (source location)`, top first, and only frames built with `-finfo-table-map` appear.
A share is the share of blocked-thread samples, so of the blocked time.
HEAD

failed=0
for stacks in "${samples[@]}"; do
  name="$(basename "$stacks" .stacks)"
  log="$dir/$name.eventlog"
  printf '\n#### %s\n\n' "$name"
  if [ ! -f "$log" ] || ! show "$log" > "$events" || [ ! -s "$events" ]; then
    echo "black-hole-stacks.sh: no readable eventlog beside $stacks" >&2
    echo "No readable eventlog."
    failed=1
    continue
  fi
  awk '
    BEGIN { ownerState["R"] = "running or ready"; ownerState["M"] = "blocked on an MVar or I/O"; ownerState["T"] = "blocked on STM"; ownerState["F"] = "in a foreign call"; ownerState["X"] = "blocked on an exception"; ownerState["Q"] = "blocked on something else" }
    function at(line) { return substr(line, 1, index(line, ":") - 1) + 0 }
    # The owner a thread last stopped on at or before time t, by binary search of its stops.
    function ownerAt(th, t,   lo, hi, mid) {
      lo = 1; hi = nstop[th] + 0
      if (hi == 0 || stopAt[th, 1] > t) return ""
      while (lo < hi) { mid = int((lo + hi + 1) / 2); if (stopAt[th, mid] <= t) lo = mid; else hi = mid - 1 }
      return stopOwner[th, lo]
    }
    function top(list, n,   ids, k, i, out) {
      k = split(list, ids, " "); out = ""
      for (i = 1; i <= k && i <= n; i++) out = out (out == "" ? "" : " ← ") "`" frame[ids[i]] "`"
      return out == "" ? "(no located frame)" : out
    }
    # The eventlog: the owner of every black-hole stop, and the measured window markers.
    FNR == NR {
      if ($0 ~ /^ *[0-9]+: cap [0-9]+: stopping thread [0-9]+ \(blocked on black hole owned by thread [0-9]+\)/) {
        t = at($0); line = $0
        sub(/.*stopping thread /, "", line); th = line + 0
        sub(/.*owned by thread /, "", line); owner = line + 0
        n = ++nstop[th]; stopAt[th, n] = t; stopOwner[th, n] = owner
      } else if ($0 ~ /marker: bench-load rts major/) {
        major = at($0)
      } else if ($0 ~ /marker: bench-load rts minor/ && !minor) {
        minor = at($0); window = major
      }
      next
    }
    # The stacks: frame names, the window, and the samples.
    $1 == "K" { id = $2; $1 = ""; $2 = ""; sub(/^  /, ""); frame[id] = $0; next }
    # Sampling opens at every forced major collection, so only the samples after the last opening
    # before the close are the measured window: an opening discards what came before it.
    closed { next }
    $1 == "O" {
      opened = $2 + 0; offset = opened - window
      delete kind; delete stack; delete raw; members = ""; sampleAt = ""
      delete waiting; delete rawWaiting; delete evaluating; delete rawEvaluating; delete pair; delete state; blocked = 0
      next
    }
    $1 == "C" { flush(); closed = 1; next }
    $1 == "S" { flush(); sampleAt = $2 + 0; next }
    $1 == "H" { th = $2; $1 = ""; $2 = ""; sub(/^  /, ""); raw[th] = $0; next }
    $1 ~ /^[BRMTFXQ]$/ {
      th = $2; kind[th] = $1; $1 = ""; $2 = ""; sub(/^  /, ""); stack[th] = $0; members = members " " th
      next
    }
    function flush(   list, k, i, th, o, seen, hops, wait, eval) {
      if (sampleAt == "") return
      k = split(members, list, " ")
      for (i = 1; i <= k; i++) {
        th = list[i]
        if (kind[th] != "B") continue
        blocked++
        wait = top(stack[th], 4)
        waiting[wait]++
        if (th in raw) rawWaiting[rawTop(raw[th], 6)]++
        o = (window ? ownerAt(th, sampleAt - offset) : "")
        hops = 0
        while (o != "" && (o in kind) && kind[o] == "B" && hops < 64) { o = ownerAt(o, sampleAt - offset); hops++ }
        if (o == "") { state["owner not named in the eventlog"]++; continue }
        if (!(o in kind)) { state["owner finished"]++; continue }
        if (kind[o] == "B") { state["owner chain did not end"]++; continue }
        state["owner " ownerState[kind[o]]]++
        eval = top(stack[o], 5)
        evaluating["(" kind[o] ") " eval]++
        if (o in raw) rawEvaluating["(" kind[o] ") " rawTop(raw[o], 10)]++
        pair[wait SUBSEP eval]++
      }
      delete kind; delete stack; delete raw; members = ""; sampleAt = ""
    }
    # The RTS frames on top of a stack: U an update frame (a value under evaluation), A atomically, C catch,
    # r a return frame holding no located closure, and otherwise the first located closure the frame holds.
    function rawTop(list, n,   ids, k, i, out, f) {
      k = split(list, ids, " "); out = ""
      for (i = 1; i <= k && i <= n; i++) {
        f = (ids[i] ~ /^[0-9]+$/) ? "`" frame[ids[i]] "`" : ids[i]
        out = out (out == "" ? "" : " · ") f
      }
      return out == "" ? "(none)" : out
    }
    function ranked(arr, total, limit, heading,   n, keys, i, j, tmp) {
      n = 0
      for (key in arr) keys[++n] = key
      for (i = 2; i <= n; i++) { tmp = keys[i]; for (j = i - 1; j >= 1 && arr[keys[j]] < arr[tmp]; j--) keys[j + 1] = keys[j]; keys[j + 1] = tmp }
      printf "\n%s\n\n| share | samples | frames |\n| --: | --: | --- |\n", heading
      for (i = 1; i <= n && i <= limit; i++) printf "| %.1f%% | %d | %s |\n", 100 * arr[keys[i]] / total, arr[keys[i]], keys[i]
    }
    END {
      flush()
      if (!window) print "The eventlog has no measured window, so owners are not named."
      printf "%d blocked-thread samples.", blocked
      for (s in state) printf " %s: %d.", s, state[s]
      print ""
      if (blocked == 0) exit
      ranked(waiting, blocked, 12, "Waiting:")
      named = 0; for (e in evaluating) named += evaluating[e]
      if (named > 0) ranked(evaluating, named, 12, "Evaluating (share of samples with a named owner):")
      rawn = 0; for (e in rawWaiting) rawn += rawWaiting[e]
      if (rawn > 0) ranked(rawWaiting, rawn, 8, "Waiting, RTS frames (U is a value under evaluation; a name is a closure the frame holds):")
      rawn = 0; for (e in rawEvaluating) rawn += rawEvaluating[e]
      if (rawn > 0) ranked(rawEvaluating, rawn, 8, "Evaluating, RTS frames:")
    }
  ' "$events" "$stacks"
done
exit "$failed"
