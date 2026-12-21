#!/usr/bin/env bash
# Summarise the scheduler eventlogs of measured proxies, one row per eventlog, as Markdown.
#   eventlog-summary.sh DIR   every DIR/*.eventlog, written by a load run with BENCH_LOAD_PROXY_EVENTLOG_DIR
# The window runs from the harness's last major-collection marker before its minor-collection marker
# to that marker, which bracket the measured load. An eventlog without them is summarised whole.
# Needs ghc-events on PATH, or nix to build it from the flake's own nixpkgs. An eventlog that cannot be
# read gets a row saying so, and the script then exits 1 once every eventlog has its row.
set -euo pipefail

dir="${1:?usage: eventlog-summary.sh DIR}"
repo="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
events="$(mktemp)"
trap 'rm -f "$events" "$events.raw"' EXIT
shopt -s nullglob
logs=("$dir"/*.eventlog)
if [ "${#logs[@]}" -eq 0 ]; then
  echo "eventlog-summary.sh: no eventlog in $dir" >&2
  exit 1
fi

if command -v ghc-events > /dev/null; then
  show() { ghc-events show "$1"; }
else
  ghc_events="$(nix build --no-link --print-out-paths --inputs-from "$repo" nixpkgs#haskellPackages.ghc-events)/bin/ghc-events"
  show() { "$ghc_events" show "$1"; }
fi

cat <<'HEAD'
### Scheduler eventlog of each proxy

Capability time over the measured window. **Run** is Haskell code, **GC** is collection, and **idle with work** is a
capability with nothing to run while another thread was ready. **Black-hole waits** are threads stopped on a value
another thread was still evaluating: how many began per second, how many waited at once on average, and the mean of
the waits that began and ended in the window. **Owner state** is what the thread evaluating the value was doing when a wait
began: running, ready but not running, or stopped on another black hole, an MVar (which includes waiting for I/O under
the threaded runtime), STM, a foreign call, or another reason.

| proxy | window | caps | run | GC | idle | idle with work | black-hole waits/s | waiting at once | mean wait | owner state at a wait |
| --- | --: | --: | --: | --: | --: | --: | --: | --: | --: | --- |
HEAD

unreadable=0
for log in "${logs[@]}"; do
  name="$(basename "$log" .eventlog)"
  # Keep the timed events alone, in time order, keeping the order of events that share a time.
  if ! show "$log" > "$events.raw"; then
    echo "eventlog-summary.sh: ghc-events could not read $log" >&2
    printf '| %s | unreadable | | | | | | | | | |\n' "$name"
    unreadable=1
    continue
  fi
  # The event-type list before "Events:" has numbered lines too, so read only what follows it.
  awk 'seen && /^ *[0-9]+: / { sub(/^ */, ""); print } /^Events:/ { seen = 1 }' "$events.raw" | sort -s -t: -k1,1n > "$events"
  rm -f "$events.raw"
  awk -v name="$name" -F': ' '
    function at(line) { return substr(line, 1, index(line, ":") - 1) + 0 }
    function capOf(rest) { return substr(rest, 5) + 0 }
    # Close the open interval of every capability and the ready and blocked tallies at time t.
    function advance(t,   c, idle, dt) {
      if (t <= last) return
      dt = t - last
      if (last >= ws && t <= we) {
        idle = 0
        for (c = 0; c < ncaps; c++) {
          if (state[c] == "run") run += dt
          else if (state[c] == "gc") gc += dt
          else { idle++; idletime += dt }
        }
        if (ready > 0 && idle > 0) withwork += dt * (idle < ready ? idle : ready)
        blockedtime += dt * blocked
      }
      last = t
    }
    # A wait that began and ended in the window counts toward the mean wait.
    function ended(th, t) {
      if (since[th] >= ws && t <= we) { waits += t - since[th]; finished++ }
      delete since[th]; blocked--
    }
    BEGIN { ws = 0; we = 9e18; last = 0; ncaps = 0; split("running ready black_hole MVar STM foreign_call other_stop finished unseen", order, " ") }
    NR == FNR {
      if (FNR == 1) first = at($0)
      if ($0 ~ /marker: bench-load rts major/) major = at($0)
      if ($0 ~ /marker: bench-load rts minor/ && !wend) { wend = at($0); wstart = major }
      next
    }
    FNR == 1 { if (wend > 0 && wstart > 0) { ws = wstart; we = wend } else { ws = first } }
    {
      t = at($0); rest = substr($0, index($0, ": ") + 2)
      if (rest !~ /^cap [0-9]+: /) next
      c = capOf(rest); text = substr(rest, index(rest, ": ") + 2)
      if (c + 1 > ncaps) ncaps = c + 1
      advance(t)
      if (text ~ /^running thread /) {
        th = substr(text, 16) + 0
        if (th in isready) { delete isready[th]; ready-- }
        if (th in since) { ended(th, t) }
        state[c] = "run"; where[th] = "running"
      } else if (text ~ /^stopping thread /) {
        th = substr(text, 17) + 0
        state[c] = "idle"
        if (text ~ /black hole/) {
          where[th] = "black_hole"
          if (t >= ws && t <= we) {
            starts++
            owner = text; sub(/.*owned by thread /, "", owner); sub(/\).*/, "", owner); owner += 0
            s = where[owner]
            if (s == "") s = "unseen"
            ownerState[s]++; owners++
          }
          if (!(th in since)) { since[th] = t; blocked++ }
        } else if (text ~ /yielding|heap overflow|stack overflow/) {
          if (!(th in isready)) { isready[th] = 1; ready++ }
          where[th] = "ready"
        } else if (text ~ /finished/) {
          where[th] = "finished"
        } else if (text ~ /MVar/) {
          where[th] = "MVar"
        } else if (text ~ /I\/O/) {
          where[th] = "MVar"
        } else if (text ~ /STM/) {
          where[th] = "STM"
        } else if (text ~ /foreign call/) {
          where[th] = "foreign_call"
        } else {
          where[th] = "other_stop"
        }
      } else if (text ~ /^thread [0-9]+ is runnable/ || text ~ /^waking up thread / || text ~ /^creating thread /) {
        th = text; sub(/^[^0-9]*/, "", th); th += 0
        if (th in since) { ended(th, t) }
        if (!(th in isready)) { isready[th] = 1; ready++ }
        where[th] = "ready"
      } else if (text ~ /^starting GC/) {
        state[c] = "gc"
      } else if (text ~ /^finished GC/) {
        state[c] = "idle"
      }
    }
    END {
      if (we == 9e18) we = last
      span = we - ws
      total = span * ncaps
      if (total <= 0) { printf "| %s | no window | | | | | | | | | |\n", name; exit }
      states = ""
      for (i = 1; i in order; i++) {
        k = order[i]
        if (ownerState[k] > 0) { label = k; gsub(/_/, " ", label); states = states (states == "" ? "" : ", ") label " " sprintf("%.0f%%", 100 * ownerState[k] / owners) }
      }
      printf "| %s | %.1f s | %d | %.1f%% | %.1f%% | %.1f%% | %.1f%% | %.0f | %.1f | %s | %s |\n", \
        name, span / 1e9, ncaps, 100 * run / total, 100 * gc / total, 100 * idletime / total, 100 * withwork / total, \
        starts / (span / 1e9), blockedtime / span, \
        (finished > 0 ? sprintf("%.2f ms", waits / finished / 1e6) : "n/a"), \
        (owners > 0 ? states : "n/a")
    }
  ' "$events" "$events"
done
echo
exit "$unreadable"
