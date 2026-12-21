#!/usr/bin/env bash
# Summarise the scheduler eventlogs of measured proxies, one row per eventlog, as Markdown.
#   eventlog-summary.sh DIR   every DIR/*.eventlog, written by a load run with BENCH_LOAD_PROXY_EVENTLOG_DIR
# The window runs from the harness's last major-collection marker before its minor-collection marker
# to that marker, which bracket the measured load. An eventlog without them is summarised whole.
# Needs nix for ghc-events, from the flake's own nixpkgs.
set -euo pipefail

dir="${1:?usage: eventlog-summary.sh DIR}"
shopt -s nullglob
logs=("$dir"/*.eventlog)
if [ "${#logs[@]}" -eq 0 ]; then
  echo "eventlog-summary.sh: no eventlog in $dir" >&2
  exit 1
fi

if command -v ghc-events > /dev/null; then
  show() { ghc-events show "$1"; }
else
  ghc_events="$(nix build --no-link --print-out-paths --inputs-from . nixpkgs#haskellPackages.ghc-events)/bin/ghc-events"
  show() { "$ghc_events" show "$1"; }
fi

cat <<'HEAD'
### Scheduler eventlog of each proxy

Capability time over the measured window. **Run** is Haskell code, **GC** is collection, and **idle with work** is a
capability with nothing to run while another thread was ready. **Black-hole waits** are threads stopped on a value
another thread was still evaluating: how many began per second, how many waited at once on average, and their mean wait.
**Owner state** is what the thread evaluating the value was doing when a wait began: running, ready but not
running, or stopped, and if stopped, on what (another black hole, an MVar, I/O, STM, a foreign call, or another reason).

| proxy | window | caps | run | GC | idle | idle with work | black-hole waits/s | waiting at once | mean wait | owner state at a wait |
| --- | --: | --: | --: | --: | --: | --: | --: | --: | --: | --- |
HEAD

for log in "${logs[@]}"; do
  name="$(basename "$log" .eventlog)"
  events="$(mktemp)"
  # Keep the timed events alone, in time order.
  show "$log" | awk '/^ *[0-9]+: / { sub(/^ */, ""); print }' | sort -t: -k1,1n > "$events"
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
    BEGIN { ws = 0; we = 9e18; last = 0; ncaps = 0 }
    NR == FNR {
      if ($0 ~ /marker: bench-load rts major/) major = at($0)
      if ($0 ~ /marker: bench-load rts minor/ && !wend) { wend = at($0); wstart = major }
      next
    }
    FNR == 1 { if (wend > 0 && wstart > 0) { ws = wstart; we = wend } }
    {
      t = at($0); rest = substr($0, index($0, ": ") + 2)
      if (rest !~ /^cap [0-9]+: /) next
      c = capOf(rest); text = substr(rest, index(rest, ": ") + 2)
      if (c + 1 > ncaps) ncaps = c + 1
      advance(t)
      if (text ~ /^running thread /) {
        th = substr(text, 16) + 0
        if (th in isready) { delete isready[th]; ready-- }
        if (th in since) { if (since[th] >= ws && t <= we) { waits += t - since[th] }; delete since[th]; blocked-- }
        state[c] = "run"; where[th] = "running"
      } else if (text ~ /^stopping thread /) {
        th = substr(text, 17) + 0
        state[c] = "idle"
        if (text ~ /black hole/) {
          where[th] = "black hole"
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
          where[th] = "I/O"
        } else if (text ~ /STM/) {
          where[th] = "STM"
        } else if (text ~ /foreign call/) {
          where[th] = "foreign call"
        } else {
          where[th] = "other stop"
        }
      } else if (text ~ /^thread [0-9]+ is runnable/ || text ~ /^waking up thread / || text ~ /^creating thread /) {
        th = text; sub(/^[^0-9]*/, "", th); th += 0
        if (th in since) { if (since[th] >= ws && t <= we) { waits += t - since[th] }; delete since[th]; blocked-- }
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
      for (k in ownerState) states = states (states == "" ? "" : ", ") k " " sprintf("%.0f%%", 100 * ownerState[k] / owners)
      printf "| %s | %.1f s | %d | %.1f%% | %.1f%% | %.1f%% | %.1f%% | %.0f | %.1f | %s | %s |\n", \
        name, span / 1e9, ncaps, 100 * run / total, 100 * gc / total, 100 * idletime / total, 100 * withwork / total, \
        starts / (span / 1e9), blockedtime / span, \
        (starts > 0 ? sprintf("%.2f ms", waits / starts / 1e6) : "n/a"), \
        (owners > 0 ? states : "n/a")
    }
  ' "$events" "$events"
  rm -f "$events"
done
echo
