#!/usr/bin/env bash
# Check the eventlog summary's window and arithmetic through `task test-scripts`, on a stub ghc-events.
set -euo pipefail

repo="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT
mkdir -p "$work/bin" "$work/logs"
fail=0

# Two capabilities over a four-second window, as the harness marks it: a boot reading, the reading
# that opens the window, the one that closes it, and the retained reading after. Thread 2 waits two
# seconds on a black hole thread 1 owns while thread 1 runs, so capability 1 idles with nothing
# ready. A GC before the window and the events after it fall outside.
cat > "$work/bin/ghc-events" <<'STUB'
#!/usr/bin/env bash
set -euo pipefail
[ "$1" = show ] || exit 2
case "$2" in
  *unreadable*) exit 1 ;;
  *open*)
    # No markers, so the whole log is the window. Thread 2's wait on thread 1, which is ready, never
    # ends, so it counts as begun and waiting but not in the mean wait.
    cat <<'EVENTS'
Events:
 1000000000: cap 0: running thread 1
 2000000000: cap 0: stopping thread 1 (thread yielding)
 2000000000: cap 0: running thread 2
 3000000000: cap 0: stopping thread 2 (blocked on black hole owned by thread 1)
 4000000000: cap 0: running thread 3
EVENTS
    exit 0
    ;;
esac
cat <<'EVENTS'
Event Types:
0: Create thread (size 4)

Events:
  400000000: cap 0: marker: bench-load rts major
  500000000: cap 0: starting GC
  600000000: cap 0: finished GC
 1000000000: cap 0: marker: bench-load rts major
 1000000000: cap 0: running thread 1
 1000000000: cap 1: running thread 2
 2000000000: cap 1: stopping thread 2 (blocked on black hole owned by thread 1)
 3000000000: cap 0: stopping thread 1 (thread yielding)
 3000000000: cap 0: running thread 1
 4000000000: cap 0: waking up thread 2 on cap 1
 4000000000: cap 1: running thread 2
 5000000000: cap 0: stopping thread 1 (thread finished)
 5000000000: cap 1: stopping thread 2 (thread finished)
 5000000000: cap 0: marker: bench-load rts minor
 5500000000: cap 0: marker: bench-load rts major
 6000000000: cap 0: running thread 3
EVENTS
STUB
chmod +x "$work/bin/ghc-events"
printf 'binary\n' > "$work/logs/npm_merge-cold-loaded-1.eventlog"

check() {
  if [ "$2" = "$3" ]; then
    printf 'ok   - %s\n' "$1"
  else
    printf 'FAIL - %s\nexpected: %s\n     got: %s\n' "$1" "$2" "$3"
    fail=1
  fi
}

out="$(PATH="$work/bin:$PATH" bash "$repo/scripts/eventlog-summary.sh" "$work/logs")"
row="$(grep '^| npm_merge-cold' <<< "$out")"
check 'summarises the window between the markers' \
  '| npm_merge-cold-loaded-1 | 4.0 s | 2 | 75.0% | 0.0% | 25.0% | 0.0% | 0 | 0.5 | 2000.00 ms | running 100% |' \
  "$row"
mkdir -p "$work/open" "$work/mixed"
printf 'binary\n' > "$work/open/open.eventlog"
check 'summarises a log without markers whole, leaving an unfinished wait out of the mean' \
  '| open | 3.0 s | 1 | 66.7% | 0.0% | 33.3% | 33.3% | 0 | 0.3 | n/a | ready 100% |' \
  "$(PATH="$work/bin:$PATH" bash "$repo/scripts/eventlog-summary.sh" "$work/open" | grep '^| open')"
printf 'binary\n' > "$work/mixed/a-unreadable.eventlog"
cp "$work/logs/npm_merge-cold-loaded-1.eventlog" "$work/mixed/b.eventlog"
mixed="$(PATH="$work/bin:$PATH" bash "$repo/scripts/eventlog-summary.sh" "$work/mixed"; echo "exit $?")"
check 'gives an unreadable eventlog its row, summarises the rest, and fails' \
  '| a-unreadable | unreadable | | | | | | | | | |
| b | 4.0 s | 2 | 75.0% | 0.0% | 25.0% | 0.0% | 0 | 0.5 | 2000.00 ms | running 100% |
exit 1' \
  "$(grep -E '^\| (a|b)|^exit' <<< "$mixed")"
check 'refuses a directory without eventlogs' 1 "$(PATH="$work/bin:$PATH" bash "$repo/scripts/eventlog-summary.sh" "$work/bin" > /dev/null 2>&1; echo $?)"

exit "$fail"
