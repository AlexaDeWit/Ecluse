#!/usr/bin/env bash
# Experiment only: one runner, one harness, three proxy builds in a counterbalanced order.
set -uo pipefail
chmod +x bin/*
export BENCH_LOAD_PASSES=loaded BENCH_LOAD_PROBE_RTT=0 BENCH_LOAD_UPSTREAM_LATENCY_MS=20
run() { # run <label> <arm> <scenarios>
  rm -f bench-load-results.md
  echo "@@ARM $1 $2"
  BENCH_LOAD_SCENARIOS="$3" BENCH_LOAD_PROXY_EXE="$PWD/bin/proxy-$2" \
    bash scripts/load-cgroup.sh enter bin/proxy-new +RTS -N3 -RTS > "harness-$1.log" 2>&1 || { echo "@@FAILED $1 $2"; tail -30 "harness-$1.log"; }
  # The tables alone: the at-a-glance rows and each scenario's metric rows.
  grep -E '^\| \[|^### |^\| (proxy CPU-seconds|CPU 0 busy|allocation / attempt|harness cgroup|CPU throttled|success latency)' bench-load-results.md 2>/dev/null
  echo "@@END $1"
}
case $((RUNNER_SLOT % 3)) in
  0) ORDER="new old send send old new new old send send old new" ;;
  1) ORDER="old send new new send old old send new new send old" ;;
  2) ORDER="send new old old new send send new old old new send" ;;
esac
slot=0
for arm in $ORDER; do slot=$((slot + 1)); run "$slot" "$arm" "$SCENARIOS"; done

# How many poll and send calls each build makes, counted by the kernel over the whole machine.
# The harness is the same build in every arm, so a difference is the proxy's.
t=/sys/kernel/tracing/events/syscalls
for arm in new old send; do
  for c in ppoll sendto; do sudo sh -c "echo 'hist:keys=__syscall_nr' > $t/sys_enter_$c/trigger"; done
  run "trace-$arm" "$arm" npm/tarball-hot-path
  for c in ppoll sendto; do
    echo "@@SYSCALLS $arm $c $(sudo cat $t/sys_enter_$c/hist | grep -i 'Hits:')"
    sudo sh -c "echo '!hist:keys=__syscall_nr' > $t/sys_enter_$c/trigger"
  done
done
exit 0
