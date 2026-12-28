#!/usr/bin/env bash
# Experiment only: one runner, one harness, several pumps in a counterbalanced order.
set -uo pipefail
chmod +x bin/*
export BENCH_LOAD_PASSES=loaded BENCH_LOAD_PROBE_RTT=0 BENCH_LOAD_UPSTREAM_LATENCY_MS=20
if [ "$TRANSPORT" != plain ]; then
  export EXP_RECORDS="$TRANSPORT"
  mkdir -p exp-tls
  openssl req -x509 -newkey ec -pkeyopt ec_paramgen_curve:prime256v1 -nodes -days 2 -subj /CN=localhost \
    -addext 'subjectAltName=DNS:localhost,IP:127.0.0.1' -keyout exp-tls/key.pem -out exp-tls/cert.pem 2>/dev/null
  export EXP_TLS="$PWD/exp-tls"
  ARMS=(main grow32 join32 join64)
else
  ARMS=(main nocheck copy grow64 read64)
fi
run() { # run <label> <arm> <scenarios>
  local bin=exp pump=shipped read=
  case "$2" in
    main) ;;
    nocheck) bin=send ;;
    copy) pump=copy ;;
    grow32) pump='grow 32768' ;;
    join32) pump='join 32768' ;;
    join64) pump='join 65536' ;;
    grow64) pump='grow 65536' ;;
    grow128) pump='grow 131072' ;;
    timed64) pump='timed 65536 50' ;;
    read64) read=65536 ;;
  esac
  echo "@@ARM $1 $2"
  BENCH_LOAD_SCENARIOS="$3" BENCH_LOAD_PROXY_EXE="$PWD/bin/proxy-$bin" EXP_PUMP="$pump" EXP_READ="$read" \
    bash scripts/load-cgroup.sh enter bin/proxy-exp +RTS -N3 -RTS > "harness-$1.log" 2>&1 || { echo "@@FAILED $1 $2"; tail -30 "harness-$1.log"; }
  grep -E '^\| \[|^### |^\| (proxy CPU-seconds|CPU 0 busy|allocation / attempt|harness cgroup|CPU throttled|success latency|peak|proxy (RSS|memory))' "harness-$1.log"
  echo "@@END $1"
}
n=${#ARMS[@]}
slot=0
for round in 0 1 2 3; do
  for ((i = 0; i < n; i++)); do
    k=$(( (RUNNER_SLOT + round / 2 + (round % 2 ? n - 1 - i : i)) % n ))
    slot=$((slot + 1)); run "$slot" "${ARMS[$k]}" "$SCENARIOS"
  done
done

# Poll and send calls over the whole machine. The harness is one build, so a difference is the proxy's.
t=/sys/kernel/tracing/events/syscalls
for arm in "${ARMS[@]}"; do
  for c in ppoll sendto; do sudo sh -c "echo 'hist:keys=__syscall_nr' > $t/sys_enter_$c/trigger"; done
  run "trace-$arm" "$arm" npm/tarball-hot-path
  for c in ppoll sendto; do
    echo "@@SYSCALLS $arm $c $(sudo cat $t/sys_enter_$c/hist | grep -i 'Hits:')"
    sudo sh -c "echo '!hist:keys=__syscall_nr' > $t/sys_enter_$c/trigger"
  done
done
exit 0
