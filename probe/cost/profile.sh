#!/bin/bash
# profile.sh COST_EXE: where the time of a request goes, with and without the log.
set -uo pipefail
cost=$1

one() { # TITLE PORT PATH CONNECTIONS [logs]
  local title=$1 port=$2 path=$3 connections=$4; shift 4
  "$cost" "$port" "$@" >/tmp/log 2>&1 &
  local pid=$!
  for _ in $(seq 100); do curl -sf "http://127.0.0.1:$port$path" >/dev/null && break; sleep 0.1; done
  echo "ROW ====== $title"
  wrk -t2 -c"$connections" -d14s --latency "http://127.0.0.1:$port$path" >/tmp/wrk.txt &
  local load=$!
  sleep 1
  sudo perf record -q -F 1500 -p $pid -o /tmp/flat.data -- sleep 4 >/dev/null 2>&1
  sudo perf record -q -F 300 --call-graph dwarf,12000 -p $pid -o /tmp/tree.data -- sleep 3 >/dev/null 2>&1
  sudo timeout -s INT 2 strace -f -c -p $pid -o /tmp/calls.txt >/dev/null 2>&1
  wait $load
  sed 's/^/ROW wrk /' /tmp/wrk.txt | grep -E 'Requests/sec|50%|99%'
  sudo perf report -i /tmp/flat.data --stdio --sort dso 2>/dev/null | grep -E '^ +[0-9]' | head -8 | sed 's/^/ROW dso /'
  sudo perf report -i /tmp/flat.data --stdio --sort comm,symbol 2>/dev/null | grep -E '^ +[0-9]' | head -90 | sed 's/^/ROW sym /'
  head -16 /tmp/calls.txt | sed 's/^/ROW sys /'
  sudo perf report -i /tmp/tree.data --stdio --children --sort symbol -g none 2>/dev/null | grep -E '^ +[0-9]' | head -120 | sed 's/^/ROW inc /'
  kill -9 $pid
  wait $pid 2>/dev/null
}

export EIO_BACKEND=io-uring
one "plain, 64 connections, io_uring" 8301 /plain 64
one "plain, 64 connections, io_uring, with the log" 8302 /plain 64 logs
one "plain, 1 connection, io_uring" 8303 /plain 1
