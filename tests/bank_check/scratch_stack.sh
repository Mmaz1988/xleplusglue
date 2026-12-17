#!/usr/bin/env bash
# Scratch LiGER (:8090) and GSWB (:8091) from the sibling repos' WORKING TREES, for bank_check.py.
#
#   tests/bank_check/scratch_stack.sh start   # compile both repos, start both, wait until they serve
#   tests/bank_check/scratch_stack.sh stop
#
# The scratch LiGER runs in a working directory of its own ($STACK_DIR/liger-cwd); its resources
# are symlinks into ../liger/liger_resources. What it has loaded is kept in the storage API under
# its own name (LIGER_NAME=bank-check), so it never replaces the grammar of the LiGER you run from
# IntelliJ on :8080. XLE is found as LiGER finds it (XLEPATH, else the usual folders, else PATH). GSWB gets REDIS_API_URL=http://localhost:1, so nothing reaches the real Redis.
set -euo pipefail

HERE="$(cd "$(dirname "$0")" && pwd)"
XPG="$(cd "$HERE/../.." && pwd)"
LIGER_REPO="$(cd "$XPG/../liger" && pwd)"
GSWB_REPO="$(cd "$XPG/../GlueSemWorkbench_v2" && pwd)"
STACK_DIR="${STACK_DIR:-${TMPDIR:-/tmp}/xleplusglue-bank-check}"
LIGER_PORT=8090
GSWB_PORT=8091

pid_on() { lsof -tiTCP:"$1" -sTCP:LISTEN 2>/dev/null || true; }

stop() {
  for port in $LIGER_PORT $GSWB_PORT; do
    pid="$(pid_on $port)"
    if [ -n "$pid" ]; then kill $pid; echo "stopped :$port ($pid)"; fi
  done
}

classpath() {  # $1 repo, $2 output file
  if [ ! -s "$2" ] || [ "$1/pom.xml" -nt "$2" ]; then
    (cd "$1" && mvn -q dependency:build-classpath -Dmdep.outputFile="$2" >/dev/null)
  fi
  echo "$1/target/classes:$(cat "$2")"
}

wait_for() {  # $1 port, $2 log
  for _ in $(seq 120); do
    if [ -n "$(pid_on "$1")" ]; then echo "up :$1 (log $2)"; return 0; fi
    sleep 1
  done
  echo "timed out waiting for :$1, see $2" >&2; exit 1
}

start() {
  for port in $LIGER_PORT $GSWB_PORT; do
    if [ -n "$(pid_on $port)" ]; then echo ":$port is already in use; run '$0 stop' first" >&2; exit 1; fi
  done
  mkdir -p "$STACK_DIR"
  echo "compiling liger and GSWB working trees ..."
  (cd "$LIGER_REPO" && mvn -q compile)
  (cd "$GSWB_REPO" && mvn -q compile)

  # LiGER's own working directory: grammars as ./grammars, resources as ./liger_resources.
  local cwd="$STACK_DIR/liger-cwd"
  rm -rf "$cwd"; mkdir -p "$cwd/liger_resources/tmp"
  ln -s "$XPG/grammars" "$cwd/grammars"
  for entry in "$LIGER_REPO"/liger_resources/*; do
    name="$(basename "$entry")"
    case "$name" in xle_paths.txt|tmp) ;;  # xle_paths.txt: no longer read
      *) ln -s "$entry" "$cwd/liger_resources/$name" ;; esac
  done

  local lcp gcp
  lcp="$(classpath "$LIGER_REPO" "$STACK_DIR/liger.cp")"
  gcp="$(classpath "$GSWB_REPO" "$STACK_DIR/gswb.cp")"
  # exec: the subshell becomes java, so no shell lingers holding the caller's stdout open.
  (cd "$cwd" && exec env LIGER_NAME=bank-check java -cp "$lcp" de.ukon.liger.main.DbaMain -web --server.port=$LIGER_PORT) \
      > "$STACK_DIR/liger.log" 2>&1 < /dev/null &
  (cd "$GSWB_REPO" && exec env LIGER_API_URL="http://localhost:$LIGER_PORT" REDIS_API_URL="http://localhost:1" \
      java -cp "$gcp" webservice.WebApplication --server.port=$GSWB_PORT) \
      > "$STACK_DIR/gswb.log" 2>&1 < /dev/null &
  wait_for $LIGER_PORT "$STACK_DIR/liger.log"
  wait_for $GSWB_PORT "$STACK_DIR/gswb.log"
}

case "${1:-}" in
  start) start ;;
  stop) stop ;;
  *) echo "usage: $0 start|stop" >&2; exit 2 ;;
esac
