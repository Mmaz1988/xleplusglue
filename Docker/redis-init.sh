#!/bin/sh
set -eu

# maxmemory with noeviction: past it, writes fail with an OOM error the API reports,
# instead of the kernel killing redis-server at the container limit (2026-11-09). Kept
# well below mem_limit: the API process (up to ~2 GB parsing a large session) and the
# fork of a background save share the container.
redis-server --appendonly yes --dir /data --save 60 1 --bind 0.0.0.0 \
  --maxmemory "${REDIS_MAXMEMORY:-5gb}" --maxmemory-policy noeviction &
redis_pid="$!"
uvicorn_pid=""

cleanup() {
  if [ -n "$uvicorn_pid" ]; then
    kill "$uvicorn_pid" >/dev/null 2>&1 || true
  fi
  kill "$redis_pid" >/dev/null 2>&1 || true
}

trap cleanup INT TERM EXIT

until redis-cli ping >/dev/null 2>&1; do
  sleep 0.1
done

redis-cli SET last_session '{"modules":{},"updated_at":null,"data":{}}' NX >/dev/null

uvicorn Redis.redis_endpoints:app --host 0.0.0.0 --port 8083 &
uvicorn_pid="$!"

# Exit when EITHER process ends, so the container stops and compose restarts it. Waiting
# on uvicorn alone left a container "Up (unhealthy)" whose API answered every request with
# "connection refused" after redis-server was OOM-killed (2026-11-09).
while kill -0 "$redis_pid" 2>/dev/null && kill -0 "$uvicorn_pid" 2>/dev/null; do
  sleep 1
done
echo "redis-init: redis-server or the API exited; stopping the container" >&2
exit 1
