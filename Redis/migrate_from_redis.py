"""Copies every record of a running Redis into a new SQLite file for the storage API, then
reads both again and compares them.

    python3 -m Redis.migrate_from_redis --redis localhost:6379 --db storage.sqlite3

Redis is only read. The copy is built beside the target as <db>.migrating and renamed once
everything compared equal, so a failed run leaves no half-filled database; an existing target
is never overwritten. A record's remaining expiry and its idle time (which the session cleanup
uses) come along. Nothing may write to Redis meanwhile: stop the services, or records that
changed are reported as differences.

Talks to Redis over a socket, so it needs no redis package.
"""
import argparse
import os
import socket
import sys
import time

from Redis.kv_store import KeyValueStore

EXPIRY_TOLERANCE_SECONDS = 5


class RedisReader:
    """The few commands the migration needs, in Redis's wire protocol."""

    def __init__(self, host, port):
        self._socket = socket.create_connection((host, port), timeout=120)
        self._replies = self._socket.makefile("rb")

    def close(self):
        self._replies.close()
        self._socket.close()

    def command(self, *parts):
        encoded = [part if isinstance(part, bytes) else str(part).encode("utf-8") for part in parts]
        self._socket.sendall(b"*%d\r\n" % len(encoded) + b"".join(
            b"$%d\r\n%s\r\n" % (len(part), part) for part in encoded))
        return self._reply()

    def _reply(self):
        line = self._replies.readline()
        if not line.endswith(b"\r\n"):
            raise ConnectionError("Redis closed the connection")
        kind, rest = line[:1], line[1:-2]
        if kind == b"+":
            return rest
        if kind == b":":
            return int(rest)
        if kind == b"-":
            raise RuntimeError(f"Redis: {rest.decode('utf-8', 'replace')}")
        if kind == b"$":
            if int(rest) < 0:
                return None
            data = self._replies.read(int(rest) + 2)
            if len(data) != int(rest) + 2:
                raise ConnectionError("Redis closed the connection")
            return data[:-2]
        if kind == b"*":
            return [self._reply() for _ in range(int(rest))]
        raise RuntimeError(f"unexpected reply from Redis: {line[:80]!r}")

    def keys(self):
        cursor, found = b"0", set()
        while True:
            cursor, batch = self.command("SCAN", cursor, "COUNT", 500)
            found.update(batch)
            if cursor == b"0":
                return sorted(found)


def copy_records(redis, store):
    """Returns (records, bytes) copied."""
    count = size = 0
    for key in redis.keys():
        kind = redis.command("TYPE", key)
        if kind == b"none":
            continue  # expired since the scan
        if kind != b"string":
            raise RuntimeError(f"{key!r} is a Redis {kind.decode()}, not a string: this store never writes those")
        idle = redis.command("OBJECT", "IDLETIME", key)  # before GET, which resets it
        remaining = redis.command("PTTL", key)
        value = redis.command("GET", key)
        if value is None:
            continue
        now = time.time()
        store.import_record(key.decode("utf-8"), value,
                            expires_at=now + remaining / 1000 if remaining >= 0 else None,
                            accessed_at=now - (idle or 0))
        count, size = count + 1, size + len(value)
    return count, size


def differences(redis, store):
    """What the two do not agree on, one line per key. Keys that expired meanwhile are equal."""
    found = []
    keys = redis.keys()
    for key in keys:
        name = key.decode("utf-8")
        value = redis.command("GET", key)
        stored = store.get(name, touch=False)
        if value is None:
            continue
        if stored is None:
            if 0 <= redis.command("PTTL", key) < EXPIRY_TOLERANCE_SECONDS * 1000:
                continue
            found.append(f"{name}: missing from the new database")
        elif stored.encode("utf-8") != value:
            found.append(f"{name}: values differ ({len(value)} bytes in Redis, {store.size(name)} in the new database)")
        else:
            remaining, expires_at = redis.command("PTTL", key), store.expires_at(name)
            if (remaining >= 0) != (expires_at is not None) or (
                    remaining >= 0 and abs(expires_at - time.time() - remaining / 1000) > EXPIRY_TOLERANCE_SECONDS):
                found.append(f"{name}: expiries differ ({remaining} ms in Redis, at {expires_at} in the new database)")
    for name in set(store.scan_iter()) - {key.decode("utf-8") for key in keys}:
        if store.expires_at(name) is None:
            found.append(f"{name}: not in Redis any more")
    return sorted(found)


def _remove_database(path):
    for suffix in ("", "-wal", "-shm"):
        if os.path.exists(path + suffix):
            os.remove(path + suffix)


def migrate(redis, target):
    """Builds `target`; returns (records, bytes, differences). With differences, nothing is left."""
    if os.path.exists(target):
        raise FileExistsError(f"{target} exists already; move it away first")
    os.makedirs(os.path.dirname(os.path.abspath(target)), exist_ok=True)
    building = target + ".migrating"
    _remove_database(building)
    store = KeyValueStore(building)
    try:
        count, size = copy_records(redis, store)
        found = differences(redis, store)
    except BaseException:
        store.close()
        _remove_database(building)
        raise
    store.close()  # writes the WAL back into the file
    if found:
        _remove_database(building)
    else:
        os.replace(building, target)
    return count, size, found


def main(arguments=None):
    parser = argparse.ArgumentParser(description=__doc__.split("\n\n")[0])
    parser.add_argument("--redis", default="localhost:6379", help="host:port (default %(default)s)")
    parser.add_argument("--db", default=os.getenv("STORAGE_DB_PATH"), help="the new SQLite file (default $STORAGE_DB_PATH)")
    options = parser.parse_args(arguments)
    if not options.db:
        parser.error("--db is needed (or STORAGE_DB_PATH)")
    host, _, port = options.redis.rpartition(":")
    started = time.time()
    redis = RedisReader(host or "localhost", int(port))
    try:
        count, size, found = migrate(redis, options.db)
    except FileExistsError as error:
        print(f"Nothing done: {error}", file=sys.stderr)
        return 1
    finally:
        redis.close()
    if found:
        print(f"FAILED: {len(found)} of {count} records differ, no database written:", file=sys.stderr)
        for line in found:
            print(f"  {line}", file=sys.stderr)
        return 1
    print(f"{count} records, {size / 1e6:.1f} MB, copied and compared equal in {time.time() - started:.1f} s; "
          f"{options.db} is {os.path.getsize(options.db) / 1e6:.1f} MB")
    return 0


if __name__ == "__main__":
    sys.exit(main())
