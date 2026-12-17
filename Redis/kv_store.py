"""The storage API's database: string values under string keys in one SQLite file.

It replaces Redis, which held every record in RAM (docs/plans/INSTALLER_PLAN.md, Stage 1), and
keeps the few Redis operations redis_store.py and grammar_store.py use, with Redis's meaning:
`get`, `set` (a plain set drops an earlier expiry), `setex`, `delete`, `scan_iter`.

* Values are zlib-compressed on disk. Nothing is kept in memory between calls.
* Expiry: an expired key is never returned or listed; `purge_expired` deletes its row.
* `idle_seconds` and `size` serve the session cleanup. A read updates the access time only if
  the stored one is older than TOUCH_INTERVAL_SECONDS, so reads stay reads.

ONE process owns the file: the modules above serialise their read-modify-writes with
in-process locks. Anything else goes through the API.
"""
import contextlib
import os
import queue
import sqlite3
import threading
import time
import zlib

TOUCH_INTERVAL_SECONDS = 60
COMPRESSION_LEVEL = 5

# `value` is last: SQLite reads a row from the front, so listing keys or changing accessed_at
# leaves a large value's pages alone.
_SCHEMA = """
CREATE TABLE IF NOT EXISTS kv (
    key TEXT PRIMARY KEY,
    expires_at REAL,
    updated_at REAL NOT NULL,
    accessed_at REAL NOT NULL,
    raw_size INTEGER NOT NULL,
    value BLOB NOT NULL
);
CREATE INDEX IF NOT EXISTS kv_expires_at ON kv (expires_at) WHERE expires_at IS NOT NULL;
"""

_UPSERT = """
INSERT INTO kv (key, expires_at, updated_at, accessed_at, raw_size, value) VALUES (?, ?, ?, ?, ?, ?)
ON CONFLICT (key) DO UPDATE SET expires_at = excluded.expires_at, updated_at = excluded.updated_at,
    accessed_at = excluded.accessed_at, raw_size = excluded.raw_size, value = excluded.value
"""

_LIVE = "(expires_at IS NULL OR expires_at > ?)"


class KeyValueStore:
    def __init__(self, path, clock=time.time):
        self.path = str(path)
        self._clock = clock
        self._write_lock = threading.Lock()
        # Connections are lent out per call: the API's worker threads come and go, and a
        # connection per thread would pile up.
        self._idle_connections = queue.LifoQueue()
        with self._connection() as connection:
            connection.execute("PRAGMA journal_mode = WAL")
            connection.executescript(_SCHEMA)

    def _connect(self):
        connection = sqlite3.connect(self.path, timeout=30, isolation_level=None, check_same_thread=False)
        # With WAL, a power cut can lose the last commits but not damage the file -- what
        # Redis's once-a-second AOF gave.
        connection.execute("PRAGMA synchronous = NORMAL")
        # Cut the WAL back after a large record went through it.
        connection.execute("PRAGMA journal_size_limit = 67108864")
        return connection

    @contextlib.contextmanager
    def _connection(self):
        try:
            connection = self._idle_connections.get_nowait()
        except queue.Empty:
            connection = self._connect()
        try:
            yield connection
        except BaseException:
            connection.close()
            raise
        self._idle_connections.put(connection)

    def _write(self, statement, parameters):
        with self._write_lock, self._connection() as connection:
            return connection.execute(statement, parameters).rowcount

    def close(self):
        while True:
            try:
                self._idle_connections.get_nowait().close()
            except queue.Empty:
                return

    def check(self):
        """Raises when the database cannot be read."""
        with self._connection() as connection:
            connection.execute("SELECT 1 FROM kv LIMIT 1").fetchone()

    def get(self, key, touch=True):
        """The value, or None. `touch=False` leaves the access time alone: for the cleanup,
        whose own look at a record must not make it look used."""
        now = self._clock()
        with self._connection() as connection:
            row = connection.execute(
                f"SELECT value, accessed_at FROM kv WHERE key = ? AND {_LIVE}", (key, now)).fetchone()
        if row is None:
            return None
        if touch and now - row[1] >= TOUCH_INTERVAL_SECONDS:
            self._write("UPDATE kv SET accessed_at = ? WHERE key = ? AND accessed_at < ?", (now, key, now))
        return zlib.decompress(row[0]).decode("utf-8")

    def set(self, key, value, ex=None):
        """`ex`: seconds until the key expires; without it the key stays."""
        now = self._clock()
        self.import_record(key, value, expires_at=None if ex is None else now + ex, accessed_at=now)

    def setex(self, key, seconds, value):
        self.set(key, value, ex=seconds)

    def import_record(self, key, value, expires_at=None, accessed_at=None):
        """`set` with explicit times, for the migration from Redis and the tests."""
        raw = value.encode("utf-8") if isinstance(value, str) else bytes(value)
        now = self._clock()
        accessed_at = now if accessed_at is None else accessed_at
        self._write(_UPSERT, (key, expires_at, accessed_at, accessed_at, len(raw),
                              zlib.compress(raw, COMPRESSION_LEVEL)))

    def delete(self, *keys):
        return sum(self._write("DELETE FROM kv WHERE key = ?", (key,)) for key in keys)

    def scan_iter(self, match=None):
        """The live keys, as of the call; `match` is a glob pattern as in Redis."""
        with self._connection() as connection:
            rows = connection.execute(f"SELECT key FROM kv WHERE {_LIVE} AND key GLOB ? ORDER BY key",
                                      (self._clock(), "*" if match is None else match)).fetchall()
        return iter([key for key, in rows])

    def _field(self, name, key):
        with self._connection() as connection:
            row = connection.execute(f"SELECT {name} FROM kv WHERE key = ? AND {_LIVE}",
                                     (key, self._clock())).fetchone()
        return None if row is None else row[0]

    def idle_seconds(self, key):
        """Seconds since the key was last read or written, to about TOUCH_INTERVAL_SECONDS."""
        accessed_at = self._field("accessed_at", key)
        return None if accessed_at is None else max(0, int(self._clock() - accessed_at))

    def expires_at(self, key):
        """When the key expires (Unix time), or None."""
        return self._field("expires_at", key)

    def size(self, key):
        """The value's uncompressed size in bytes; 0 for a missing key."""
        return self._field("raw_size", key) or 0

    def purge_expired(self):
        """Deletes the rows of expired keys; returns how many."""
        return self._write("DELETE FROM kv WHERE expires_at <= ?", (self._clock(),))


_STORE = None
_STORE_LOCK = threading.Lock()


def store_client():
    """This process's store, opened on first use at STORAGE_DB_PATH."""
    global _STORE
    with _STORE_LOCK:
        if _STORE is None:
            path = os.getenv("STORAGE_DB_PATH")
            if not path:
                # No default: a guessed path would serve an empty store without saying why.
                raise RuntimeError("STORAGE_DB_PATH is not set: it names the storage API's SQLite file")
            os.makedirs(os.path.dirname(os.path.abspath(path)), exist_ok=True)
            _STORE = KeyValueStore(path)
        return _STORE
