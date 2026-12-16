"""The migration from Redis (Redis/migrate_from_redis.py), against a stand-in for Redis's replies.

    python3 -m unittest Redis.tests.test_migrate_from_redis        (from the repo root)
"""
import io
import os
import shutil
import sys
import tempfile
import time
import unittest

sys.path.insert(0, os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__)))))  # the repo root

from Redis.kv_store import KeyValueStore  # noqa: E402
from Redis.migrate_from_redis import RedisReader, migrate  # noqa: E402


class FakeReader(RedisReader):
    """records: {key: (value, remaining ms or -1, idle seconds)}; after a key's first GET the
    value in `changes` is served."""

    def __init__(self, records, changes=None, kind=b"string"):
        self.records, self.changes, self.kind = records, changes or {}, kind

    def command(self, name, *parts):
        if name == "SCAN":
            return [b"0", list(self.records)]
        key = parts[-1]
        if name == "TYPE":
            return self.kind
        if name == "GET":
            value = self.records[key][0]
            if key in self.changes:
                self.records[key] = (self.changes[key], *self.records[key][1:])
            return value
        return self.records[key][{"PTTL": 1, "OBJECT": 2}[name]]


class MigrationTest(unittest.TestCase):
    def setUp(self):
        self.folder = tempfile.mkdtemp()
        self.addCleanup(shutil.rmtree, self.folder)
        self.target = os.path.join(self.folder, "new", "store.sqlite3")

    def test_values_expiries_and_idle_times_come_along(self):
        records = {b"a": ("Ä{}".encode(), -1, 5000), b"lease": (b"x", 60_000, 0)}
        self.assertEqual(migrate(FakeReader(records), self.target), (2, 5, []))
        self.assertEqual(os.listdir(os.path.dirname(self.target)), ["store.sqlite3"])
        store = KeyValueStore(self.target)
        self.addCleanup(store.close)
        self.assertAlmostEqual(store.idle_seconds("a"), 5000, delta=2)
        self.assertEqual(store.get("a"), "Ä{}")
        self.assertIsNone(store.expires_at("a"))
        self.assertAlmostEqual(store.expires_at("lease"), time.time() + 60, delta=2)

    def test_a_difference_leaves_no_database(self):
        _, _, found = migrate(FakeReader({b"a": (b"old", -1, 0)}, changes={b"a": b"new"}), self.target)
        self.assertEqual(len(found), 1)
        self.assertEqual(os.listdir(os.path.dirname(self.target)), [])

    def test_an_existing_database_is_not_overwritten(self):
        os.makedirs(os.path.dirname(self.target))
        with open(self.target, "w") as file:
            file.write("mine")
        with self.assertRaises(FileExistsError):
            migrate(FakeReader({}), self.target)
        with open(self.target) as file:
            self.assertEqual(file.read(), "mine")

    def test_a_record_that_is_not_a_string_stops_it(self):
        with self.assertRaises(RuntimeError):
            migrate(FakeReader({b"a": (b"", -1, 0)}, kind=b"hash"), self.target)
        self.assertEqual(os.listdir(os.path.dirname(self.target)), [])

    def test_the_wire_protocol(self):
        reader = RedisReader.__new__(RedisReader)
        reader._replies = io.BytesIO(b"+OK\r\n:-1\r\n$4\r\na\r\nb\r\n$-1\r\n*2\r\n$1\r\n0\r\n*1\r\n$1\r\nk\r\n-ERR no\r\n")
        self.assertEqual([reader._reply() for _ in range(5)], [b"OK", -1, b"a\r\nb", None, [b"0", [b"k"]]])
        with self.assertRaises(RuntimeError):
            reader._reply()


if __name__ == "__main__":
    unittest.main()
