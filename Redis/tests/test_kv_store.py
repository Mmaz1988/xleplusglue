"""The SQLite store behind the storage API (Redis/kv_store.py).

    python3 -m unittest Redis.tests.test_kv_store        (from the repo root)
"""
import json
import os
import sqlite3
import sys
import threading
import unittest

sys.path.insert(0, os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__)))))  # the repo root

from Redis.kv_store import KeyValueStore  # noqa: E402
from Redis.redis_store import (  # noqa: E402
    ANALYSIS_DOCUMENT_TTL_SECONDS,
    SESSION_LEASE_TTL_SECONDS,
    hold_session_lease,
    leased_session_keys,
    load_analysis_document,
    save_analysis_document,
)
from Redis.tests.temp_store import TempStore  # noqa: E402


class KeyValueStoreTest(unittest.TestCase):
    def setUp(self):
        self.now = 1_000_000.0
        self.store = TempStore(clock=lambda: self.now)

    def rows(self):
        connection = sqlite3.connect(self.store.path)
        try:
            return connection.execute("SELECT count(*) FROM kv").fetchone()[0]
        finally:
            connection.close()

    def test_values_round_trip(self):
        for value in ("", "text", "Ä \U0001F600 \x00", json.dumps({"a": [1, None]}), "x" * 3_000_000):
            self.store.set("k", value)
            self.assertEqual(self.store.get("k"), value)
        self.assertEqual(self.store.size("k"), 3_000_000)
        self.assertLess(os.path.getsize(self.store.path), 3_000_000, "values are compressed on disk")
        self.assertIsNone(self.store.get("missing"))
        self.assertEqual(self.store.size("missing"), 0)
        self.assertIsNone(self.store.idle_seconds("missing"))

    def test_delete(self):
        self.store.set("a", "1")
        self.store.set("b", "2")
        self.assertEqual(self.store.delete("a", "b", "c"), 2)
        self.assertEqual(self.store.values, {})

    def test_an_expired_key_is_gone_at_once_and_its_row_after_a_purge(self):
        self.store.setex("k", 10, "v")
        self.store.set("stays", "v")
        self.now += 9.9
        self.assertEqual(self.store.get("k"), "v")
        self.now += 0.1
        self.assertIsNone(self.store.get("k"))
        self.assertEqual(list(self.store.scan_iter()), ["stays"])
        self.assertEqual(self.rows(), 2)
        self.assertEqual(self.store.purge_expired(), 1)
        self.assertEqual(self.rows(), 1)

    def test_reading_does_not_renew_an_expiry_but_writing_does(self):
        self.store.setex("k", 100, "v")
        self.now += 70
        self.store.get("k")  # old enough to update the access time
        self.assertEqual(self.store.expires_at("k"), 1_000_100)
        self.store.setex("k", 100, "v")
        self.assertEqual(self.store.expires_at("k"), 1_000_170)
        self.store.set("k", "v")
        self.assertIsNone(self.store.expires_at("k"), "a plain set drops the expiry, as in Redis")

    def test_scan_matches_like_redis(self):
        for key in ("session_open:a:1", "session_open:b:1", "session-open", "Session_open:c", "chat_document:x"):
            self.store.set(key, "v")
        self.assertEqual(list(self.store.scan_iter(match="session_open:*")), ["session_open:a:1", "session_open:b:1"])
        self.assertEqual(len(list(self.store.scan_iter())), 5)

    def test_idle_time_follows_reads_at_most_once_a_minute(self):
        self.store.set("k", "v")
        self.now += 59
        self.store.get("k")
        self.assertEqual(self.store.idle_seconds("k"), 59, "a read within the minute writes nothing")
        self.now += 1
        self.store.get("k", touch=False)
        self.assertEqual(self.store.idle_seconds("k"), 60, "the cleanup's look does not count as use")
        self.store.get("k")
        self.assertEqual(self.store.idle_seconds("k"), 0)

    def test_records_and_idle_times_survive_a_restart(self):
        self.store.set("k", "v")
        self.store.setex("short", 100, "v")
        self.store.close()
        self.now += 500
        reopened = KeyValueStore(self.store.path, clock=lambda: self.now)
        self.addCleanup(reopened.close)
        self.assertEqual(reopened.idle_seconds("k"), 500)
        self.assertEqual(reopened.get("k"), "v")
        self.assertIsNone(reopened.get("short"), "expiry goes on while the service is down")

    def test_parallel_readers_and_writers(self):
        errors = []

        def work(number):
            try:
                for turn in range(40):
                    self.store.set(f"k{number}", f"{number}-{turn}" * 5000)
                    self.store.get(f"k{(number + 1) % 8}")
                    list(self.store.scan_iter())
            except Exception as error:
                errors.append(error)

        threads = [threading.Thread(target=work, args=(number,)) for number in range(8)]
        for thread in threads:
            thread.start()
        for thread in threads:
            thread.join()
        self.assertEqual(errors, [])
        self.assertEqual(self.store.values, {f"k{n}": f"{n}-39" * 5000 for n in range(8)})

    def test_documents_and_leases_expire(self):
        save_analysis_document("a", {"sentences": []}, client=self.store)
        hold_session_lease("bank:x", "tab", client=self.store)
        self.assertEqual(leased_session_keys(client=self.store), {"bank:x"})
        self.assertEqual(save_analysis_document("a", {}, client=self.store)["document"]["revision"], 2)
        self.now += SESSION_LEASE_TTL_SECONDS
        self.assertEqual(leased_session_keys(client=self.store), set())
        self.assertIsNotNone(load_analysis_document("a", client=self.store))
        self.now += ANALYSIS_DOCUMENT_TTL_SECONDS
        self.assertIsNone(load_analysis_document("a", client=self.store))


if __name__ == "__main__":
    unittest.main()
