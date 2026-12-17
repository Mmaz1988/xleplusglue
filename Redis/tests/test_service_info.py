"""The shape of /health, and that its own requests stay out of the log.

    python3 -m unittest Redis.tests.test_service_info      (from the repo root)
"""
import logging
import tempfile
import unittest

from Redis.kv_store import KeyValueStore
from Redis.service_info import health, quiet_health_log, version


class ServiceInfoTest(unittest.TestCase):
    def test_the_answer_says_what_is_missing(self):
        self.assertEqual({"status": "ok", "version": version(), "needs": {}, "message": None}, health())
        answer = health({"vampire": True, "swipl": False}, ["No Prolog."])
        self.assertEqual(("incomplete", "No Prolog."), (answer["status"], answer["message"]))

    def test_only_answered_health_requests_are_left_out_of_the_log(self):
        quiet_health_log()
        access = logging.getLogger("uvicorn.access")
        with self.assertLogs(access, "INFO") as seen:
            for method, path, status in (("GET", "/health", 200), ("GET", "/health", 503), ("GET", "/x", 200)):
                access.info('%s - "%s %s HTTP/%s" %d', "1.2.3.4:5", method, path, "1.1", status)
        self.assertEqual(2, len(seen.records))

    def test_check_notices_a_lost_database(self):
        with tempfile.TemporaryDirectory() as folder:
            store = KeyValueStore(f"{folder}/a.sqlite3")
            store.check()
            store._write("DROP TABLE kv", ())
            with self.assertRaises(Exception):
                store.check()
            store.close()


if __name__ == "__main__":
    unittest.main()
