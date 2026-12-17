"""LiGER's record of what it has loaded: kept per name, and never swept with the sessions.

    python3 -m unittest Redis.tests.test_liger_state      (from the repo root)
"""
import unittest

from Redis.liger_state import InvalidLigerName, load_liger_state, save_liger_state
from Redis.redis_store import cleanup_regression_store
from Redis.tests.temp_store import TempStore

STATE = {"grammar": {"store": "grammars", "path": "dev/g.lfg.glue", "revision": 92}, "rules": None}


class LigerStateTest(unittest.TestCase):
    def setUp(self):
        self.client = TempStore()

    def test_each_liger_has_its_own_record(self):
        self.assertIsNone(load_liger_state("default", client=self.client))
        save_liger_state("default", STATE, client=self.client)
        save_liger_state("bank-check", {"grammar": None}, client=self.client)
        self.assertEqual(STATE, load_liger_state("default", client=self.client))

    def test_the_cleanup_keeps_it_however_old(self):
        save_liger_state("default", STATE, client=self.client)
        self.client.age("liger_state:default", 400 * 24 * 3600)
        cleanup_regression_store(client=self.client)
        self.assertEqual(STATE, load_liger_state("default", client=self.client))

    def test_a_name_is_a_plain_word(self):
        for name in ("", "a:b", "a/b", None):
            with self.assertRaises(InvalidLigerName):
                load_liger_state(name, client=self.client)


if __name__ == "__main__":
    unittest.main()
