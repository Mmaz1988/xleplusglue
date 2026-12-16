"""A KeyValueStore on a temporary file for tests, with two helpers to look inside and to age records."""
import shutil
import tempfile
import time
import weakref

from Redis.kv_store import KeyValueStore


def _discard(connections, folder):
    while not connections.empty():
        connections.get_nowait().close()
    shutil.rmtree(folder, ignore_errors=True)


class TempStore(KeyValueStore):
    def __init__(self, clock=time.time):
        folder = tempfile.mkdtemp(prefix="xpg-store-")
        super().__init__(f"{folder}/store.sqlite3", clock=clock)
        weakref.finalize(self, _discard, self._idle_connections, folder)

    @property
    def values(self):
        """Every live record, read without touching it."""
        return {key: KeyValueStore.get(self, key, touch=False) for key in self.scan_iter()}

    def age(self, key, idle_seconds):
        """Makes the record look last used that long ago."""
        self.import_record(key, KeyValueStore.get(self, key, touch=False), accessed_at=self._clock() - idle_seconds)
