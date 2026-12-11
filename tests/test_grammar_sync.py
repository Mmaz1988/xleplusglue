"""tools/grammar_sync.py: every cell of the three-way comparison, deletions, races, guards.

The store is Redis/grammar_store.py on a fake redis, called in-process, so neither Redis
nor the API needs to be up:

    python3 -m unittest tests.test_grammar_sync         (from the repo root)
"""
import base64
import os
import shutil
import sys
import tempfile
import types
import unittest

sys.path.insert(0, os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
sys.modules.setdefault("redis", types.SimpleNamespace(Redis=object))

from Redis import grammar_store as gs  # noqa: E402
from Redis.grammar_paths import sha256_of  # noqa: E402
from tools import grammar_sync  # noqa: E402
from tests.test_grammar_store import FakeRedis  # noqa: E402

STORE = "grammars"


class InProcessStore:
    """HttpStore's interface over the store functions."""

    def __init__(self):
        self.client = FakeRedis()
        self.before_write = None  # a hook to change the store between plan and write

    def manifest(self):
        return gs.load_manifest(STORE, client=self.client)

    def read(self, paths):
        return {p: grammar_sync._bytes_of(v)
                for p, v in gs.read_files(STORE, paths, client=self.client).items()}

    def write(self, path, data, base_sha256):
        if self.before_write:
            hook, self.before_write = self.before_write, None
            hook()
        try:
            return gs.write_file(STORE, path, base64_data=base64.b64encode(data).decode(),
                                 base_sha256=base_sha256, updated_by="sync", client=self.client)
        except gs.GrammarStoreConflict as exc:
            raise grammar_sync.StoreConflict(str(exc))

    def delete(self, path, base_sha256):
        try:
            return gs.delete_file(STORE, path, base_sha256=base_sha256, client=self.client)
        except gs.GrammarStoreConflict as exc:
            raise grammar_sync.StoreConflict(str(exc))

    # The explorer's side, for the tests.
    def edit(self, path, text):
        entry = self.manifest()["files"].get(path)
        base = entry["sha256"] if entry and not entry.get("deleted") else None
        gs.write_file(STORE, path, text=text, base_sha256=base, client=self.client)

    def remove(self, path):
        gs.delete_file(STORE, path, base_sha256=self.manifest()["files"][path]["sha256"],
                       client=self.client)

    def text(self, path):
        stored = gs.read_files(STORE, [path], client=self.client)[path]
        return None if stored is None else stored.get("text")


class GrammarSyncTest(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.mkdtemp()
        self.root = os.path.join(self.tmp, "grammars")
        os.makedirs(self.root)
        self.state_dir = os.path.join(self.tmp, "state")
        self.store = InProcessStore()

    def tearDown(self):
        shutil.rmtree(self.tmp)

    def disk(self, path, text=None):
        full = os.path.join(self.root, path)
        if text is None:
            if os.path.exists(full):
                with open(full, encoding="utf-8") as handle:
                    return handle.read()
            return None
        os.makedirs(os.path.dirname(full), exist_ok=True)
        with open(full, "w", encoding="utf-8") as handle:
            handle.write(text)

    def unlink(self, path):
        os.unlink(os.path.join(self.root, path))

    def run_tool(self, *argv):
        lines = []
        code = grammar_sync.main(list(argv) + ["--root", self.root, "--state-dir", self.state_dir],
                                 store=self.store, out=lines.append)
        return code, lines

    def actions(self, lines, kind):
        return sorted(line.split()[1] for line in lines if line.split()[0] == kind)

    def test_first_sync_pushes_and_pulls_and_flags_differences(self):
        self.disk("dev/only_disk.lfg", "D")
        self.disk("dev/both_same.lfg", "S")
        self.disk("dev/both_differ.lfg", "disk")
        self.store.edit("dev/only_store.lfg", "R")
        self.store.edit("dev/both_same.lfg", "S")
        self.store.edit("dev/both_differ.lfg", "store")
        code, lines = self.run_tool("sync")
        self.assertEqual(code, 1, lines)
        self.assertEqual(self.actions(lines, "push"), ["dev/only_disk.lfg"])
        self.assertEqual(self.actions(lines, "pull"), ["dev/only_store.lfg"])
        self.assertEqual(self.actions(lines, "conflict"), ["dev/both_differ.lfg"])
        self.assertEqual(self.store.text("dev/only_disk.lfg"), "D")
        self.assertEqual(self.disk("dev/only_store.lfg"), "R")
        self.assertEqual(self.disk("dev/both_differ.lfg"), "disk", "a conflict touches neither side")
        self.assertEqual(self.store.text("dev/both_differ.lfg"), "store")

    def synced(self):
        self.disk("a.lfg", "A")
        self.disk("b.lfg", "B")
        self.assertEqual(self.run_tool("sync")[0], 0)
        self.assertEqual(self.run_tool("status"), (0, ["clean"]))

    def test_disk_edit_is_pushed(self):
        self.synced()
        self.disk("a.lfg", "A2")
        code, lines = self.run_tool("status")
        self.assertEqual(self.actions(lines, "push"), ["a.lfg"])
        self.assertEqual(lines[-1], "1 change(s) not applied", "status does not call it clean")
        self.assertEqual(self.store.text("a.lfg"), "A", "status changes nothing")
        self.run_tool("sync")
        self.assertEqual(self.store.text("a.lfg"), "A2")
        self.assertEqual(self.run_tool("status"), (0, ["clean"]))

    def test_store_edit_is_pulled(self):
        self.synced()
        self.store.edit("a.lfg", "A3")
        self.run_tool("sync")
        self.assertEqual(self.disk("a.lfg"), "A3")
        self.assertEqual(self.run_tool("status"), (0, ["clean"]))

    def test_both_edited_is_a_conflict_until_resolved(self):
        self.synced()
        self.disk("a.lfg", "disk")
        self.store.edit("a.lfg", "store")
        code, lines = self.run_tool("sync")
        self.assertEqual(code, 1)
        self.assertEqual(self.actions(lines, "conflict"), ["a.lfg"])
        self.assertEqual((self.disk("a.lfg"), self.store.text("a.lfg")), ("disk", "store"))
        self.assertEqual(self.run_tool("resolve", "a.lfg", "--take", "remote")[0], 0)
        self.assertEqual(self.disk("a.lfg"), "store")
        self.assertEqual(self.run_tool("status"), (0, ["clean"]))

    def test_resolve_take_local(self):
        self.synced()
        self.disk("a.lfg", "disk")
        self.store.edit("a.lfg", "store")
        self.run_tool("resolve", "a.lfg", "--take", "local")
        self.assertEqual(self.store.text("a.lfg"), "disk")
        self.assertEqual(self.run_tool("status"), (0, ["clean"]))

    def test_same_edit_on_both_sides_is_not_a_conflict(self):
        self.synced()
        self.disk("a.lfg", "same")
        self.store.edit("a.lfg", "same")
        self.assertEqual(self.run_tool("sync"), (0, ["clean"]))

    def test_deletions_travel_both_ways(self):
        self.synced()
        self.unlink("a.lfg")
        self.store.remove("b.lfg")
        code, lines = self.run_tool("sync")
        self.assertEqual(code, 0, lines)
        self.assertIsNone(self.store.text("a.lfg"))
        self.assertIsNone(self.disk("b.lfg"))
        self.assertEqual(self.run_tool("status"), (0, ["clean"]))

    def test_deleted_on_one_side_edited_on_the_other_is_a_conflict(self):
        self.synced()
        self.unlink("a.lfg")
        self.store.edit("a.lfg", "edited")
        code, lines = self.run_tool("sync")
        self.assertEqual(self.actions(lines, "conflict"), ["a.lfg"])
        self.assertEqual(self.store.text("a.lfg"), "edited")

    def test_one_direction_leaves_the_other_pending(self):
        self.synced()
        self.disk("a.lfg", "A2")
        self.store.edit("b.lfg", "B2")
        code, lines = self.run_tool("push")
        self.assertEqual(self.store.text("a.lfg"), "A2")
        self.assertEqual(self.disk("b.lfg"), "B", "push does not pull")
        self.assertEqual(self.actions(lines, "(pull)"), ["b.lfg"])
        self.run_tool("pull")
        self.assertEqual(self.disk("b.lfg"), "B2")

    def test_store_changing_during_a_push_is_a_conflict_not_an_overwrite(self):
        self.synced()
        self.disk("a.lfg", "disk")
        self.store.before_write = lambda: self.store.edit("a.lfg", "explorer")
        code, lines = self.run_tool("sync")
        self.assertEqual(code, 1, lines)
        self.assertEqual(self.store.text("a.lfg"), "explorer")
        code, lines = self.run_tool("status")
        self.assertEqual(self.actions(lines, "conflict"), ["a.lfg"])

    def test_generated_and_hidden_files_are_left_out(self):
        self.disk("g/main.lfg.glue", "glue")
        self.disk("g/main.lfg", "generated")
        self.disk("g/main.lfg.fileindexdir/x.lfg", "index")
        self.disk("g/.DS_Store", "mac")
        self.disk("g/tok.fst", "")
        with open(os.path.join(self.root, "g/tok.fst"), "wb") as handle:
            handle.write(bytes([0, 159, 146, 150]))
        self.run_tool("sync")
        files = {p for p, e in self.store.manifest()["files"].items() if not e.get("deleted")}
        self.assertEqual(files, {"g/main.lfg.glue", "g/tok.fst"})
        self.assertEqual(self.store.manifest()["files"]["g/tok.fst"]["sha256"],
                         sha256_of(bytes([0, 159, 146, 150])))

    def test_dry_run_changes_nothing(self):
        self.disk("a.lfg", "A")
        self.run_tool("sync", "--dry-run")
        self.assertEqual(self.store.manifest()["files"], {})
        self.assertFalse(os.path.exists(self.state_dir))

    def test_mass_deletion_needs_force(self):
        for i in range(12):
            self.disk(f"f{i}.lfg", str(i))
        self.run_tool("sync")
        shutil.rmtree(self.root)
        os.makedirs(self.root)
        code, lines = self.run_tool("sync")
        self.assertEqual(code, 2, lines)
        self.assertEqual(len([p for p, e in self.store.manifest()["files"].items()
                              if not e.get("deleted")]), 12, "nothing deleted without --force")
        self.assertEqual(self.run_tool("sync", "--force")[0], 0)


if __name__ == "__main__":
    unittest.main()
