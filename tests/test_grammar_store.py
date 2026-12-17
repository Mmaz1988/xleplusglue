"""Grammar store (Redis/grammar_store.py): conditional writes, tombstones, revisions, paths.

Runs against a temporary SQLite file, so no service needs to be up:

    python3 -m unittest tests.test_grammar_store        (from the repo root)
"""
import base64
import json
import os
import sys
import unittest

sys.path.insert(0, os.path.dirname(os.path.dirname(os.path.abspath(__file__))))

from Redis import grammar_store as gs  # noqa: E402
from Redis.grammar_paths import (  # noqa: E402
    InvalidGrammarPath,
    normalize,
    select,
    sha256_of,
)
from Redis.tests.temp_store import TempStore  # noqa: E402


class GrammarStoreTest(unittest.TestCase):
    def setUp(self):
        self.client = TempStore()

    def write(self, path, text, base=None, store="grammars"):
        return gs.write_file(store, path, text=text, base_sha256=base, updated_by="test",
                             client=self.client)

    def test_create_then_read(self):
        result = self.write("dev/a.lfg.glue", "A\n")
        self.assertEqual(result["revision"], 1)
        self.assertEqual(result["sha256"], sha256_of("A\n"))
        files = gs.read_files("grammars", ["dev/a.lfg.glue", "dev/missing.lfg"], client=self.client)
        self.assertEqual(files["dev/a.lfg.glue"], {"text": "A\n", "sha256": sha256_of("A\n")})
        self.assertIsNone(files["dev/missing.lfg"])
        self.assertEqual(gs.list_stores(client=self.client)["stores"],
                         [{"store": "grammars", "revision": 1, "fileCount": 1}])

    def test_a_new_database_gets_an_empty_store(self):
        gs.ensure_a_store(client=self.client)
        self.assertEqual(gs.list_stores(client=self.client)["stores"],
                         [{"store": "grammars", "revision": 0, "fileCount": 0}])
        self.write("a.lfg", "A")
        self.assertEqual(gs.list_stores(client=self.client)["stores"],
                         [{"store": "grammars", "revision": 1, "fileCount": 1}])

    def test_a_database_with_a_store_of_another_name_gets_none(self):
        self.write("a.lfg", "A", store="mine")
        gs.ensure_a_store(client=self.client)
        self.assertEqual(["mine"], [s["store"] for s in gs.list_stores(client=self.client)["stores"]])

    def test_create_over_existing_is_a_conflict(self):
        first = self.write("a.lfg", "A")
        with self.assertRaises(gs.GrammarStoreConflict) as caught:
            self.write("a.lfg", "B")
        self.assertEqual(caught.exception.current_sha256, first["sha256"])
        self.assertEqual(gs.read_files("grammars", ["a.lfg"], client=self.client)["a.lfg"],
                         {"text": "A", "sha256": sha256_of("A")}, "a refused write changes nothing")

    def test_update_needs_the_current_sha(self):
        first = self.write("a.lfg", "A")
        second = self.write("a.lfg", "B", base=first["sha256"])
        self.assertEqual(second["revision"], 2)
        with self.assertRaises(gs.GrammarStoreConflict):
            self.write("a.lfg", "C", base=first["sha256"])  # stale base
        manifest = gs.load_manifest("grammars", client=self.client)
        self.assertEqual(manifest["revision"], 2)
        self.assertEqual(manifest["files"]["a.lfg"]["sha256"], sha256_of("B"))

    def test_unchanged_write_does_not_bump_the_revision(self):
        first = self.write("a.lfg", "A")
        again = self.write("a.lfg", "A", base=first["sha256"])
        self.assertFalse(again["changed"])
        self.assertEqual(gs.load_manifest("grammars", client=self.client)["revision"], 1)

    def test_delete_leaves_a_tombstone_and_since_reports_it(self):
        a = self.write("a.lfg", "A")
        self.write("b.lfg", "B")
        gs.delete_file("grammars", "a.lfg", base_sha256=a["sha256"], client=self.client)
        manifest = gs.load_manifest("grammars", client=self.client)
        self.assertTrue(manifest["files"]["a.lfg"]["deleted"])
        self.assertEqual(manifest["revision"], 3)
        self.assertNotIn(f"grammar_store:grammars:blob:{a['sha256']}", self.client.values,
                         "a blob nothing names any more is deleted")
        changed = gs.load_manifest("grammars", since=2, client=self.client)["files"]
        self.assertEqual(list(changed), ["a.lfg"])
        self.assertIsNone(gs.read_files("grammars", ["a.lfg"], client=self.client)["a.lfg"])
        # A deleted file can be created again, from "does not exist".
        self.assertEqual(self.write("a.lfg", "A2")["revision"], 4)
        self.assertEqual(gs.list_stores(client=self.client)["stores"][0]["fileCount"], 2)

    def test_delete_with_a_stale_sha_is_refused(self):
        a = self.write("a.lfg", "A")
        self.write("a.lfg", "B", base=a["sha256"])
        with self.assertRaises(gs.GrammarStoreConflict):
            gs.delete_file("grammars", "a.lfg", base_sha256=a["sha256"], client=self.client)

    def test_rename_moves_content_and_refuses_an_existing_target(self):
        a = self.write("a.lfg", "A")
        b = self.write("b.lfg", "B")
        with self.assertRaises(gs.GrammarStoreConflict):
            gs.rename_file("grammars", "a.lfg", "b.lfg", base_sha256=a["sha256"], client=self.client)
        moved = gs.rename_file("grammars", "a.lfg", "sub/c.lfg", base_sha256=a["sha256"],
                               client=self.client)
        self.assertEqual(moved["revision"], 3)
        files = gs.read_files("grammars", ["a.lfg", "sub/c.lfg", "b.lfg"], client=self.client)
        self.assertIsNone(files["a.lfg"])
        self.assertEqual(files["sub/c.lfg"], {"text": "A", "sha256": sha256_of("A")})
        self.assertEqual(files["b.lfg"], {"text": "B", "sha256": sha256_of("B")})
        self.assertEqual(b["revision"], 2)

    def test_binary_and_text_sent_as_bytes(self):
        blob = bytes([0, 1, 2, 255])
        result = gs.write_file("grammars", "tok/t.fst", base64_data=base64.b64encode(blob).decode(),
                               client=self.client)
        self.assertEqual(result["sha256"], sha256_of(blob))
        entry = gs.load_manifest("grammars", client=self.client)["files"]["tok/t.fst"]
        self.assertEqual(entry["kind"], "binary")
        # UTF-8 text sent as base64 is stored (and served) as text, with the same sha.
        text = "Ä lexicon\n"
        gs.write_file("grammars", "lex.lfg", base64_data=base64.b64encode(text.encode()).decode(),
                      client=self.client)
        self.assertEqual(gs.read_files("grammars", ["lex.lfg"], client=self.client)["lex.lfg"],
                         {"text": text, "sha256": sha256_of(text)})
        self.assertEqual(gs.load_manifest("grammars", client=self.client)["files"]["lex.lfg"]["sha256"],
                         sha256_of(text))

    def test_stores_are_separate(self):
        self.write("a.lfg", "A", store="grammars")
        self.write("a.lfg", "other", store="scratch")
        self.assertEqual(gs.read_files("grammars", ["a.lfg"], client=self.client)["a.lfg"], {"text": "A", "sha256": sha256_of("A")})
        self.assertEqual(json.loads(self.client.values[gs.INDEX_KEY]), ["grammars", "scratch"])
        with self.assertRaises(gs.InvalidStoreName):
            self.write("a.lfg", "A", store="../x")


class GrammarStoreHistoryTest(unittest.TestCase):
    def setUp(self):
        self.client = TempStore()

    def write(self, path, text):
        entry = gs.load_manifest("grammars", client=self.client)["files"].get(path)
        base = entry["sha256"] if entry and not entry.get("deleted") else None
        return gs.write_file("grammars", path, text=text, base_sha256=base, client=self.client)

    def blobs(self):
        return {k for k in self.client.values if ":blob:" in k}

    def test_a_pinned_revision_reads_as_it_was(self):
        self.write("a.lfg", "A1")
        self.write("b.lfg", "B1")
        pinned = gs.pin_snapshot("grammars", client=self.client)
        self.assertEqual((pinned["revision"], pinned["currentRevision"]), (2, 2))
        self.write("a.lfg", "A2")
        b = gs.load_manifest("grammars", client=self.client)["files"]["b.lfg"]["sha256"]
        gs.delete_file("grammars", "b.lfg", base_sha256=b, client=self.client)
        self.write("c.lfg", "C")

        old = gs.read_files("grammars", ["a.lfg", "b.lfg", "c.lfg"], revision=2, client=self.client)
        self.assertEqual(old, {"a.lfg": {"text": "A1", "sha256": sha256_of("A1")}, "b.lfg": {"text": "B1", "sha256": sha256_of("B1")}, "c.lfg": None})
        now = gs.read_files("grammars", ["a.lfg", "b.lfg"], client=self.client)
        self.assertEqual(now, {"a.lfg": {"text": "A2", "sha256": sha256_of("A2")}, "b.lfg": None})
        again = gs.pin_snapshot("grammars", revision=2, client=self.client)
        self.assertEqual((again["revision"], again["currentRevision"]), (2, 5))

    def test_an_unpinned_revision_is_gone(self):
        self.write("a.lfg", "A1")
        self.write("a.lfg", "A2")
        with self.assertRaises(gs.SnapshotGone):
            gs.pin_snapshot("grammars", revision=1, client=self.client)
        with self.assertRaises(gs.SnapshotGone):
            gs.read_files("grammars", ["a.lfg"], revision=1, client=self.client)
        self.assertEqual(len(self.blobs()), 1, "A1's blob went when A2 replaced it")

    def test_looking_at_a_revision_pins_nothing(self):
        gs.write_file("grammars", "a.lfg", text="v1\n", client=self.client)
        self.assertEqual(gs.load_revision("grammars", 1, client=self.client)["currentRevision"], 1)
        self.assertEqual(gs.list_snapshots("grammars", client=self.client)["snapshots"], [])
        gs.pin_snapshot("grammars", client=self.client)
        before = gs.list_snapshots("grammars", client=self.client)
        gs.write_file("grammars", "a.lfg", text="v2\n", base_sha256=sha256_of(b"v1\n"), client=self.client)
        old = gs.load_revision("grammars", 1, client=self.client)
        self.assertEqual((old["revision"], old["currentRevision"]), (1, 2))
        self.assertEqual(old["files"]["a.lfg"]["sha256"], sha256_of(b"v1\n"))
        self.assertEqual(gs.list_snapshots("grammars", client=self.client), before)
        with self.assertRaises(gs.SnapshotGone):
            gs.load_revision("grammars", 7, client=self.client)

    def test_the_history_keeps_the_most_recently_used(self):
        old_limit = gs.SNAPSHOT_LIMIT
        gs.SNAPSHOT_LIMIT = 2
        try:
            self.write("a.lfg", "v1")
            gs.pin_snapshot("grammars", client=self.client)           # r1
            self.write("a.lfg", "v2")
            gs.pin_snapshot("grammars", client=self.client)           # r2
            gs.pin_snapshot("grammars", revision=1, client=self.client)  # r1 used again
            self.write("a.lfg", "v3")
            gs.pin_snapshot("grammars", client=self.client)           # r3 pushes r2 out
            kept = [i["revision"] for i in gs.list_snapshots("grammars", client=self.client)["snapshots"]]
            self.assertEqual(kept, [3, 1])
            with self.assertRaises(gs.SnapshotGone):
                gs.read_files("grammars", ["a.lfg"], revision=2, client=self.client)
            self.assertEqual(gs.read_files("grammars", ["a.lfg"], revision=1, client=self.client)["a.lfg"],
                             {"text": "v1", "sha256": sha256_of("v1")})
            self.assertEqual(len(self.blobs()), 2, "v2's blob went with r2; v1 and v3 stay")
        finally:
            gs.SNAPSHOT_LIMIT = old_limit

    def test_a_blob_shared_by_two_paths_stays_while_one_names_it(self):
        self.write("a.lfg", "same")
        self.write("b.lfg", "same")
        self.write("a.lfg", "different")
        self.assertEqual(gs.read_files("grammars", ["b.lfg"], client=self.client)["b.lfg"], {"text": "same", "sha256": sha256_of("same")})


def b64(text):
    return base64.b64encode(text.encode("utf-8")).decode("ascii")


class GrammarStoreUploadTest(unittest.TestCase):
    """A folder upload syncs the store folder to it, three-way against the last upload."""

    def setUp(self):
        self.client = TempStore()

    def write(self, path, text, base=None):
        return gs.write_file("grammars", path, text=text, base_sha256=base, updated_by="test",
                             client=self.client)

    def upload(self, files, base=None, overwrite=(), dry_run=False, folder="dev/g"):
        return gs.upload_folder("grammars", folder, {k: b64(v) for k, v in files.items()},
                                base=base, overwrite=overwrite, dry_run=dry_run,
                                client=self.client)

    def actions(self, result):
        return {a["path"]: a["action"] for a in result["actions"]}

    def text(self, path):
        content = gs.read_files("grammars", [path], client=self.client)[path]
        return None if content is None else content["text"]

    def test_first_upload_creates_and_skips_generated_files(self):
        result = self.upload({"main.lfg.glue": "M", "main.lfg": "generated", "lex.lfg": "L",
                              ".DS_Store": "x", "main.lfg.fileindexdir/i": "x", "a.lfg~": "x"})
        self.assertEqual(self.actions(result), {"dev/g/main.lfg.glue": "create",
                                                "dev/g/lex.lfg": "create"})
        self.assertEqual(result["ignored"], [".DS_Store", "a.lfg~", "main.lfg",
                                             "main.lfg.fileindexdir/i"])
        self.assertTrue(result["applied"])
        self.assertEqual(result["revision"], 1)  # one revision for the whole upload
        self.assertEqual(self.text("dev/g/lex.lfg"), "L")
        self.assertEqual(result["base"], {"dev/g/main.lfg.glue": sha256_of("M"),
                                          "dev/g/lex.lfg": sha256_of("L")})

    def test_what_a_browser_uploaded_to_an_earlier_installation_is_no_conflict_in_a_new_one(self):
        base = self.upload({"a.lfg": "A"})["base"]
        self.client = TempStore()
        self.assertEqual(self.actions(self.upload({"a.lfg": "A"}, base=base)), {"dev/g/a.lfg": "create"})

    def test_a_dry_run_writes_nothing(self):
        result = self.upload({"a.lfg": "A"}, dry_run=True)
        self.assertEqual(self.actions(result), {"dev/g/a.lfg": "create"})
        self.assertFalse(result["applied"])
        self.assertIsNone(self.text("dev/g/a.lfg"))
        self.assertEqual(gs.load_manifest("grammars", client=self.client)["revision"], 0)

    def test_local_changes_and_deletions_since_the_last_upload_are_applied(self):
        base = self.upload({"a.lfg": "A", "b.lfg": "B", "c.lfg": "C"})["base"]
        result = self.upload({"a.lfg": "A2", "c.lfg": "C", "d.lfg": "D"}, base=base)
        self.assertEqual(self.actions(result), {"dev/g/a.lfg": "update", "dev/g/b.lfg": "delete",
                                                "dev/g/c.lfg": "unchanged", "dev/g/d.lfg": "create"})
        self.assertEqual(self.text("dev/g/a.lfg"), "A2")
        self.assertIsNone(self.text("dev/g/b.lfg"))
        self.assertNotIn("dev/g/b.lfg", result["base"])
        manifest = gs.load_manifest("grammars", client=self.client)
        self.assertTrue(manifest["files"]["dev/g/b.lfg"]["deleted"])

    def test_store_edits_since_the_last_upload_are_conflicts_and_kept(self):
        base = self.upload({"a.lfg": "A", "b.lfg": "B", "c.lfg": "C"})["base"]
        self.write("dev/g/a.lfg", "A-store", base=sha256_of("A"))      # edited in the explorer
        self.write("dev/g/e.lfg", "E-store")                          # added in the explorer
        gs.delete_file("grammars", "dev/g/c.lfg", base_sha256=sha256_of("C"), client=self.client)
        result = self.upload({"a.lfg": "A-local", "b.lfg": "B", "c.lfg": "C"}, base=base)
        self.assertEqual(self.actions(result), {"dev/g/a.lfg": "conflict", "dev/g/b.lfg": "unchanged",
                                                "dev/g/c.lfg": "conflict", "dev/g/e.lfg": "conflict"})
        self.assertFalse(result["applied"])
        self.assertEqual(self.text("dev/g/a.lfg"), "A-store")
        self.assertEqual(self.text("dev/g/e.lfg"), "E-store")
        # A conflict left alone keeps its old base, so the next upload still sees it.
        self.assertEqual(result["base"]["dev/g/a.lfg"], sha256_of("A"))

    def test_without_a_base_differing_files_conflict_until_overwritten(self):
        self.write("dev/g/a.lfg", "A-store")
        self.write("dev/g/x.lfg", "X")
        self.write("dev/other.lfg", "O")  # outside the folder: never touched
        result = self.upload({"a.lfg": "A-local", "n.lfg": "N"})
        self.assertEqual(self.actions(result), {"dev/g/a.lfg": "conflict", "dev/g/n.lfg": "create",
                                                "dev/g/x.lfg": "conflict"})
        self.assertEqual(self.text("dev/g/a.lfg"), "A-store")
        result = self.upload({"a.lfg": "A-local", "n.lfg": "N"}, base=result["base"],
                             overwrite=["dev/g/a.lfg", "dev/g/x.lfg"])
        self.assertEqual(self.actions(result), {"dev/g/a.lfg": "update", "dev/g/n.lfg": "unchanged",
                                                "dev/g/x.lfg": "delete"})
        self.assertEqual(self.text("dev/g/a.lfg"), "A-local")
        self.assertIsNone(self.text("dev/g/x.lfg"))
        self.assertEqual(self.text("dev/other.lfg"), "O")

    def test_binary_files_stay_binary(self):
        data = bytes([0, 1, 2, 255])
        gs.upload_folder("grammars", "dev/g", {"tok.fst": base64.b64encode(data).decode()},
                         dry_run=False, client=self.client)
        entry = gs.load_manifest("grammars", client=self.client)["files"]["dev/g/tok.fst"]
        self.assertEqual(entry["kind"], "binary")

    def test_the_folder_must_be_a_store_folder(self):
        for folder in ("", "/abs", "../up"):
            with self.assertRaises(InvalidGrammarPath):
                gs.upload_folder("grammars", folder, {}, client=self.client)


class GrammarPathsTest(unittest.TestCase):
    def test_normalize(self):
        self.assertEqual(normalize("dev//x/./a.lfg"), "dev/x/a.lfg")
        self.assertEqual(normalize("dev\\a.lfg"), "dev/a.lfg")
        for bad in ["", "/etc/passwd", "../x.lfg", "dev/../../x", "dev/.DS_Store",
                    "dev/.#a.lfg", "dev/a.lfg~", "dev/m.lfg.fileindexdir/x.lfg"]:
            with self.assertRaises(InvalidGrammarPath, msg=bad):
                normalize(bad)

    def test_select_drops_generated_lfg_siblings(self):
        listing = ["a/main.lfg.glue", "a/main.lfg", "a/plain.lfg", "a/x.fst", "a/.DS_Store",
                   "a/main.lfg.fileindexdir/i.lfg", "a/liger/c.liger.yaml"]
        self.assertEqual(select(listing),
                         ["a/liger/c.liger.yaml", "a/main.lfg.glue", "a/plain.lfg", "a/x.fst"])


if __name__ == "__main__":
    unittest.main()
