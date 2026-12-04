"""Regression-session schema dispatch: the current version round-trips, every other refuses.

The store used to stamp `schemaVersion = 2` onto every payload it saved, so a v2 session
and a v3 one were indistinguishable on read and v3 client code would have read a v2
session's fields as if they were its own. These tests pin the three outcomes that
replaced the guessing.

Runs against a fake redis (a dict), so no service needs to be up:

    python3 tests/test_regression_session_versions.py
"""
import json
import os
import sys
import types

sys.path.insert(0, os.path.dirname(os.path.dirname(os.path.abspath(__file__))))

# The store imports the redis client at module scope purely to build a connection in
# redis_client(), which these tests never call -- they pass their own client in. Stub the
# module so the test runs with nothing installed and nothing running.
sys.modules.setdefault("redis", types.SimpleNamespace(Redis=object))

from Redis.redis_store import (  # noqa: E402
    REGRESSION_SCHEMA_VERSION,
    UnsupportedSchemaVersion,
    _build_session_summary,
    delete_regression_sessions,
    load_regression_session,
    load_regression_session_json,
    load_regression_session_skeleton_json,
    load_regression_document_json,
    patch_regression_session,
    save_regression_session,
)


class FakeRedis:
    """Enough of the redis client for the session store: get/set/delete of strings."""

    def __init__(self):
        self.values = {}

    def get(self, key):
        return self.values.get(key)

    def set(self, key, value, ex=None):
        self.values[key] = value

    def delete(self, key):
        self.values.pop(key, None)


def v2_session():
    return {
        "schemaVersion": 2,
        "metadata": {"id": "s1", "redisSessionKey": "s1"},
        "inputs": {"grammarPath": "g"},
        "analysis": {
            "system": {"regressionTestResults": [{"id": "p1"}], "inferenceResults": [{"id": "n1"}]},
            "human": {},
            "saveState": {"lastLogicType": "tff"},
        },
    }


def check(condition, message):
    if not condition:
        raise AssertionError(message)
    print(f"  ok: {message}")


def test_v2_is_refused_rather_than_upgraded():
    """v2/v3 support was deleted together with the store's contents (2026-08-21).

    The only stored sessions were testing artifacts, and carrying migration code for data
    that no longer exists means maintaining a path nothing exercises until it silently
    rots. Refused loudly, never read with the wrong field expectations.
    """
    client = FakeRedis()
    client.set("regression_session:s1", json.dumps(v2_session()))

    try:
        load_regression_session("s1", client=client)
    except UnsupportedSchemaVersion as error:
        check(error.version == 2, "the refusal names the version it found")
    else:
        raise AssertionError("a v2 session was read instead of being refused")


def test_v3_is_refused_rather_than_upgraded():
    client = FakeRedis()
    stored = v2_session()
    stored["schemaVersion"] = 3
    stored["analysis"]["document"] = {"sentences": [], "reasoningUpdates": []}
    client.set("regression_session:s2", json.dumps(stored))

    try:
        load_regression_session("s2", client=client)
    except UnsupportedSchemaVersion as error:
        check(error.version == 3, "a v3 session is refused the same way")
    else:
        raise AssertionError("a v3 session was read instead of being refused")


def test_v4_is_refused_rather_than_upgraded():
    """v4 stored the derived joins (`structures`/`mergedGraphs`) on every DiscourseUpdate
    and addressed them from `DiscourseAnalysis.structureId`. v5 removed both, so a v4
    document's discourse entries point at fields a v5 reader does not have. Refused for
    the same reason as v2/v3 -- the stored sessions are testing artifacts, and a silent
    read with the wrong field expectations is exactly what the versioning prevents."""
    client = FakeRedis()
    stored = v2_session()
    stored["schemaVersion"] = 4
    stored["analysis"]["documents"] = {
        "n1": {"discourseUpdates": [{"id": "du-1", "structures": {"k": {}}, "discourse": []}]},
    }
    client.set("regression_session:s7", json.dumps(stored))

    try:
        load_regression_session("s7", client=client)
    except UnsupportedSchemaVersion as error:
        check(error.version == 4, "a v4 session is refused the same way")
    else:
        raise AssertionError("a v4 session was read instead of being refused")


def test_current_version_round_trips_unchanged():
    client = FakeRedis()
    payload = v2_session()
    payload["schemaVersion"] = REGRESSION_SCHEMA_VERSION
    payload["analysis"].pop("document", None)
    # A current client writes `save_state`; the `saveState` spelling was a v2 artifact and its
    # normalization died with the upgrade path.
    payload["analysis"]["save_state"] = payload["analysis"].pop("saveState")
    payload["analysis"]["documents"] = {
        "n1": {
            "sentences": [], "sequences": [], "elements": [], "discourseUpdates": [],
            "reasoningUpdates": [{"id": "ru-n1", "itemId": "n1",
                                  "assignments": [{"id": "a1"}, {"id": "a2"}]}],
        },
    }

    save_regression_session("s5", payload, client=client)
    loaded = load_regression_session("s5", client=client)
    check(loaded["schemaVersion"] == REGRESSION_SCHEMA_VERSION,
          "a current-version save is not stamped back")
    check(len(loaded["analysis"]["documents"]["n1"]["reasoningUpdates"]) == 1,
          "the per-item documents survive the round trip")
    check(loaded["analysis"]["save_state"]["lastLogicType"] == "tff",
          "save_state survives the round trip")
    check("upgradedFrom" not in loaded, "nothing is reported as upgraded any more")


def test_documents_default_to_an_empty_map_rather_than_being_synthesized():
    """Only the client can build real documents; inventing a partition server-side would
    guess at item membership."""
    client = FakeRedis()
    payload = v2_session()
    payload["schemaVersion"] = REGRESSION_SCHEMA_VERSION
    payload["analysis"].pop("document", None)

    save_regression_session("s6", payload, client=client)
    loaded = load_regression_session("s6", client=client)
    check(loaded["analysis"]["documents"] == {}, "documents defaults to an empty map")


def v5_session_with_top_k():
    payload = v2_session()
    payload["schemaVersion"] = 5
    payload["analysis"]["save_state"] = payload["analysis"].pop("saveState")
    payload["inputs"]["vampirePreferences"] = {
        "logic_type": 0, "anaphora_selection": "top_k", "anaphora_top_k": 2, "anaphora_rankers": ["recency"]}
    payload["analysis"]["system"]["inferenceResults"] = [{
        "id": "n1", "anaphoraSelection": {"mode": "top_k", "k": 2, "applied": True, "used": 2, "total": 5}}]
    payload["analysis"]["documents"] = {"n1": {"reasoningUpdates": [
        {"id": "ru-n1", "anaphoraSelection": {"mode": "top_k", "k": 2, "applied": False}, "assignments": []},
        {"id": "ru-n2", "anaphoraSelection": {"mode": "all", "k": 1, "applied": True}, "assignments": []},
    ]}}
    return payload


def test_v5_is_upgraded_to_the_reading_selection_on_read():
    """The reference banks are v5 sessions: their top-k is per semantic reading, the v6 one
    global, so a re-run may change verdicts (accepted 2026-10-27); stored ones stay."""
    client = FakeRedis()
    client.set("regression_session:s9", json.dumps(v5_session_with_top_k()))

    loaded = load_regression_session("s9", client=client)
    check(loaded["schemaVersion"] == 6, "a v5 session reads as v6")
    preferences = loaded["inputs"]["vampirePreferences"]
    check(preferences["reading_selection"] == {"criteria": ["lm"], "filters": [], "k": 2},
          "top-k becomes the global top-k by the LM alone")
    check("anaphora_selection" not in preferences and "anaphora_top_k" not in preferences,
          "the old fields are gone")
    check(preferences["anaphora_rankers"] == ["recency"], "the other settings stay")
    updates = loaded["analysis"]["documents"]["n1"]["reasoningUpdates"]
    check(updates[0]["readingSelection"] == {"criteria": ["lm"], "filters": [], "k": 2, "applied": False},
          "a recorded top-k keeps whether it was applied")
    check(updates[1]["readingSelection"] == {"criteria": [], "filters": [], "k": None, "applied": True},
          "a recorded `all` is every reading")
    check(all("anaphoraSelection" not in update for update in updates), "no old record is left")
    check(loaded["analysis"]["system"]["inferenceResults"][0]["readingSelection"]
          == {"criteria": ["lm"], "filters": [], "k": 2, "applied": True, "used": 2, "total": 5},
          "an inference result keeps its coverage")


def test_v5_is_upgraded_on_write_and_all_needs_no_setting():
    client = FakeRedis()
    payload = v5_session_with_top_k()
    payload["inputs"]["vampirePreferences"] = {"anaphora_selection": "all", "anaphora_top_k": 1}
    save_regression_session("s10", payload, client=client)

    stored = json.loads(client.get("regression_session:s10"))
    check(stored["schemaVersion"] == 6, "a v5 write is stored as v6")
    check(stored["inputs"]["vampirePreferences"] == {},
          "`all` leaves no setting: the client's default selects every reading")


def test_unsupported_version_is_refused_rather_than_read():
    client = FakeRedis()
    stored = v2_session()
    stored["schemaVersion"] = 99
    client.set("regression_session:s3", json.dumps(stored))

    try:
        load_regression_session("s3", client=client)
    except UnsupportedSchemaVersion as exc:
        check(exc.version == 99, "the refusal names the version it found")
    else:
        raise AssertionError("a session newer than this server must not be read")

    try:
        save_regression_session("s4", stored, client=client)
    except UnsupportedSchemaVersion:
        check(True, "an unsupported version is refused on write too")
    else:
        raise AssertionError("an unsupported version must not be stored")


def test_the_listing_counts_across_every_per_item_document():
    """The dashboard reads `inferenceResults` when a session carries it, and otherwise
    counts reasoning updates -- now summed across every item's document, not one."""
    with_array = v2_session()
    with_array["schemaVersion"] = REGRESSION_SCHEMA_VERSION
    check(_build_session_summary("s1", with_array)["inferenceCount"] == 1,
          "a session with an inferenceResults array still counts it")

    per_item = v2_session()
    per_item["schemaVersion"] = REGRESSION_SCHEMA_VERSION
    per_item["analysis"]["system"]["inferenceResults"] = []
    per_item["analysis"]["documents"] = {
        "n1": {"reasoningUpdates": [
            {"id": "ru-n1", "itemId": "n1", "assignments": [{"id": "a1"}, {"id": "a2"}]}]},
        "n2": {"reasoningUpdates": [
            {"id": "ru-n2", "itemId": "n2", "assignments": [{"id": "a3"}]}]},
    }
    summary = _build_session_summary("s2", per_item)
    check(summary["inferenceCount"] == 2,
          "one update per item document, counted across all of them")
    check(summary["hasInferenceResults"] is True, "the dashboard flag follows the documents")
    check(summary["assignmentCount"] == 3,
          "assignments are counted across every document, not just the first")
    check(summary["schemaVersion"] == REGRESSION_SCHEMA_VERSION,
          "the listing says which schema each session is")


def test_patch_replaces_only_the_named_paths():
    """Autosave rewrote the whole 8-12 MB session every few seconds during a run, which
    produced ~25 MB of Redis AOF per minute. With `--appendonly yes --save 60 1` and no
    maxmemory, that churn forces repeated AOF rewrites and RDB saves -- each a fork that
    transiently doubles Redis's footprint. Measured: RSS spiking 170 MB -> 1140 MB from a
    12 MB dataset. Almost none of the session changes during a run.
    """
    client = FakeRedis()
    payload = v2_session()
    payload["schemaVersion"] = REGRESSION_SCHEMA_VERSION
    payload["analysis"].pop("document", None)
    payload["analysis"]["save_state"] = payload["analysis"].pop("saveState")
    payload["analysis"]["save_state"]["lastAnnotations"] = {"S0": "the big immutable parse phase"}
    payload["analysis"]["documents"] = {"n0": {"reasoningUpdates": []}}
    save_regression_session("s7", payload, client=client)

    patch_regression_session("s7", {
        "analysis.documents": {"n0": {"reasoningUpdates": [{"id": "ru-n0"}]}},
    }, client=client)

    loaded = load_regression_session("s7", client=client)
    check(loaded["analysis"]["documents"]["n0"]["reasoningUpdates"] == [{"id": "ru-n0"}],
          "the named path is replaced")
    check(loaded["analysis"]["save_state"]["lastAnnotations"] == {"S0": "the big immutable parse phase"},
          "everything else survives untouched -- the point of patching")
    check(loaded["analysis"]["save_state"]["lastLogicType"] == "tff",
          "siblings inside a patched path's parent survive too")
    check(loaded["schemaVersion"] == REGRESSION_SCHEMA_VERSION, "the version is preserved")


def test_patch_creates_missing_intermediate_nodes():
    client = FakeRedis()
    payload = v2_session()
    payload["schemaVersion"] = REGRESSION_SCHEMA_VERSION
    payload["analysis"].pop("document", None)
    payload["analysis"]["save_state"] = payload["analysis"].pop("saveState")
    save_regression_session("s8", payload, client=client)

    patch_regression_session("s8", {"analysis.system.inferenceResults": [{"id": "n0"}]}, client=client)

    loaded = load_regression_session("s8", client=client)
    check(loaded["analysis"]["system"]["inferenceResults"] == [{"id": "n0"}],
          "a path through a missing node is created rather than dropped")


def test_patch_refuses_a_session_that_does_not_exist():
    """Patching a key with nothing stored would otherwise invent a session from fragments."""
    client = FakeRedis()
    try:
        patch_regression_session("nope", {"analysis.documents": {}}, client=client)
    except KeyError:
        pass
    else:
        raise AssertionError("patching a missing session should be refused")


def current_session(documents):
    payload = v2_session()
    payload["schemaVersion"] = REGRESSION_SCHEMA_VERSION
    payload["analysis"]["save_state"] = payload["analysis"].pop("saveState")
    payload["analysis"]["documents"] = documents
    return payload


def doc(name, assignments=1):
    return {"sentences": [{"id": name}], "discourseUpdates": [],
            "reasoningUpdates": [{"id": f"ru-{name}", "assignments": [{"id": "a"}] * assignments}]}


class CountingRedis(FakeRedis):
    """Records which keys were read and written."""

    def __init__(self):
        super().__init__()
        self.reads, self.writes = [], []

    def get(self, key):
        self.reads.append(key)
        return super().get(key)

    def set(self, key, value, ex=None):
        self.writes.append(key)
        super().set(key, value, ex)


def test_documents_are_stored_apart_and_a_patch_touches_only_its_own():
    """A long discourse made one document 240 MB; stored inline, a discriminant pick parsed
    and rewrote all of it, and the store was OOM-killed (2026-11-03)."""
    client = CountingRedis()
    save_regression_session("s9", current_session({"n0": doc("n0"), "n1": doc("n1")}), client=client)
    check(set(client.values) >= {"regression_session:s9", "regression_document:s9:n0", "regression_document:s9:n1"},
          "each document has a key of its own")
    check(json.loads(client.values["regression_session:s9"])["analysis"]["documents"] == {},
          "the session key holds no document")

    client.reads.clear(), client.writes.clear()
    patch_regression_session("s9", {"analysis.documentSelections": {"n0": {"du": {}}}}, client=client)
    check(not any(key.startswith("regression_document:") for key in client.reads + client.writes),
          "a patch of the selections reads and writes no document")

    client.reads.clear(), client.writes.clear()
    patch_regression_session("s9", {"analysis.documents.n1": doc("n1", assignments=3)}, client=client)
    check(not any(key.endswith(":n0") for key in client.reads + client.writes), "nor of n1, n0")
    patch_regression_session("s9", {"analysis.documents.n0.sentences": [{"id": "x"}]}, client=client)

    loaded = load_regression_session("s9", client=client)
    check(loaded["analysis"]["documents"]["n0"]["sentences"] == [{"id": "x"}], "a path below a document patches it")
    check(len(loaded["analysis"]["documents"]["n1"]["reasoningUpdates"][0]["assignments"]) == 3, "n1 replaced")
    check(loaded["analysis"]["documentSelections"] == {"n0": {"du": {}}}, "the selections stored")
    check("_storage" not in loaded, "the storage bookkeeping is not part of the session")
    check(json.loads(load_regression_session_json("s9", client=client)) == loaded,
          "the text load (documents spliced in unparsed) says the same as the parsed one")
    index = json.loads(client.values["regression_sessions_index"])
    check(index[0]["assignmentCount"] == 4, "the listing counts patched documents without reading them")

    patch_regression_session("s9", {"analysis.documents": {"n1": doc("n1")}}, client=client)
    check("regression_document:s9:n0" not in client.values, "replacing every document drops those not named")
    delete_regression_sessions(["s9"], client=client)
    check(not any(key.startswith("regression_document:s9") for key in client.values), "deleting takes the documents")


def test_a_session_is_built_and_trimmed_document_by_document():
    """A full bank was ~500 MB of JSON: the client cannot build it as one body (V8's string
    limit, the tab's heap), so it stores the session without documents, then patches each
    document in, and removes one by patching it with null (2026-11-04)."""
    client = CountingRedis()
    save_regression_session("s10", current_session({}), client=client)
    for name in ("n0", "n1", "n2"):
        patch_regression_session("s10", {f"analysis.documents.{name}": doc(name)}, client=client)
    loaded = load_regression_session("s10", client=client)
    check(sorted(loaded["analysis"]["documents"]) == ["n0", "n1", "n2"], "documents added one patch at a time")

    client.reads.clear(), client.writes.clear()
    patch_regression_session("s10", {"analysis.documents.n1": None}, client=client)
    check("regression_document:s10:n1" not in client.values, "a null document path removes the document")
    check(not any(key.endswith(":n0") or key.endswith(":n2") for key in client.reads + client.writes),
          "and touches no other document")
    loaded = load_regression_session("s10", client=client)
    check(sorted(loaded["analysis"]["documents"]) == ["n0", "n2"], "the rest stay")
    index = json.loads(client.values["regression_sessions_index"])
    check(next(entry for entry in index if entry["sessionKey"] == "s10")["assignmentCount"] == 2,
          "the listing no longer counts the removed document")


def test_a_session_stored_inline_is_read_and_split_on_its_next_write():
    client = FakeRedis()
    inline = current_session({"n0": doc("n0")})
    inline["metadata"]["createdAt"] = "2026-11-01T00:00:00+00:00"
    client.set("regression_session:old", json.dumps(inline))
    check(load_regression_session("old", client=client)["analysis"]["documents"]["n0"]["sentences"] == [{"id": "n0"}],
          "read as it is")
    check(json.loads(load_regression_session_json("old", client=client))["analysis"]["documents"]["n0"]
          == doc("n0"), "and as text")
    patch_regression_session("old", {"inputs.grammarPath": "h"}, client=client)
    check("regression_document:old:n0" in client.values, "split on the first patch")
    loaded = load_regression_session("old", client=client)
    check(loaded["analysis"]["documents"]["n0"] == doc("n0") and loaded["inputs"]["grammarPath"] == "h",
          "nothing lost")


def test_a_session_is_loaded_document_by_document():
    """A bank too large for one body (lilt-bank-auto, 619 MB, past Chrome's string limit,
    2026-11-05) is read as its skeleton, then each document on its own."""
    client = CountingRedis()
    save_regression_session("s11", current_session({}), client=client)
    for name in ("n0", "n1"):
        patch_regression_session("s11", {f"analysis.documents.{name}": doc(name)}, client=client)
    client.reads.clear()
    parts = json.loads(load_regression_session_skeleton_json("s11", client=client))
    check(parts["documentIds"] == ["n0", "n1"], "the skeleton names the documents")
    check(parts["session"]["analysis"]["documents"] == {}, "and carries none")
    check(not any(key.startswith("regression_document:") and ":@" not in key for key in client.reads),
          "reading no document (the skeleton's sections, keys ending :@<path>, are part of it)")
    check("_storage" not in parts["session"], "the storage bookkeeping stays in the store")
    whole = load_regression_session("s11", client=client)
    rebuilt = parts["session"]
    rebuilt["analysis"]["documents"] = {
        name: json.loads(load_regression_document_json("s11", name, client=client)) for name in parts["documentIds"]}
    check(rebuilt == whole, "skeleton plus documents is the session")
    check(load_regression_document_json("s11", "n9", client=client) is None, "a missing document is None")
    check(json.loads(load_regression_session_skeleton_json("nothing", client=client))
          == {"session": {}, "documentIds": []}, "nothing stored: an empty session")


def test_an_inline_session_comes_whole_from_the_skeleton_load():
    client = FakeRedis()
    inline = current_session({"n0": doc("n0")})
    client.set("regression_session:old2", json.dumps(inline))
    parts = json.loads(load_regression_session_skeleton_json("old2", client=client))
    check(parts["documentIds"] == [] and parts["session"]["analysis"]["documents"]["n0"] == doc("n0"),
          "stored inline: the documents come with the session, none left to read")


def bulky_session():
    session = current_session({"n0": doc("n0")})
    session["analysis"]["save_state"]["lastAnnotations"] = {"S0": {"big": "x" * 1000}}
    session["analysis"]["save_state"]["lastVampireResults"] = {"n0": [{"glyph": "<svg/>"}]}
    session["analysis"]["save_state"]["lastGswbOutputs"] = {"S0": {"solutions": []}}
    session["analysis"]["system"]["regressionTestResults"] = [{"id": "S0"}, {"id": "S1"}]
    session["analysis"]["system"]["inferenceResults"] = [{"id": "n0"}, {"id": "n1"}, {"id": "n2"}]
    return session


SECTION_KEYS = {f"regression_document:s12:@{path}" for path in (
    "analysis.save_state.lastAnnotations", "analysis.save_state.lastVampireResults",
    "analysis.save_state.lastGswbOutputs", "analysis.system.regressionTestResults",
    "analysis.system.inferenceResults")}


def test_the_bulky_parts_of_the_skeleton_are_stored_apart():
    """lilt-bank-auto-heuristic's skeleton was 129 MB, 115 of it these four paths, and every
    patch parsed and rewrote it; with the data that took Redis past its limit (OOM,
    2026-11-09). Each is now a key of its own, and a patch touches only what it names."""
    client = CountingRedis()
    session = bulky_session()
    save_regression_session("s12", session, client=client)
    check(SECTION_KEYS <= set(client.values), "each bulky path has a key of its own")
    check(len(client.values["regression_session:s12"]) < 2000, "the skeleton holds none of them")

    client.reads.clear(), client.writes.clear()
    patch_regression_session("s12", {"analysis.documentSelections": {"n0": {}}}, client=client)
    check(not any(":@" in key for key in client.reads + client.writes),
          "a small patch reads and writes no section")

    client.reads.clear(), client.writes.clear()
    patch_regression_session("s12", {"analysis.save_state.lastVampireResults": {"n0": []}}, client=client)
    check(not any(":@" in key for key in client.reads), "a section patched wholesale is not read")
    check([key for key in client.writes if ":@" in key]
          == ["regression_document:s12:@analysis.save_state.lastVampireResults"], "only its own key is written")

    patch_regression_session("s12", {"analysis.save_state.lastAnnotations.S1": {"new": 1}}, client=client)
    loaded = load_regression_session("s12", client=client)
    expected = bulky_session()["analysis"]
    check(loaded["analysis"]["save_state"]["lastAnnotations"]
          == dict(expected["save_state"]["lastAnnotations"], S1={"new": 1}),
          "a path inside a section patches it, keeping the rest")
    check(loaded["analysis"]["save_state"]["lastVampireResults"] == {"n0": []}, "the patched section")
    check(loaded["analysis"]["save_state"]["lastGswbOutputs"] == expected["save_state"]["lastGswbOutputs"]
          and loaded["analysis"]["system"]["regressionTestResults"] == expected["system"]["regressionTestResults"],
          "the untouched sections")
    check(json.loads(load_regression_session_json("s12", client=client)) == loaded,
          "the text load says the same as the parsed one")
    parts = json.loads(load_regression_session_skeleton_json("s12", client=client))
    check(parts["session"]["analysis"]["save_state"] == loaded["analysis"]["save_state"]
          and parts["session"]["analysis"]["system"] == loaded["analysis"]["system"],
          "the skeleton load carries the sections")
    index = json.loads(client.values["regression_sessions_index"])
    entry = next(entry for entry in index if entry["sessionKey"] == "s12")
    check(entry["parseCount"] == 2 and entry["hasParseResults"], "the listing counts the stored parses")
    check(entry["inferenceCount"] == 3, "and the stored inference results")

    delete_regression_sessions(["s12"], client=client)
    check(not any(key.startswith("regression_document:s12") for key in client.values),
          "deleting takes the sections")


def test_a_session_stored_before_the_sections_is_split_on_its_next_write():
    client = FakeRedis()
    save_regression_session("s13", current_session({}), client=client)
    # As written before the sections existed: a skeleton with the bulky parts inline.
    stored = json.loads(client.values["regression_session:s13"])
    stored["analysis"]["save_state"]["lastAnnotations"] = {"S0": {"a": 1}}
    stored["_storage"].pop("sections")
    for key in [key for key in client.values if ":@" in key]:
        del client.values[key]
    client.set("regression_session:s13", json.dumps(stored))
    check(load_regression_session("s13", client=client)["analysis"]["save_state"]["lastAnnotations"]
          == {"S0": {"a": 1}}, "read as it is")
    patch_regression_session("s13", {"inputs.grammarPath": "g"}, client=client)
    check("regression_document:s13:@analysis.save_state.lastAnnotations" in client.values,
          "split on the next patch")
    check(load_regression_session("s13", client=client)["analysis"]["save_state"]["lastAnnotations"]
          == {"S0": {"a": 1}}, "nothing lost")


def main():
    tests = [value for name, value in sorted(globals().items()) if name.startswith("test_")]
    for test in tests:
        print(f"\n{test.__name__}")
        test()
    print(f"\n{len(tests)} test(s) passed.")


if __name__ == "__main__":
    main()
