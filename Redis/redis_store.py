import copy
import json
import logging
import os
import re
import threading
import uuid
from datetime import datetime, timezone

import redis

logger = logging.getLogger(__name__)


ANALYSIS_DOCUMENT_TTL_SECONDS = int(os.getenv("ANALYSIS_DOCUMENT_TTL_SECONDS", "900"))


def redis_client():
    return redis.Redis(
        host=os.getenv("REDIS_HOST", "localhost"),
        port=int(os.getenv("REDIS_PORT", "6379")),
        db=int(os.getenv("REDIS_DB", "0")),
        decode_responses=True,
    )


def load_last_session(session_key="last_session", client=None):
    client = client or redis_client()
    raw = client.get(session_key)
    if not raw:
        return {"results": {}}

    if isinstance(raw, bytes):
        raw = raw.decode("utf-8")

    try:
        return json.loads(raw)
    except json.JSONDecodeError:
        return {"results": {}}


def save_last_session(session_key, payload, client=None):
    client = client or redis_client()
    client.set(session_key, json.dumps(_prepare_last_session_payload(payload)))


def _build_last_session_summary(payload):
    payload = payload or {"results": {}}
    results = payload.get("results", {}) if isinstance(payload, dict) else {}

    item_count = len(results) if isinstance(results, dict) else 0
    proof_count = 0

    if isinstance(results, dict):
        for checks in results.values():
            if not isinstance(checks, list):
                continue
            for check in checks:
                if isinstance(check, dict):
                    proof_count += len(check.get("proof_files", []))

    return {"item_count": item_count, "proof_count": proof_count}


def _prepare_last_session_payload(payload):
    prepared = dict(payload or {})
    prepared["_summary"] = _build_last_session_summary(prepared)
    # When the results last changed, for the store cleanup: Redis's own idle time restarts
    # at zero whenever Redis reloads, so it cannot age a record across restarts.
    prepared["updatedAt"] = _now_iso()
    return prepared


def clear_last_session(session_key, client=None):
    client = client or redis_client()
    client.delete(session_key)


def _analysis_document_key(session_key):
    return f"analysis_document:{session_key}"


def load_analysis_document(session_key, client=None):
    client = client or redis_client()
    raw = client.get(_analysis_document_key(session_key))
    if not raw:
        return None
    if isinstance(raw, bytes):
        raw = raw.decode("utf-8")
    try:
        return json.loads(raw)
    except json.JSONDecodeError:
        return None


def save_analysis_document(session_key, payload, client=None):
    client = client or redis_client()
    current = load_analysis_document(session_key, client=client)
    document = dict(payload or {})
    now = _now_iso()
    document["documentId"] = document.get("documentId") or session_key
    document["semanticType"] = document.get("semanticType") or "lfgxdrt"
    document["createdAt"] = document.get("createdAt") or (current or {}).get("createdAt") or now
    document["updatedAt"] = now
    document["revision"] = int((current or {}).get("revision", 0)) + 1
    client.setex(
        _analysis_document_key(session_key),
        ANALYSIS_DOCUMENT_TTL_SECONDS,
        json.dumps(document),
    )
    return {"status": "ok", "document": document}


def clear_analysis_document(session_key, client=None):
    client = client or redis_client()
    client.delete(_analysis_document_key(session_key))
    return {"status": "ok"}


CHAT_DOCUMENT_TTL_SECONDS = int(os.getenv("CHAT_DOCUMENT_TTL_SECONDS", "1800"))


def _chat_document_key(session_key):
    return f"chat_document:{session_key}"


def load_chat_document(session_key, client=None):
    client = client or redis_client()
    raw = client.get(_chat_document_key(session_key))
    if not raw:
        return None
    if isinstance(raw, bytes):
        raw = raw.decode("utf-8")
    try:
        return json.loads(raw)
    except json.JSONDecodeError:
        return None


def save_chat_document(session_key, payload, client=None):
    client = client or redis_client()
    current = load_chat_document(session_key, client=client)
    document = dict(payload or {})
    now = _now_iso()
    document["documentId"] = document.get("documentId") or session_key
    document["semanticType"] = document.get("semanticType") or "lfgxdrt"
    document["createdAt"] = document.get("createdAt") or (current or {}).get("createdAt") or now
    document["updatedAt"] = now
    document["revision"] = int((current or {}).get("revision", 0)) + 1
    client.setex(
        _chat_document_key(session_key),
        CHAT_DOCUMENT_TTL_SECONDS,
        json.dumps(document),
    )
    return {"status": "ok", "document": document}


def clear_chat_document(session_key, client=None):
    client = client or redis_client()
    client.delete(_chat_document_key(session_key))
    return {"status": "ok"}


def _gswb_batch_session_key(session_key):
    return f"gswb_batch_session:{session_key}"


def save_gswb_batch_session(session_key, payload, client=None):
    client = client or redis_client()
    payload = dict(payload or {})
    payload["updatedAt"] = _now_iso()
    if not payload.get("createdAt"):
        payload["createdAt"] = payload["updatedAt"]
    client.set(_gswb_batch_session_key(session_key), json.dumps(payload))
    return {"status": "ok", "session": payload}


def load_gswb_batch_session(session_key, client=None):
    client = client or redis_client()
    raw = client.get(_gswb_batch_session_key(session_key))
    if not raw:
        return {"outputs": {}, "report": ""}
    if isinstance(raw, bytes):
        raw = raw.decode("utf-8")
    try:
        return json.loads(raw)
    except json.JSONDecodeError:
        return {"outputs": {}, "report": ""}


def clear_gswb_batch_session(session_key, client=None):
    client = client or redis_client()
    client.delete(_gswb_batch_session_key(session_key))
    return {"status": "ok"}


def summarize_gswb_batch_session(session_key, client=None):
    payload = load_gswb_batch_session(session_key, client=client)
    outputs = payload.get("outputs", {}) if isinstance(payload, dict) else {}
    report = payload.get("report", "") if isinstance(payload, dict) else ""
    return {
        "sessionKey": session_key,
        "item_count": len(outputs) if isinstance(outputs, dict) else 0,
        "report_size": len(report) if isinstance(report, str) else 0,
        "updatedAt": payload.get("updatedAt") or _now_iso(),
    }


def _sessions_index_key():
    return "regression_sessions_index"


def _session_storage_key(session_key):
    return f"regression_session:{session_key}"


def _session_document_key(session_key, document_id):
    return f"regression_document:{session_key}:{document_id}"


def _vampire_progress_key(session_key):
    return f"vampire_progress:{session_key}"


def _now_iso():
    return datetime.now(timezone.utc).isoformat()


def _safe_len(value):
    return len(value) if isinstance(value, list) else 0


def _section(payload, *path):
    current = payload if isinstance(payload, dict) else {}
    for key in path:
        if not isinstance(current, dict):
            return {}
        current = current.get(key, {})
    return current if isinstance(current, dict) else {}


class UnsupportedSchemaVersion(Exception):
    """A stored or submitted regression session declares a version we do not handle.

    Raised rather than guessed at: a v2 session read as v3 (or the reverse) is not a
    parse error, it silently reads the wrong fields, which is precisely what the
    versioning exists to prevent.
    """

    def __init__(self, version, supported=None):
        self.version = version
        self.supported = list(supported or SUPPORTED_REGRESSION_SCHEMA_VERSIONS)
        super().__init__(
            f"regression session schemaVersion {version!r} is not supported "
            f"(this server understands {self.supported})"
        )


# v5 is v4 with the derived joins gone from the pragmatic layer: a DiscourseUpdate no
# longer carries `structures`/`mergedGraphs`, and each DiscourseAnalysis carries a
# `ruleBranch` number instead of a `structureId` pointing into them. Both joins are
# recomputable from the element's own syntax and semantics, and storing them made a
# session scale with the reading x rule-branch cross product (one measured item: 60 MB,
# of which 0.04 MB was the discourse analyses).
#
# v4 holds one XlePlusGlueDocument PER NLI ITEM under analysis.documents (keyed by item
# id, or by sentence id for a parse-only run). See docs/plans/SHARED_PIPELINE_PLAN.md
# Stage 3 for why per-item: one document is one discourse, and two items quoting the same
# sentence must each hold their own SentenceAnalysis because the same sentence may be
# disambiguated differently per item. v5 keeps that shape unchanged.
#
# v2 (three parallel result arrays), v3 (one session-wide document) and now v4 are NOT
# readable. The upgrade paths were deleted with the store's contents on 2026-08-21: the
# only stored sessions were testing artifacts, and carrying migration code for data that
# no longer exists means maintaining a path nothing exercises until it silently rots. An
# older session is refused loudly by UnsupportedSchemaVersion, the same as a future one.
#
# v6 replaces the pronoun-specific anaphora selection with the general reading selection
# (N4 6d): `vampirePreferences.anaphora_selection`/`anaphora_top_k` become
# `reading_selection` {criteria, filters, k}, and every recorded `anaphoraSelection` (on a
# ReasoningUpdate, on an inference result) becomes `readingSelection`. A v5 session is
# upgraded on read and on write (`_upgrade_v5`): the reference banks are v5 sessions, and a
# client bundle built before v6 still writes v5.
REGRESSION_SCHEMA_VERSION = 6
SUPPORTED_REGRESSION_SCHEMA_VERSIONS = (5, 6)


def _reading_selection_from_anaphora_selection(old):
    """A v5 `{mode, k, ...}` as a v6 reading selection: top-k becomes the global top-k by the
    LM alone, no filters; `all` (or nothing) is every reading. Other keys (`applied`,
    `used`, `total`) are kept."""
    old = old if isinstance(old, dict) else {}
    kept = {key: value for key, value in old.items() if key not in ("mode", "k")}
    if old.get("mode") == "top_k":
        try:
            k = max(1, int(old.get("k") or 1))
        except (TypeError, ValueError):
            k = 1
        return {"criteria": ["lm"], "filters": [], "k": k, **kept}
    return {"criteria": [], "filters": [], "k": None, **kept}


def _upgrade_v5(payload):
    """v5 -> v6, in place on a copy. See REGRESSION_SCHEMA_VERSION."""
    upgraded = json.loads(json.dumps(payload))
    upgraded["schemaVersion"] = 6

    preferences = _section(upgraded, "inputs", "vampirePreferences")
    if preferences:
        mode = preferences.pop("anaphora_selection", None)
        k = preferences.pop("anaphora_top_k", None)
        if mode == "top_k" and "reading_selection" not in preferences:
            preferences["reading_selection"] = _reading_selection_from_anaphora_selection(
                {"mode": mode, "k": k})

    def upgrade_record(record):
        if isinstance(record, dict) and "anaphoraSelection" in record:
            record["readingSelection"] = _reading_selection_from_anaphora_selection(
                record.pop("anaphoraSelection"))

    documents = _section(upgraded, "analysis").get("documents")
    for document in (documents.values() if isinstance(documents, dict) else []):
        updates = document.get("reasoningUpdates") if isinstance(document, dict) else None
        for update in (updates if isinstance(updates, list) else []):
            upgrade_record(update)
    results = _section(upgraded, "analysis", "system").get("inferenceResults")
    for result in (results if isinstance(results, list) else []):
        upgrade_record(result)
    return upgraded


def _declared_schema_version(payload):
    """The version a payload claims. Absent means v2 -- the shape that predates the field
    being written by anything other than this module, and is no longer supported."""
    raw = payload.get("schemaVersion") if isinstance(payload, dict) else None
    if raw is None:
        return 2
    try:
        return int(raw)
    except (TypeError, ValueError):
        raise UnsupportedSchemaVersion(raw)


def _empty_analysis_document():
    """One document skeleton.

    Field names mirror XlePlusGlueDocument in the client's models.ts, which is what
    actually goes over the wire (`sentences`/`sequences`/`elements`), not the uppercase
    registry names the data-model prose uses. An upgraded v2 session gets an empty
    document rather than a missing one, so a reader never has to distinguish "no reasoning
    results" from "this session predates reasoning results".
    """
    return {
        "semanticType": "lfgxdrt",
        "sentences": [],
        "sequences": [],
        "elements": [],
        "discourseUpdates": [],
        "reasoningUpdates": [],
    }


def _prepare_regression_session_payload(session_key, payload):
    prepared = dict(payload or {})
    # Honour the version the writer declared instead of stamping every payload v2, which
    # is what made an old and a new session indistinguishable on read.
    version = _declared_schema_version(prepared)
    if version not in SUPPORTED_REGRESSION_SCHEMA_VERSIONS:
        raise UnsupportedSchemaVersion(version)
    if version == 5:
        prepared = _upgrade_v5(prepared)
        version = 6
    prepared["schemaVersion"] = version

    metadata = dict(_section(prepared, "metadata"))
    now = _now_iso()
    metadata["id"] = metadata.get("id") or metadata.get("redisSessionKey") or session_key
    metadata["redisSessionKey"] = metadata.get("redisSessionKey") or session_key or metadata["id"]
    metadata["updatedAt"] = now
    metadata["createdAt"] = metadata.get("createdAt") or now
    metadata.setdefault("testsuiteUpdateMode", "write")
    metadata["hasRunVampire"] = bool(metadata.get("hasRunVampire"))
    # Defaults to TRUE when absent, unlike every other flag here: a session written before
    # the field existed ran inference, and coercing a missing key to False would silently
    # turn it off for all of them.
    metadata["enableInference"] = bool(metadata.get("enableInference", True))
    prepared["metadata"] = metadata

    inputs = dict(_section(prepared, "inputs"))
    inputs.setdefault("grammarPath", "")
    inputs.setdefault("testsuite", {"filename": "", "text": "", "loadedText": ""})
    inputs.setdefault("rules", {"filename": "", "text": "", "loadedText": ""})
    inputs.setdefault("axioms", {"filename": "", "text": "", "loadedText": ""})
    inputs.setdefault("gswbPreferences", {})
    inputs.setdefault("vampirePreferences", {})
    prepared["inputs"] = inputs

    analysis = dict(_section(prepared, "analysis"))
    system = dict(_section(analysis, "system"))
    human = dict(_section(analysis, "human"))
    save_state = dict(_section(analysis, "save_state"))
    system.setdefault("sentenceMap", {})
    system.setdefault("regressionTestItems", [])
    system.setdefault("regressionTestResults", [])
    system.setdefault("inferenceResults", [])
    human.setdefault("selectedSolutionIdsBySentence", {})
    human.setdefault("selectedScopeIdsBySentence", {})
    human.setdefault("selectedMcIdsBySentence", {})
    save_state.setdefault("lastGswbOutputs", None)
    save_state.setdefault("lastAnnotations", None)
    save_state.setdefault("lastVampireResults", None)
    save_state.setdefault("lastLogicType", "fof")
    save_state.setdefault("lastVampireScopeIdsBySentence", {})
    save_state.setdefault("lastVampireMcIdsBySentence", {})
    save_state.setdefault("lastVampireSolutionIdsBySentence", {})
    save_state.setdefault("sortedMCmap", {})
    analysis["system"] = system
    analysis["human"] = human
    analysis["save_state"] = save_state
    # v4's carrier for reasoning results: one document per NLI item. Defaulted to an empty
    # map, never synthesized from the arrays above -- only the client can build real
    # documents, and inventing a partition here would guess at item membership.
    analysis.setdefault("documents", {})
    prepared["analysis"] = analysis

    return prepared


def _document_stats(document):
    """What the listing counts of one document: its reasoning updates and their assignments."""
    updates = document.get("reasoningUpdates") if isinstance(document, dict) else None
    updates = updates if isinstance(updates, list) else []
    return {"updates": len(updates),
            "assignments": sum(_safe_len(update.get("assignments")) for update in updates
                               if isinstance(update, dict))}


def _build_session_summary(session_key, payload, document_stats=None, section_stats=None):
    metadata = _section(payload, "metadata")
    system = _section(payload, "analysis", "system")
    analysis = _section(payload, "analysis")
    # The inference view is derived from the per-item documents' reasoning updates, but
    # `system.inferenceResults` is still written and preferred when present: a session
    # showing "0 inferences" because the listing stopped reading the old array would read
    # as a broken run.
    if document_stats is None:
        documents = analysis.get("documents")
        documents = documents if isinstance(documents, dict) else {}
        document_stats = {key: _document_stats(document) for key, document in documents.items()}
    update_count = sum(stats["updates"] for stats in document_stats.values())
    def count(field):
        """A list's length, also when it is stored as a section (its marker in the skeleton)."""
        path = f"analysis.system.{field}"
        if system.get(field) == _section_marker(path):
            return ((section_stats or {}).get(path) or {}).get("length", 0)
        return _safe_len(system.get(field))

    inference_count = count("inferenceResults") or update_count
    parse_count = count("regressionTestResults")
    return {
        "sessionKey": session_key,
        "schemaVersion": _declared_schema_version(payload),
        "displayLabel": metadata.get("redisSessionKey")
        or metadata.get("id")
        or session_key,
        "createdAt": metadata.get("createdAt") or _now_iso(),
        "updatedAt": metadata.get("updatedAt") or _now_iso(),
        "parseCount": parse_count,
        "inferenceCount": inference_count,
        "hasParseResults": parse_count > 0,
        "hasInferenceResults": inference_count > 0,
        "assignmentCount": sum(stats["assignments"] for stats in document_stats.values()),
    }


def _load_sessions_index(client):
    raw = client.get(_sessions_index_key())
    if not raw:
        return []
    if isinstance(raw, bytes):
        raw = raw.decode("utf-8")
    try:
        data = json.loads(raw)
        return data if isinstance(data, list) else []
    except json.JSONDecodeError:
        return []


def _save_sessions_index(client, sessions):
    client.set(_sessions_index_key(), json.dumps(sessions))


# Every index change is a read-modify-write of one JSON list, and the endpoints run in a
# thread pool: two deletes in parallel each read the old list, and the last writer put the
# other's bank back -- listed, with its blob already gone. One lock serialises them; the
# CRUD service is a single uvicorn process (Docker/redis-init.sh) and is the index's only
# writer.
_SESSIONS_INDEX_LOCK = threading.Lock()


def _update_sessions_index(client, mutate):
    with _SESSIONS_INDEX_LOCK:
        sessions = mutate(_load_sessions_index(client))
        _save_sessions_index(client, sessions)
        return sessions


def list_recent_sessions(client=None):
    client = client or redis_client()
    sessions = _load_sessions_index(client)
    return sorted(sessions, key=lambda item: item.get("updatedAt", ""), reverse=True)


# How a session is stored: the session without its documents under
# regression_session:<key> (with `_storage` naming them and their counts), and each
# per-item document under regression_document:<key>:<item id>. A long discourse makes one
# document hundreds of megabytes; stored inline, every patch -- a discriminant pick -- parsed
# and rewrote all of it, which took the store down (OOM, 2026-11-03). Now a patch of one
# document writes that document, and a patch of anything else never reads a document.
# Sessions stored inline before are read as they are and split on their next write.
_STORAGE_FIELD = "_storage"

# Writes of one session are read-modify-writes of its skeleton; the endpoints run in a
# thread pool, so they are serialised, as the index is.
_SESSION_WRITE_LOCK = threading.RLock()

# The bulky parts of the skeleton, each stored under a key of its own
# (regression_document:<key>:@<path>, so deleting and sweeping a session's documents takes
# them along). In the stored skeleton the path holds a marker. Without this, every patch --
# an autosave of a few bytes -- parsed and rewrote them: 115 of the 129 MB of
# lilt-bank-auto-heuristic's skeleton, which with the data itself took Redis past its limit
# (OOM, 2026-11-09). A patch of one of these paths now writes that key without reading it.
_SECTION_PATHS = (
    "analysis.save_state.lastAnnotations",
    "analysis.save_state.lastVampireResults",
    "analysis.save_state.lastGswbOutputs",
    "analysis.system.regressionTestResults",
    "analysis.system.inferenceResults",
)
_SECTION_MARKER_PREFIX = "__regression_section__:"


def _section_storage_key(session_key, path):
    return _session_document_key(session_key, "@" + path)


def _section_marker(path):
    return _SECTION_MARKER_PREFIX + path


def _get_path(payload, parts):
    """(found, value) at the dotted path's parts."""
    current = payload
    for part in parts:
        if not isinstance(current, dict) or part not in current:
            return False, None
        current = current[part]
    return True, current


def _set_path(payload, parts, value):
    """Sets the value, copying the dicts on the way so the caller's payload is not changed."""
    root = dict(payload)
    current = root
    for part in parts[:-1]:
        child = current.get(part)
        child = dict(child) if isinstance(child, dict) else {}
        current[part] = child
        current = child
    current[parts[-1]] = value
    return root


def _section_stats(value):
    return {"length": len(value) if isinstance(value, (list, dict)) else 0}


def _extract_sections(client, session_key, skeleton, previous_sections):
    """Writes each section the skeleton holds a value for to its own key and leaves the
    marker in its place; a section holding its marker stays as stored. Returns the skeleton
    to store and the sections' stats."""
    sections = {}
    for path in _SECTION_PATHS:
        parts = path.split(".")
        found, value = _get_path(skeleton, parts)
        if not found:
            client.delete(_section_storage_key(session_key, path))
            continue
        if value == _section_marker(path):
            if path in previous_sections:
                sections[path] = previous_sections[path]
            continue
        client.set(_section_storage_key(session_key, path), json.dumps(value))
        sections[path] = _section_stats(value)
        skeleton = _set_path(skeleton, parts, _section_marker(path))
    return skeleton, sections


def _section_text(client, session_key, path):
    raw = client.get(_section_storage_key(session_key, path))
    if raw is None:
        # Never silently: a section the skeleton names but the store lost reads as null.
        logger.warning("Regression session %s: section %s is missing from the store", session_key, path)
        return "null"
    return raw.decode("utf-8") if isinstance(raw, bytes) else raw


def _splice_sections_json(client, session_key, text, storage):
    """The skeleton's JSON text with each section's stored text in place of its marker."""
    for path in (storage.get("sections") or {}):
        text = text.replace(json.dumps(_section_marker(path)), _section_text(client, session_key, path), 1)
    return text


def _restore_sections(client, session_key, payload, storage):
    """The parsed skeleton with each section's value in place of its marker."""
    for path in (storage.get("sections") or {}):
        parts = path.split(".")
        found, value = _get_path(payload, parts)
        if found and value == _section_marker(path):
            payload = _set_path(payload, parts, json.loads(_section_text(client, session_key, path)))
    return payload


def _write_session(client, session_key, skeleton, documents_to_write, document_ids, document_stats, previous_ids=(),
                   previous_sections=None):
    """Write the documents named and the skeleton's sections, then the skeleton naming
    `document_ids`, then drop the documents no longer named. Returns the sections' stats."""
    for document_id, text in documents_to_write.items():
        client.set(_session_document_key(session_key, document_id), text)
    skeleton, sections = _extract_sections(client, session_key, skeleton, previous_sections or {})
    skeleton = dict(skeleton)
    analysis = dict(skeleton.get("analysis") or {})
    analysis["documents"] = {}
    skeleton["analysis"] = analysis
    skeleton[_STORAGE_FIELD] = {"documentIds": list(document_ids), "documentStats": document_stats,
                                "sections": sections}
    client.set(_session_storage_key(session_key), json.dumps(skeleton))
    for document_id in set(previous_ids) - set(document_ids):
        client.delete(_session_document_key(session_key, document_id))
    return sections


def _stored_skeleton(client, session_key):
    """The stored skeleton, its document ids and stats; a session stored inline is split
    here (its documents written apart), once. None if nothing is stored."""
    raw = client.get(_session_storage_key(session_key))
    if not raw:
        return None
    if isinstance(raw, bytes):
        raw = raw.decode("utf-8")
    try:
        stored = json.loads(raw)
    except json.JSONDecodeError:
        return None
    if not isinstance(stored, dict):
        return None
    storage = stored.pop(_STORAGE_FIELD, None)
    if isinstance(storage, dict):
        return (stored, list(storage.get("documentIds") or []), dict(storage.get("documentStats") or {}),
                dict(storage.get("sections") or {}))
    documents = _section(stored, "analysis").get("documents")
    documents = documents if isinstance(documents, dict) else {}
    stats = {key: _document_stats(document) for key, document in documents.items()}
    sections = _write_session(client, session_key, stored,
                              {key: json.dumps(document) for key, document in documents.items()},
                              list(documents), stats)
    stored.setdefault("analysis", {})["documents"] = {}
    return stored, list(documents), stats, sections


def save_regression_session(session_key, payload, client=None):
    client = client or redis_client()
    payload = _prepare_regression_session_payload(session_key, payload)
    documents = payload["analysis"].get("documents") or {}
    stats = {key: _document_stats(document) for key, document in documents.items()}
    with _SESSION_WRITE_LOCK:
        previous = _stored_skeleton(client, session_key)
        _write_session(client, session_key, payload, {key: json.dumps(document) for key, document in documents.items()},
                       list(documents), stats, previous[1] if previous else ())

    summary = _build_session_summary(session_key, payload, stats)
    sessions = _update_sessions_index(client, lambda sessions: [summary] + [
        session for session in sessions if session.get("sessionKey") != session_key])
    # The session is not sent back: the writer has it, and echoing hundreds of megabytes
    # through FastAPI's encoder cost more memory than the write.
    return {"status": "ok", "recent_sessions": sessions}


def patch_regression_session(session_key, paths, client=None):
    """Update named paths of a stored session, leaving everything else byte-identical.

    A regression session is 8-12 MB, and its parts change at wildly different rates: the
    parse phase (`lastAnnotations` alone is ~5 MB) is written once and then immutable for
    the rest of the run, while reasoning results change every few seconds. Rewriting the
    whole document each time produced ~25 MB of Redis AOF per minute during a run, which
    is what forced the AOF rewrites -- and an AOF rewrite forks Redis, transiently
    doubling its memory.

    `paths` maps a dotted path to its new value, e.g.
    `{"analysis.documents": {...}, "analysis.system.inferenceResults": [...]}`. Each path
    is replaced wholesale; there is no deep merge below the named node, because a
    predictable replace is easier to reason about than a merge whose result depends on
    what was already there.
    """
    client = client or redis_client()
    with _SESSION_WRITE_LOCK:
        found = _stored_skeleton(client, session_key)
        if not found:
            raise KeyError(f"no stored session under {session_key!r}")
        skeleton, document_ids, stats, sections = found
        previous_ids = list(document_ids)
        written = {}

        def put_document(document_id, document):
            written[document_id] = json.dumps(document)
            stats[document_id] = _document_stats(document)
            if document_id not in document_ids:
                document_ids.append(document_id)

        for path, value in (paths or {}).items():
            parts = [part for part in str(path).split(".") if part]
            if not parts:
                continue
            in_document = parts[:2] == ["analysis", "documents"]
            if in_document:
                if len(parts) == 2:
                    # Every document at once: those not named any more go.
                    document_ids.clear()
                    stats.clear()
                    written.clear()
                    for document_id, document in (value or {}).items():
                        put_document(document_id, document)
                    continue
                document_id = parts[2]
                if len(parts) == 3 and value is None:
                    # A document removed: the client patches its path with null, so dropping
                    # an item needs no full save of the whole session.
                    if document_id in document_ids:
                        document_ids.remove(document_id)
                    stats.pop(document_id, None)
                    written.pop(document_id, None)
                    continue
                if len(parts) == 3:
                    put_document(document_id, value)
                    continue
                # Below a document: that document is read, changed and written.
                raw = written.get(document_id) or client.get(_session_document_key(session_key, document_id))
                document = json.loads(raw) if raw else {}
                target, parts = document, parts[3:]
            else:
                # A path inside a section: the section is read into the skeleton first, or
                # the walk below would replace its marker with a fresh {}.
                for section_path in _SECTION_PATHS:
                    section_parts = section_path.split(".")
                    if len(parts) > len(section_parts) and parts[:len(section_parts)] == section_parts:
                        found_section, marker = _get_path(skeleton, section_parts)
                        if found_section and marker == _section_marker(section_path):
                            skeleton = _set_path(skeleton, section_parts, json.loads(
                                _section_text(client, session_key, section_path)))
                target = skeleton
            for part in parts[:-1]:
                existing = target.get(part)
                if not isinstance(existing, dict):
                    existing = {}
                    target[part] = existing
                target = existing
            target[parts[-1]] = value
            if in_document:
                put_document(document_id, document)

        skeleton = _prepare_regression_session_payload(session_key, skeleton)
        sections = _write_session(client, session_key, skeleton, written, document_ids, stats, previous_ids,
                                  sections)

    summary = _build_session_summary(session_key, skeleton, stats, sections)
    sessions = _update_sessions_index(client, lambda sessions: [summary] + [
        session for session in sessions if session.get("sessionKey") != session_key])
    return {"status": "ok", "recent_sessions": sessions}


def _stored_document_texts(client, session_key, storage):
    texts = {}
    for document_id in storage.get("documentIds") or []:
        raw = client.get(_session_document_key(session_key, document_id))
        if raw:
            texts[document_id] = raw.decode("utf-8") if isinstance(raw, bytes) else raw
    return texts


def load_regression_session_json(session_key, client=None):
    """The stored session as JSON text, its documents spliced in as stored: a document is
    never parsed on the way out (a long discourse is hundreds of megabytes, and parsing it
    and FastAPI's encoder walking it were most of a load's memory). "{}" if nothing is
    stored; refusals as load_regression_session."""
    client = client or redis_client()
    raw = client.get(_session_storage_key(session_key))
    if not raw:
        return "{}"
    if isinstance(raw, bytes):
        raw = raw.decode("utf-8")
    try:
        payload = json.loads(raw)
    except json.JSONDecodeError:
        return "{}"
    if not isinstance(payload, dict):
        return "{}"
    storage = payload.pop(_STORAGE_FIELD, None)
    version = _declared_schema_version(payload)
    if not isinstance(storage, dict) or version != REGRESSION_SCHEMA_VERSION:
        # Stored inline, or v5 (upgraded as a whole): read as a whole.
        return json.dumps(load_regression_session(session_key, client=client))
    texts = _stored_document_texts(client, session_key, storage)
    marker = f"__documents_{uuid.uuid4().hex}__"
    payload.setdefault("analysis", {})["documents"] = marker
    documents = "{" + ",".join(f"{json.dumps(key)}:{text}" for key, text in texts.items()) + "}"
    text = _splice_sections_json(client, session_key, json.dumps(payload), storage)
    return text.replace(json.dumps(marker), documents, 1)


def load_regression_session_skeleton_json(session_key, client=None):
    """The stored session WITHOUT its documents, as JSON text
    `{"session": ..., "documentIds": [...]}`; the client then reads each document with
    load_regression_document_json. A bank's documents together pass Chrome's string limit
    (2^29 - 24 characters, ~537 MB: lilt-bank-auto, 619 MB, could not be loaded as one
    body, 2026-11-05), and building that body took the store's memory with it. A session
    stored inline, or v5, comes whole, with no ids left to read. `{"session": {},
    "documentIds": []}` if nothing is stored; refusals as load_regression_session."""
    client = client or redis_client()
    raw = client.get(_session_storage_key(session_key))
    payload = None
    if raw:
        try:
            payload = json.loads(raw.decode("utf-8") if isinstance(raw, bytes) else raw)
        except json.JSONDecodeError:
            payload = None
    if not isinstance(payload, dict):
        return json.dumps({"session": {}, "documentIds": []})
    storage = payload.pop(_STORAGE_FIELD, None)
    if not isinstance(storage, dict) or _declared_schema_version(payload) != REGRESSION_SCHEMA_VERSION:
        return json.dumps({"session": load_regression_session(session_key, client=client), "documentIds": []})
    payload.setdefault("analysis", {})["documents"] = {}
    return _splice_sections_json(client, session_key, json.dumps(
        {"session": payload, "documentIds": list(storage.get("documentIds") or [])}), storage)


def load_regression_document_json(session_key, document_id, client=None):
    """One stored per-item document as its stored text, unparsed; None if there is none."""
    client = client or redis_client()
    raw = client.get(_session_document_key(session_key, document_id))
    if not raw:
        return None
    return raw.decode("utf-8") if isinstance(raw, bytes) else raw


def load_regression_session(session_key, client=None):
    """Read a stored session, dispatching on its declared schemaVersion.

    Never guesses: a session this server does not understand -- older or newer -- is
    refused rather than read with the wrong field expectations.
    """
    client = client or redis_client()
    raw = client.get(_session_storage_key(session_key))
    if not raw:
        return {}
    if isinstance(raw, bytes):
        raw = raw.decode("utf-8")
    try:
        payload = json.loads(raw)
    except json.JSONDecodeError:
        return {}
    if not isinstance(payload, dict):
        return {}
    storage = payload.pop(_STORAGE_FIELD, None)
    if isinstance(storage, dict):
        payload = _restore_sections(client, session_key, payload, storage)
        payload.setdefault("analysis", {})["documents"] = {
            key: json.loads(text) for key, text in _stored_document_texts(client, session_key, storage).items()}

    version = _declared_schema_version(payload)
    if version == REGRESSION_SCHEMA_VERSION:
        return payload
    if version == 5:
        return _upgrade_v5(payload)
    # No in-place upgrade: v2/v3/v4 sessions were dropped with the store's contents.
    # Refused rather than read with the wrong field expectations, same as a future version.
    raise UnsupportedSchemaVersion(version)


def delete_regression_session(session_key, client=None):
    return delete_regression_sessions([session_key], client=client)


# Keys that are not a bank's own results however a bank is named.
_RESERVED_KEYS = {"last_session", "regression_sessions_index"}


def _is_last_session_record(client, key):
    """Whether `key` holds a Vampire results record (what run_vampire merges into under the
    bank's own key), so deleting a bank never takes an unrelated key of the same name."""
    if key in _RESERVED_KEYS or ":" in key:
        return False
    raw = client.get(key)
    if not raw:
        return False
    if isinstance(raw, bytes):
        raw = raw.decode("utf-8")
    try:
        payload = json.loads(raw)
    except json.JSONDecodeError:
        return False
    return isinstance(payload, dict) and "results" in payload


def _delete_session_documents(client, session_key):
    """The documents a session's skeleton names (see _STORAGE_FIELD)."""
    raw = client.get(_session_storage_key(session_key))
    if not raw:
        return
    try:
        storage = json.loads(raw).get(_STORAGE_FIELD)
    except (json.JSONDecodeError, AttributeError):
        return
    for document_id in (storage or {}).get("documentIds") or []:
        client.delete(_session_document_key(session_key, document_id))
    for path in (storage or {}).get("sections") or {}:
        client.delete(_section_storage_key(session_key, path))


def delete_regression_sessions(session_keys, client=None):
    """Delete banks with everything stored under their key -- the session, its Vampire
    results and its progress record -- and drop them from the index in ONE update."""
    client = client or redis_client()
    keys = [str(key) for key in (session_keys or []) if str(key or "").strip()]
    for session_key in keys:
        _delete_session_documents(client, session_key)
        client.delete(_session_storage_key(session_key))
        client.delete(_vampire_progress_key(session_key))
        if _is_last_session_record(client, session_key):
            client.delete(session_key)
    deleted = set(keys)
    sessions = _update_sessions_index(client, lambda sessions: [
        session for session in sessions if session.get("sessionKey") not in deleted])
    return {"status": "ok", "deleted": keys, "recent_sessions": sessions}


# The key a regression session gets until it is saved under a name: "session-" and its
# creation time (models.ts createRegressionTestingSession). Save As refuses names of this
# shape, so the pattern tells unnamed working sessions from banks.
DEFAULT_SESSION_KEY = re.compile(r"^session-\d{4}-\d{2}-\d{2}_\d{2}-\d{2}-\d{2}-\d{3}Z$")
# Keys of other views that live beside the banks and are never swept here.
_FOREIGN_KEY_PREFIXES = ("chat-", "analysis-")


def is_default_session_key(session_key):
    return bool(DEFAULT_SESSION_KEY.match(str(session_key or "")))


def _idle_seconds(client, key):
    """Seconds since the key was last read or written (Redis OBJECT IDLETIME), or None."""
    try:
        idle = client.object("idletime", key)
    except Exception:
        return None
    return int(idle) if idle is not None else None


def _age_seconds(iso, now):
    try:
        then = datetime.fromisoformat(str(iso).replace("Z", "+00:00"))
    except (TypeError, ValueError):
        return None
    if then.tzinfo is None:
        then = then.replace(tzinfo=timezone.utc)
    return (now - then).total_seconds()


# A browser holding a session open renews its lease every couple of minutes; one that stops
# (tab closed, machine asleep) lets it lapse, and the session becomes sweepable again.
SESSION_LEASE_TTL_SECONDS = 600
# How long a session or record must sit untouched before a sweep may take it. Short: open
# sessions are protected by their lease, not by this; it only covers the moment between
# creating a session and its first lease.
CLEANUP_MAX_AGE_SECONDS = 30 * 60


def _session_lease_key(session_key, holder_id):
    return f"session_open:{session_key}:{holder_id}"


def hold_session_lease(session_key, holder_id, client=None):
    client = client or redis_client()
    client.set(_session_lease_key(session_key, holder_id), _now_iso(), ex=SESSION_LEASE_TTL_SECONDS)
    return {"status": "ok", "ttlSeconds": SESSION_LEASE_TTL_SECONDS}


def release_session_lease(session_key, holder_id, client=None):
    client = client or redis_client()
    client.delete(_session_lease_key(session_key, holder_id))
    return {"status": "ok"}


def leased_session_keys(client=None):
    """Sessions some browser currently holds open."""
    client = client or redis_client()
    leased = set()
    for key in client.scan_iter(match="session_open:*"):
        key = key.decode("utf-8") if isinstance(key, bytes) else key
        session_key = key[len("session_open:"):].rsplit(":", 1)[0]
        if session_key:
            leased.add(session_key)
    return leased


def _running_session_keys(client, now, horizon_seconds=3600):
    """Sessions whose progress record says a Vampire run is going and moved recently."""
    running = set()
    for key in client.scan_iter(match="vampire_progress:*"):
        key = key.decode("utf-8") if isinstance(key, bytes) else key
        raw = client.get(key)
        if isinstance(raw, bytes):
            raw = raw.decode("utf-8")
        try:
            progress = json.loads(raw) if raw else {}
        except json.JSONDecodeError:
            continue
        if not isinstance(progress, dict) or progress.get("state") not in ("running", "cancel_requested"):
            continue
        age = _age_seconds(progress.get("updatedAt"), now)
        if age is None or age < horizon_seconds:
            running.add(key[len("vampire_progress:"):])
    return running


def cleanup_regression_store(keep=(), busy=(), max_age_seconds=CLEANUP_MAX_AGE_SECONDS, dry_run=False,
                             client=None, now=None):
    """Sweep what nothing will open again.

    * Unnamed sessions (DEFAULT_SESSION_KEY) no browser holds open and untouched for
      `max_age_seconds`: abandoned working sessions. Deleted
      with their Vampire results and progress record.
    * Vampire results and progress records whose session no longer exists, idle as long --
      left behind by banks deleted before deletion took them along, and by runs of sessions
      that were never saved.
    * Index entries whose session no longer exists.

    Never touched: sessions a browser holds open (their lease, see hold_session_lease), `keep`,
    sessions with a Vampire run in progress (`busy`, and any whose progress record says it is
    running), chat and analysis keys, and the store's own keys.
    """
    client = client or redis_client()
    now = now or datetime.now(timezone.utc)
    protected = ({str(key) for key in (keep or ())} | {str(key) for key in (busy or ())}
                 | leased_session_keys(client) | _running_session_keys(client, now))
    index = _load_sessions_index(client)
    indexed = {entry.get("sessionKey"): entry for entry in index}
    report = {"dryRun": bool(dry_run), "sessions": [], "results": [], "progress": [], "documents": [],
              "indexEntries": [], "bytes": 0}

    def size(key):
        try:
            return int(client.memory_usage(key) or 0)
        except Exception:
            return 0

    def stale(key, updated_at=None):
        age = _age_seconds(updated_at, now) if updated_at else None
        if age is None:
            age = _idle_seconds(client, key)
        return age is not None and age >= max_age_seconds

    def stamp(key):
        """The record's own updatedAt, if it is a JSON object that has one."""
        raw = client.get(key)
        if isinstance(raw, bytes):
            raw = raw.decode("utf-8")
        try:
            payload = json.loads(raw) if raw else None
        except (TypeError, json.JSONDecodeError):
            return None
        return payload.get("updatedAt") if isinstance(payload, dict) else None

    stored_sessions = set()
    for key in client.scan_iter(match="regression_session:*"):
        key = key.decode("utf-8") if isinstance(key, bytes) else key
        stored_sessions.add(key[len("regression_session:"):])

    for session_key in sorted(stored_sessions):
        if not is_default_session_key(session_key) or session_key in protected:
            continue
        if stale(_session_storage_key(session_key), (indexed.get(session_key) or {}).get("updatedAt")):
            report["sessions"].append(session_key)
            report["bytes"] += size(_session_storage_key(session_key))

    for key in client.scan_iter():
        key = key.decode("utf-8") if isinstance(key, bytes) else key
        if key.startswith("session_open:"):
            continue
        if key.startswith("regression_document:"):
            # A document whose session is gone (a crash between the writes of a save).
            owner = key[len("regression_document:"):].rsplit(":", 1)[0]
            if owner not in protected and (owner not in stored_sessions or owner in report["sessions"]) \
                    and (owner in report["sessions"] or stale(key)):
                report["documents"].append(key)
                report["bytes"] += size(key)
            continue
        if key.startswith("vampire_progress:"):
            owner = key[len("vampire_progress:"):]
            if owner in protected or owner.startswith(_FOREIGN_KEY_PREFIXES):
                continue
            if (owner not in stored_sessions or owner in report["sessions"]) and stale(key, stamp(key)):
                report["progress"].append(key)
                report["bytes"] += size(key)
        elif ":" not in key and key not in _RESERVED_KEYS and key not in protected \
                and not key.startswith(_FOREIGN_KEY_PREFIXES):
            # Results written before they were stamped are aged by their run's progress
            # record, which always was.
            if (key not in stored_sessions or key in report["sessions"]) \
                    and _is_last_session_record(client, key) \
                    and stale(key, stamp(key) or stamp(_vampire_progress_key(key))):
                report["results"].append(key)
                report["bytes"] += size(key)

    deleted = set(report["sessions"])
    report["indexEntries"] = [key for key in indexed
                              if key not in protected and (key in deleted or key not in stored_sessions)]

    if not dry_run:
        for session_key in report["sessions"]:
            client.delete(_session_storage_key(session_key))
        for key in report["results"] + report["progress"] + report["documents"]:
            client.delete(key)
        dropped = set(report["indexEntries"])
        if dropped:
            _update_sessions_index(client, lambda sessions: [
                session for session in sessions if session.get("sessionKey") not in dropped])
    return report


def _default_vampire_progress(session_key):
    return {
        "sessionKey": session_key,
        "runId": None,
        "state": "idle",
        "cancelRequested": False,
        "activeItemId": None,
        "completedItemIds": [],
        "changedItemIds": [],
        "itemResults": {},
        "itemCount": 0,
        "proofCount": 0,
        "totalItemCount": 0,
        "updatedAt": _now_iso(),
    }


def load_vampire_progress(session_key="last_session", client=None):
    client = client or redis_client()
    raw = client.get(_vampire_progress_key(session_key))
    if not raw:
        return _default_vampire_progress(session_key)

    if isinstance(raw, bytes):
        raw = raw.decode("utf-8")

    try:
        payload = json.loads(raw)
        if isinstance(payload, dict):
            payload.setdefault("sessionKey", session_key)
            payload.setdefault("runId", None)
            payload.setdefault("state", "idle")
            payload.setdefault("cancelRequested", False)
            payload.setdefault("activeItemId", None)
            payload.setdefault("completedItemIds", [])
            payload.setdefault("changedItemIds", [])
            payload.setdefault("itemResults", {})
            payload.setdefault("itemCount", 0)
            payload.setdefault("proofCount", 0)
            payload.setdefault("totalItemCount", 0)
            payload.setdefault("updatedAt", _now_iso())
            return payload
    except json.JSONDecodeError:
        pass

    return _default_vampire_progress(session_key)


def save_vampire_progress(session_key, payload, client=None):
    client = client or redis_client()
    prepared = dict(_default_vampire_progress(session_key))
    prepared.update(dict(payload or {}))
    prepared["sessionKey"] = session_key
    # Stamped unconditionally, NOT `prepared.get("updatedAt") or _now_iso()`. Every writer
    # (`run_vampire.py`'s `_update_vampire_progress`) loads the record, mutates it and saves
    # it back, so `updatedAt` is always already set by the time it gets here and the `or`
    # never fired again -- the whole run kept the timestamp of its first snapshot. A record
    # that cannot say when it last moved cannot distinguish a live run from a dead one,
    # which is exactly how a completed run read as one still in progress. 2026-09-08.
    prepared["updatedAt"] = _now_iso()
    client.set(_vampire_progress_key(session_key), json.dumps(prepared))
    return prepared


def request_vampire_cancel(session_key, client=None):
    client = client or redis_client()
    progress = load_vampire_progress(session_key, client=client)
    progress["state"] = "cancel_requested"
    progress["cancelRequested"] = True
    progress["updatedAt"] = _now_iso()
    client.set(_vampire_progress_key(session_key), json.dumps(progress))
    return progress


def clear_vampire_progress(session_key, client=None):
    client = client or redis_client()
    client.delete(_vampire_progress_key(session_key))
    return {"status": "ok"}


def summarize_last_session(payload=None):
    payload = payload or {"results": {}}
    if isinstance(payload, dict):
        summary = payload.get("_summary")
        if isinstance(summary, dict) and "item_count" in summary and "proof_count" in summary:
            return summary

    results = payload.get("results", {}) if isinstance(payload, dict) else {}
    return _build_last_session_summary({"results": results})


def merge_last_session(session_key, payload, client=None):
    client = client or redis_client()
    existing = load_last_session(session_key, client=client)
    merged_payload = dict(existing) if isinstance(existing, dict) else {}
    incoming_payload = dict(payload or {})

    existing_results = merged_payload.get("results", {})
    incoming_results = incoming_payload.get("results", {})
    merged_results = dict(existing_results) if isinstance(existing_results, dict) else {}
    if isinstance(incoming_results, dict):
        merged_results.update(incoming_results)

    merged_payload.update({key: value for key, value in incoming_payload.items() if key != "results"})
    merged_payload["results"] = merged_results
    final_payload = _prepare_last_session_payload(merged_payload)
    client.set(session_key, json.dumps(final_payload))
    # No session echoed back: the caller (Vampire, once per item) has no use for it, and
    # serialising a 25 MB session per call was a large part of the API's memory peaks.
    return {"status": "ok", "summary": final_payload.get("_summary", {})}
