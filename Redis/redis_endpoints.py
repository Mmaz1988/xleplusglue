import logging
import os
import threading
from typing import Optional

from fastapi import FastAPI, HTTPException, Response
from fastapi.middleware.cors import CORSMiddleware
from fastapi.responses import JSONResponse

from Redis import grammar_store
from Redis.grammar_paths import InvalidGrammarPath
from Redis.grammar_store import GrammarStoreConflict, InvalidStoreName, SnapshotGone
from Redis.http_compression import add_compression
from Redis.kv_store import store_client
from Redis.liger_state import InvalidLigerName, load_liger_state, save_liger_state
from Redis.service_info import health as health_answer, quiet_health_log
from Redis.redis_store import (
    UnsupportedSchemaVersion,
    clear_chat_document,
    clear_gswb_batch_session,
    clear_analysis_document,
    clear_last_session,
    clear_vampire_progress,
    delete_regression_sessions,
    cleanup_regression_store,
    hold_session_lease,
    release_session_lease,
    load_chat_document,
    load_gswb_batch_session,
    load_analysis_document,
    load_last_session,
    load_vampire_progress,
    load_regression_session_json,
    load_regression_session_skeleton_json,
    load_regression_document_json,
    list_recent_sessions,
    merge_last_session,
    request_vampire_cancel,
    save_chat_document,
    save_gswb_batch_session,
    save_analysis_document,
    save_vampire_progress,
    patch_regression_session,
    save_regression_session,
    summarize_last_session,
)


logger = logging.getLogger("redis_endpoints")

app = FastAPI()
quiet_health_log()

# The store sweeps itself every so often (cleanup_regression_store): unnamed sessions no
# browser holds open, and records left without a session. 0 turns it off.
CLEANUP_INTERVAL_MINUTES = float(os.getenv("SESSION_CLEANUP_INTERVAL_MINUTES", "30"))


def _cleanup_loop(stop: threading.Event):
    while not stop.wait(CLEANUP_INTERVAL_MINUTES * 60):
        try:
            report = cleanup_regression_store()
            removed = len(report["sessions"]) + len(report["results"]) + len(report["progress"])
            if removed or report["indexEntries"]:
                logger.warning("Store cleanup: %d sessions %s, %d results, %d progress records, "
                               "%d index entries, %.1f MB", len(report["sessions"]), report["sessions"],
                               len(report["results"]), len(report["progress"]),
                               len(report["indexEntries"]), report["bytes"] / 1e6)
        except Exception:
            logger.exception("Store cleanup failed; trying again next interval")


_cleanup_stop = threading.Event()


# Expired rows (analysis and chat documents, session leases) are never served; this frees
# their space. Independent of the session cleanup above, which can be turned off.
EXPIRY_PURGE_INTERVAL_SECONDS = 300


def _expiry_loop(stop: threading.Event):
    while not stop.wait(EXPIRY_PURGE_INTERVAL_SECONDS):
        try:
            store_client().purge_expired()
        except Exception:
            logger.exception("Deleting expired records failed; trying again next interval")


@app.on_event("startup")
def open_store():
    # Here rather than on the first request: a database that does not open stops the service.
    store_client().purge_expired()
    grammar_store.ensure_a_store()
    threading.Thread(target=_expiry_loop, args=(_cleanup_stop,), daemon=True, name="expiry-purge").start()


@app.on_event("startup")
def start_cleanup_loop():
    if CLEANUP_INTERVAL_MINUTES > 0:
        threading.Thread(target=_cleanup_loop, args=(_cleanup_stop,), daemon=True,
                         name="store-cleanup").start()


@app.on_event("shutdown")
def stop_cleanup_loop():
    _cleanup_stop.set()
# Before CORS, so CORS stays outermost (see add_compression).
add_compression(app)
app.add_middleware(
    CORSMiddleware,
    allow_origins=["*"],
    allow_credentials=True,
    allow_methods=["*"],
    allow_headers=["*"],
)


@app.get("/")
def root():
    return {"service": "redis-crud"}


@app.get("/health")
def health():
    """503 when the database cannot be read, so that Docker's health check fails too."""
    try:
        store_client().check()
    except Exception as exc:
        return JSONResponse(status_code=503, content=health_answer(
            {"database": False}, [f"The database cannot be read: {exc}."]))
    return health_answer({"database": True})


@app.get("/last_session/{session_key}")
def get_last_session(session_key: str):
    try:
        return load_last_session(session_key)
    except Exception as exc:
        raise HTTPException(status_code=500, detail=str(exc))


@app.put("/last_session/{session_key}/merge")
def put_last_session_merge(session_key: str, payload: dict):
    try:
        return merge_last_session(session_key, payload)
    except Exception as exc:
        raise HTTPException(status_code=500, detail=str(exc))


@app.delete("/last_session/{session_key}")
def delete_last_session(session_key: str):
    try:
        clear_last_session(session_key)
        return {"status": "ok"}
    except Exception as exc:
        raise HTTPException(status_code=500, detail=str(exc))


@app.get("/last_session/{session_key}/summary")
def get_last_session_summary(session_key: str):
    try:
        return summarize_last_session(load_last_session(session_key))
    except Exception as exc:
        raise HTTPException(status_code=500, detail=str(exc))


@app.get("/analysis_document/{session_key}")
def get_analysis_document(session_key: str):
    try:
        return load_analysis_document(session_key)
    except Exception as exc:
        raise HTTPException(status_code=500, detail=str(exc))


@app.put("/analysis_document/{session_key}")
def put_analysis_document(session_key: str, payload: dict):
    try:
        return save_analysis_document(session_key, payload)
    except Exception as exc:
        raise HTTPException(status_code=500, detail=str(exc))


@app.delete("/analysis_document/{session_key}")
def delete_analysis_document(session_key: str):
    try:
        return clear_analysis_document(session_key)
    except Exception as exc:
        raise HTTPException(status_code=500, detail=str(exc))


@app.get("/chat_document/{session_key}")
def get_chat_document(session_key: str):
    try:
        return load_chat_document(session_key)
    except Exception as exc:
        raise HTTPException(status_code=500, detail=str(exc))


@app.put("/chat_document/{session_key}")
def put_chat_document(session_key: str, payload: dict):
    try:
        return save_chat_document(session_key, payload)
    except Exception as exc:
        raise HTTPException(status_code=500, detail=str(exc))


@app.delete("/chat_document/{session_key}")
def delete_chat_document(session_key: str):
    try:
        return clear_chat_document(session_key)
    except Exception as exc:
        raise HTTPException(status_code=500, detail=str(exc))


@app.get("/regression_sessions")
def get_regression_sessions():
    try:
        return list_recent_sessions()
    except Exception as exc:
        raise HTTPException(status_code=500, detail=str(exc))


@app.get("/regression_session/{session_key}")
def get_regression_session(session_key: str):
    try:
        # As text: the documents are spliced in as stored, never parsed and re-encoded.
        return Response(content=load_regression_session_json(session_key), media_type="application/json")
    except UnsupportedSchemaVersion as exc:
        # 409, not 500: the store is fine, this server is simply older than what is in it.
        # A client that gets a 500 retries; one that gets this should tell the user to
        # update rather than silently show an empty session.
        raise HTTPException(status_code=409, detail=str(exc))
    except Exception as exc:
        raise HTTPException(status_code=500, detail=str(exc))


@app.get("/regression_session/{session_key}/skeleton")
def get_regression_session_skeleton(session_key: str):
    """The session without its documents, and their ids: a client loads a bank document by
    document (see load_regression_session_skeleton_json)."""
    try:
        return Response(content=load_regression_session_skeleton_json(session_key), media_type="application/json")
    except UnsupportedSchemaVersion as exc:
        raise HTTPException(status_code=409, detail=str(exc))
    except Exception as exc:
        raise HTTPException(status_code=500, detail=str(exc))


@app.get("/regression_session/{session_key}/document/{document_id}")
def get_regression_document(session_key: str, document_id: str):
    try:
        text = load_regression_document_json(session_key, document_id)
    except Exception as exc:
        raise HTTPException(status_code=500, detail=str(exc))
    if text is None:
        raise HTTPException(status_code=404, detail=f"no document {document_id!r} in session {session_key!r}")
    return Response(content=text, media_type="application/json")


@app.put("/regression_session/{session_key}")
def put_regression_session(session_key: str, payload: dict):
    try:
        return save_regression_session(session_key, payload)
    except UnsupportedSchemaVersion as exc:
        raise HTTPException(status_code=422, detail=str(exc))
    except Exception as exc:
        raise HTTPException(status_code=500, detail=str(exc))


@app.patch("/regression_session/{session_key}/patch")
def patch_regression_session_endpoint(session_key: str, payload: dict):
    """Replace named paths of a stored session, leaving the rest untouched.

    A session's parts change at very different rates -- the parse phase is written once
    and immutable thereafter, reasoning results change every few seconds -- so rewriting
    the whole 8-12 MB document on every autosave was most of the write volume during a
    run. See patch_regression_session.
    """
    try:
        return patch_regression_session(session_key, payload.get("paths") or {})
    except KeyError as exc:
        raise HTTPException(status_code=404, detail=str(exc))
    except UnsupportedSchemaVersion as exc:
        raise HTTPException(status_code=422, detail=str(exc))
    except Exception as exc:
        raise HTTPException(status_code=500, detail=str(exc))


@app.post("/session_lease/{session_key}/{holder_id}")
def hold_session_lease_endpoint(session_key: str, holder_id: str):
    """A browser that has a regression session open renews this every couple of minutes; the
    store cleanup leaves leased sessions alone."""
    try:
        return hold_session_lease(session_key, holder_id)
    except Exception as exc:
        raise HTTPException(status_code=500, detail=str(exc))


@app.post("/session_lease/{session_key}/{holder_id}/release")
def release_session_lease_endpoint(session_key: str, holder_id: str):
    try:
        return release_session_lease(session_key, holder_id)
    except Exception as exc:
        raise HTTPException(status_code=500, detail=str(exc))


@app.post("/regression_sessions/cleanup")
def cleanup_regression_sessions_endpoint(payload: dict):
    try:
        return cleanup_regression_store(
            keep=payload.get("keep") or [],
            busy=payload.get("busy") or [],
            max_age_seconds=int(float(payload.get("maxAgeHours", 0.5)) * 3600),
            dry_run=bool(payload.get("dryRun", False)),
        )
    except Exception as exc:
        raise HTTPException(status_code=500, detail=str(exc))


@app.post("/regression_sessions/delete")
def delete_regression_sessions_endpoint(payload: dict):
    try:
        return delete_regression_sessions(payload.get("sessionKeys") or [])
    except Exception as exc:
        raise HTTPException(status_code=500, detail=str(exc))


@app.get("/vampire_progress/{session_key}")
def get_vampire_progress(session_key: str):
    try:
        return load_vampire_progress(session_key)
    except Exception as exc:
        raise HTTPException(status_code=500, detail=str(exc))


@app.put("/vampire_progress/{session_key}")
def put_vampire_progress(session_key: str, payload: dict):
    try:
        return save_vampire_progress(session_key, payload)
    except Exception as exc:
        raise HTTPException(status_code=500, detail=str(exc))


@app.post("/vampire_progress/{session_key}/cancel")
def post_vampire_progress_cancel(session_key: str):
    try:
        return request_vampire_cancel(session_key)
    except Exception as exc:
        raise HTTPException(status_code=500, detail=str(exc))


@app.delete("/vampire_progress/{session_key}")
def delete_vampire_progress_endpoint(session_key: str):
    try:
        return clear_vampire_progress(session_key)
    except Exception as exc:
        raise HTTPException(status_code=500, detail=str(exc))


@app.get("/gswb_batch_session/{session_key}")
def get_gswb_batch_session(session_key: str):
    try:
        return load_gswb_batch_session(session_key)
    except Exception as exc:
        raise HTTPException(status_code=500, detail=str(exc))


@app.put("/gswb_batch_session/{session_key}")
def put_gswb_batch_session(session_key: str, payload: dict):
    try:
        return save_gswb_batch_session(session_key, payload)
    except Exception as exc:
        raise HTTPException(status_code=500, detail=str(exc))


@app.delete("/gswb_batch_session/{session_key}")
def delete_gswb_batch_session(session_key: str):
    try:
        return clear_gswb_batch_session(session_key)
    except Exception as exc:
        raise HTTPException(status_code=500, detail=str(exc))


@app.get("/liger_state/{name}")
def get_liger_state(name: str):
    """`state` is null before LiGER's first load, so a 404 can only mean an API without this route."""
    try:
        return {"state": load_liger_state(name)}
    except InvalidLigerName as exc:
        raise HTTPException(status_code=422, detail=str(exc))


@app.put("/liger_state/{name}")
def put_liger_state(name: str, payload: dict):
    try:
        return {"state": save_liger_state(name, payload)}
    except InvalidLigerName as exc:
        raise HTTPException(status_code=422, detail=str(exc))


# --- Grammar store (docs/plans/GRAMMAR_STORE_PLAN.md) -------------------------------------
# Grammar files in the database for the client's grammar explorer and LiGER's /use_stored_grammar;
# tools/grammar_sync.py keeps a store and the checkout's grammars/ in step. Every change
# names the sha256 it was based on: a mismatch is 409 with the store's current sha256.


def _grammar_store_call(call):
    try:
        return call()
    except SnapshotGone as exc:
        # 410: the revision existed but has left the history; the caller decides what next.
        raise HTTPException(status_code=410, detail=str(exc))
    except GrammarStoreConflict as exc:
        raise HTTPException(status_code=409, detail={
            "message": str(exc), "path": exc.path, "currentSha256": exc.current_sha256,
        })
    except (InvalidGrammarPath, InvalidStoreName, ValueError) as exc:
        raise HTTPException(status_code=422, detail=str(exc))
    except HTTPException:
        raise
    except Exception as exc:
        raise HTTPException(status_code=500, detail=str(exc))


@app.get("/grammar_stores")
def get_grammar_stores():
    return _grammar_store_call(grammar_store.list_stores)


@app.get("/grammar_store/{store}/manifest")
def get_grammar_store_manifest(store: str, since: Optional[int] = None, revision: Optional[int] = None):
    """With `revision`, that revision's files, read without pinning it (410 if not in the history)."""
    if revision is not None:
        return _grammar_store_call(lambda: grammar_store.load_revision(store, revision))
    return _grammar_store_call(lambda: grammar_store.load_manifest(store, since=since))


@app.post("/grammar_store/{store}/read")
def post_grammar_store_read(store: str, payload: dict):
    paths = payload.get("paths")
    if not isinstance(paths, list):
        raise HTTPException(status_code=422, detail="body needs a 'paths' list")
    revision = payload.get("revision")
    return _grammar_store_call(lambda: {"files": grammar_store.read_files(store, paths, revision=revision)})


@app.post("/grammar_store/{store}/snapshot")
def post_grammar_store_snapshot(store: str, payload: Optional[dict] = None):
    """Pins a revision in the history: the current one, or `revision` if still there (410 if not)."""
    revision = (payload or {}).get("revision")
    return _grammar_store_call(lambda: grammar_store.pin_snapshot(store, revision=revision))


@app.get("/grammar_store/{store}/snapshots")
def get_grammar_store_snapshots(store: str):
    return _grammar_store_call(lambda: grammar_store.list_snapshots(store))


@app.put("/grammar_store/{store}/file")
def put_grammar_store_file(store: str, payload: dict):
    return _grammar_store_call(lambda: grammar_store.write_file(
        store,
        payload.get("path"),
        text=payload.get("text"),
        base64_data=payload.get("base64"),
        base_sha256=payload.get("baseSha256"),
        updated_by=payload.get("updatedBy") or "unknown",
    ))


@app.post("/grammar_store/{store}/delete")
def post_grammar_store_delete(store: str, payload: dict):
    return _grammar_store_call(lambda: grammar_store.delete_file(
        store,
        payload.get("path"),
        base_sha256=payload.get("baseSha256"),
        updated_by=payload.get("updatedBy") or "unknown",
    ))


@app.post("/grammar_store/{store}/upload")
def post_grammar_store_upload(store: str, payload: dict):
    """Syncs a store folder to an uploaded local folder (grammar_store.upload_folder);
    `dryRun` (default true) only plans."""
    files = payload.get("files")
    if not isinstance(files, dict):
        raise HTTPException(status_code=422, detail="body needs a 'files' object")
    return _grammar_store_call(lambda: grammar_store.upload_folder(
        store,
        payload.get("folder"),
        files,
        base=payload.get("base"),
        overwrite=payload.get("overwrite") or [],
        dry_run=payload.get("dryRun", True) is not False,
        updated_by=payload.get("updatedBy") or "upload",
    ))


@app.post("/grammar_store/{store}/rename")
def post_grammar_store_rename(store: str, payload: dict):
    return _grammar_store_call(lambda: grammar_store.rename_file(
        store,
        payload.get("source"),
        payload.get("target"),
        base_sha256=payload.get("baseSha256"),
        updated_by=payload.get("updatedBy") or "unknown",
    ))
