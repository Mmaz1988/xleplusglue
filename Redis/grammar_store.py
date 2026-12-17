"""Grammar files kept in the storage API's database, so the browser's grammar explorer and a LiGER can reach them.

A store (default name `grammars`) mirrors the checkout's `grammars/` folder. It is
persistent development state, not a session: no expiry, and it never shares keys with the
regression store or the volatile analysis/chat documents. `tools/grammar_sync.py` keeps it
and the checkout in step; see docs/plans/GRAMMAR_STORE_PLAN.md.

Keys
  grammar_store_index                      JSON list of store names
  grammar_store:<store>:manifest           JSON {revision, files: {path: entry}}
  grammar_store:<store>:blob:<sha256>      JSON {text} or {base64}: content, shared by sha
  grammar_store:<store>:snapshot:<rev>     JSON {revision, files: {path: entry}, pinnedAt}
  grammar_store:<store>:snapshots          JSON [{revision, pinnedAt}], most recent first

A manifest entry is {sha256, kind: text|binary, size, revision, updatedAt, updatedBy}, or a
tombstone {deleted: true, revision, updatedAt, updatedBy} once the file is deleted, so a
reader can tell "deleted since I last looked" from "never existed". `revision` is store-wide
and increases with every change; an entry's `revision` is the one it last changed at.

History: a revision a LiGER parsed with is pinned as a snapshot (`pin_snapshot`), so a
session that recorded it can be restored exactly. The SNAPSHOT_LIMIT most recently used
snapshots are kept; a blob goes once neither the manifest nor a kept snapshot names it.

Every change is conditional on the sha256 the writer last saw (`base_sha256`; None for a
file that should not exist yet). A mismatch raises GrammarStoreConflict and changes nothing,
which is how two writers -- the explorer and the sync tool -- never overwrite each other.
"""
import base64
import json
import os
import threading
from datetime import datetime, timezone

from Redis.grammar_paths import InvalidGrammarPath, is_text, normalize, select, sha256_of
from Redis.kv_store import store_client

INDEX_KEY = "grammar_store_index"
DEFAULT_STORE = "grammars"
SNAPSHOT_LIMIT = int(os.getenv("GRAMMAR_STORE_SNAPSHOTS", "50"))

# One writer at a time: the manifest is read, changed and written back as one JSON value.
# The API is a single uvicorn process, as for the regression store's locks.
_WRITE_LOCK = threading.Lock()


class GrammarStoreConflict(Exception):
    def __init__(self, path, current_sha256, message):
        super().__init__(message)
        self.path = path
        self.current_sha256 = current_sha256


class InvalidStoreName(ValueError):
    pass


class SnapshotGone(LookupError):
    """The revision asked for is not (or no longer) in the store's history."""


def _now_iso():
    return datetime.now(timezone.utc).isoformat()


def _check_store(store):
    if not isinstance(store, str) or not store or not all(c.isalnum() or c in "-_" for c in store):
        raise InvalidStoreName(f"store names are letters, digits, '-' and '_': {store!r}")
    return store


def _manifest_key(store):
    return f"grammar_store:{store}:manifest"


def _blob_key(store, sha):
    return f"grammar_store:{store}:blob:{sha}"


def _snapshot_key(store, revision):
    return f"grammar_store:{store}:snapshot:{int(revision)}"


def _snapshots_key(store):
    return f"grammar_store:{store}:snapshots"


def _load_json(client, key):
    raw = client.get(key)
    if not raw:
        return None
    if isinstance(raw, bytes):
        raw = raw.decode("utf-8")
    return json.loads(raw)


def _load_manifest(client, store):
    return _load_json(client, _manifest_key(store)) or {"revision": 0, "files": {}}


def _live(entry):
    return entry is not None and not entry.get("deleted")


def list_stores(client=None):
    client = client or store_client()
    names = _load_json(client, INDEX_KEY) or []
    stores = []
    for name in names:
        manifest = _load_manifest(client, name)
        live = [e for e in manifest["files"].values() if _live(e)]
        stores.append({"store": name, "revision": manifest["revision"], "fileCount": len(live)})
    return {"stores": stores}


def load_manifest(store=DEFAULT_STORE, since=None, client=None):
    """The manifest; with `since`, only entries (tombstones included) changed after it."""
    client = client or store_client()
    manifest = _load_manifest(client, _check_store(store))
    if since is not None:
        since = int(since)
        manifest = {
            "revision": manifest["revision"],
            "files": {p: e for p, e in manifest["files"].items() if e.get("revision", 0) > since},
        }
    manifest["store"] = store
    return manifest


def read_files(store, paths, revision=None, client=None):
    """{path: {text|base64, sha256}|None}, None for a path the store does not hold. With
    `revision`, as of that snapshot (SnapshotGone when it is not in the history)."""
    client = client or store_client()
    _check_store(store)
    if revision is None:
        files = _load_manifest(client, store)["files"]
    else:
        snapshot = _load_json(client, _snapshot_key(store, revision))
        if snapshot is None:
            raise SnapshotGone(f"revision {revision} of '{store}' is not in the store's history")
        files = snapshot["files"]
    out = {}
    for path in paths:
        try:
            normalized = normalize(path)
        except InvalidGrammarPath:
            out[path] = None
            continue
        entry = files.get(normalized)
        if not _live(entry):
            out[path] = None
            continue
        content = _load_json(client, _blob_key(store, entry["sha256"]))
        # The sha comes along, so a reader holds the exact base for its next save.
        out[path] = None if content is None else {**content, "sha256": entry["sha256"]}
    return out


def _check_base(manifest, path, base_sha256):
    entry = manifest["files"].get(path)
    current = entry["sha256"] if _live(entry) else None
    if current != base_sha256:
        if current is None:
            message = f"{path} does not exist in the store"
        elif base_sha256 is None:
            message = f"{path} already exists in the store"
        else:
            message = f"{path} changed in the store since it was read"
        raise GrammarStoreConflict(path, current, message)


def _content(text, base64_data):
    if (text is None) == (base64_data is None):
        raise ValueError("give exactly one of text and base64")
    if text is not None:
        data = text.encode("utf-8")
        return data, {"text": text}
    data = base64.b64decode(base64_data, validate=True)
    if is_text(data):
        # A text file sent as bytes (the sync tool reads files as bytes) is still text.
        return data, {"text": data.decode("utf-8")}
    return data, {"base64": base64_data}


def _register_store(client, store):
    names = _load_json(client, INDEX_KEY) or []
    if store not in names:
        names.append(store)
        client.set(INDEX_KEY, json.dumps(sorted(names)))


def ensure_a_store(client=None):
    """An empty DEFAULT_STORE if there is no store at all, so that a new database has one to upload
    grammars into: the client lists the stores and uploads to one of them."""
    client = client or store_client()
    with _WRITE_LOCK:
        if not _load_json(client, INDEX_KEY):
            _register_store(client, DEFAULT_STORE)


def write_file(store, path, *, text=None, base64_data=None, base_sha256=None,
               updated_by="unknown", client=None):
    client = client or store_client()
    _check_store(store)
    path = normalize(path)
    data, stored = _content(text, base64_data)
    sha = sha256_of(data)
    with _WRITE_LOCK:
        manifest = _load_manifest(client, store)
        _check_base(manifest, path, base_sha256)
        entry = manifest["files"].get(path)
        if _live(entry) and entry["sha256"] == sha:
            return {"path": path, "sha256": sha, "revision": manifest["revision"], "changed": False}
        revision = manifest["revision"] + 1
        # Blob first, manifest second: the manifest is the commit point, so a crash in
        # between leaves an orphan blob rather than a manifest naming a missing one.
        client.set(_blob_key(store, sha), json.dumps(stored))
        old_sha = entry["sha256"] if _live(entry) else None
        manifest["files"][path] = {
            "sha256": sha,
            "kind": "text" if "text" in stored else "binary",
            "size": len(data),
            "revision": revision,
            "updatedAt": _now_iso(),
            "updatedBy": updated_by,
        }
        manifest["revision"] = revision
        client.set(_manifest_key(store), json.dumps(manifest))
        _register_store(client, store)
        _release(client, store, manifest, [old_sha])
    return {"path": path, "sha256": sha, "revision": revision, "changed": True}


def _tombstone(manifest, path, revision, updated_by):
    manifest["files"][path] = {
        "deleted": True,
        "revision": revision,
        "updatedAt": _now_iso(),
        "updatedBy": updated_by,
    }


def delete_file(store, path, *, base_sha256, updated_by="unknown", client=None):
    client = client or store_client()
    _check_store(store)
    path = normalize(path)
    if base_sha256 is None:
        raise ValueError("deleting needs the sha256 of the file being deleted")
    with _WRITE_LOCK:
        manifest = _load_manifest(client, store)
        _check_base(manifest, path, base_sha256)
        revision = manifest["revision"] + 1
        _tombstone(manifest, path, revision, updated_by)
        manifest["revision"] = revision
        client.set(_manifest_key(store), json.dumps(manifest))
        _release(client, store, manifest, [base_sha256])
    return {"path": path, "revision": revision}


def rename_file(store, source, target, *, base_sha256, updated_by="unknown", client=None):
    client = client or store_client()
    _check_store(store)
    source, target = normalize(source), normalize(target)
    if source == target:
        raise ValueError("source and target are the same path")
    if base_sha256 is None:
        raise ValueError("renaming needs the sha256 of the file being renamed")
    with _WRITE_LOCK:
        manifest = _load_manifest(client, store)
        _check_base(manifest, source, base_sha256)
        _check_base(manifest, target, None)
        revision = manifest["revision"] + 1
        moved = dict(manifest["files"][source])
        moved.update({"revision": revision, "updatedAt": _now_iso(), "updatedBy": updated_by})
        manifest["files"][target] = moved
        _tombstone(manifest, source, revision, updated_by)
        manifest["revision"] = revision
        client.set(_manifest_key(store), json.dumps(manifest))
    return {"source": source, "target": target, "sha256": moved["sha256"], "revision": revision}


# --- Folder upload -------------------------------------------------------------------------

def upload_folder(store, folder, files, *, base=None, overwrite=(), dry_run=True,
                  updated_by="upload", client=None):
    """Makes the store folder `folder` match an uploaded local folder, as one revision.

    `files` maps paths relative to the uploaded folder to base64 content; which of them
    are stored follows the sync tool's rules (`select`: no generated or editor files, no
    `X.lfg` beside its `X.lfg.glue`). `base` is {path: sha256} of the folder as the
    uploader last uploaded or saw it (None: never). Per store path, three-way like
    `tools/grammar_sync.py`:

        same content in both                          -> unchanged
        only the upload differs from the base         -> create / update / delete
        the store changed since the base, or no base  -> conflict, left alone unless the
          to tell which side changed                     path is in `overwrite`

    A store file missing from the upload is deleted only when the store still holds what
    the base says. Returns {folder, revision, applied, ignored, actions, base}: `actions`
    one {path, action, reason?} per path (sorted), `base` the folder's shas the uploader
    holds afterwards (a conflict left alone keeps its old base entry). With `dry_run`
    nothing is written.
    """
    client = client or store_client()
    _check_store(store)
    folder = normalize(folder)
    base = {} if base is None else dict(base)
    know_base = bool(base)
    overwrite = set(overwrite or ())
    uploaded = {}
    ignored = []
    for rel, encoded in (files or {}).items():
        try:
            path = normalize(f"{folder}/{rel}")
        except InvalidGrammarPath:
            ignored.append(rel)
            continue
        uploaded[path] = encoded
    kept = set(select(uploaded))
    ignored.extend(sorted(p[len(folder) + 1:] for p in uploaded if p not in kept))
    local = {}
    for path in kept:
        data, stored = _content(None, uploaded[path])
        local[path] = (sha256_of(data), data, stored)

    prefix = folder + "/"
    with _WRITE_LOCK:
        manifest = _load_manifest(client, store)
        if not manifest["files"]:
            # Never held a file (a deleted one leaves a tombstone): the base is of another database
            # at the same address, such as an earlier installation, and says nothing about this one.
            base, know_base = {}, False
        remote = {p: e["sha256"] for p, e in manifest["files"].items()
                  if p.startswith(prefix) and _live(e)}
        actions = []
        changes = []  # (path, sha or None to delete, data, stored)
        new_base = {p: s for p, s in base.items() if p.startswith(prefix)}
        for path in sorted(set(local) | set(remote)):
            mine = local[path][0] if path in local else None
            theirs = remote.get(path)
            was = base.get(path)
            if mine == theirs:
                actions.append({"path": path, "action": "unchanged"})
                new_base[path] = theirs
                continue
            if mine is None:
                action = "delete"
            elif theirs is None:
                action = "create"
            else:
                action = "update"
            if theirs != was and not (theirs is None and not know_base):
                if theirs is None:
                    reason = "deleted in the store since the last upload"
                elif not know_base:
                    reason = ("in the store with other content, and no earlier upload says "
                              "which side changed" if mine is not None else
                              "in the store but not in the upload, and no earlier upload says "
                              "whether it was deleted locally")
                elif was is None:
                    reason = "added in the store since the last upload"
                else:
                    reason = "changed in the store since the last upload"
                if path not in overwrite:
                    actions.append({"path": path, "action": "conflict", "wouldBe": action,
                                    "reason": reason})
                    continue
                actions.append({"path": path, "action": action, "overwrites": True,
                                "reason": reason})
            else:
                actions.append({"path": path, "action": action})
            changes.append((path, mine, local[path] if mine else None))
            if mine is None:
                new_base.pop(path, None)
            else:
                new_base[path] = mine

        revision = manifest["revision"]
        if changes and not dry_run:
            revision += 1
            released = []
            for path, sha, item in changes:
                entry = manifest["files"].get(path)
                if _live(entry):
                    released.append(entry["sha256"])
                if sha is None:
                    _tombstone(manifest, path, revision, updated_by)
                    continue
                _, data, stored = item
                client.set(_blob_key(store, sha), json.dumps(stored))
                manifest["files"][path] = {
                    "sha256": sha,
                    "kind": "text" if "text" in stored else "binary",
                    "size": len(data),
                    "revision": revision,
                    "updatedAt": _now_iso(),
                    "updatedBy": updated_by,
                }
            manifest["revision"] = revision
            client.set(_manifest_key(store), json.dumps(manifest))
            _register_store(client, store)
            _release(client, store, manifest, released)
    return {
        "store": store,
        "folder": folder,
        "revision": revision,
        "applied": bool(changes) and not dry_run,
        "ignored": sorted(ignored),
        "actions": actions,
        "base": new_base if not dry_run else base,
    }


# --- History -------------------------------------------------------------------------------

def _load_snapshot_index(client, store):
    return _load_json(client, _snapshots_key(store)) or []


def _referenced(client, store, manifest):
    shas = {e["sha256"] for e in manifest["files"].values() if _live(e)}
    for item in _load_snapshot_index(client, store):
        snapshot = _load_json(client, _snapshot_key(store, item["revision"])) or {"files": {}}
        shas.update(e["sha256"] for e in snapshot["files"].values())
    return shas


def _release(client, store, manifest, shas):
    """Deletes the blobs among `shas` that nothing references any more."""
    shas = {s for s in shas if s}
    if not shas:
        return
    for sha in shas - _referenced(client, store, manifest):
        client.delete(_blob_key(store, sha))


def pin_snapshot(store, revision=None, client=None):
    """Keeps a revision in the history and returns it as {revision, currentRevision, files}.

    Without `revision`, the current one is pinned. With one, it is re-pinned (counted as
    just used) if the history still has it, else SnapshotGone. Pinning the oldest out of
    a full history drops it, and the blobs only it named.
    """
    client = client or store_client()
    _check_store(store)
    with _WRITE_LOCK:
        manifest = _load_manifest(client, store)
        current = manifest["revision"]
        if revision is None or int(revision) == current:
            revision = current
            snapshot = _load_json(client, _snapshot_key(store, revision))
            if snapshot is None:
                snapshot = {
                    "revision": revision,
                    "files": {p: {k: e[k] for k in ("sha256", "kind", "size")}
                              for p, e in manifest["files"].items() if _live(e)},
                }
        else:
            revision = int(revision)
            snapshot = _load_json(client, _snapshot_key(store, revision))
            if snapshot is None:
                raise SnapshotGone(f"revision {revision} of '{store}' is not in the "
                                   f"store's history (the store is at {current})")
        snapshot["pinnedAt"] = _now_iso()
        client.set(_snapshot_key(store, revision), json.dumps(snapshot))
        index = [i for i in _load_snapshot_index(client, store) if i["revision"] != revision]
        index.insert(0, {"revision": revision, "pinnedAt": snapshot["pinnedAt"]})
        kept, dropped = index[:SNAPSHOT_LIMIT], index[SNAPSHOT_LIMIT:]
        client.set(_snapshots_key(store), json.dumps(kept))
        if dropped:
            gone_shas = set()
            for item in dropped:
                old = _load_json(client, _snapshot_key(store, item["revision"])) or {"files": {}}
                gone_shas.update(e["sha256"] for e in old["files"].values())
                client.delete(_snapshot_key(store, item["revision"]))
            _release(client, store, manifest, gone_shas)
    return {"store": store, "revision": revision, "currentRevision": current,
            "files": snapshot["files"]}


def load_revision(store, revision, client=None):
    """A revision's files as pin_snapshot returns them, without pinning or re-pinning it:
    for readers that only look (LiGER's /xle_lexical_edges). SnapshotGone as there."""
    client = client or store_client()
    _check_store(store)
    revision = int(revision)
    manifest = _load_manifest(client, store)
    current = manifest["revision"]
    if revision == current:
        files = {p: e for p, e in manifest["files"].items() if _live(e)}
    else:
        snapshot = _load_json(client, _snapshot_key(store, revision))
        if snapshot is None:
            raise SnapshotGone(f"revision {revision} of '{store}' is not in the "
                               f"store's history (the store is at {current})")
        files = snapshot["files"]
    return {"store": store, "revision": revision, "currentRevision": current, "files": files}


def list_snapshots(store, client=None):
    client = client or store_client()
    _check_store(store)
    return {"store": store, "snapshots": _load_snapshot_index(client, store)}
