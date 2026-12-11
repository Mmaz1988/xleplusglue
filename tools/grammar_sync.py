#!/usr/bin/env python3
"""Keep a Redis grammar store and the checkout's grammars/ folder in step.

The client's grammar explorer edits grammars in the Redis store; this tool runs on the
host, where it sees the checkout, and moves changes both ways. It decides per file with a
three-way comparison against the last sync (kept in .grammar_sync/<store>.json):

    changed only on disk      -> push it to the store
    changed only in the store -> pull it to disk
    changed on both sides     -> conflict: reported, neither copy touched
    same content both sides   -> nothing to do

Deletions count as changes. A first sync (no state yet) pushes files the store lacks,
pulls files the disk lacks, and reports a conflict for any file present on both sides with
different content. A conflict is settled by hand with `resolve <path> --take local|remote`.

    python3 tools/grammar_sync.py status
    python3 tools/grammar_sync.py sync [--watch 2] [--dry-run]
    python3 tools/grammar_sync.py push | pull          (one direction only)
    python3 tools/grammar_sync.py resolve dev/x.lfg.glue --take local

Exit status: 0 clean, 1 conflicts remain, 2 an error. See docs/plans/GRAMMAR_STORE_PLAN.md.
Which files take part is decided by Redis/grammar_paths.py, shared with the Redis API.
"""
import argparse
import base64
import gzip
import json
import os
import sys
import tempfile
import time
import urllib.error
import urllib.parse
import urllib.request

REPO_ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
sys.path.insert(0, REPO_ROOT)

from Redis.grammar_paths import is_ignored, select, sha256_of  # noqa: E402

DEFAULT_API = os.getenv("GRAMMAR_STORE_API", "http://localhost:8083")
UPDATED_BY = "grammar_sync"


class StoreConflict(Exception):
    """The store refused a change because the file moved on since it was read."""


# --- The store, over HTTP ------------------------------------------------------------------

class HttpStore:
    def __init__(self, api, store):
        self.base = api.rstrip("/") + "/grammar_store/" + urllib.parse.quote(store, safe="")

    def _call(self, method, path, body=None):
        data = None
        headers = {}
        if body is not None:
            data = json.dumps(body).encode("utf-8")
            headers["Content-Type"] = "application/json"
            if len(data) > 4096:
                data = gzip.compress(data, 5)
                headers["Content-Encoding"] = "gzip"
        request = urllib.request.Request(self.base + path, data=data, method=method, headers=headers)
        try:
            with urllib.request.urlopen(request, timeout=60) as response:
                return json.loads(response.read().decode("utf-8"))
        except urllib.error.HTTPError as error:
            detail = error.read().decode("utf-8", "replace")
            if error.code == 409:
                raise StoreConflict(detail) from None
            raise RuntimeError(f"{method} {path}: HTTP {error.code} {detail}") from None

    def manifest(self):
        return self._call("GET", "/manifest")

    def read(self, paths):
        files = self._call("POST", "/read", {"paths": list(paths)})["files"]
        return {path: _bytes_of(stored) for path, stored in files.items()}

    def write(self, path, data, base_sha256):
        return self._call("PUT", "/file", {
            "path": path,
            "base64": base64.b64encode(data).decode("ascii"),
            "baseSha256": base_sha256,
            "updatedBy": UPDATED_BY,
        })

    def delete(self, path, base_sha256):
        return self._call("POST", "/delete", {"path": path, "baseSha256": base_sha256,
                                              "updatedBy": UPDATED_BY})


def _bytes_of(stored):
    if stored is None:
        return None
    if "text" in stored:
        return stored["text"].encode("utf-8")
    return base64.b64decode(stored["base64"])


# --- The disk ------------------------------------------------------------------------------

class Disk:
    """The checkout's grammars/ folder. Hashes are cached by (mtime, size) for --watch."""

    def __init__(self, root):
        self.root = os.path.abspath(root)
        self._hashes = {}

    def listing(self):
        found = []
        for directory, subdirs, files in os.walk(self.root):
            relative_dir = os.path.relpath(directory, self.root).replace(os.sep, "/")
            relative_dir = "" if relative_dir == "." else relative_dir + "/"
            # Prune generated and hidden directories before descending into them.
            subdirs[:] = [d for d in subdirs if not is_ignored(relative_dir + d + "/x")]
            found.extend(relative_dir + name for name in files)
        return found

    def _full(self, path):
        return os.path.join(self.root, *path.split("/"))

    def sha(self, path):
        full = self._full(path)
        try:
            stat = os.stat(full)
        except FileNotFoundError:
            return None
        key = (stat.st_mtime_ns, stat.st_size)
        cached = self._hashes.get(path)
        if cached and cached[0] == key:
            return cached[1]
        sha = sha256_of(self.read(path))
        self._hashes[path] = (key, sha)
        return sha

    def read(self, path):
        with open(self._full(path), "rb") as handle:
            return handle.read()

    def write(self, path, data):
        full = self._full(path)
        os.makedirs(os.path.dirname(full), exist_ok=True)
        handle, temp = tempfile.mkstemp(dir=os.path.dirname(full), prefix=".grammar_sync-")
        try:
            with os.fdopen(handle, "wb") as out:
                out.write(data)
            if os.path.exists(full):
                os.chmod(temp, os.stat(full).st_mode & 0o7777)
            else:
                os.chmod(temp, 0o644)
            os.replace(temp, full)
        except BaseException:
            if os.path.exists(temp):
                os.unlink(temp)
            raise

    def delete(self, path):
        try:
            os.unlink(self._full(path))
        except FileNotFoundError:
            pass


# --- The last sync -------------------------------------------------------------------------

class State:
    def __init__(self, path):
        self.path = path
        self.files = {}
        if os.path.exists(path):
            with open(path, encoding="utf-8") as handle:
                self.files = json.load(handle).get("files", {})

    def save(self, store_revision):
        os.makedirs(os.path.dirname(self.path), exist_ok=True)
        temp = self.path + ".tmp"
        with open(temp, "w", encoding="utf-8") as handle:
            json.dump({"revision": store_revision, "files": dict(sorted(self.files.items()))},
                      handle, indent=1)
        os.replace(temp, self.path)

    def set(self, path, sha):
        if sha is None:
            self.files.pop(path, None)
        else:
            self.files[path] = sha


# --- Deciding and acting -------------------------------------------------------------------

def plan(disk, remote_manifest, state):
    """[(action, path, local_sha, remote_sha)] for every file that is not in step, plus the
    files that are, as action 'same' (so their base can be recorded)."""
    remote = {path: entry["sha256"] for path, entry in remote_manifest["files"].items()
              if not entry.get("deleted")}
    local_paths = disk.listing()
    candidates = select(set(local_paths) | set(remote) | set(state.files))
    actions = []
    for path in candidates:
        local = disk.sha(path)
        theirs = remote.get(path)
        base = state.files.get(path)
        if local == theirs:
            actions.append(("same", path, local, theirs))
        elif theirs == base:
            actions.append(("push", path, local, theirs))
        elif local == base:
            actions.append(("pull", path, local, theirs))
        else:
            actions.append(("conflict", path, local, theirs))
    return actions


def apply(actions, disk, store, state, directions, dry_run, report):
    conflicts = 0
    pulls = [a for a in actions if a[0] == "pull" and "pull" in directions and a[3] is not None]
    pulled = store.read([a[1] for a in pulls]) if pulls and not dry_run else {}
    for action, path, local, theirs in actions:
        if action == "same":
            state.set(path, local)
            continue
        if action == "conflict":
            conflicts += 1
            report("conflict", path, _describe(local, theirs))
            continue
        if action not in directions:
            report(f"({action})", path, "pending")
            continue
        report(action, path, "delete" if (local if action == "push" else theirs) is None else "")
        if dry_run:
            continue
        try:
            if action == "push":
                if local is None:
                    store.delete(path, theirs)
                else:
                    store.write(path, disk.read(path), theirs)
                state.set(path, local)
            else:
                if theirs is None:
                    disk.delete(path)
                else:
                    data = pulled.get(path)
                    if data is None or sha256_of(data) != theirs:
                        # Changed again between the manifest and the read: next round.
                        report("skip", path, "changed in the store while syncing")
                        continue
                    disk.write(path, data)
                state.set(path, theirs)
        except StoreConflict:
            conflicts += 1
            report("conflict", path, "the store changed while syncing")
    return conflicts


class MassDeletion(RuntimeError):
    pass


def _refuse_mass_deletion(actions, directions, known, force):
    """A wrong --root or an emptied store looks exactly like "everything was deleted" and
    would be faithfully copied to the other side. Above half of the known files, ask."""
    if force or known < 10:
        return
    for direction, side in (("push", 2), ("pull", 3)):
        doomed = [a for a in actions if a[0] == direction and a[side] is None]
        if direction in directions and len(doomed) * 2 > known:
            where = "the store" if direction == "push" else "disk"
            raise MassDeletion(f"this would delete {len(doomed)} of {known} files from {where}; "
                               "check --root/--store, or pass --force")


def _describe(local, theirs):
    if local is None:
        return "deleted on disk, changed in the store"
    if theirs is None:
        return "changed on disk, deleted in the store"
    return "changed on disk and in the store"


def run_once(args, disk, store, state, report):
    manifest = store.manifest()
    actions = plan(disk, manifest, state)
    if args.command == "status":
        for action, path, local, theirs in actions:
            if action != "same":
                report(action, path, _describe(local, theirs) if action == "conflict" else "")
        return sum(1 for a in actions if a[0] == "conflict")
    directions = {"sync": {"push", "pull"}, "push": {"push"}, "pull": {"pull"}}[args.command]
    _refuse_mass_deletion(actions, directions, len(state.files), args.force)
    conflicts = apply(actions, disk, store, state, directions, args.dry_run, report)
    if not args.dry_run:
        state.save(store.manifest()["revision"])
    return conflicts


def resolve(args, disk, store, state, report):
    path = args.path
    manifest = store.manifest()
    entry = manifest["files"].get(path)
    theirs = entry["sha256"] if entry and not entry.get("deleted") else None
    local = disk.sha(path)
    if args.take == "local":
        if local is None and theirs is not None:
            store.delete(path, theirs)
        elif local is not None:
            store.write(path, disk.read(path), theirs)
        state.set(path, local)
        report("push", path, "taken from disk")
    else:
        if theirs is None:
            disk.delete(path)
        else:
            disk.write(path, store.read([path])[path])
        state.set(path, theirs)
        report("pull", path, "taken from the store")
    state.save(store.manifest()["revision"])
    return 0


def main(argv=None, store=None, out=print):
    parser = argparse.ArgumentParser(description=__doc__.split("\n\n")[0])
    parser.add_argument("command", choices=["status", "sync", "push", "pull", "resolve"])
    parser.add_argument("path", nargs="?", help="for resolve: the file, relative to the root")
    parser.add_argument("--take", choices=["local", "remote"], help="for resolve")
    parser.add_argument("--api", default=DEFAULT_API, help="Redis API (default %(default)s)")
    parser.add_argument("--store", default="grammars", help="store name (default %(default)s)")
    parser.add_argument("--root", default=os.path.join(REPO_ROOT, "grammars"))
    parser.add_argument("--state-dir", default=os.path.join(REPO_ROOT, ".grammar_sync"))
    parser.add_argument("--dry-run", action="store_true", help="say what would happen")
    parser.add_argument("--force", action="store_true",
                        help="allow a sync that deletes more than half of the files on one side")
    parser.add_argument("--watch", type=float, metavar="SECONDS",
                        help="repeat every SECONDS until interrupted")
    args = parser.parse_args(argv)
    if args.command == "resolve" and not (args.path and args.take):
        parser.error("resolve needs a path and --take local|remote")

    if not os.path.isdir(args.root):
        out(f"error: no such folder: {args.root}")
        return 2
    store = store or HttpStore(args.api, args.store)
    disk = Disk(args.root)
    state = State(os.path.join(args.state_dir, args.store + ".json"))

    def report(action, path, note=""):
        out(f"{action:10} {path}" + (f"  ({note})" if note else ""))

    try:
        if args.command == "resolve":
            return resolve(args, disk, store, state, report)
        if not args.watch:
            # What is still not in step once this run is over: conflicts, and changes that
            # were only reported (status, --dry-run, the other direction of push/pull).
            pending = []

            def counting_report(action, path, note=""):
                report(action, path, note)
                if action.startswith("(") or (
                        action in ("push", "pull") and (args.command == "status" or args.dry_run)):
                    pending.append(path)

            conflicts = run_once(args, disk, store, state, counting_report)
            summary = [f"{conflicts} conflict(s)"] if conflicts else []
            summary += [f"{len(pending)} change(s) not applied"] if pending else []
            out(", ".join(summary) or "clean")
            return 1 if conflicts else 0
        # Watching, a standing conflict is reported once, not on every round.
        shown = None
        while True:
            standing = []

            def watch_report(action, path, note=""):
                if action == "conflict":
                    standing.append((action, path, note))
                else:
                    report(action, path, note)

            run_once(args, disk, store, state, watch_report)
            if standing != shown:
                for line in standing:
                    report(*line)
                stamp = time.strftime("%H:%M:%S")
                out(f"{stamp} {len(standing)} conflict(s)" if standing else f"{stamp} clean")
                shown = standing
            time.sleep(args.watch)
    except KeyboardInterrupt:
        return 0
    except (RuntimeError, urllib.error.URLError, OSError) as error:
        out(f"error: {error}")
        return 2


if __name__ == "__main__":
    sys.exit(main())
