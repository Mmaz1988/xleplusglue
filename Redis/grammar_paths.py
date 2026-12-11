"""Which files under `grammars/` belong in a grammar store, and how their paths are spelled.

Shared by the Redis API (`Redis/grammar_store.py`) and the host-side sync tool
(`tools/grammar_sync.py`), so both sides agree on what is stored. No third-party imports:
the sync tool runs on the host with a plain Python.

Paths are relative to the store's root (the checkout's `grammars/`), `/`-separated, with
no `.` or `..` segments.
"""
import hashlib

# XLE writes an index directory beside each grammar it loads; it is rebuilt on demand.
_GENERATED_DIR_SUFFIXES = (".fileindexdir",)
# Editor leftovers and OS clutter.
_IGNORED_SUFFIXES = ("~", ".bak", ".swp", ".swo", ".tmp", ".orig")


class InvalidGrammarPath(ValueError):
    pass


def normalize(path):
    """The canonical spelling of a store path, or InvalidGrammarPath."""
    if not isinstance(path, str) or not path.strip():
        raise InvalidGrammarPath("empty path")
    spelled = path.replace("\\", "/")
    if spelled.startswith("/"):
        raise InvalidGrammarPath(f"absolute path not allowed: {path}")
    parts = [part for part in spelled.split("/") if part not in ("", ".")]
    if not parts:
        raise InvalidGrammarPath(f"empty path: {path}")
    if any(part == ".." for part in parts):
        raise InvalidGrammarPath(f"'..' not allowed: {path}")
    normalized = "/".join(parts)
    if is_ignored(normalized):
        raise InvalidGrammarPath(f"not stored (generated or editor file): {path}")
    return normalized


def is_ignored(path):
    """True for files a store never holds, judged from the path alone."""
    parts = path.split("/")
    if any(part.endswith(_GENERATED_DIR_SUFFIXES) for part in parts[:-1]):
        return True
    if any(part.startswith(".") for part in parts):
        # dotfiles and dot-directories: .DS_Store, Emacs lock files (.#x), .git, ...
        return True
    name = parts[-1]
    if name.endswith(_GENERATED_DIR_SUFFIXES):
        return True
    return name.endswith(_IGNORED_SUFFIXES) or name.startswith("#")


def is_generated_lfg(path, present):
    """An `X.lfg` whose `X.lfg.glue` is present: LiGER's glue compiler regenerates it.

    `present` is the set of paths known on the same side (disk or store).
    """
    return path.endswith(".lfg") and (path + ".glue") in present


def select(paths):
    """The storable subset of a listing: drops ignored files and generated `.lfg` siblings."""
    candidates = {p for p in paths if not is_ignored(p)}
    return sorted(p for p in candidates if not is_generated_lfg(p, candidates))


def sha256_of(data):
    if isinstance(data, str):
        data = data.encode("utf-8")
    return hashlib.sha256(data).hexdigest()


def is_text(data):
    """Text means UTF-8 without NUL bytes; anything else is stored as an opaque blob."""
    if b"\x00" in data:
        return False
    try:
        data.decode("utf-8")
    except UnicodeDecodeError:
        return False
    return True

