"""What a LiGER has loaded: its grammar and rule set, so that it finds them again after a restart
(docs/plans/INSTALLER_PLAN.md, Stage 2). One record per LiGER name; LiGER writes it and alone
gives it meaning. The session cleanup leaves it alone (its key has a ":")."""
import json
import re

from Redis.kv_store import store_client

_NAME = re.compile(r"^[A-Za-z0-9_-]+$")


class InvalidLigerName(ValueError):
    pass


def _key(name):
    if not _NAME.match(str(name or "")):
        raise InvalidLigerName(f"Not a LiGER name: {name!r}")
    return f"liger_state:{name}"


def load_liger_state(name, client=None):
    """The record, or None before the first load."""
    raw = (client or store_client()).get(_key(name))
    return None if raw is None else json.loads(raw)


def save_liger_state(name, state, client=None):
    (client or store_client()).set(_key(name), json.dumps(state))
    return state
