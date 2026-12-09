from typing import List, Optional

from pydantic import BaseModel, Field


class Context(BaseModel):
    original: str
    prolog_drs: str
    prolog_fol: str
    tptp: str
    box: str
    semantic: str = ""


def tptp_bundle_problem(bundle) -> Optional[str]:
    """Why a tptp_checks entry cannot be run, else None. An entry nests its four checks under
    `checks` and spells its other fields camelCase (`contextTptp`, `assignmentId`), as every
    client sends them; a snake_case spelling would otherwise be dropped without a word."""
    if not isinstance(bundle, dict):
        return "a tptp_checks entry must be an object"
    if not isinstance(bundle.get("checks"), dict):
        return "a tptp_checks entry needs its checks under 'checks'"
    stale = [key for key in ("context_tptp", "assignment_id") if key in bundle]
    if stale:
        return "tptp_checks entries spell these fields camelCase: " + ", ".join(stale)
    return None


class VampireRequest(BaseModel):
    text: str
    context: List[Context] = Field(default_factory=list)
    axioms: str = ""
    # LiGER's grammar axioms, {"prolog": [...], "tptp": [...]}, not yet encoded for a logic:
    # encoded here with this request's logic type (vampire_call.grammar_axiom_lines).
    grammar_axioms: dict = Field(default_factory=dict)
    hypothesis: str = ""
    active_indices: List[int] = Field(default_factory=list)
    vampire_preferences: dict = Field(default_factory=dict)
    tptp_checks: List[dict] = Field(default_factory=list)
    # Both optional and unset by default so existing callers (e.g. the local test harness)
    # keep today's flat tmp/<session_key>-<uuid> behavior. When a real chat session sends
    # both, _make_vampire_tmp_root groups this call's tmp files under that session/turn
    # instead of a fresh unrelated directory per call.
    session_key: Optional[str] = None
    turn_index: Optional[int] = None


class VampireMultipleRequest(BaseModel):
    nli_items: dict
    vampire_preferences: dict
    session_key: str = "last_session"
    # Names this run on its progress record and in cancel requests. Generated when absent.
    run_id: Optional[str] = None


class Check(BaseModel):
    glyph: str
    # None when not computed: an inconsistent reading's informativity is not checked
    # (informativity_evidence 'skipped'), and a conflict between its two checks is no verdict.
    informative: Optional[bool]
    # None when Vampire could not read a consistency check's problem (evidence 'error').
    consistent: Optional[bool]
    relevant: bool
    # What the verdict rests on (vampire_call.discourse_checks): consistency 'model',
    # 'saturation', 'refuted', 'assumed', 'conflict', 'contradictory_context', 'error';
    # informativity 'model', 'saturation', 'refuted', 'assumed', 'conflict', 'skipped', 'error'.
    consistency_evidence: str = ""
    informativity_evidence: str = ""
    proof_files: List[str]
    semantic_svg: str = ""
    # Echoed back from the submitted tptp_checks bundle so a client can pair a verdict with
    # the assignment it belongs to by id. Verdicts used to be matched by array position,
    # which silently mispairs as soon as a bundle is filtered or reordered anywhere.
    assignment_id: str = ""


class VampireResponse(BaseModel):
    context: List[Context]
    active_indices: List[int]
    context_checks_mapping: dict
