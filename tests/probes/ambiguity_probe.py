"""Every reading of a few ambiguous discourses (PRESUPPOSITION_PRONOUN_PIPELINE_PLAN.md, hand-off step 1).

Runs each discourse the way every view does -- every sentence parsed and derived once on its own,
then appended one at a time (one LiGER sequence call, each new reading merged by
/merge_sequence_semantics with the readings of its own parse pairing, moved by the part's
sourceIndexOffset), the post-processing rules, /generate_pcdrs, /collapse_anaphora -- and
prints every reading: its parse pairing, semantic combination and rule branch, A:, P:, the
collapse report, the pragmatic profile and the collapsed DRS. It judges nothing: it is the raw
material for the expected readings of the ambiguity test set.

usage (scratch servers, no TAM rules):
  LIGER_URL=http://localhost:8090 GSWB_URL=http://localhost:8091 python3 tests/probes/ambiguity_probe.py [id filter]
"""
import json
import os
import re
import sys

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), ".."))
os.environ.setdefault("DUMP_REQUESTS", "0")
import test_presupposition_examples as pe  # noqa: E402  (sets grammar/rules paths)
import test_full_analysis_workflow as w  # noqa: E402
import discourse_readings as dr  # noqa: E402

MAX_COMBINATIONS = 24  # reading combinations per parse pairing

DISCOURSES = {
    # syntactic: PP attachment
    "syn1": ["Kim saw a man with a telescope."],
    "syn2": ["Kim saw a man with a telescope.", "He smiled."],
    "syn3": ["Kim saw the man with the telescope."],
    # semantic: scope
    "sem1": ["Every man saw a dog."],
    "sem2": ["Every man saw a dog.", "It barked."],
    "sem3": ["Every man saw a dog that liked him."],
    # pragmatic: pronouns, binding, sites
    "prag1": ["A man saw a man.", "He smiled."],
    "prag2": ["A man saw a man that liked him."],
    "prag3": ["A man saw a man.", "The man smiled."],
    "prag4": ["A man saw the man."],
    "prag5": ["No man saw the cat."],
    "prag6": ["No man saw the cat.", "It smiled."],
}


def readings(sentences, semantics, pragmatics):
    """(scope, solution, collapse) for every reading of the discourse."""
    found = []
    for event in dr.events(sentences, semantics, pragmatics, MAX_COMBINATIONS):
        if event[0] == "rules failed":
            found.append((event[1], None, event[2]))
        elif event[0] == "branch":
            _, scope, _, _, pcdrs = event
            for rejected in pcdrs.get("rejected") or []:
                found.append((scope, rejected, "rejected: " + (rejected.get("rejection") or "")))
            for solution in pcdrs.get("solutions") or []:
                collapsed = w._post_json(f"{w.GSWB_URL}/collapse_anaphora",
                                         {"semantic": solution["semantic"], "parentSolutionId": solution["id"]})
                found.append((scope, solution, collapsed))
    return found


def mappings(text):
    return " ".join(m.group(0) for m in re.finditer(r"[AP]:\[[^\]]*\]", text))


def profile(solution):
    p = solution.get("pragmaticProfile") or {}
    return " ".join(f"{k[:4]}{p.get(k)}" for k in ("pronouns", "binding", "accommodation") if p.get(k) is not None)


def main():
    only = sys.argv[1] if len(sys.argv) > 1 else ""
    semantics, pragmatics = pe._rules()
    dump = {}
    for discourse_id, sentences in DISCOURSES.items():
        if only and only not in discourse_id:
            continue
        found = readings(sentences, semantics, pragmatics)
        accepted = [f for f in found if isinstance(f[2], dict)]
        print(f"\n##### {discourse_id}: {' '.join(sentences)}  ({len(accepted)} readings)")
        dump[discourse_id] = []
        last_semantic = None
        for scope, solution, result in found:
            if not isinstance(result, dict):
                mapped = (solution or {}).get("semantic") or " ".join(
                    (solution or {}).get(k) or "" for k in ("anaphoraMapping", "presuppositionMapping"))
                print(f"  {scope}: {result}  {mappings(mapped) or mapped}")
                continue
            pcdrs = solution["semantic"]
            root = re.sub(r",[AP]:\[[^\]]*\]", "", pcdrs)
            if root != last_semantic:
                print(f"  PCDRS {root}")
                last_semantic = root
            print(f"    {scope} {mappings(pcdrs) or '-'} | {result.get('collapseReport') or '-'} | {profile(solution)}")
            print(f"        = {result.get('semantic') or result.get('rejection')}")
            dump[discourse_id].append({"scope": scope, "pcdrs": pcdrs, "collapsed": result.get("semantic"),
                                       "report": result.get("collapseReport"),
                                       "profile": solution.get("pragmaticProfile")})
    out = os.environ.get("AMBIGUITY_DUMP")
    if out:
        with open(out, "w") as f:
            json.dump(dump, f, indent=1)


if __name__ == "__main__":
    main()
