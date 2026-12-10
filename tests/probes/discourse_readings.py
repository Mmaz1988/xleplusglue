"""A discourse's PCDRS readings, the way every view builds them (clean-up D8: shared by the
ambiguity and discriminant probes): every sentence parsed and derived once on its own, then
appended one at a time; per parse pairing and reading combination the syntax/semantics union and
the post-processing rules; per rule branch /generate_pcdrs.

`events` is lazy, so the services are called in the order the probes always called them."""
import os
import sys
from collections import defaultdict

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), ".."))
import test_full_analysis_workflow as w  # noqa: E402

MAX_COMBINATIONS = 24  # reading combinations per parse pairing


def events(sentences, semantics, pragmatics, max_combinations=MAX_COMBINATIONS):
    """Yields, in order:
      ("rules failed", origin, message)              the rules failed on a combination;
      ("combination", origin, merged, structure)     the rules ran on it (before its branches);
      ("branch", scope, origin, merged, pcdrs)       one rule branch's /generate_pcdrs answer.
    origin is v<parses>/c<combination>, scope adds /r<rule branch>."""
    parses = [w.liger_annotate(s, semantics)["solutions"] for s in sentences]
    own = [w.derive_once(ps, f"s{i}") for i, ps in enumerate(parses)]
    discourse = [((j,), r, parses[0][j]["structureJson"]) for j, rs in sorted(own[0].items()) for r in rs]
    for k in range(1, len(sentences)):
        discourse = w.append_sentence(sentences[:k + 1], semantics, parses,
                                      [(t, r) for t, r, *_ in discourse], own[k])
    by_parses = defaultdict(list)
    for t, merged, structure, *_ in discourse:
        by_parses[t].append((merged, structure))

    for t, combinations in by_parses.items():
        v = ".".join(map(str, t))
        for c, (merged, structure) in enumerate(combinations[:max_combinations]):
            origin = f"v{v}/c{c}"
            base = w.liger_merge_structure(structure, w.reading(merged)["graph"])["structureJson"]
            try:
                applied = w.liger_apply_rules_to_structure(base, pragmatics, f"v{v}c{c}.json")
            except RuntimeError as error:
                yield "rules failed", origin, f"rules failed: {str(error)[:200]}"
                continue
            yield "combination", origin, merged, structure
            for r, annotation in enumerate(applied.get("annotations") or []):
                scope = f"{origin}/r{r}"
                pcdrs = w._post_json(f"{w.GSWB_URL}/generate_pcdrs", {
                    "semantic": w.reading(merged)["semString"], "parentSolutionId": scope,
                    "mergedStructure": annotation["structureJson"], "rulesApplied": True,
                    "includeSvg": False})
                yield "branch", scope, origin, merged, pcdrs
