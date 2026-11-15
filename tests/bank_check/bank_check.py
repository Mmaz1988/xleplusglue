"""Re-runs stored regression banks (Redis regression sessions) through the scratch LiGER/GSWB of
scratch_stack.sh and compares the result with what the bank stored: per sentence, the meaning
constructor sets LiGER extracts and the readings GSWB composes.

This is the check for the Prolog path (parse -> meaning constructors -> GSWB semantics) after a
change or clean-up in liger or GSWB. The default banks are the minimal Prolog-path requirements:

  prolog-simple        XLE grammar without .glue (MCs read from XLE's Prolog output,
                       GlueSemantics.extractMCsFromFs), in-built semantics (parseSem), Hepple
  prolog-simple-fstr   .glue grammar (literal notation), meaning strings, Hepple
  basic-short-prolog   fracas .glue grammar with Prolog DRT (style 4), Lev, Prolog AXIOM rule

usage:
  tests/bank_check/scratch_stack.sh start
  python3 tests/bank_check/bank_check.py [bank ...]
  tests/bank_check/scratch_stack.sh stop

Exit status 0 when every bank matches its stored result, 1 otherwise. Each bank is run with its own
inputs: grammar (via /change_grammar on the scratch LiGER only), rule text, GSWB preferences.
Vampire verdicts are not re-run here: basic-short-prolog's inference items still need a UI run, or
a replay of its stored .p files (see the bank-replay notes).

Before trusting a difference, check that the bank itself was recorded with the grammar it names:
a bank parsed before its grammar was loaded stores another grammar's constructors.
"""
import json
import re
import sys
import urllib.error
import urllib.request

LIGER, GSWB, REDIS = "http://localhost:8090", "http://localhost:8091", "http://localhost:8083"
DEFAULT_BANKS = ["prolog-simple", "prolog-simple-fstr", "basic-short-prolog"]


def call(url, body=None):
    data = None if body is None else json.dumps(body).encode()
    req = urllib.request.Request(url, data, {"Content-Type": "application/json"},
                                 method="POST" if body is not None else "GET")
    try:
        with urllib.request.urlopen(req, timeout=1800) as r:
            raw = r.read()
    except urllib.error.HTTPError as e:
        raise RuntimeError(f"{url}: HTTP {e.code}: {e.read()[:300]!r}") from None
    return json.loads(raw) if raw else None


def norm(text):
    """Whitespace collapsed, Prolog variables (_9000) numbered by first appearance."""
    if text is None:
        return ""
    names = {}
    text = re.sub(r"_\d+", lambda m: names.setdefault(m.group(0), f"_V{len(names)}"), str(text))
    return re.sub(r"\s+", " ", text).strip()


def reading(solution):
    sa = solution.get("semanticAnalysis") or {}
    return norm(sa.get("prologRender") or sa.get("semString") or solution.get("solution")
                or solution.get("semantic") or "")


def mc_sets(annotation):
    return sorted(norm(s.get("meaningConstructors")) for s in (annotation or {}).get("solutions") or [])


def proof_inputs(solutions, sentence_id):
    """What the client sends to /deduce for one sentence alone (as timing_probe.py)."""
    seen, proofs = set(), []
    for i, s in enumerate(solutions):
        pid = s.get("solutionKey") or f"{sentence_id}-{i}"
        mcs = s.get("meaningConstructors") or ""
        if not mcs.strip() or pid in seen:
            continue
        seen.add(pid)
        proofs.append({"proofId": pid, "sentenceId": sentence_id, "solutionKey": pid, "mcSetId": pid,
                       "meaningConstructors": mcs, "structure": s.get("structureJson"),
                       "sentenceAnalysis": s.get("sentenceAnalysis"), "sequenceAnalysis": s.get("sequenceAnalysis")})
    return proofs


def check_bank(key):
    session = call(f"{REDIS}/regression_session/{key}")
    session = session.get("session", session)
    inputs, analysis = session["inputs"], session["analysis"]
    sentence_map = analysis["system"]["sentenceMap"]
    stored_results = {r["sentence_id"]: r for r in analysis["system"]["regressionTestResults"]}
    stored_annotations = analysis["save_state"].get("lastAnnotations") or {}
    prefs = inputs["gswbPreferences"]
    logic = "fof" if str(inputs["vampirePreferences"].get("logic_type")) == "0" else "tff"
    rules = (inputs.get("rules") or {}).get("text") or ""
    rules_file = (inputs.get("rules") or {}).get("filename")
    print(f"== {key}: {len(sentence_map)} sentences, grammar {inputs['grammarPath']}, "
          f"prover {prefs.get('prover')}, style {prefs.get('outputstyle')}, parseSem {prefs.get('parseSem')}")

    call(f"{LIGER}/change_grammar", {"grammar": inputs["grammarPath"]})
    if rules_file:
        call(f"{LIGER}/load_rules", {"grammar": rules_file})
    batch = call(f"{LIGER}/apply_rules_to_batch", {"sentences": sentence_map, "ruleString": rules, "logicType": logic})
    annotations = batch["annotations"]

    problems = []
    for sid in sorted(sentence_map, key=lambda k: int(k[1:])):
        sentence = sentence_map[sid]
        ann = annotations.get(sid) or {}
        if str(ann.get("success")).lower() == "false":
            problems.append(f"{sid} {sentence!r}: LiGER failed: {ann.get('failureMessage')}")
            continue
        if sid in stored_annotations and mc_sets(ann) != mc_sets(stored_annotations[sid]):
            problems.append(f"{sid} {sentence!r}: meaning constructors differ\n"
                            f"      stored: {mc_sets(stored_annotations[sid])[:2]}\n"
                            f"      now:    {mc_sets(ann)[:2]}")
        proofs = proof_inputs(ann.get("solutions") or [], sid)
        if not proofs:
            problems.append(f"{sid} {sentence!r}: no meaning constructors")
            continue
        try:
            out = call(f"{GSWB}/deduce", {"premises": "\n".join(p["meaningConstructors"] for p in proofs),
                                          "gswbPreferences": prefs, "structure": proofs[0]["structure"],
                                          "proofs": proofs})
        except RuntimeError as e:
            problems.append(f"{sid} {sentence!r}: GSWB failed: {e}")
            continue
        now = sorted(reading(s) for s in out.get("solutions") or [])
        stored = sorted(reading(s) for s in (stored_results.get(sid) or {}).get("gswbSolutions") or [])
        if not now:
            problems.append(f"{sid} {sentence!r}: GSWB found no reading (stored {len(stored)})")
        elif sid in stored_results and now != stored:
            problems.append(f"{sid} {sentence!r}: readings differ ({len(stored)} stored, {len(now)} now)\n"
                            f"      stored: {stored[:2]}\n      now:    {now[:2]}")
    for p in problems:
        print("  DIFF " + p)
    print(f"  {'ok' if not problems else str(len(problems)) + ' difference(s)'}: "
          f"{len(sentence_map) - len({p.split()[0] for p in problems})}/{len(sentence_map)} sentences match")
    return not problems


if __name__ == "__main__":
    banks = sys.argv[1:] or DEFAULT_BANKS
    results = {bank: check_bank(bank) for bank in banks}
    print("\n" + "\n".join(f"{'PASS' if ok else 'FAIL'}  {bank}" for bank, ok in results.items()))
    sys.exit(0 if all(results.values()) else 1)
