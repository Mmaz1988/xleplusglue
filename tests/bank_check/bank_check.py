"""Re-runs stored regression banks (Redis regression sessions) through the scratch LiGER/GSWB of
scratch_stack.sh and compares the result with what the bank stored: per sentence, the meaning
constructor sets LiGER extracts and the readings GSWB composes.

This is the check for the Prolog path (parse -> meaning constructors -> GSWB semantics) after a
change or clean-up in liger or GSWB. The default banks are the minimal Prolog-path requirements:

  prolog-simple        .glue grammar (literal notation), meaning strings, Hepple
  prolog-simple-fstr   XLE grammar without .glue (MCs read from XLE's Prolog output,
                       GlueSemantics.extractMCsFromFs), in-built semantics (parseSem), Hepple
  basic-short-prolog   fracas .glue grammar with Prolog DRT (style 4), Lev, Prolog AXIOM rule

usage:
  tests/bank_check/scratch_stack.sh start
  python3 tests/bank_check/bank_check.py [--no-vampire] [bank ...]
  tests/bank_check/scratch_stack.sh stop

Exit status 0 when every bank matches its stored result, 1 otherwise. Each bank is run with its own
inputs: grammar (via /change_grammar on the scratch LiGER only), rule text, GSWB preferences.
A bank that stores inference results (basic-short-prolog) also gets a Vampire stage: its stored
Prolog DRS readings go to the Vampire service (:8082, the docker image -- rebuild it after an
inference/*.py change) as the regression client sends them, and per check the .p formulas and the
verdicts are compared with the stored ones. It runs from the bank's stored GSWB output, so it
tests DRS merge, Boxer conversion and Prolog grammar-axiom translation on their own. --no-vampire
skips it. Run nothing else on Vampire meanwhile: max_duration is a few seconds, and load flips
timeouts.

Before trusting a difference, check that the bank itself was recorded with the grammar it names:
a bank parsed before its grammar was loaded stores another grammar's constructors.
"""
import json
import re
import sys
import urllib.error
import urllib.request

LIGER, GSWB, REDIS = "http://localhost:8090", "http://localhost:8091", "http://localhost:8083"
VAMPIRE = "http://localhost:8082"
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


def check_bank(key, vampire=True):
    session = call(f"{REDIS}/regression_session/{key}")
    session = session.get("session", session)
    ok = check_parse(key, session)
    if vampire and (session["analysis"]["save_state"].get("lastVampireResults") or {}):
        ok = check_vampire(key, session) and ok
    return ok


def check_parse(key, session):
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


def merged_grammar_axioms(annotations):
    """mergeGrammarAxioms (client models.ts): the union over every syntactic analysis, in order."""
    merged = {"prolog": [], "tptp": [], "tffTypes": []}
    for ann in annotations:
        for sol in (ann or {}).get("solutions") or []:
            for kind, values in (sol.get("axioms") or {}).items():
                for v in values or []:
                    if v and v.strip() and v.strip() not in merged.setdefault(kind, []):
                        merged[kind].append(v.strip())
    return merged


def vampire_items(session):
    """The nli_items the regression client sends on the Prolog-DRT path
    (runVampireFromCurrentState with useDisambiguated, submitVampireRequest without tptp_checks):
    per sentence the selected readings' prologRender, one string per sentence."""
    analysis, inputs = session["analysis"], session["inputs"]
    save_state = analysis["save_state"]
    outputs, annotations = save_state["lastGswbOutputs"], save_state.get("lastAnnotations") or {}
    selection = save_state.get("lastVampireSolutionIdsBySentence") or {}
    axioms = (inputs.get("axioms") or {})
    axioms = axioms.get("loadedText") or axioms.get("text") or ""

    def texts(sentence_ids):
        out = []
        for sid in sentence_ids:
            chosen = set(selection.get(sid) or [])
            sols = [s for s in (outputs.get(sid) or {}).get("solutions") or [] if s.get("id") in chosen]
            renders = [(s.get("semanticAnalysis") or {}).get("prologRender") or "" for s in sols]
            if renders:
                out.append("\n".join(renders))
        return out

    items = {}
    for item in analysis["system"]["regressionTestItems"]:
        if item["id"] not in save_state["lastVampireResults"]:
            continue
        sids = list(item.get("premises") or []) + list(item.get("conclusion") or [])
        items[item["id"]] = {"premises": texts(item.get("premises") or []),
                             "hypothesis": texts(item.get("conclusion") or []),
                             "axioms": axioms,
                             "grammar_axioms": merged_grammar_axioms(annotations.get(s) for s in sids)}
    return items


def problem_text(proof_file):
    """A .p file without the run summary Vampire's run appends (paths, timing, status)."""
    return re.sub(r"\s+", " ", proof_file.split("% ---- Vampire run ----")[0]).strip()


VERDICT = ("consistent", "informative", "relevant")


def check_vampire(key, session):
    stored = session["analysis"]["save_state"]["lastVampireResults"]
    prefs = session["inputs"]["vampirePreferences"]
    items = vampire_items(session)
    session_key = f"bank-check-{key}"
    print(f"== {key} (Vampire): {len(items)} items, {sum(len(v) for v in stored.values())} stored checks, "
          f"preferences {json.dumps({k: prefs.get(k) for k in ('logic_type', 'max_duration', 'model_building', 'allow_fallback')})}")
    try:
        call(f"{VAMPIRE}/vampire_multiple_request",
             {"nli_items": items, "vampire_preferences": prefs, "session_key": session_key})
        results = (call(f"{VAMPIRE}/last_session/{session_key}") or {}).get("results") or {}
    finally:
        for path in (f"last_session/{session_key}", f"vampire_progress/{session_key}"):
            try:
                urllib.request.urlopen(urllib.request.Request(f"{VAMPIRE}/{path}", method="DELETE"), timeout=60)
            except Exception:
                pass

    problems, notes = [], []
    for item_id, old in stored.items():
        new = results.get(item_id) or []
        if len(new) != len(old):
            problems.append(f"{item_id}: {len(old)} checks stored, {len(new)} now")
            continue
        for i, (o, n) in enumerate(zip(old, new)):
            old_files, new_files = o.get("proof_files") or [], n.get("proof_files") or []
            differing = [j for j, (a, b) in enumerate(zip(old_files, new_files))
                         if problem_text(a) != problem_text(b)]
            if len(old_files) != len(new_files):
                problems.append(f"{item_id} check {i}: {len(old_files)} .p files stored, {len(new_files)} now")
            if differing:
                j = differing[0]
                problems.append(f"{item_id} check {i}: problem differs in .p file(s) {differing}\n"
                                f"      stored: {problem_text(old_files[j])[:300]}\n"
                                f"      now:    {problem_text(new_files[j])[:300]}")
            evidence = ("consistency_evidence", "informativity_evidence")
            if tuple(o.get(k) for k in VERDICT) != tuple(n.get(k) for k in VERDICT):
                problems.append(f"{item_id} check {i}: verdict differs: stored "
                                f"{dict((k, o.get(k)) for k in VERDICT)}, now {dict((k, n.get(k)) for k in VERDICT)}")
            elif tuple(o.get(k) for k in evidence) != tuple(n.get(k) for k in evidence):
                notes.append(f"{item_id} check {i}: evidence {tuple(o.get(k) for k in evidence)} -> "
                             f"{tuple(n.get(k) for k in evidence)}, same verdict (timing, not a failure)")
    for p in problems:
        print("  DIFF " + p)
    for n in notes:
        print("  note " + n)
    bad_items = {p.split()[0].rstrip(":") for p in problems}
    print(f"  {'ok' if not problems else str(len(problems)) + ' difference(s)'}: "
          f"{len(stored) - len(bad_items)}/{len(stored)} items match")
    return not problems


if __name__ == "__main__":
    args = sys.argv[1:]
    vampire = "--no-vampire" not in args
    banks = [a for a in args if a != "--no-vampire"] or DEFAULT_BANKS
    results = {bank: check_bank(bank, vampire) for bank in banks}
    print("\n" + "\n".join(f"{'PASS' if ok else 'FAIL'}  {bank}" for bank, ok in results.items()))
    sys.exit(0 if all(results.values()) else 1)
