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

An LFGxDRT bank (output style 5, e.g. basic-short-pragmatic) gets the LFGxDRT reasoning stage
instead: every stored reasoning assignment is rebuilt as the regression client builds it
(storedReadingChecks: the stored discourse reading, its sentence readings' graphs as the check ASTs,
the premises' reading as the prior) and sent through GSWB's /reasoning_check_asts and
/collapse_and_tptp_batch; the context and four check TPTP formulas are compared with the stored
ones. The recomputed bundles then go to Vampire as tptp_checks, and per assignment the .p problems
and the verdict are compared. It runs from the stored discourse readings, so merge, rules and
/generate_pcdrs are not replayed (tests/test_full_analysis_workflow.py covers those end to end).

Before trusting a difference, check that the bank itself was recorded with the grammar it names:
a bank parsed before its grammar was loaded stores another grammar's constructors.
"""
import json
import os
import re
import sys
import urllib.error
import urllib.request

LIGER, GSWB, REDIS = "http://localhost:8090", "http://localhost:8091", "http://localhost:8083"
VAMPIRE = os.environ.get("VAMPIRE_URL", "http://localhost:8082")  # another Vampire, e.g. new code on :8092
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
    if not vampire or not (session["analysis"]["save_state"].get("lastVampireResults") or {}):
        return ok
    if int(session["inputs"]["gswbPreferences"].get("outputstyle", 0)) == 5:
        return check_lfgxdrt_reasoning(key, session) and ok
    return check_vampire(key, session) and ok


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



def run_vampire(key, items, prefs):
    """Submits nli_items as the regression client does; returns last_session's results."""
    session_key = f"bank-check-{key}"
    try:
        call(f"{VAMPIRE}/vampire_multiple_request",
             {"nli_items": items, "vampire_preferences": prefs, "session_key": session_key})
        return (call(f"{VAMPIRE}/last_session/{session_key}") or {}).get("results") or {}
    finally:
        for path in (f"last_session/{session_key}", f"vampire_progress/{session_key}"):
            try:
                urllib.request.urlopen(urllib.request.Request(f"{VAMPIRE}/{path}", method="DELETE"), timeout=60)
            except Exception:
                pass


def compare_check(where, old, new, problems, notes):
    """One stored Vampire check against its rerun: the .p problems and the verdict."""
    old_files, new_files = old.get("proof_files") or [], new.get("proof_files") or []
    differing = [j for j, (a, b) in enumerate(zip(old_files, new_files)) if problem_text(a) != problem_text(b)]
    if len(old_files) != len(new_files):
        problems.append(f"{where}: {len(old_files)} .p files stored, {len(new_files)} now")
    if differing:
        j = differing[0]
        problems.append(f"{where}: problem differs in .p file(s) {differing}\n"
                        f"      stored: {problem_text(old_files[j])[:300]}\n"
                        f"      now:    {problem_text(new_files[j])[:300]}")
    evidence = ("consistency_evidence", "informativity_evidence")
    if tuple(old.get(k) for k in VERDICT) != tuple(new.get(k) for k in VERDICT):
        problems.append(f"{where}: verdict differs: stored {dict((k, old.get(k)) for k in VERDICT)}, "
                        f"now {dict((k, new.get(k)) for k in VERDICT)}")
    elif tuple(old.get(k) for k in evidence) != tuple(new.get(k) for k in evidence):
        notes.append(f"{where}: evidence {tuple(old.get(k) for k in evidence)} -> "
                     f"{tuple(new.get(k) for k in evidence)}, same verdict (timing, not a failure)")


def reasoning_request(document, update, assignment):
    """The GSWB inputs of one stored assignment, built as the regression client's
    storedReadingChecks builds them. Returns (reading, prior, premise ASTs, hypothesis ASTs)."""
    reading = next((r for du in document.get("discourseUpdates") or [] for r in du.get("discourse") or []
                    if r.get("id") == assignment["discourseId"]), None)
    if reading is None:
        raise ValueError(f"discourse reading {assignment['discourseId']} is not stored")
    premise_ids, hypothesis_ids = update["premiseElementIds"], update["hypothesisElementIds"]
    parts = reading["semanticOrigin"].split("+")
    sentence_ids = premise_ids + hypothesis_ids
    if len(parts) != len(sentence_ids):
        raise ValueError(f"reading {reading['semanticOrigin']} has {len(parts)} part(s) for {len(sentence_ids)} sentence(s)")
    sentences = {s["id"]: s for s in document.get("sentences") or []}
    readings = []
    for sem_id, sentence_id in zip(parts, sentence_ids):
        found = next((sem for sem in (sentences.get(sentence_id) or {}).get("semantics") or []
                      if sem.get("semId") == sem_id), None)
        if not found or not found.get("graph"):
            raise ValueError(f"sentence reading {sem_id} of {sentence_id} is not stored with its graph")
        readings.append(found)
    count = len(premise_ids)
    if count == 1:
        prior = readings[0]
    else:
        sequence = next((q for q in document.get("sequences") or [] if q.get("id") == "+".join(premise_ids)), {})
        prior = next((sem for sem in sequence.get("semantics") or [] if sem.get("semId") == "+".join(parts[:count])), None)
    if not prior or not prior.get("semString"):
        raise ValueError(f"no stored premises reading {'+'.join(parts[:count])}")
    return (reading, prior["semString"], [r["graph"] for r in readings[:count]],
            [r["graph"] for r in readings[count:]])


def check_lfgxdrt_reasoning(key, session):
    analysis, inputs = session["analysis"], session["inputs"]
    stored = analysis["save_state"]["lastVampireResults"]
    prefs = inputs["vampirePreferences"]
    annotations = analysis["save_state"].get("lastAnnotations") or {}
    axioms = inputs.get("axioms") or {}
    axioms = axioms.get("loadedText") or axioms.get("text") or ""
    items_by_id = {item["id"]: item for item in analysis["system"]["regressionTestItems"]}
    problems, notes, bundles, asts_cache = [], [], {}, {}
    count = 0
    for document in (analysis.get("documents") or {}).values():
        for update in document.get("reasoningUpdates") or []:
            typed = update.get("logicType") == "tff"
            for assignment in update.get("assignments") or []:
                count += 1
                where = f"{update['itemId']} {assignment['id']}"
                try:
                    reading, prior, premise_asts, hypothesis_asts = reasoning_request(document, update, assignment)
                except ValueError as e:
                    problems.append(f"{where}: {e}")
                    continue
                cache_key = json.dumps([premise_asts, hypothesis_asts, typed], sort_keys=True)
                if cache_key not in asts_cache:
                    asts_cache[cache_key] = call(f"{GSWB}/reasoning_check_asts", {
                        "premiseAsts": premise_asts, "hypothesisAsts": hypothesis_asts, "typed": typed})
                checks = (asts_cache[cache_key] or {}).get("checks") or {}
                items = [{"name": "context", "semantic": prior}, {"name": "sequence", "semantic": reading["drsString"]}]
                items += [{"name": name, "semantic": check["semantic"]} for name, check in checks.items()]
                result = (call(f"{GSWB}/collapse_and_tptp_batch", {
                    "items": [i for i in items if i["semantic"]], "typed": typed,
                    "parentSolutionId": reading["id"]}) or {}).get("results") or {}
                context = (result.get("context") or {}).get("tptp") or ""
                if norm(context) != norm(assignment.get("contextTptp")):
                    problems.append(f"{where}: context TPTP differs\n      stored: {norm(assignment.get('contextTptp'))[:300]}"
                                    f"\n      now:    {norm(context)[:300]}")
                new_checks = {}
                for name, old in (assignment.get("checks") or {}).items():
                    new = result.get(name) or {}
                    if new.get("rejection"):
                        problems.append(f"{where}: {name}: the collapse now rejects the reading ({new['rejection']})")
                    elif norm(new.get("tptp")) != norm(old.get("tptp")):
                        problems.append(f"{where}: {name} TPTP differs\n      stored: {norm(old.get('tptp'))[:300]}"
                                        f"\n      now:    {norm(new.get('tptp'))[:300]}")
                    new_checks[name] = {k: v for k, v in new.items() if k in ("tptp", "anaphoraMapping",
                                        "presuppositionMapping", "stateMap", "collapseReport")}
                bundles.setdefault(update["itemId"], []).append({
                    "pairId": f"pxq-{update['itemId']}-{reading['semanticOrigin']}", "assignmentId": assignment["id"],
                    "mappingId": reading["id"], "checks": new_checks, "contextTptp": context})
    print(f"== {key} (LFGxDRT reasoning): {count} stored assignments, {len(bundles)} items; GSWB TPTP "
          f"{'ok' if not problems else 'differs'}")

    items = {}
    for item_id, item_bundles in bundles.items():
        item = items_by_id.get(item_id) or {}
        sids = list(item.get("premises") or []) + list(item.get("conclusion") or [])
        items[item_id] = {"premises": [], "hypothesis": [], "axioms": axioms,
                          "grammar_axioms": merged_grammar_axioms(annotations.get(s) for s in sids),
                          "tptp_checks": item_bundles}
    print(f"== {key} (LFGxDRT Vampire): {sum(len(b) for b in bundles.values())} bundles, "
          f"{sum(len(v) for v in stored.values())} stored checks, preferences "
          f"{json.dumps({k: prefs.get(k) for k in ('logic_type', 'max_duration', 'model_building', 'allow_fallback')})}")
    results = run_vampire(key, items, prefs) if items else {}
    for item_id, old_checks in stored.items():
        new_by_id = {c.get("assignment_id"): c for c in results.get(item_id) or []}
        for old in old_checks:
            new = new_by_id.get(old.get("assignment_id"))
            where = f"{item_id} {old.get('assignment_id')}"
            if new is None:
                problems.append(f"{where}: no Vampire result now")
                continue
            compare_check(where, old, new, problems, notes)
    for p in problems:
        print("  DIFF " + p)
    for n in notes:
        print("  note " + n)
    print(f"  {'ok' if not problems else str(len(problems)) + ' difference(s)'}: {count} assignments")
    return not problems


if __name__ == "__main__":
    args = sys.argv[1:]
    vampire = "--no-vampire" not in args
    banks = [a for a in args if a != "--no-vampire"] or DEFAULT_BANKS
    results = {bank: check_bank(bank, vampire) for bank in banks}
    print("\n" + "\n".join(f"{'PASS' if ok else 'FAIL'}  {bank}" for bank, ok in results.items()))
    sys.exit(0 if all(results.values()) else 1)
