"""Drives short dialogues through chat's Prolog-DRT path, turn by turn, as the chat component
does (chat.component.ts sendMessage, non-LFGxDRT branch), and compares each turn with a recorded
expectation.

Per turn: LiGER /apply_rules_xle (the sentence and the rule text) -> GSWB /deduce over every
analysis' meaning constructors -> Vampire /vampire_request with the previous turn's context,
the turn's readings as hypothesis and the grammar axioms collected so far (from each turn's
selected analysis). The context Vampire returns is the next turn's context. This is the path
the regression bank check does not cover: the single request, mergeDrs of context and
hypothesis, printDRS, conversion of the merged DRS and the context bookkeeping.

Settings (grammar, rule text, GSWB and Vampire preferences) come from the basic-short-prolog
bank, so this checks the same configuration as bank_check.py.

usage:
  tests/bank_check/scratch_stack.sh start
  python3 tests/bank_check/chat_check.py [--record] [dialogue ...]
  tests/bank_check/scratch_stack.sh stop

Needs the scratch LiGER/GSWB (:8090/:8091), Redis API (:8083, for the bank's settings) and the
Vampire service (:8082, the docker image -- rebuild it after an inference/*.py change). Run
nothing else on Vampire meanwhile: max_duration is a few seconds, and load flips timeouts.
--record rewrites chat_check_expected.json from this run (after checking the invariants);
look at the diff before committing it. Exit status 0 when every dialogue holds its invariants
and matches the expectation, 1 otherwise.
"""
import json
import os
import sys

from bank_check import GSWB, LIGER, REDIS, VAMPIRE, call, merged_grammar_axioms, norm, problem_text

SETTINGS_BANK = "basic-short-prolog"
EXPECTED = os.path.join(os.path.dirname(os.path.abspath(__file__)), "chat_check_expected.json")

# Taken from inference-basic-short: each dialogue ends in an entailed, a contradicted or an
# open last turn, and two go through the copula's Prolog grammar axiom.
DIALOGUES = {
    "nobel": ["A Swede won a Nobel prize.", "Every Swede is a Scandinavian.",
              "A Scandinavian won a Nobel prize."],
    "dog-contradiction": ["A dog appeared.", "No dog appeared."],
    "dog-cat": ["A dog appeared.", "No cat appeared."],
    "boxer-crazy": ["All boxers are crazy.", "Butch is a boxer.", "Butch is crazy."],
    "boxer-slow": ["All boxers are slow.", "Butch is a boxer.", "Butch is not slow."],
    "mia": ["If Mia snorts, then Vincent smokes.", "Vincent smokes.", "Mia snorts."],
}

VERDICT = ("consistent", "informative", "relevant")


def settings():
    session = call(f"{REDIS}/regression_session/{SETTINGS_BANK}")
    inputs = session.get("session", session)["inputs"]
    axioms = inputs.get("axioms") or {}
    return {"grammar": inputs["grammarPath"],
            "rules": (inputs.get("rules") or {}).get("text") or "",
            "axioms": axioms.get("loadedText") or axioms.get("text") or "",
            "gswb": inputs["gswbPreferences"],
            "vampire": inputs["vampirePreferences"]}


def turn(sentence, index, context, grammar_axioms, cfg, problems, label):
    """One chat turn. Returns (record, context, grammar_axioms); record is None when the turn
    stops before Vampire (the chat says so and keeps its context)."""
    where = f"{label} turn {index} {sentence!r}"
    liger = call(f"{LIGER}/apply_rules_xle", {"sentence": sentence, "ruleString": cfg["rules"]})
    solutions = liger.get("solutions") or []
    selected = next((s for s in solutions if ((s.get("graph") or {}).get("graphElements"))), None) \
        or (solutions[0] if solutions else None)
    if not selected or not (selected.get("graph") or {}).get("graphElements"):
        problems.append(f"{where}: LiGER found no analysis")
        return None, context, grammar_axioms
    proofs = [{"proofId": s.get("solutionKey") or f"sentence-{i + 1}", "solutionKey": s.get("solutionKey"),
               "meaningConstructors": s["meaningConstructors"], "structure": s.get("structureJson")}
              for i, s in enumerate(solutions)
              if isinstance(s.get("meaningConstructors"), str) and s["meaningConstructors"].strip()]
    grammar_axioms = merged_grammar_axioms([{"solutions": [{"axioms": grammar_axioms}]},
                                            {"solutions": [selected]}])
    gswb = call(f"{GSWB}/deduce", {"premises": "\n".join(p["meaningConstructors"] for p in proofs),
                                   "gswbPreferences": cfg["gswb"],
                                   "structure": selected.get("structureJson"), "proofs": proofs or None})
    readings = [(s.get("semanticAnalysis") or {}) for s in gswb.get("solutions") or []]
    renders = [r.get("svg") or r.get("prologRender") or "" for r in readings]
    if not renders or not any(r.strip() for r in renders):
        problems.append(f"{where}: GSWB found no reading")
        return None, context, grammar_axioms

    response = call(f"{VAMPIRE}/vampire_request", {
        "text": sentence, "context": context, "axioms": cfg["axioms"], "grammar_axioms": grammar_axioms,
        "hypothesis": "\n".join(renders), "active_indices": [], "vampire_preferences": cfg["vampire"],
        "session_key": "bank-check-chat", "turn_index": index})
    new_context = response.get("context") or []
    mapping = response.get("context_checks_mapping") or {}
    checks = [mapping[k] for k in sorted(mapping, key=int)]

    # Invariants, whatever the verdicts.
    if not new_context:
        problems.append(f"{where}: Vampire returned no context")
    for i, ctx in enumerate(new_context):
        if not (ctx.get("prolog_drs") or "").strip() or not (ctx.get("tptp") or "").strip():
            problems.append(f"{where}: context {i} lacks its Prolog DRS or its TPTP formula")
        if not (ctx.get("box") or "").strip():
            problems.append(f"{where}: context {i} has no printed box (printDRS)")
    if not context:
        if checks:
            problems.append(f"{where}: the first turn ran {len(checks)} checks; it has nothing to check against")
        if len(new_context) < len(readings):
            problems.append(f"{where}: {len(readings)} readings, but {len(new_context)} contexts")
    elif len(checks) != len(new_context):
        problems.append(f"{where}: {len(new_context)} contexts, {len(checks)} checks mapped to them")
    for i, check in enumerate(checks):
        if len(check.get("proof_files") or []) != 4:
            problems.append(f"{where}: check {i} has {len(check.get('proof_files') or [])} .p files, not 4")
        if "error" in (check.get("consistency_evidence"), check.get("informativity_evidence")):
            problems.append(f"{where}: check {i}: Vampire could not read a problem")
    # A context that grew carries this turn's text; one that did not is a previous context.
    previous = {norm(c.get("prolog_drs")) for c in context}
    for i, ctx in enumerate(new_context):
        if norm(ctx.get("prolog_drs")) in previous:
            continue
        if context and not (ctx.get("original") or "").endswith(sentence):
            problems.append(f"{where}: context {i} is new but its text does not end with this turn")

    record = {
        "sentence": sentence,
        "readings": [norm(r.get("prologRender")) for r in readings],
        "grammar_axioms": grammar_axioms.get("prolog", []) + grammar_axioms.get("tptp", []),
        "context": [{"original": c.get("original"), "prolog_drs": norm(c.get("prolog_drs")),
                     "tptp": norm(c.get("tptp"))} for c in new_context],
        "checks": [dict({k: c.get(k) for k in VERDICT},
                        problems=[problem_text(p) for p in c.get("proof_files") or []]) for c in checks],
    }
    return record, new_context, grammar_axioms


def run_dialogue(label, sentences, cfg, problems):
    context, grammar_axioms, records = [], {"prolog": [], "tptp": [], "tffTypes": []}, []
    for index, sentence in enumerate(sentences):
        record, context, grammar_axioms = turn(sentence, index, context, grammar_axioms, cfg, problems, label)
        records.append(record)
    return records


def compare(label, expected, actual, problems):
    if expected is None:
        problems.append(f"{label}: no recorded expectation (run with --record)")
        return
    for index, (e, a) in enumerate(zip(expected, actual)):
        where = f"{label} turn {index} {(e or a or {}).get('sentence')!r}"
        if (e is None) != (a is None):
            problems.append(f"{where}: {'stopped' if a is None else 'ran'} now, "
                            f"{'stopped' if e is None else 'ran'} when recorded")
            continue
        if e is None:
            continue
        for key in ("readings", "grammar_axioms", "context"):
            if e[key] != a[key]:
                problems.append(f"{where}: {key} differ\n      recorded: {json.dumps(e[key])[:400]}\n"
                                f"      now:      {json.dumps(a[key])[:400]}")
        if len(e["checks"]) != len(a["checks"]):
            problems.append(f"{where}: {len(e['checks'])} checks recorded, {len(a['checks'])} now")
            continue
        for i, (ec, ac) in enumerate(zip(e["checks"], a["checks"])):
            differing = [j for j, (x, y) in enumerate(zip(ec["problems"], ac["problems"])) if x != y]
            if differing:
                j = differing[0]
                problems.append(f"{where}: check {i}: problem differs in .p file(s) {differing}\n"
                                f"      recorded: {ec['problems'][j][:300]}\n      now:      {ac['problems'][j][:300]}")
            if any(ec[k] != ac[k] for k in VERDICT):
                problems.append(f"{where}: check {i}: verdict differs: recorded "
                                f"{ {k: ec[k] for k in VERDICT} }, now { {k: ac[k] for k in VERDICT} }")
    if len(expected) != len(actual):
        problems.append(f"{label}: {len(expected)} turns recorded, {len(actual)} now")


def main(args):
    record = "--record" in args
    names = [a for a in args if a != "--record"] or list(DIALOGUES)
    unknown = [n for n in names if n not in DIALOGUES]
    if unknown:
        sys.exit(f"unknown dialogue(s) {unknown}; known: {list(DIALOGUES)}")
    cfg = settings()
    print(f"== chat (Prolog DRT): settings of {SETTINGS_BANK}: grammar {cfg['grammar']}, "
          f"prover {cfg['gswb'].get('prover')}, style {cfg['gswb'].get('outputstyle')}")
    call(f"{LIGER}/change_grammar", {"grammar": cfg["grammar"]})
    expected = json.load(open(EXPECTED)) if os.path.exists(EXPECTED) else {}

    results, actual = {}, {}
    for name in names:
        problems = []
        actual[name] = run_dialogue(name, DIALOGUES[name], cfg, problems)
        invariants_ok = not problems
        if not record:
            compare(name, expected.get(name), actual[name], problems)
        for p in problems:
            print("  DIFF " + p)
        last = actual[name][-1]
        verdicts = [tuple(c[k] for k in VERDICT) for c in (last or {}).get("checks", [])]
        print(f"  {'ok  ' if not problems else 'FAIL'} {name}: {len(DIALOGUES[name])} turns, "
              f"last turn's checks (consistent, informative, relevant): {verdicts}")
        results[name] = invariants_ok if record else not problems

    if record:
        if all(results.values()):
            expected.update(actual)
            with open(EXPECTED, "w") as f:
                json.dump(expected, f, indent=1, ensure_ascii=False)
                f.write("\n")
            print(f"recorded {list(actual)} in {EXPECTED}")
        else:
            print("not recorded: an invariant failed")
    print("\n" + "\n".join(f"{'PASS' if ok else 'FAIL'}  chat {name}" for name, ok in results.items()))
    return 0 if all(results.values()) else 1


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
