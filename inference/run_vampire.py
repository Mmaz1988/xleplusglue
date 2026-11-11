import os
import subprocess
from fastapi import FastAPI, HTTPException
from fastapi.middleware.cors import CORSMiddleware
from pydantic import BaseModel
import re
import traceback
import time
import shutil
import logging
import uuid

import vampire_runs


from vampire_call import (generate_tptp_files, massacer, generate_svg_glyph, discourse_checks,
                          informativity_needed, CONSISTENCY_CHECKS, INFORMATIVITY_CHECKS,
                          comment_line, CHECK_ROLES, translate_prolog_axioms, grammar_type_lines,
                          grammar_axiom_lines, wrap_hyphenated_words)
from vampire_models import VampireRequest, VampireResponse, Context, Item, Check, VampireMultipleRequest
from vampire_redis_calls import merge_and_save_last_session, load_vampire_progress, save_vampire_progress
from logging_config import session_log_file

# Level and handlers are configured once in logging_config, from the entrypoint.
logger = logging.getLogger(__name__)

vampire_command = 'vampire'

# Retrieve the helper file path from the environment variable
BOXER = os.getenv("BOXER_PATH", "boxer")

# Base directory every per-request scratch dir (_make_vampire_tmp_root) is created under.
# Bind-mount this (see Docker/docker-compose.yaml's `vampire` service) to inspect generated
# .p files from the host when KEEP_TPTP_FILES is on.
TPTP_BASE_DIR = "tmp"

# When set, _cleanup_tmp_root leaves each request's generated .p (TPTP) files on disk
# instead of deleting them right after the request finishes -- for inspecting exactly what
# was sent to Vampire. Off by default (matches the old always-delete behavior). Toggle via
# the VAMPIRE_KEEP_TPTP env var (Docker/docker-compose.yaml wires this to a compose var).
KEEP_TPTP_FILES = os.getenv("VAMPIRE_KEEP_TPTP", "false").strip().lower() in ("1", "true", "yes", "on")


class VampireCancelled(Exception):
    pass


def _safe_path_part(name) -> str:
    return re.sub(r"[^A-Za-z0-9_.-]+", "_", str(name)) or "_"


def _make_vampire_tmp_root(session_key: str, turn_index: int = None) -> str:
    """Builds this call's scratch/debug-output directory.

    With a real chat turn_index (single chat proof calls, once a real session_key/turn_index
    is supplied): tmp/<session_key>/turn-<NNN>/<call-uuid> -- so KEEP_TPTP_FILES output for
    a whole conversation lands under one session directory, grouped by turn, instead of one
    unrelated directory per proof call. Without turn_index (regression batch calls, or any
    caller not yet sending it): unchanged flat tmp/<session_key>-<uuid> layout.
    """
    safe_session_key = re.sub(r"[^A-Za-z0-9_.-]+", "_", session_key or "session")
    if turn_index is not None:
        turn_dir = os.path.join(TPTP_BASE_DIR, safe_session_key, f"turn-{turn_index:03d}")
        return os.path.join(turn_dir, uuid.uuid4().hex)
    return os.path.join(TPTP_BASE_DIR, f"{safe_session_key}-{uuid.uuid4().hex}")


def _cleanup_tmp_root(tmp_root=None):
    if tmp_root and not KEEP_TPTP_FILES:
        shutil.rmtree(tmp_root, ignore_errors=True)


def ensure_tptp_base_dir():
    """Makes sure TPTP_BASE_DIR exists, without touching anything already in it.

    A chat session's tmp/<session>/turn-<NNN>/ tree is now meant to persist for the whole
    conversation, which can outlive a single container lifetime (e.g. the vampire service
    restarting mid-conversation during development). This used to instead unconditionally
    wipe every child of TPTP_BASE_DIR on every startup (clear_tptp_base_dir) -- harmless
    under the old design, where each call got its own disposable UUID directory and nothing
    meaningful ever spanned a restart, but under the session/turn-scoped layout it silently
    destroyed already-completed turns the next time the container restarted. See
    docs/PIPELINE_STATUS.md for the incident this came from.
    """
    os.makedirs(TPTP_BASE_DIR, exist_ok=True)


def _vampire_session_key(request):
    return getattr(request, "session_key", "last_session")


def _update_vampire_progress(session_key, **updates):
    try:
        progress = load_vampire_progress(session_key)
    except Exception:
        progress = {"sessionKey": session_key}

    progress.update(updates)
    progress.setdefault("completedItemIds", [])
    progress.setdefault("changedItemIds", [])
    progress.setdefault("itemResults", {})
    progress.setdefault("itemCount", 0)
    progress.setdefault("proofCount", 0)
    progress.setdefault("totalItemCount", 0)
    progress["sessionKey"] = session_key
    try:
        save_vampire_progress(session_key, progress)
    except Exception:
        # Progress is telemetry. It must never take the run down with it -- a transient
        # Redis timeout (the store is single-worker and also serves multi-megabyte session
        # writes) used to propagate out of the batch loop and 500 the whole request,
        # leaving the record stuck on "running" forever. 2026-08-22.
        logger.warning("Unable to persist Vampire progress; continuing", exc_info=True)


def _ensure_not_cancelled(session_key=None):
    # The run's own cancel event (vampire_runs), not a flag on the progress record: the
    # client clears that record before each submission, which used to clear a pending
    # cancel with it. A request outside a batch run (chat's single request) has no run.
    run = vampire_runs.current_run()
    if run is not None and run.cancelled:
        raise VampireCancelled()


def _item_value(item, key, default=None):
    if isinstance(item, dict):
        return item.get(key, default)
    return getattr(item, key, default)


def _bundle_value(bundle, *keys, default=""):
    """First non-empty value among `keys`.

    The clients are TypeScript and send camelCase; this module was written expecting
    snake_case. `context_tptp` was read while both clients sent `contextTptp`, so the
    fof(context, axiom, ...) line was never emitted by a mechanism that looked wired up.
    Accept both spellings rather than pick a side and break the other caller.
    """
    for key in keys:
        value = _item_value(bundle, key, None)
        if value:
            return value
    return default


def generate_translated_check_files(checks, axioms="", logic="fof", output_folder="tmp/current/", context_tptp=""):
    os.makedirs(output_folder, exist_ok=True)
    files = []
    for name in ("info_pos_check", "info_neg_check", "cons_pos_check", "cons_neg_check"):
        formula = checks[name]["tptp"]
        context_axiom = f"{logic}(context, axiom, ({context_tptp})).\n" if context_tptp else ""
        # Same header the legacy Prolog path writes, so a kept .p file says what it is
        # without cross-referencing the request. Only q is available here: GSWB composes
        # p into each check formula itself and returns no standalone hypothesis TPTP.
        header = (f"% check = {name}\n"
                  f"% q (context) = {comment_line(context_tptp) if context_tptp else '(none sent)'}\n"
                  f"% p (hypothesis) = (not sent separately; folded into the check formula)\n")
        content = (f"{header}\n{axioms}\n\n{context_axiom}"
                   f"{logic}({name}, {CHECK_ROLES[name]}, ({formula})).\n")
        path = os.path.join(output_folder, f"sem_{name}.p")
        with open(path, "w") as file:
            file.write(content)
        files.append(content)
    return files


FMB = ["-sa", "fmb"]
CASC = ["--mode", "casc"]


def vampire_settings(preferences):
    """(logic type, Vampire mode, time limit in s, fallback) from a request's
    vampire_preferences. Model building runs fof's positive checks with finite model building
    (_run_files), everything else runs casc. `allow_fallback` (default on) lets a check fmb
    leaves undecided run again with casc (_retry_undecided_with_casc)."""
    preferences = preferences or {}
    logic_type = "fof" if str(preferences.get('logic_type', 0)) == '0' else "tff"
    model_building = preferences.get('model_building') is True
    vampire_mode = FMB if logic_type == "fof" and model_building else CASC
    max_duration = int(preferences.get('max_duration', 45))
    fallback = preferences.get('allow_fallback', True) is not False
    return logic_type, vampire_mode, max_duration, fallback


def run_tptp_vampire_batch(checks, axioms, logic_type, vampire_mode,
                           max_duration, output_folder, context_tptp="", fallback=True):
    generated = generate_translated_check_files(
        checks, axioms=axioms, logic=logic_type, output_folder=output_folder,
        context_tptp=context_tptp)
    return _run_check_files(generated, vampire_mode, max_duration, output_folder, fallback)


def _run_check_files(generated, vampire_mode, max_duration, output_folder, fallback):
    """Runs the check files written to `output_folder` (`generated`: their contents, in
    CHECK_ROLES order) and returns (proof files, results). The consistency checks run first;
    the informativity checks only when they do not show the reading inconsistent
    (vampire_call.informativity_needed), so an inconsistent reading has two results. A proof
    file is the .p file as Vampire ran it, with the run's summary block
    (vampire_call.append_result_summary) -- the same text a kept tmp file has; the generated
    text where Vampire wrote none (a cancel, or a check that was not run)."""
    files = dict(zip((f"sem_{name}.p" for name in CHECK_ROLES), generated))
    skipped = set()
    try:
        results = _run_files(CONSISTENCY_CHECKS, files, vampire_mode, max_duration, output_folder, fallback)
        if informativity_needed(results):
            results += _run_files(INFORMATIVITY_CHECKS, files, vampire_mode, max_duration,
                                  output_folder, fallback)
        else:
            skipped = {f"sem_{name}.p" for name in INFORMATIVITY_CHECKS}
    finally:
        if not KEEP_TPTP_FILES:
            shutil.rmtree(output_folder, ignore_errors=True)
    by_file = {result.get("Filename"): result for result in results}
    proof_files = [NOT_RUN_NOTE + content if filename in skipped
                   else (by_file.get(filename) or {}).get("Proof File") or content
                   for filename, content in files.items()]
    return proof_files, results


# Heads a check's proof file when the check was not run.
NOT_RUN_NOTE = "% Not run: the consistency checks show the reading inconsistent, so its informativity is not computed.\n"


def _run_files(names, files, vampire_mode, max_duration, output_folder, fallback):
    """Runs the checks `names` of the folder. With model building (fmb) only the positive
    checks -- the two that expect a model -- run with fmb, and with the fallback those it
    leaves undecided again with casc; the negative checks expect a refutation and run with
    casc right away (fmb proves unsatisfiability only by ruling out every domain size)."""
    def run(mode, selected):
        if not selected:
            return []
        found = massacer(output_folder, mode=mode, timeout=max_duration, vampire_path="bin",
                         filenames=[f"sem_{name}.p" for name in selected], cleanup=False)
        # A cancel kills the running process; what it left behind is not a verdict and must
        # not be recorded as one.
        _ensure_not_cancelled(None)
        return found

    if vampire_mode != FMB:
        return run(vampire_mode, names)
    positive = [name for name in names if name.endswith("_pos_check")]
    results = run(FMB, positive)
    if fallback:
        results = _retry_undecided_with_casc(results, files, max_duration, output_folder)
    return results + run(CASC, [name for name in names if name not in positive])


def _check(results, proof_files, assignment_id=""):
    """A reading's Check from its check results."""
    verdict = discourse_checks(data=results)
    return Check(glyph=generate_svg_glyph(results, verdict),
                 consistent=verdict.consistent,
                 informative=verdict.informative,
                 relevant=verdict.relevant,
                 consistency_evidence=verdict.consistency_evidence,
                 informativity_evidence=verdict.informativity_evidence,
                 proof_files=proof_files,
                 assignment_id=assignment_id)


def _undecided(result):
    return (result.get("SZS Status") in ("Timeout", "Unknown", "GaveUp")
            or result.get("Termination Reason") in ("Timeout", "Time limit"))


def _retry_undecided_with_casc(results, files, max_duration, output_folder):
    """Finite model building (model building, fof) proves a check unsatisfiable only by ruling
    out every domain size up to a bound it derives from the problem's sorts. When it derives
    none it tries ever larger sizes until the time limit, on checks a refutation settles at
    once: basic-short n8 with a noun's existence postulate (forall X (boxer(X) => exists E
    arg1(E,X))) tried sizes 1..169 in 300 s, where without it fmb stops after size 3; the
    logic needs no infinite domain, fmb's bound detection just finds no bound (2026-11-04).
    Each check fmb left undecided is run again with casc; its result, and its proof file's
    summary block, are casc's. `files`: each check file's generated content by file name.

    Only this call's undecided checks are run, each from its content in `files`: with
    VAMPIRE_KEEP_TPTP files of an earlier run stay in the retry folder, and they used to be
    run and taken over by file name, so an item got another item's verdicts (basic-short n10,
    "Butch is crazy.", judged against "All boxers are slow.", 2026-11-07). The consistency
    and the informativity checks are retried in separate calls into the same folder."""
    undecided = {result.get("Filename") for result in results if _undecided(result)}
    if not undecided:
        return results
    logger.info("fmb left %d of %d checks undecided; retrying them with casc", len(undecided), len(results))
    retry_folder = output_folder.rstrip("/") + "-casc"
    os.makedirs(retry_folder, exist_ok=True)
    for filename in undecided:
        with open(os.path.join(retry_folder, filename), "w") as file:
            file.write(files[filename])
    retried = {result.get("Filename"): result
               for result in massacer(retry_folder, mode=CASC, timeout=max_duration, vampire_path="bin",
                                      filenames=undecided, cleanup=False)}
    if not KEEP_TPTP_FILES:
        for filename in undecided:
            try:
                os.remove(os.path.join(retry_folder, filename))
            except OSError:
                pass
        try:
            os.rmdir(retry_folder)
        except OSError:
            pass
    _ensure_not_cancelled(None)
    # A retried check's result and proof file are casc's; the mark keeps that fmb ran first.
    for result in retried.values():
        result["FMB Ran"] = True
    return [retried.get(result.get("Filename"), result) if result.get("Filename") in undecided else result
            for result in results]


def _request_axioms(axioms, grammar_axioms, logic_type, prolog_translations):
    """The grammar's tff type declarations, then the background axioms (TPTP text, already
    encoded), then the grammar axioms encoded for this run's logic type. Types come first:
    everything after them may use the symbols they declare."""
    types = grammar_type_lines(grammar_axioms, logic_type, axioms)
    lines = grammar_axiom_lines(grammar_axioms, logic_type, prolog_translations)
    text = f"{axioms or ''}\n{lines}" if lines else (axioms or "")
    return f"{types}\n{text}" if types else text


def _translate_grammar_axioms(grammar_axiom_sets, logic_type, tmp_root):
    """One swipl call for the Prolog grammar axioms of every item in the request."""
    terms = [term for axioms in grammar_axiom_sets for term in (axioms or {}).get("prolog") or []]
    return translate_prolog_axioms(terms, logic_type, os.path.join(tmp_root, "grammar_axioms"))


def _single_lfgxdrt_request(request, tmp_root, logic_type, vampire_mode, max_duration, axioms, fallback):
    current_checks = []
    for index, tptp_bundle in enumerate(request.tptp_checks):
        checks = _item_value(tptp_bundle, "checks", tptp_bundle)
        output_folder = os.path.join(tmp_root, "tptp", str(index))
        proof_files, results = run_tptp_vampire_batch(
            checks, axioms, logic_type, vampire_mode,
            max_duration, output_folder,
            _bundle_value(tptp_bundle, "context_tptp", "contextTptp"), fallback)
        current_checks.append(_check(results, proof_files,
                                     _bundle_value(tptp_bundle, "assignment_id", "assignmentId")))

    return VampireResponse(
        context=[],
        active_indices=list(range(len(current_checks))),
        context_checks_mapping={i: check for i, check in enumerate(current_checks)})

# function for calling predicate with a specific knowledgebase and input
def useProlog(knowledgeBase, inputString):
    """
    Runs a Prolog knowledge base with a given input query.

    Improvements:
    - Uses `communicate()` instead of multiple `write()` calls.
    - Handles errors properly.
    - Ensures the Prolog process terminates correctly.
    - Uses a timeout to prevent hanging.
    """
    try:
        # Start Prolog
        with subprocess.Popen(['swipl'],
                              stdin=subprocess.PIPE,
                              stdout=subprocess.PIPE,
                              stderr=subprocess.PIPE,
                              text=True) as prolog:

            # Construct the full Prolog input as a single string
            prolog_input = f"{knowledgeBase}\n{inputString}\nhalt.\n"

            # Send the input and get the output
            stdout, stderr = prolog.communicate(prolog_input, timeout=10)

            # Handle output
            if stderr:
                logger.warning("Prolog errors: %s", stderr.strip())
            return stdout.strip() if stdout else None

    except subprocess.TimeoutExpired:
        logger.error("Prolog execution timed out.")
        return None
    except Exception as e:
        logger.error("Prolog execution failed: %s", e)
        return None

#merge two DRSs
def mergeDrs(firstOne, secondOne, tmp_root="tmp"):
    logger.debug("Merging DRSs: %s, %s", firstOne, secondOne)
    os.makedirs(tmp_root, exist_ok=True)
    merged_file = os.path.join(tmp_root, "mergedRes.txt")
    callToMerge = "presupDRT:printMerged(" + firstOne + "," + secondOne + ",'" + merged_file + "')."
    useProlog(f"[{os.path.join(BOXER,'presupDRT')}].",callToMerge)

    filepath = merged_file
    mergedRes = open(filepath, 'r').read()

    pattern = r"\d+? ((?:drs|merge)\(.*?\))\n"
    matches = re.findall(pattern, mergedRes, re.DOTALL)  # Use DOTALL to match across multiple lines
    logger.debug("Extracted merged Drs: %s", matches)

    if os.path.exists(merged_file):
        os.remove(merged_file)
    return matches

#print boxer output
def printDRS(Drs, tmp_root="tmp"):
    if not os.path.exists(tmp_root):
        os.makedirs(tmp_root, exist_ok=True)

    # logger.info("Trying to print DRS: %s", Drs)

    Drs = wrap_hyphenated_words(Drs)

    boxing_file = os.path.join(tmp_root, "boxing.txt")
    inputDrs = "printDrs:saveToFile(" + Drs + ",'" + boxing_file + "')."
    useProlog(f"[{os.path.join(BOXER,'printDrs')}].",inputDrs)

    filepath = boxing_file
    boxed = open(filepath, 'r').read()

    # logger.info("Generated following DRS: %s", boxed)

    if os.path.exists(boxing_file):
        os.remove(boxing_file)
    return boxed


def extract_drs_blocks(text):
    pattern = r"((?:drs|merge|alfa)\(.*?\))\n"
    matches = re.findall(pattern, text, re.DOTALL)  # Use DOTALL to match across multiple lines
    logger.debug("Extracted %d DRS blocks with %r: %s", len(matches), pattern, matches)
    return matches


# manipulate a string to be readable by vampire
def inputToFof(inputstring):
    fofstring = inputstring.replace("input_formula","fof")
    return fofstring


#convert drs to fol to tptp and get the vampire output from that
def conversion(formula, tptp_type="fof", tmp_root="tmp"):
    logger.debug("Converting formula to TPTP: %s", formula)
    os.makedirs(tmp_root, exist_ok=True)
    #if formula contains app or merge, resolve first.

    formulas = []

    resolve_file = os.path.join(tmp_root, "unpure.txt")
    if "app(" in formula or "merge(" in formula:
        logger.debug("Resolving application or merge in formula: %s", formula)
        resolve_input = "presupDRT:resolve2file(" + formula + ",'" + resolve_file + "')."
        useProlog(f"[{os.path.join(BOXER,'presupDRT')}].",resolve_input)
        #stip digits and whitespaces in the beginning (.e.g 1 drs(...))
        formula = open(resolve_file, 'r').read()
        pattern = r"\d+? (.*?)\n"
        formulas = re.findall(pattern, formula, re.DOTALL)  # Use DOTALL to match across multiple lines
        logger.debug("Resolved formula: %s", formulas)
    else:
        formulas = [formula]



    new_fols = []
    prologs = []
    #get prolog output of drs to fol
    for formula in formulas:
        drs2fol_file = os.path.join(tmp_root, "folly.txt")
        betterformula = "drs2fol:printfol(" + formula + ",'"+ drs2fol_file +"')."
        logger.debug("Calling Prolog to convert DRS to FOL: %s", betterformula)
        useProlog(f"[{os.path.join(BOXER,'drs2fol')}].",betterformula)
        logger.debug("Loading knowledge base [%s].", os.path.join(BOXER, 'drs2fol'))

        newfol = open(drs2fol_file, 'r').read()
        logger.debug("Function conversion generated following formula: %s", newfol)
        #now get TPTP string from Prolog
        fof_file = os.path.join(tmp_root, "fof.txt")

        # tptp conversion file
        tptp_prolog = ""
        betterfol = ""
        if tptp_type == "fof":
            betterfol = "fol2fof(" + newfol + ",'" + fof_file + "')."
            tptp_prolog = "fol2fof"
        else:
            betterfol = "fol2tff(" + newfol + ",'" + fof_file + "')."
            tptp_prolog = "fol2tff"
        # betterfol = "fol2tptp(" + newfol + ",'" +fof_file+"')."

        logger.debug("Calling Prolog to convert FOL to TPTP: %s", betterfol)
        useProlog(f"[{os.path.join(BOXER,tptp_prolog)}].",betterfol)

        data = open(fof_file, 'r').read()
        data = inputToFof(data)
        data = wrap_hyphenated_words(data)

        if newfol not in new_fols:
            new_fols.append(newfol)

        if data not in prologs:
            prologs.append(data)

        # delete tmp folders and content after use
        os.remove(drs2fol_file)
        os.remove(fof_file)

    os.remove(resolve_file) if os.path.exists(resolve_file) else None

    logger.debug("Generated TPTP formulas: %s", new_fols)

    return new_fols, prologs


def run_vampire_batch(ctx_tptp, hypothesis_tptp, axioms, logic_type, vampire_mode, max_duration,
                      output_folder, fallback=True):
    generated = generate_tptp_files(ctx_tptp, hypothesis_tptp, axioms=axioms, logic=logic_type,
                                    output_folder=output_folder)
    return _run_check_files(generated, vampire_mode, max_duration, output_folder, fallback)


#what a DRT input should look like
#class Formula(BaseModel):
#    formula: str
#   newformula: str

def single_vampire_request(request):
    session_key = _vampire_session_key(request)
    with session_log_file(session_key):
        return _single_vampire_request(request, session_key)


def _single_vampire_request(request, session_key):
    started_at = time.monotonic()
    tmp_root = _make_vampire_tmp_root(session_key, request.turn_index)
    new_context = []
    new_active_indices = []
    current_checks = []

    logger.info("Single Vampire request %s: contexts=%d, tptp_checks=%s",
                session_key, len(request.context or []), bool(request.tptp_checks))
    logger.debug("Received Vampire Request: %s", request)

    if request.tptp_checks:
        logic_type, vampire_mode, max_duration, fallback = vampire_settings(request.vampire_preferences)
        axioms = _request_axioms(
            request.axioms, request.grammar_axioms, logic_type,
            _translate_grammar_axioms([request.grammar_axioms], logic_type, tmp_root))
        result = _single_lfgxdrt_request(request, tmp_root, logic_type, vampire_mode, max_duration,
                                         axioms, fallback)
        _cleanup_tmp_root(tmp_root)
        logger.info("Single Vampire request %s finished (tptp checks) in %.1fs",
                    session_key, time.monotonic() - started_at)
        return result

    readings = extract_drs_blocks(request.hypothesis)
    logger.debug("Readings extracted: %s", readings)

    logic_type, vampire_mode, max_duration, fallback = vampire_settings(request.vampire_preferences)
    logger.debug("Using Vampire mode: %s (%s) with max duration: %d seconds",
                 vampire_mode, logic_type, max_duration)
    axioms = _request_axioms(
        request.axioms, request.grammar_axioms, logic_type,
        _translate_grammar_axioms([request.grammar_axioms], logic_type, tmp_root))

    hypotheses = []
    for reading in readings:
        prolog_hypotheses, fof_hypotheses = conversion(reading, tptp_type=logic_type, tmp_root=tmp_root)
        for prolog_hypothesis, fof_hypothesis in zip(prolog_hypotheses, fof_hypotheses):
            # fof_hypothesis = extract_fof(fof_hypothesis)
            context = Context(original=request.text, prolog_drs=reading, prolog_fol=prolog_hypothesis,
                              tptp=fof_hypothesis, box=printDRS(reading, tmp_root=tmp_root))
            hypotheses.append(context)

    if not request.context:
        new_context = hypotheses
        new_active_indices = [i for i in range(len(hypotheses))]
        logger.debug("No context provided; returning hypotheses")

    else:
        logger.debug("Context provided. Processing hypotheses.")
        logger.debug("First context: %s", request.context[0].tptp)

        active_contexts = request.context

        if request.active_indices:
            active_contexts = [ctx for i, ctx in enumerate(request.context) if i in request.active_indices]

        for ctx in active_contexts:
            for hypothesis in hypotheses:
                output_folder = os.path.join(tmp_root, "current")
                proof_files, results = run_vampire_batch(
                    ctx.tptp,
                    hypothesis.tptp,
                    axioms,
                    logic_type,
                    vampire_mode,
                    max_duration,
                    output_folder,
                    fallback,
                )
                logger.debug("Vampire Results: %s", results)

                check = _check(results, proof_files)
                consistent, informative = check.consistent, check.informative
                logger.debug("Consistent: %s, Informative: %s, Relevant: %s", consistent, informative, check.relevant)

                #Placeholder code
                if consistent and informative:
                    # Create new context
                    new_prolog = mergeDrs(ctx.prolog_drs,hypothesis.prolog_drs, tmp_root=tmp_root)
                    for prolog in new_prolog:
                        # Should be singleton lists because mergeDrs above already resolves ambiguities
                        prolog_hypotheses, fof_hypotheses = conversion(prolog,tptp_type=logic_type, tmp_root=tmp_root)
                        prolog_hypothesis = prolog_hypotheses[0]
                        fof_hypothesis = fof_hypotheses[0]
                        # fof_hypothesis = extract_fof(fof_hypothesis)
                        context = Context(original=ctx.original + " " + hypothesis.original,
                                          prolog_drs=prolog, prolog_fol=prolog_hypothesis,
                                          tptp=fof_hypothesis, box=printDRS(prolog, tmp_root=tmp_root))
                        if context not in new_context:
                            new_context.append(context)
                            current_checks.append(check)
                elif ctx not in new_context:
                    # Keep old context
                    new_context.append(ctx)
                    current_checks.append(check)

        new_active_indices = [i for i in range(len(new_context))]


    context_checks_mapping = {}
    # Create context_checks_mapping
    for i, check in enumerate(current_checks):
        context_checks_mapping[i] = check

    logger.debug("Returning Vampire Response: %s, %s, %s",
                 new_context, new_active_indices, context_checks_mapping)

    result = VampireResponse(context=new_context,
                                 active_indices=new_active_indices,
                                 context_checks_mapping=context_checks_mapping)
    _cleanup_tmp_root(tmp_root)
    logger.info("Single Vampire request %s finished: %d contexts, %d checks, %.1fs",
                session_key, len(new_context), len(context_checks_mapping),
                time.monotonic() - started_at)
    return result


def _run_tptp_item(nli_item, axioms, logic_type, vampire_mode,
                   max_duration, tmp_root, session_key, fallback, on_branch=None, item_id=None):
    """Runs an item's check bundles, each in its own folder tmp_root/tptp/<item>/<bundle>: the
    items of one batch share tmp_root, and a folder shared across items mixes their files."""
    checks = []
    branch_index = 0
    item_root = os.path.join(tmp_root, "tptp", _safe_path_part(item_id)) if item_id is not None \
        else os.path.join(tmp_root, "tptp")
    for tptp_bundle in _item_value(nli_item, "tptp_checks", []):
        _ensure_not_cancelled(session_key)
        branch_root = os.path.join(item_root, str(branch_index))
        tptp_checks = _item_value(tptp_bundle, "checks", tptp_bundle)
        proof_files, results = run_tptp_vampire_batch(
            tptp_checks, axioms, logic_type, vampire_mode,
            max_duration, branch_root,
            _bundle_value(tptp_bundle, "context_tptp", "contextTptp"), fallback)
        checks.append(_check(results, proof_files,
                             _bundle_value(tptp_bundle, "assignment_id", "assignmentId")))
        branch_index += 1
        if on_branch:
            on_branch(checks)
    return checks


# Define the Pydantic model for request validation
def multiple_vampire_request(request):
    """Raises vampire_runs.RunInProgress while another run of this session is active."""
    session_key = _vampire_session_key(request)
    run_id = getattr(request, "run_id", None) or uuid.uuid4().hex
    run = vampire_runs.start_run(session_key, run_id)
    try:
        with session_log_file(session_key):
            return _multiple_vampire_request(request, session_key, run_id)
    finally:
        vampire_runs.finish_run(run)


def _multiple_vampire_request(request, session_key, run_id):
    started_at = time.monotonic()
    tmp_root = _make_vampire_tmp_root(session_key)

    logic_type, vampire_mode, max_duration, fallback = vampire_settings(request.vampire_preferences)
    # One line per request instead of one per branch: the per-check subprocess
    # lines are at DEBUG, so this is what a default-level run reports.
    logger.info("Vampire request %s: items=%d, logic=%s, mode=%s, max duration=%ds, casc fallback=%s",
                session_key, len(request.nli_items), logic_type, vampire_mode, max_duration,
                "on" if fallback else "off")

    # Inference id to Check
    inference_results = {}
    # Items whose FULL check set (every TPTP branch, or every premise/hypothesis pair) has
    # finished -- distinct from inference_results, which gets an entry as soon as an item's
    # *first* branch/pair completes. itemCount used to be len(inference_results), so a
    # single multi-branch item (e.g. the 8-branch modus ponens case) reached "itemCount ==
    # totalItemCount" the instant its first branch finished, showing 100% long before the
    # run was actually done. proofCount (a Check per branch/pair, counted as they land) does
    # not have this problem and is left as-is.
    completed_item_ids = []
    # Per completed item, milliseconds from its start to its last check -- so a client can
    # name the slowest and fastest item of a run.
    item_timings_ms = {}

    persisted_item_ids = set()

    def persist_item(item_id):
        """Saves an item's checks to last_session, once. A run that stops mid-item saves
        the branches it has (persist_unfinished_items)."""
        checks = inference_results.get(item_id)
        if not checks:
            return
        persisted_item_ids.add(item_id)
        try:
            merge_and_save_last_session(
                session_key, {"results": {item_id: [item.dict() for item in checks]}})
        except Exception:
            logger.warning("Unable to persist last_session to Redis CRUD service", exc_info=True)

    def persist_unfinished_items():
        for item_id in list(inference_results):
            if item_id not in persisted_item_ids:
                persist_item(item_id)

    def complete_item(item_id, item_started_at):
        completed_item_ids.append(item_id)
        item_timings_ms[item_id] = int((time.monotonic() - item_started_at) * 1000)

    def snapshot_progress(state: str, active_item_id=None):
        _update_vampire_progress(
            session_key,
            runId=run_id,
            state=state,
            cancelRequested=(state == "cancelled"),
            activeItemId=active_item_id,
            itemCount=len(completed_item_ids),
            proofCount=sum(len(check_list) for check_list in inference_results.values()),
            completedItemIds=list(completed_item_ids),
            # Deliberately NOT the results themselves: they are already persisted to
            # last_session, nothing reads them back off the progress record, and copying
            # them here made every per-branch snapshot rewrite the whole run's output.
            itemResults={key: len(checks) for key, checks in inference_results.items()},
            itemTimingsMs=dict(item_timings_ms),
            totalItemCount=len(request.nli_items),
        )

    # Encoded once, up front, for this run's logic type: a grammar axiom that cannot be
    # translated fails the request by name instead of dropping out of every problem.
    prolog_translations = _translate_grammar_axioms(
        [_item_value(item, "grammar_axioms", {}) for item in request.nli_items.values()],
        logic_type, tmp_root)
    item_axioms = {
        item_id: _request_axioms(_item_value(item, "axioms", ""),
                                 _item_value(item, "grammar_axioms", {}),
                                 logic_type, prolog_translations)
        for item_id, item in request.nli_items.items()}

    snapshot_progress("running")

    try:
        for id, nli_item in request.nli_items.items():
            _ensure_not_cancelled(session_key)
            item_started_at = time.monotonic()
            # Presence of the key, not truthiness of its value: an lfgxdrt item whose
            # reading-pair preparation failed on the client (see nliPreparationFailures in
            # the regression component) is sent with tptp_checks=[] rather than omitted, so
            # this item still has zero checks to contribute, not "not a TPTP item". Treating
            # `[]` as falsy used to route it into the legacy Prolog/DRS branch below instead,
            # which assumes at least one premise and crashed the whole batch (including
            # every already-completed item's progress) on `premises[0]` of an empty list.
            if _item_value(nli_item, "tptp_checks", None) is not None:
                def _on_branch(checks_so_far, item_id=id):
                    # Progress per branch; results are saved once per item (persist_item):
                    # each save rewrites the whole last_session, and per branch that was
                    # 1569 rewrites of 25 MB in one lilt-bank run, enough to get Redis
                    # OOM-killed (2026-11-09).
                    inference_results[item_id] = checks_so_far
                    snapshot_progress("running", item_id)

                inference_results[id] = _run_tptp_item(
                    nli_item,
                    item_axioms[id],
                    logic_type,
                    vampire_mode,
                    max_duration,
                    tmp_root,
                    session_key,
                    fallback,
                    on_branch=_on_branch,
                    item_id=id)
                persist_item(id)
                complete_item(id, item_started_at)
                snapshot_progress("running", id)
                continue
            output_folder = os.path.join(tmp_root, "current")
            # merge premises into one drs

            if not nli_item.get('premises') or not nli_item.get('hypothesis'):
                # A malformed/empty item must not take the rest of the batch down with it --
                # everything already merged into last_session for prior items in this
                # request is otherwise lost to the resulting 500.
                logger.warning("Skipping NLI item %s: empty premises or hypothesis", id)
                inference_results[id] = []
                complete_item(id, item_started_at)
                snapshot_progress("running", id)
                continue

            if len(nli_item['premises']) > 1:
                while len(nli_item['premises']) > 1:
                    _ensure_not_cancelled(session_key)
                    logger.debug("Current premises to merge: %s and %s1 ", nli_item['premises'][0], nli_item['premises'][1])
                    first = extract_drs_blocks(nli_item['premises'][0]) if isinstance(nli_item['premises'][0], str) else nli_item['premises'][0]
                    second = extract_drs_blocks(nli_item['premises'][1]) if isinstance(nli_item['premises'][1], str) else nli_item['premises'][1]

                    merged_list = []

                    for reading1 in first:
                        for reading2 in second:
                            _ensure_not_cancelled(session_key)
                            merged = mergeDrs(reading1, reading2, tmp_root=tmp_root)
                            for drs in merged:
                                if drs not in merged_list:
                                    merged_list.append(drs)
                                    logger.debug("Updated merged list: %s", merged_list)

                    nli_item['premises'] = [merged_list] + nli_item['premises'][2:]

            else:
                nli_item['premises'] = [extract_drs_blocks(nli_item['premises'][0])]

            premise_semantics = nli_item['premises'][0]
            logger.debug("Premise semantics: %s", premise_semantics)

            # This might require fixing if there are multiple hyptheses
            hypothesis_semantics = []
            for item in nli_item['hypothesis']:
                _ensure_not_cancelled(session_key)
                hypothesis_semantics += extract_drs_blocks(item)

            logger.debug("Hypothesis semantics: %s", hypothesis_semantics)

            inference_checks = []

            #Efficiency addition so that each formula only has to be converted once
            p_conversions = {}
            h_conversions = {}

            for i,sem in enumerate(premise_semantics):
                _ensure_not_cancelled(session_key)
                prolog_premises, fof_premises = conversion(sem, tptp_type=logic_type, tmp_root=tmp_root)
                p_conversions[f'p_{i}'] = (prolog_premises, fof_premises)

            for j,sem in enumerate(hypothesis_semantics):
                _ensure_not_cancelled(session_key)
                prolog_hypotheses, fof_hypotheses = conversion(sem, tptp_type=logic_type, tmp_root=tmp_root)
                h_conversions[f'h_{j}'] = (prolog_hypotheses, fof_hypotheses)

            logger.debug("Premise conversions: %s", p_conversions)
            logger.debug("Hypothesis conversions: %s", h_conversions)

            for p_key in p_conversions.keys():
                for h_key in h_conversions.keys():
                    _ensure_not_cancelled(session_key)

                    prolog_premises, fof_premises = p_conversions[p_key]
                    prolog_hypotheses, fof_hypotheses = h_conversions[h_key]

                    for fof_premise in fof_premises:
                        for fof_hypothesis in fof_hypotheses:
                            _ensure_not_cancelled(session_key)
                            logger.debug("Processing premise: %s and hypothesis: %s", fof_premise, fof_hypothesis)
                            proof_files, results = run_vampire_batch(
                                fof_premise,
                                fof_hypothesis,
                                item_axioms[id],
                                logic_type,
                                vampire_mode,
                                max_duration,
                                output_folder,
                                fallback,
                            )
                            logger.debug("Vampire Results: %s", results)

                            check = _check(results, proof_files)
                            logger.debug("Consistent: %s, Informative: %s, Relevant: %s",
                                         check.consistent, check.informative, check.relevant)

                            inference_checks.append(check)
                            inference_results[id] = inference_checks
                            snapshot_progress("running", id)

            inference_results[id] = inference_checks
            persist_item(id)
            complete_item(id, item_started_at)
            snapshot_progress("running", id)

        snapshot_progress("completed")

        logger.info("Vampire request %s completed: %d items, %d check bundles, %.1fs",
                    session_key, len(inference_results),
                    sum(len(checks) for checks in inference_results.values()),
                    time.monotonic() - started_at)
        return {"status": "ok", "runId": run_id}
    except VampireCancelled:
        persist_unfinished_items()
        snapshot_progress("cancelled")
        logger.info("Vampire request %s cancelled after %d items, %d check bundles, %.1fs",
                    session_key, len(inference_results),
                    sum(len(checks) for checks in inference_results.values()),
                    time.monotonic() - started_at)
        # The record keeps saying "cancelled" for this run id rather than being deleted:
        # it is how the client learns the run has actually stopped.
        return {"status": "cancelled", "runId": run_id,
                "results": {key: [item.dict() for item in checks] for key, checks in inference_results.items()}}
    except Exception as failure:
        # A run that dies must SAY it died. Without this the progress record kept its last
        # "running" snapshot forever and the client polled it indefinitely -- the failure
        # presented as a run that had simply stopped making progress, with the real cause
        # (a Redis timeout under concurrent load) visible only in this service's log.
        logger.error("Vampire request %s failed after %d items", session_key,
                     len(completed_item_ids), exc_info=True)
        persist_unfinished_items()
        try:
            _update_vampire_progress(
                session_key,
                runId=run_id,
                state="failed",
                activeItemId=None,
                failure=f"{type(failure).__name__}: {failure}",
                itemCount=len(completed_item_ids),
                totalItemCount=len(request.nli_items),
            )
        except Exception:
            logger.warning("Unable to record the failure in Vampire progress", exc_info=True)
        raise
    finally:
        _cleanup_tmp_root(tmp_root)


"""
Utilities
"""




#Otter commands to potentially execute
#bin/vampire --mode model_check  eprover.p
#values for saturation_algorithm: fmb, otter
#bin/vampire --saturation_algorithm fmb  eprover.p

# def extract_fof(text):
#     pattern = r"fof\(\w+,\w+,(.*?)\)\s*"
#     match = re.search(pattern, text)
#     return match.group(1)
