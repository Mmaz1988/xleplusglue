import shutil
import os
import subprocess
import re
import logging
import time
import traceback
from collections import namedtuple
from html import escape

import vampire_runs

# Level and handlers are configured once in logging_config, from the entrypoint.
logger = logging.getLogger(__name__)

# Same flag/env var as run_vampire.KEEP_TPTP_FILES -- read independently here rather than
# imported, since this module has no other dependency on run_vampire. When set, massacer()
# leaves each folder's .p files on disk instead of deleting them right after running Vampire.
KEEP_TPTP_FILES = os.getenv("VAMPIRE_KEEP_TPTP", "false").strip().lower() in ("1", "true", "yes", "on")

# Marker for the block append_result_summary() writes at the end of each .p file. Also used
# to strip a previous run's block, so re-running Vampire over the same file (the fmb -> casc
# retry in run_vampire._retry_undecided_with_casc) replaces the summary instead of stacking them.
SUMMARY_MARKER = "% ---- Vampire run ----"

# The four discourse checks (Blackburn & Bos), T the context and h the hypothesis:
#   cons_pos  T & h         satisfiable (a model)  -> consistent
#   cons_neg  T => ~h       valid (a refutation)   -> inconsistent
#   info_pos  ~(T => h)     satisfiable (a model)  -> informative
#   info_neg  T => h        valid (a refutation)   -> uninformative
# A positive check succeeds with a model, a negative one with a refutation. The negative
# checks test validity: they are written as conjectures and Vampire negates them itself, so
# both checks of a property search the same clause set (T & h, T & ~h). Must match
# ReasoningCheckType.tptpRole() in LFGxDRT, which builds the LFGxDRT-path formulas in exactly
# this shape. The order is the order of a reading's proof files.
CHECK_ROLES = {
    "info_pos_check": "axiom",
    "info_neg_check": "conjecture",
    "cons_pos_check": "axiom",
    "cons_neg_check": "conjecture",
}
# Each property's (positive, negative) check.
CONSISTENCY_CHECKS = ("cons_pos_check", "cons_neg_check")
INFORMATIVITY_CHECKS = ("info_pos_check", "info_neg_check")


BOXER = os.getenv("BOXER_PATH", "boxer")


class GrammarAxiomError(ValueError):
    """A grammar axiom (from a LiGER AXIOM annotation) could not be translated to TPTP."""


# A hyphenated word: two or more word-character runs joined by hyphens. TPTP's plain words
# have no hyphen, so such a name (pc-6082) must be quoted; a negative number (-1) has no word
# characters before its hyphen and is not one.
_HYPHENATED_WORD = re.compile(r"(?<![\w$'])[A-Za-z0-9_]+(?:-[A-Za-z0-9_]+)+(?![\w'])")


def quote_hyphenated_atoms(formula):
    """`formula` with every hyphenated word outside quotes quoted, as LFGxDRT's
    TptpSupport.quoteAtom quotes such a name: arg1(E,pc-6082) -> arg1(E,'pc-6082'). Already
    quoted names ('pc-6082') are left as they are. A Vampire input detail the grammar writer
    need not know: LiGER rules write names into TPTP axioms as they are (lower(strip(%p)))."""
    parts = re.split(r"('(?:[^'\\]|\\.|'')*')", formula)
    return "".join(part if index % 2 else _HYPHENATED_WORD.sub(lambda m: f"'{m.group(0)}'", part)
                   for index, part in enumerate(parts))


def wrap_hyphenated_words(text):
    pattern = r'\b[\w\d]+-[\w\d]+\b'
    return re.sub(pattern, lambda m: f"'{m.group(0)}'", text)


# Translates every axiom in one swipl process: one OK/ERR line per axiom, so a term that
# does not parse or translate is named instead of silently dropping out of the problem.
_AXIOM_TRANSLATOR = r"""
:- use_module('{boxer}/fol2fof').
:- use_module('{boxer}/fol2tff').
{drs_modules}
one(I, S, L) :-
    catch(( term_string(T, S), tr(T, L, F)
          -> format("OK\t~w\t~w~n", [I, F])
          ;  format("ERR\t~w\tno translation~n", [I]) ),
          E, format("ERR\t~w\t~q~n", [I, E])).
tr(T, L, F) :- T =.. [drs|_], !, betaConvert(T, C), resolveDrs(C, R), drs2fol(R, Fol), tptp(L, Fol, F).
tr(T, L, F) :- tptp(L, T, F).
tptp(fof, Fol, F) :- fol2fof_string(Fol, F).
tptp(tff, Fol, F) :- fol2tff_string(Fol, F).
"""
_DRS_MODULES = """:- use_module('{boxer}/betaConversionDRT').
:- use_module('{boxer}/presupDRT').
:- use_module('{boxer}/drs2fol').
"""


def _prolog_string(text):
    return '"' + text.replace("\\", "\\\\").replace('"', '\\"') + '"'


def translate_prolog_axioms(terms, logic, workdir, timeout=30):
    """Translates Prolog FOL/DRS axiom terms (LiGER AXIOM values) to TPTP formulas for
    `logic` ('fof' or 'tff'), in one swipl call. Returns {term: formula}. Raises
    GrammarAxiomError naming every term that could not be translated."""
    terms = list(dict.fromkeys(term.strip() for term in terms if term and term.strip()))
    if not terms:
        return {}
    os.makedirs(workdir, exist_ok=True)
    program = os.path.join(workdir, "grammar_axioms.pl")
    needs_drs = any(term.startswith("drs(") for term in terms)
    boxer = os.path.abspath(BOXER)
    with open(program, "w") as file:
        file.write(_AXIOM_TRANSLATOR.format(
            boxer=boxer, drs_modules=_DRS_MODULES.format(boxer=boxer) if needs_drs else ""))
        for index, term in enumerate(terms):
            file.write(f"ax({index}, {_prolog_string(term)}).\n")
    goal = f"forall(ax(I, S), one(I, S, {logic}))"
    try:
        completed = subprocess.run(["swipl", "-q", "-g", goal, "-t", "halt", program],
                                   capture_output=True, text=True, timeout=timeout)
    except subprocess.TimeoutExpired:
        raise GrammarAxiomError(f"translating {len(terms)} grammar axiom(s) to {logic} timed out")
    formulas, errors = {}, []
    for line in completed.stdout.splitlines():
        status, _, rest = line.partition("\t")
        index, _, detail = rest.partition("\t")
        if status == "OK" and index.isdigit():
            formulas[terms[int(index)]] = wrap_hyphenated_words(detail.strip())
        elif status == "ERR" and index.isdigit():
            errors.append(f"{terms[int(index)]}: {detail}")
    missing = [term for term in terms if term not in formulas
               and not any(error.startswith(term + ":") for error in errors)]
    errors += [f"{term}: no output from swipl ({completed.stderr.strip()[:300]})" for term in missing]
    if errors:
        raise GrammarAxiomError(f"grammar axiom(s) could not be translated to {logic}: "
                                + "; ".join(errors))
    return formulas


def grammar_axiom_lines(grammar_axioms, logic, prolog_translations):
    """The TPTP lines for one item's grammar axioms, encoded for this run's logic.

    grammar_axioms is LiGER's {prolog: [...], tptp: [...]}: TPTP formulas are used as
    written but for quote_hyphenated_atoms, Prolog terms via prolog_translations (from
    translate_prolog_axioms)."""
    grammar_axioms = grammar_axioms or {}
    formulas = [prolog_translations[term.strip()]
                for term in grammar_axioms.get("prolog") or [] if term and term.strip()]
    formulas += [quote_hyphenated_atoms(formula.strip()) for formula in grammar_axioms.get("tptp") or []
                 if formula and formula.strip()]
    formulas = list(dict.fromkeys(formulas))
    return "".join(f"{logic}(grammar_axiom{index}, axiom, ({formula})).\n"
                   for index, formula in enumerate(formulas))


# A tff type declaration in background axiom text: tff(name, type, body).
_TFF_TYPE_DECLARATION = re.compile(r"tff\(\s*[^,()]+?\s*,\s*type\s*,\s*(.*?)\)\s*\.", re.S)


def _split_type_declaration(body):
    """`symbol: signature` -> (symbol, signature with whitespace normalized). The symbol may
    be quoted ('pc-6082'), so its colon is the first one outside quotes."""
    body = body.strip()
    if body.startswith("'"):
        closing = body.find("'", 1)
        colon = body.find(":", closing + 1) if closing != -1 else -1
    else:
        colon = body.find(":")
    if colon <= 0:
        raise GrammarAxiomError(f"TFF type declaration without 'symbol: type': {body}")
    signature = " ".join(body[colon + 1:].split())
    if not signature:
        raise GrammarAxiomError(f"TFF type declaration without a type: {body}")
    return body[:colon].strip(), signature


def _type_key(signature):
    """Two signatures are the same type whatever their spacing."""
    return "".join(signature.split())


def grammar_type_lines(grammar_axioms, logic, background=""):
    """The tff type declarations for one item's grammar types (LiGER's `tffTypes`, TFF_TYPE
    values): each symbol once, before anything that uses it. fof has no types: none.

    A symbol the background axioms already declare with the same type is not declared again;
    the same symbol with two different types fails by name, rather than Vampire rejecting
    the problem or one of them silently winning."""
    if logic != "tff":
        return ""
    declared = {}
    for body in _TFF_TYPE_DECLARATION.findall(background or ""):
        symbol, signature = _split_type_declaration(body)
        declared[symbol] = (signature, "the background axioms")
    lines = []
    for body in (grammar_axioms or {}).get("tffTypes") or []:
        if not body or not body.strip():
            continue
        symbol, signature = _split_type_declaration(body)
        if symbol in declared:
            known, origin = declared[symbol]
            if _type_key(known) != _type_key(signature):
                raise GrammarAxiomError(f"{symbol} is declared as {known} by {origin} "
                                        f"and as {signature} by the grammar rules")
            continue
        declared[symbol] = (signature, "the grammar rules")
        lines.append(f"tff(grammar_type{len(lines)}, type, {symbol}: {signature}).\n")
    return "".join(lines)


def comment_line(value):
    """Flattens a value so it is safe on a single TPTP `%` comment line."""
    return " ".join(str(value).split())


def build_vampire_command(file_path, mode, timeout, vampire_path="bin"):
    """The exact argv Vampire is invoked with -- one definition, so the command recorded in
    the .p file summary cannot drift from the command that was actually run."""
    return [str(os.path.join(vampire_path, "vampire")), str(file_path), "-t", str(timeout)] + list(mode)


def append_result_summary(file_path, result, timeout, elapsed=None):
    """Appends how Vampire was called and what it answered to the .p file, as TPTP comments,
    and returns the file as it now stands (None if it could not be read or written).

    The .p files under tmp/ are kept for debugging (VAMPIRE_KEEP_TPTP); on their own they say
    nothing about the run they came from, so the verdict and the invocation are recorded next
    to the formulas that produced them. The returned text is what a client shows as the proof
    file, so it reads the same as a kept tmp file.
    """
    if not os.path.isfile(file_path):
        return None
    lines = [
        SUMMARY_MARKER,
        f"% command: {comment_line(' '.join(result.get('Command') or []) or 'Unknown')}",
        f"% time limit: {comment_line(timeout)}s"
        + (f" (returned after {elapsed:.2f}s)" if elapsed is not None else ""),
        f"% SZS status: {comment_line(result.get('SZS Status'))}",
        f"% termination reason: {comment_line(result.get('Termination Reason'))}",
        f"% termination phase: {comment_line(result.get('Termination Phase'))}",
        f"% finite model found: {comment_line(result.get('Finite Model Found'))}",
    ] + ([f"% error: {comment_line(result.get('Error'))}"] if result.get("Error") else [])
    try:
        with open(file_path) as file:
            content = file.read()
        marker_at = content.find(SUMMARY_MARKER)
        if marker_at != -1:
            content = content[:marker_at]
        content = content.rstrip("\n") + "\n\n" + "\n".join(lines) + "\n"
        with open(file_path, mode="w") as file:
            file.write(content)
        return content
    except OSError as error:
        # A summary is debugging sugar -- never let it take down a Vampire run.
        logger.warning("Could not write the run summary into %s: %s", file_path, error)
        return None


def generate_tptp_files(context, hypothesis, axioms="", logic="fof", output_folder = "tmp/current/"):
    """
    Generates TPTP files from a CSV file containing formulas p and q, including comments with the original formulas.

    Parameters:
    - csv_path (str): Path to the input CSV file with columns 'id', 'p', and 'q'.
    - output_folder (str): Directory where the TPTP files will be saved.
    - separator (str): The delimiter used in the CSV file (default is ';').
    """
    # Ensure the output directory exists
    os.makedirs(output_folder, exist_ok=True)

    # Define TPTP templates with placeholders for p and q
    # Every check but cons_pos carries q as a separate axiom, as the LFGxDRT path does; a
    # conjecture check is then the all-axiom problem q & ~X (axiom q + conjecture X).
    templates = {
        'info_pos_check': '{0}(context, axiom, ({q})).\n'
                          '{0}(info_pos_check, axiom, ~(({q}) => ({p}))).\n',
        'info_neg_check': '{0}(context, axiom, ({q})).\n'
                          '{0}(info_neg_check, conjecture, (({q}) => ({p}))).\n',
        'cons_pos_check': '{0}(cons_pos_check, axiom, ({q} & {p})).\n',
        'cons_neg_check': '{0}(context, axiom, ({q})).\n'
                          '{0}(cons_neg_check, conjecture, (({q}) => ~({p}))).\n'
    }
    q = context
    p = hypothesis
    # Generate and write TPTP files for each template
    files = []
    for suffix, template in templates.items():
        tptp_content = ""
        # read in axioms_file
        tptp_content += f"{axioms}\n\n"

        # The templates below bind q to the context and p to the hypothesis, so label
        # them that way round -- these comments used to print the context under "p =".
        tptp_content += f"% check = {suffix}\n"
        tptp_content += f"% q (context) = {comment_line(q)}\n"
        tptp_content += f"% p (hypothesis) = {comment_line(p)}\n"
        tptp_content += template.format(logic,q=q,p=p)
        filename = f"sem_{suffix}.p"
        file_path = os.path.join(output_folder, filename)
        logger.debug("Writing TPTP file %s with content:\n%s\n", file_path, tptp_content)

        files.append(tptp_content)

        with open(file_path, mode='w') as file:
            file.write(tptp_content)

    return files

def extract_vampire_info(output):
    """
    Extracts the termination reason, termination phase, whether a finite model was found, and the SZS status from Vampire's output.

    Parameters:
    - output (str): The standard output from Vampire.

    Returns:
    - termination_reason (str): The reason why Vampire stopped (e.g., Satisfiable, Refutation, Time limit, etc.).
    - termination_phase (str): The phase in which Vampire terminated (e.g., Saturation, Preprocessing).
    - finite_model_found (str): "True" if a finite model was found, "False" if explicitly stated otherwise, "Unknown" if no information is provided.
    - szs_status (str): The SZS status (e.g., "Satisfiable", "Theorem", "CounterSatisfiable", "Timeout").
    """
    # Extract the last termination reason
    termination_matches = re.findall(r"% Termination reason: (.+)", output)
    termination_reason = termination_matches[-1].strip() if termination_matches else "Unknown"

    # Terminantion reason refutation not found
    if "Refutation not found" in termination_reason:
        termination_reason = "Refutation not found"

    # Extract the last termination phase (if available)
    termination_phase_matches = re.findall(r"% Termination phase: (.+)", output)
    termination_phase = termination_phase_matches[-1].strip() if termination_phase_matches else "Unknown"

    # Extract all finite model mentions and take the last relevant occurrence
    finite_model_matches = re.findall(r"(Finite Model Found!|finite model not found)", output)
    if finite_model_matches:
        last_mention = finite_model_matches[-1]
        finite_model_found = "True" if last_mention == "Finite Model Found!" else "False"
    else:
        finite_model_found = "Unknown"

    # Extract the last SZS status
    szs_matches = re.findall(r"% SZS status (\w+) for", output)
    szs_status = szs_matches[-1].strip() if szs_matches else "Unknown"

    return termination_reason, termination_phase, finite_model_found, szs_status

# How Vampire says it could not read a problem (in auto input mode it tries TPTP, then SMT-LIB).
_INPUT_ERROR = re.compile(r"^%?\s*(parse error .*|User error: .*|Parser exception: .*)$", re.M)


def input_error(stdout, stderr=""):
    """Vampire's first complaint about its input (a TPTP parse error, a user error), or None."""
    match = _INPUT_ERROR.search(f"{stdout or ''}\n{stderr or ''}")
    return match.group(1).strip() if match else None


def bloodsuck(file_path, mode=["-sa", "fmb"], timeout=15,vampire_path="bin"):
    """
    Runs Vampire theorem prover on a single .p file and extracts relevant information.

    Parameters:
    - file_path (str): Path to the .p file.
    - mode (list): List of additional Vampire mode arguments.
    - timeout (int): Timeout in seconds for the Vampire process.

    Returns:
    - result (dict): A dictionary containing the extracted information.
    """
    filename = os.path.basename(file_path)
    command = build_vampire_command(file_path, mode, timeout, vampire_path)
    result = {
        "Filename": filename,
        # The invocation itself, so the summary written into the .p file (and any caller
        # reporting a verdict) can say which Vampire mode produced it.
        "Command": command,
        "Termination Reason": "Unknown",
        "Termination Phase": "Unknown",
        "Finite Model Found": "Unknown",
        "SZS Status": "Unknown"
    }

    logger.debug("Executing: %s", " ".join(command))
    # print("Executing: ", " ".join(command), "\r", flush=True)

    started_at = time.monotonic()
    try:
        # Run Vampire with timeout. Popen rather than subprocess.run so the batch run this
        # belongs to can kill it on cancel (vampire_runs) instead of waiting out the limit.
        process = subprocess.Popen(
            command,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            text=True,
        )
        vampire_runs.register_process(process)
        try:
            stdout, stderr = process.communicate(timeout=timeout)
        except subprocess.TimeoutExpired:
            process.kill()
            stdout, stderr = process.communicate()
            raise subprocess.TimeoutExpired(command, timeout, output=stdout, stderr=stderr)
        finally:
            vampire_runs.unregister_process(process)
        #Logg exit code
        logger.debug("Vampire exited with code: %s", process.returncode)

        run = vampire_runs.current_run()
        if run is not None and run.cancelled:
            result.update({"Termination Reason": "Cancelled", "Termination Phase": "Cancelled",
                           "SZS Status": "Cancelled"})
            return result

        # Extract information from the output
        output = stdout
        # print(f"Vampire Output: {output}")
        # print(f"Error output: {completed_process.stderr}")
        # logger.info("Vampire Output: %s" + output)
        # logger.debug("Error output: %s" + completed_process.stderr)
        # print(output)
        termination_reason, termination_phase, finite_model_found, szs_status = extract_vampire_info(output)

        # Update the result dictionary
        result.update({
            "Termination Reason": termination_reason,
            "Termination Phase": termination_phase,
            "Finite Model Found": finite_model_found,
            "SZS Status": szs_status
        })
        error = input_error(stdout, stderr)
        if error and szs_status not in SATISFIABLE + UNSATISFIABLE:
            # Vampire could not read the file: no answer about the formulas, never "assumed".
            logger.error("%s: Vampire could not read the problem: %s", filename, error)
            result.update({"Termination Reason": "Input error", "SZS Status": "InputError", "Error": error})

    except subprocess.TimeoutExpired as e:
        logger.warning("Vampire process timed out after %d seconds", timeout)
        result["Termination Reason"] = "Timeout"
        result["Termination Phase"] = "Timeout"
        result["Finite Model Found"] = "Unknown"
        result["SZS Status"] = "Timeout"
        if e.stdout:
            logger.warning("Partial STDOUT before timeout:\n%s", e.stdout)
        if e.stderr:
            logger.warning("Partial STDERR before timeout:\n%s", e.stderr)
    except Exception as e:
        #print stacktrace
        logger.error("An error occurred while running Vampire: %s", e)
        logger.error("Stacktrace: %s", traceback.format_exc())

        result["Termination Reason"] = f"Error: {e}"
        result["SZS Status"] = "InputError"
        result["Error"] = f"Vampire did not run: {e}"

    # The .p file with the run's summary block, for the client's proof-file view; massacer
    # deletes the folder afterwards unless VAMPIRE_KEEP_TPTP is set.
    result["Proof File"] = append_result_summary(file_path, result, timeout,
                                                 elapsed=time.monotonic() - started_at)

    return result

def massacer(folder_path, mode=["-sa", "fmb"], timeout=15, vampire_path="bin", filenames=None,
             cleanup=True):
    """
    Runs Vampire on the .p files in the given folder, in file name order.

    Parameters:
    - folder_path (str): Path to the folder containing .p files.
    - mode (list): List of additional Vampire mode arguments.
    - timeout (int): Timeout in seconds for each Vampire process.
    - filenames (iterable): Only these files of the folder; all .p files when None.
    - cleanup (bool): Delete the folder afterwards (unless VAMPIRE_KEEP_TPTP is set). A caller
      that runs the folder's files in several calls deletes it itself.

    Returns:
    - results (list): One result dict per file run (see bloodsuck).
    """
    results = []

    # Ensure the folder exists
    if not os.path.isdir(folder_path):
        logger.error("Folder '%s' does not exist.", folder_path)

    wanted = None if filenames is None else set(filenames)
    for filename in sorted(os.listdir(folder_path)):
        if filename.endswith(".p") and (wanted is None or filename in wanted):
            file_path = os.path.join(folder_path, filename)
            result = bloodsuck(file_path, mode, timeout, vampire_path)
            results.append(result)

    # delete all files from the run-specific output folder
    if cleanup and not KEEP_TPTP_FILES:
        shutil.rmtree(folder_path, ignore_errors=True)

    return results


# What a check's Vampire run says about the clause set it searched. For a conjecture check
# that set is the axioms and the negated conjecture, so Theorem is a refutation like
# Unsatisfiable, and CounterSatisfiable a model like Satisfiable. ContradictoryAxioms is a
# refutation that did not need the conjecture: the context and background axioms alone.
SATISFIABLE = ("Satisfiable", "CounterSatisfiable")
UNSATISFIABLE = ("Unsatisfiable", "Theorem")
UNDECIDED_SZS = ("Timeout", "Unknown", "GaveUp", "Cancelled")
INPUT_ERROR_SZS = "InputError"


def clause_set_status(result):
    """'sat', 'unsat', 'contradictory_axioms', 'error' (Vampire could not read the problem) or
    'undecided' for one check's result. The SZS status decides; without one, the termination
    reason."""
    szs = (result or {}).get("SZS Status")
    if szs == INPUT_ERROR_SZS:
        return "error"
    if szs in SATISFIABLE:
        return "sat"
    if szs in UNSATISFIABLE:
        return "unsat"
    if szs == "ContradictoryAxioms":
        return "contradictory_axioms"
    reason = (result or {}).get("Termination Reason")
    if reason == "Satisfiable":
        return "sat"
    if reason == "Refutation":
        return "unsat"
    return "undecided"


def decide_property(positive, negative):
    """(holds, evidence) for one property from its positive (model-building) and negative
    (validity) check. Both search the same clause set, so a model from either shows the
    property holds and a refutation from either that it fails.

    evidence: 'model' (a finite model was found), 'saturation' (satisfiable without a model,
    e.g. casc saturated), 'refuted', 'undecided', 'conflict' (a model and a refutation of the
    same clause set: a soundness alarm), 'contradictory_context' (the axioms alone are
    contradictory), 'error' (Vampire could not read a check's problem: no answer at all).
    holds is None for 'undecided', 'conflict' and 'error'."""
    checks = [result for result in (positive, negative) if result]
    statuses = [clause_set_status(result) for result in checks]
    if "error" in statuses:
        return None, "error"
    if "contradictory_axioms" in statuses:
        return False, "contradictory_context"
    models = [result for result, status in zip(checks, statuses) if status == "sat"]
    refuted = "unsat" in statuses
    if models and refuted:
        return None, "conflict"
    if models:
        found = any(result.get("Finite Model Found") == "True" for result in models)
        return True, "model" if found else "saturation"
    if refuted:
        return False, "refuted"
    return None, "undecided"


def check_name(filename):
    """'sem_cons_pos_check.p' -> 'cons_pos_check'."""
    name = os.path.basename(filename or "")
    name = name[len("sem_"):] if name.startswith("sem_") else name
    return name[:-len(".p")] if name.endswith(".p") else name


def results_by_check(data):
    return {check_name(result.get("Filename")): result for result in data or []}


def informativity_needed(consistency_results):
    """False when the consistency checks show the reading inconsistent. If the context is
    consistent and the reading is not, T => h is not valid: an inconsistent hypothesis never
    follows from its context, and its informativity is not computed (Blackburn & Bos's Curt
    drops inconsistent readings before testing informativity). Also false for a context that
    is contradictory on its own, where every hypothesis would follow."""
    by_name = results_by_check(consistency_results)
    holds, _ = decide_property(*(by_name.get(name) for name in CONSISTENCY_CHECKS))
    return holds is not False


DiscourseVerdict = namedtuple(
    "DiscourseVerdict",
    "consistent informative relevant consistency_evidence informativity_evidence")


def discourse_checks(data):
    """The verdict of one reading's check results (bloodsuck dicts, any order; without
    informativity results when informativity_needed said no).

    - consistent: False when the reading is refuted (or its context is contradictory);
      True with a model, and also when undecided (assumed) or in conflict (logged).
    - informative: None when not computed (an inconsistent reading: 'skipped') or in
      conflict; False when T => h is proved; True with a model, and also when undecided --
      the maxim of relevance (relevant=True, evidence 'assumed').
    - Either is None with evidence 'error' when Vampire could not read one of its checks'
      problems (a TPTP parse error): no verdict, and never one assumed.
    """
    by_name = results_by_check(data)
    for name, result in by_name.items():
        szs = result.get("SZS Status")
        if szs == "ContradictoryAxioms":
            logger.warning("%s: Vampire found the axioms (context and background axioms) "
                           "inconsistent on their own", result.get("Filename"))
        elif szs not in SATISFIABLE + UNSATISFIABLE + UNDECIDED_SZS + (INPUT_ERROR_SZS,):
            logger.warning("%s: unexpected SZS status %r, counted as undecided",
                           result.get("Filename"), szs)

    holds, consistency_evidence = decide_property(*(by_name.get(name) for name in CONSISTENCY_CHECKS))
    if consistency_evidence == "conflict":
        logger.warning("Consistency checks disagree on the same clause set (a model and a "
                       "refutation): %s", {name: by_name[name].get("SZS Status")
                                           for name in CONSISTENCY_CHECKS if name in by_name})
    consistent = None if consistency_evidence == "error" else holds is not False
    if consistency_evidence == "undecided":
        consistency_evidence = "assumed"

    if consistent is False:
        return DiscourseVerdict(False, None, False, consistency_evidence, "skipped")

    holds, informativity_evidence = decide_property(*(by_name.get(name) for name in INFORMATIVITY_CHECKS))
    if informativity_evidence == "conflict":
        logger.warning("Informativity checks disagree on the same clause set (a model and a "
                       "refutation): %s", {name: by_name[name].get("SZS Status")
                                           for name in INFORMATIVITY_CHECKS if name in by_name})
    if informativity_evidence == "undecided":
        return DiscourseVerdict(consistent, True, True, consistency_evidence, "assumed")
    return DiscourseVerdict(consistent, holds, False, consistency_evidence, informativity_evidence)


# Rows of the glyph: (check, superscript, the check's question, what success says).
GLYPH_ROWS = [
    ("cons_pos_check", "+", "T ∧ h satisfiable?", "▲ yes, a model: consistent"),
    ("cons_neg_check", "-", "T → ¬h valid?", "▲ yes, a refutation: inconsistent"),
    ("info_pos_check", "+", "¬(T → h) satisfiable?", "▲ yes, a model: informative"),
    ("info_neg_check", "-", "T → h valid?", "▲ yes, a refutation: uninformative"),
]
# Every row draws its own test's outcome: green ▲ the test succeeded, red ▼ it failed,
# yellow undecided. A positive check succeeds with a model, a negative one with a refutation,
# so GLYPH_SYMBOLS (written for the positive rows: a model is ▲) is flipped on the negative
# rows. Both checks of a property search the same clause set, so where both are decided
# their rows show opposite symbols.
GLYPH_SYMBOLS = {
    "Satisfiable": ("▲", "green", 16),
    "CounterSatisfiable": ("▲", "green", 16),
    "Theorem": ("▼", "red", 16),
    "ContradictoryAxioms": ("▼", "red", 16),
    "Refutation": ("▼", "red", 16),
    "Refutation not found": ("●", "yellow", 18),
    "Unknown": ("●", "yellow", 18),
    "Unsatisfiable": ("▼", "red", 16),
    "True": ("▲", "green", 16),
    "False": ("▼", "red", 16),
    "InputError": ("✖", "red", 16),
    "Input error": ("✖", "red", 16),
    "Timeout": ("■", "yellow", 16),
    "Time limit": ("■", "yellow", 16),
}
GLYPH_COLUMNS = ["Termination Reason", "SZS Status", "Finite Model Found"]
GLYPH_SUCCESS = ("\u25b2", "green", 16)
GLYPH_FAILURE = ("\u25bc", "red", 16)


def glyph_symbol(value, negative):
    """(symbol, colour, size) of one cell; on a negative check's row a model is the test's
    failure and a refutation its success."""
    symbol = GLYPH_SYMBOLS.get(value, ("?", "black", 16))
    if negative and symbol[:2] == GLYPH_SUCCESS[:2]:
        return GLYPH_FAILURE
    if negative and symbol[:2] == GLYPH_FAILURE[:2]:
        return GLYPH_SUCCESS
    return symbol


# Which glyph generate_svg_glyph draws: "grid" (one cell per check, 2 x 2) or "columns" (one
# row per check, three cells: termination reason, SZS status, finite model found).
GLYPH_STYLE = os.getenv("VAMPIRE_GLYPH_STYLE", "grid").strip().lower()


def generate_svg_glyph(data, verdict=None, style=None):
    """One reading's four checks as an inline SVG, in GLYPH_STYLE (or `style`)."""
    if (style or GLYPH_STYLE) == "columns":
        return generate_columns_glyph(data, verdict)
    return generate_grid_glyph(data, verdict)


# Grid cells: (property, check, sign, question, what success says).
GRID_CELLS = [
    ("C", "cons_pos_check", "+", "T \u2227 h satisfiable?", "yes, a model: consistent"),
    ("C", "cons_neg_check", "-", "T \u2192 \u00ach valid?", "yes, a refutation: inconsistent"),
    ("I", "info_pos_check", "+", "\u00ac(T \u2192 h) satisfiable?", "yes, a model: informative"),
    ("I", "info_neg_check", "-", "T \u2192 h valid?", "yes, a refutation: uninformative"),
]


# Succeeded is blue, not green: red/green is the pair most colour vision deficiencies merge.
GRID_SUCCESS_COLOUR = "#1565c0"


def grid_cell(result, negative):
    """(symbol, colour, filled, what it says) for one check. Direction and colour are the
    test's outcome: blue \u25b2 succeeded, red \u25bc failed. Filled is a decisive answer; hollow
    \u25b3 is the one weak answer, a positive check (one of the two that expect a model) found
    satisfiable without a finite model (saturation). Yellow \u25a0 time limit, \u25cf no answer;
    grey \u2013 not run."""
    if result is None:
        return "\u2013", "#9e9e9e", True, "not run: inconsistent reading"
    status = clause_set_status(result)
    if status == "error":
        return "\u2013", "#b71c1c", True, "error: " + (result.get("Error") or "Vampire could not read the problem")
    if status == "undecided":
        timed_out = (result.get("SZS Status") == "Timeout"
                     or result.get("Termination Reason") in ("Timeout", "Time limit"))
        return ("\u25a0", "#e0b000", True, "time limit") if timed_out else ("\u25cf", "#e0b000", True, "no answer")
    refuted = status in ("unsat", "contradictory_axioms")
    if negative:
        return ("\u25b2", GRID_SUCCESS_COLOUR, True, "succeeded") if refuted else ("\u25bc", "red", True, "failed")
    if refuted:
        return "\u25bc", "red", True, "failed (refuted)"
    if result.get("Finite Model Found") == "True":
        return "\u25b2", GRID_SUCCESS_COLOUR, True, "succeeded"
    return "\u25b3", GRID_SUCCESS_COLOUR, False, "succeeded (satisfiable, no finite model)"


def grid_shape(symbol, color, filled, x, y):
    """A cell's symbol as an SVG shape centred on (x, y): exact geometry, the same in every
    font, a hollow triangle the same size as a filled one. data-symbol names the symbol."""
    half, rise = 9, 8   # a triangle 18 wide and 16 high
    if symbol in "\u25b2\u25b3\u25bc\u25bd":
        up = symbol in "\u25b2\u25b3"
        tip, base = (y - rise, y + rise) if up else (y + rise, y - rise)
        points = f"{x},{tip} {x - half},{base} {x + half},{base}"
        paint = (f'fill="{color}" stroke="black" stroke-width="2"' if filled
                 else f'fill="none" stroke="{color}" stroke-width="2.5"')
        return f'<polygon data-symbol="{symbol}" points="{points}" {paint} stroke-linejoin="round"/>'
    if symbol == "\u25a0":
        return (f'<rect data-symbol="{symbol}" x="{x - 5}" y="{y - 5}" width="10" height="10" '
                f'fill="{color}" stroke="black" stroke-width="2"/>')
    if symbol == "\u25cf":
        return f'<circle data-symbol="{symbol}" cx="{x}" cy="{y}" r="5" fill="{color}" stroke="black" stroke-width="2"/>'
    return (f'<line data-symbol="{symbol}" x1="{x - 6}" y1="{y}" x2="{x + 6}" y2="{y}" '
            f'stroke="{color}" stroke-width="2"/>')


def _mode_of(result):
    command = " ".join(result.get("Command") or [])
    return "casc" if "casc" in command else "fmb" if "fmb" in command else ""


def generate_grid_glyph(data, verdict=None):
    """
    The four checks as a 2 x 2 board in a 3 x 3 grid: a row per property (C consistency, I
    informativity), the positive check (+) left, the negative one (-) right, with the labels
    in the first row and column. Each cell draws its own test's outcome (grid_cell), so where
    both checks of a property are decided the row reads one success and one failure. Hovering
    a cell names its formula, the outcome and Vampire's literal answer; the glyph's own title
    names the verdict's evidence.

    Lines: only the two thick dashed ones separating the labels from the board, across the
    grid. A margin keeps neighbouring glyphs apart.
    """
    by_name = results_by_check(data)
    # Nine squares of one size: the labels' row and column are as large as the board's fields.
    cell, margin = 30, 6
    left = top = cell
    width = height = cell * 3

    # Empty space around the grid, so glyphs side by side (an ambiguous sentence's readings)
    # stay apart; the grid is drawn inside it.
    size = width + 2 * margin
    svg = (f'<svg width="{size}" height="{size}" xmlns="http://www.w3.org/2000/svg">'
           f'<g transform="translate({margin},{margin})">')
    if verdict is not None:
        svg += (f'<title>consistency: {escape(verdict.consistency_evidence)}; '
                f'informativity: {escape(verdict.informativity_evidence)}</title>')
    # The corner square: M when finite model building (fmb) ran on any of the checks -- also
    # one a casc retry decided after fmb left it open (its "FMB Ran" mark, run_vampire).
    fmb = [prop + sign for prop, name, sign, _, _ in GRID_CELLS
           if name in by_name and (_mode_of(by_name[name]) == "fmb" or by_name[name].get("FMB Ran"))]
    corner = ("model building (fmb) ran: " + ", ".join(fmb)) if fmb else "no model building: casc only"
    svg += (f'<g><title>{escape(corner)}</title><rect x="0" y="0" width="{cell}" height="{cell}" fill="white" '
            f'fill-opacity="0"/>' + (f'<text x="{cell // 2}" y="{cell // 2}" font-size="17" font-weight="bold" '
                                     f'fill="black" text-anchor="middle" dominant-baseline="middle">M</text>'
                                     if fmb else "") + '</g>')
    headers = (("+", "+ checks: satisfiability (they expect a model)"),
               ("\u2212", "\u2212 checks: validity (they expect a refutation)"))
    for column, (sign, title) in enumerate(headers):
        x = left + cell * column + cell // 2
        svg += (f'<text x="{x}" y="{cell // 2}" font-size="18" font-weight="bold" fill="black" '
                f'text-anchor="middle" dominant-baseline="middle"><title>{escape(title)}</title>{sign}</text>')
    for row, label in enumerate(("C", "I")):
        y = top + cell * row + cell // 2
        svg += (f'<text x="{cell // 2}" y="{y}" font-size="19" fill="black" font-weight="bold" '
                f'text-anchor="middle" dominant-baseline="middle">{label}</text>')
    thick = 'stroke="#424242" stroke-width="2" stroke-dasharray="5,3"'
    # The only lines: the two separating the labels from the board, edge to edge.
    svg += f'<line x1="0" y1="{top}" x2="{width}" y2="{top}" {thick}/>'
    svg += f'<line x1="{left}" y1="0" x2="{left}" y2="{height}" {thick}/>'
    for index, (prop, name, sign, question, success) in enumerate(GRID_CELLS):
        row, column = divmod(index, 2)
        result = by_name.get(name)
        symbol, color, filled, outcome = grid_cell(result, sign == "-")
        x = left + cell * column + cell // 2
        y = top + cell * row + cell // 2
        raw = "" if result is None else (
            f" \u00b7 {result.get('SZS Status')} / {result.get('Termination Reason')} / "
            f"finite model: {result.get('Finite Model Found')}" + (f" / {_mode_of(result)}" if _mode_of(result) else ""))
        tooltip = f"{prop}{sign} {question} {outcome}" + (f" ({success})" if outcome == "succeeded" else "") + raw
        tint = (f'<rect x="{x - cell // 2}" y="{y - cell // 2}" width="{cell}" height="{cell}" fill="#fdd8d8"/>'
                if outcome.startswith("error") else "")
        svg += f'<g><title>{escape(tooltip)}</title>{tint}{grid_shape(symbol, color, filled, x, y)}</g>'
    svg += "</g></svg>"
    return svg


def generate_columns_glyph(data, verdict=None):
    """
    A compact inline SVG of one reading's four checks: a Consistency block (C) above an
    Informativity block (I), each with its positive (+) and then its negative (-) check.
    Columns: termination reason, SZS status | finite model found, each drawn as the row's test
    outcome (green ▲ succeeded, red ▼ failed, yellow undecided). A check that was not run
    (informativity of an inconsistent reading) keeps its row, drawn as grey dashes. Hovering
    a row names its formula; the glyph's own title names the verdict's evidence.
    """
    by_name = results_by_check(data)

    padding = 5
    symbol_size = 16
    row_spacing, col_spacing = 18, 18
    superscript_size = 10
    superscript_x_offset = 18

    num_rows = len(GLYPH_ROWS)
    width = col_spacing * len(GLYPH_COLUMNS) + 34 + padding * 2
    height = row_spacing * num_rows + padding * 2

    svg = f'<svg width="{width}" height="{height}" xmlns="http://www.w3.org/2000/svg">'
    if verdict is not None:
        svg += (f'<title>consistency: {escape(verdict.consistency_evidence)}; '
                f'informativity: {escape(verdict.informativity_evidence)}</title>')

    for i, (name, superscript, question, success) in enumerate(GLYPH_ROWS):
        check = by_name.get(name)
        y = i * row_spacing + (row_spacing // 2) + padding
        tooltip = f"{superscript} {question} {success}" if check else \
            f"{superscript} {question} not checked: inconsistent reading"
        svg += f'<g><title>{escape(tooltip)}</title>'
        for j, column in enumerate(GLYPH_COLUMNS):
            x = j * col_spacing + (col_spacing // 2) + 15 + padding
            if check is None:
                svg += (f'<text x="{x}" y="{y}" font-size="{symbol_size}" fill="#9e9e9e" '
                        f'text-anchor="middle" dominant-baseline="middle">–</text>')
                continue
            symbol, color, size = glyph_symbol(check.get(column), superscript == "-")
            svg += (f'<text x="{x}" y="{y}" font-size="{size}" fill="{color}" stroke="black" '
                    f'stroke-width="1.5" text-anchor="middle" dominant-baseline="middle">{symbol}</text>')
        svg += (f'<text x="{width - superscript_x_offset - padding}" y="{y - 3}" '
                f'font-size="{superscript_size}" fill="black" text-anchor="middle">{superscript}</text>')
        svg += '</g>'

    # Dividing line between the Consistency and the Informativity block
    divider_y = row_spacing * 2 + padding - 2
    svg += f'<line x1="{padding}" y1="{divider_y}" x2="{width - padding - 10}" y2="{divider_y}" stroke="black" stroke-width="1"/>'

    # Vertical dashed divider after the first two columns
    vertical_divider_x = padding + col_spacing * 2 + 15
    svg += (f'<line x1="{vertical_divider_x}" y1="{padding}" '
            f'x2="{vertical_divider_x}" y2="{height - padding}" '
            f'stroke="black" stroke-width="1" stroke-dasharray="4,2"/>')

    svg += f'<text x="{padding + 5}" y="{divider_y - 3}" font-size="{symbol_size}" fill="black" font-weight="bold" text-anchor="middle">C</text>'
    svg += f'<text x="{padding + 5}" y="{divider_y + 14}" font-size="{symbol_size}" fill="black" font-weight="bold" text-anchor="middle">I</text>'

    svg += "</svg>"
    return svg
