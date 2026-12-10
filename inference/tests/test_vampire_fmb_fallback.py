"""Model building (fof) runs every check with finite model building. A check fmb cannot decide
is run again with casc, one check at a time, on the TPTP path the views use. Only the positive
checks (the two that expect a model) run with fmb; the negative ones run with casc right away.
The consistency checks run (and are retried) first; the informativity checks only for a
reading they do not show inconsistent.

fmb proves a check unsatisfiable only by ruling out every domain size up to a bound it derives
from the problem's sorts; with the nouns' existence postulates it derived none for basic-short
n8 and n15 and tried ever larger sizes until the time limit, on checks casc refutes at once
(2026-11-04). The legacy Prolog path retries the same way (it used to rerun everything on a
timeout majority). The vampire preference allow_fallback (default on) switches the retry off.

Vampire is faked out, so nothing needs to be running:

    lm/venv/bin/python inference/tests/test_vampire_fmb_fallback.py
"""
import os
import sys
import tempfile

_INFERENCE = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
sys.path.insert(0, os.path.dirname(_INFERENCE))  # the repo root, for Redis.http_compression in a checkout
sys.path.insert(0, _INFERENCE)

import run_vampire  # noqa: E402

CHECKS = {name: {"tptp": "p"} for name in ("info_pos_check", "info_neg_check", "cons_pos_check", "cons_neg_check")}


def check(condition, message):
    if not condition:
        raise AssertionError(message)
    print(f"  ok: {message}")


def run(fmb_statuses, fallback=True, legacy=False, proof_files_out=None, casc=None):
    """fmb_statuses: per check file, what fmb answers. casc answers `casc` (default Theorem)
    for every file it gets. Each fake run writes a proof file naming its mode, as bloodsuck's
    summary does."""
    calls = []
    casc = casc or {"SZS Status": "Theorem", "Termination Reason": "Refutation"}

    def fake_massacer(folder, mode, timeout, vampire_path, filenames=None, cleanup=True):
        files = sorted(f for f in os.listdir(folder) if f.endswith(".p")
                       and (filenames is None or f in filenames))
        calls.append((mode, files))
        def proof(f):
            with open(os.path.join(folder, f)) as file:
                return file.read() + f"% command: vampire {' '.join(mode)}\n"
        if mode == ["-sa", "fmb"]:
            return [{"Filename": f, "Proof File": proof(f), **fmb_statuses[f]} for f in files]
        return [{"Filename": f, "Proof File": proof(f), **casc} for f in files]

    original = run_vampire.massacer
    run_vampire.massacer = fake_massacer
    try:
        with tempfile.TemporaryDirectory() as folder:
            if legacy:
                proof_files, results = run_vampire.run_vampire_batch(
                    "q", "p", "", "fof", ["-sa", "fmb"], 3, folder + "/run", fallback)
            else:
                proof_files, results = run_vampire.run_tptp_vampire_batch(
                    CHECKS, "", "fof", ["-sa", "fmb"], 3, folder + "/run", "", fallback)
    finally:
        run_vampire.massacer = original
    if proof_files_out is not None:
        proof_files_out.extend(proof_files)
    return calls, {r["Filename"]: r["SZS Status"] for r in results}


TIME_LIMIT = {"SZS Status": "Unknown", "Termination Reason": "Time limit"}
DECIDED = {"SZS Status": "CounterSatisfiable", "Termination Reason": "Finite model found"}
REFUTED = {"SZS Status": "Theorem", "Termination Reason": "Refutation"}
FMB = ["-sa", "fmb"]
CASC = ["--mode", "casc"]
CONS = ["sem_cons_neg_check.p", "sem_cons_pos_check.p"]
INFO = ["sem_info_neg_check.p", "sem_info_pos_check.p"]


CONS_POS, CONS_NEG = ["sem_cons_pos_check.p"], ["sem_cons_neg_check.p"]
INFO_POS, INFO_NEG = ["sem_info_pos_check.p"], ["sem_info_neg_check.p"]


def test_only_the_positive_checks_run_with_fmb():
    calls, _ = run({f"sem_{name}.p": DECIDED for name in CHECKS}, casc=DECIDED)
    check(calls == [(FMB, CONS_POS), (CASC, CONS_NEG), (FMB, INFO_POS), (CASC, INFO_NEG)],
          "model building: the + checks with fmb, the - checks with casc right away")


def test_only_the_undecided_positive_checks_are_retried_with_casc():
    killed = {"SZS Status": "Timeout", "Termination Reason": "Timeout"}
    calls, results = run({"sem_cons_pos_check.p": DECIDED, "sem_info_pos_check.p": killed}, casc=REFUTED)
    check(calls == [(FMB, CONS_POS), (CASC, CONS_NEG), (FMB, INFO_POS), (CASC, INFO_POS), (CASC, INFO_NEG)],
          "casc retries the + check fmb left undecided; the - checks are not retried")
    check(results["sem_info_pos_check.p"] == "Theorem" and results["sem_cons_pos_check.p"] == "CounterSatisfiable",
          "its casc verdict replaces the fmb timeout; the decided one keeps fmb's")


def test_consistency_is_decided_before_informativity_runs():
    calls, _ = run({"sem_cons_pos_check.p": TIME_LIMIT, "sem_info_pos_check.p": DECIDED}, casc=REFUTED)
    check(calls == [(FMB, CONS_POS), (CASC, CONS_POS), (CASC, CONS_NEG)],
          "casc refutes the reading: inconsistent, informativity is not run")


def test_an_inconsistent_reading_does_not_run_informativity():
    proof_files = []
    calls, results = run({f"sem_{name}.p": REFUTED for name in CHECKS}, proof_files_out=proof_files, casc=REFUTED)
    check(calls == [(FMB, CONS_POS), (CASC, CONS_NEG)], "only the consistency checks run")
    check(set(results) == set(CONS), "two results")
    check(all(f.startswith(run_vampire.NOT_RUN_NOTE) for f in proof_files[:2])
          and not any(f.startswith(run_vampire.NOT_RUN_NOTE) for f in proof_files[2:]),
          "the informativity proof files say they were not run")


def test_no_retry_when_the_fallback_is_off():
    calls, results = run({f"sem_{name}.p": TIME_LIMIT for name in CHECKS}, fallback=False, casc=TIME_LIMIT)
    check(calls == [(FMB, CONS_POS), (CASC, CONS_NEG), (FMB, INFO_POS), (CASC, INFO_NEG)],
          "allow_fallback off: no retry; undecided consistency is assumed, so informativity runs")
    check(set(results.values()) == {"Unknown"}, "the undecided checks stay undecided")


def test_the_legacy_path_runs_the_same_way():
    statuses = {f"sem_{name}.p": DECIDED for name in CHECKS}
    statuses["sem_info_pos_check.p"] = TIME_LIMIT
    calls, _ = run(statuses, legacy=True, casc=DECIDED)
    check(calls == [(FMB, CONS_POS), (CASC, CONS_NEG), (FMB, INFO_POS), (CASC, INFO_POS), (CASC, INFO_NEG)],
          "the legacy (Prolog DRS) path: the same modes and the same retry")


def test_proof_files_are_the_run_files_in_check_order():
    statuses = {f"sem_{name}.p": DECIDED for name in CHECKS}
    statuses["sem_cons_pos_check.p"] = TIME_LIMIT
    proof_files = []
    run(statuses, proof_files_out=proof_files, casc=DECIDED)
    check([f.splitlines()[0] for f in proof_files] == [f"% check = {name}" for name in CHECKS],
          "one proof file per check, in info_pos, info_neg, cons_pos, cons_neg order")
    check(proof_files[2].endswith("% command: vampire --mode casc\n")
          and proof_files[0].endswith("% command: vampire -sa fmb\n")
          and proof_files[1].endswith("% command: vampire --mode casc\n"),
          "each carries the summary of the run that decided it: casc for the retried and the - checks")


def test_settings_default_the_fallback_on():
    check(run_vampire.vampire_settings({"logic_type": 0, "model_building": True})
          == ("fof", ["-sa", "fmb"], 45, True), "absent allow_fallback means on")
    check(run_vampire.vampire_settings({"logic_type": 0, "model_building": True,
                                        "allow_fallback": False})[3] is False, "false turns it off")


def main():
    tests = [value for name, value in sorted(globals().items()) if name.startswith("test_")]
    for test in tests:
        print(f"\n{test.__name__}")
        test()
    print(f"\n{len(tests)} test(s) passed.")

from script_tests import as_test_case  # noqa: E402

ScriptTests = as_test_case(globals())

if __name__ == "__main__":
    main()
