"""The four discourse checks and their verdict (Blackburn & Bos; Session 4 of the course).

T the context, h the hypothesis:
  cons_pos  T & h      satisfiable -> consistent       cons_neg  T => ~h  valid -> inconsistent
  info_pos  ~(T => h)  satisfiable -> informative      info_neg  T => h   valid -> uninformative

The negative checks are TPTP conjectures, which Vampire negates: both checks of a property
search the same clause set, Theorem is a refutation like Unsatisfiable and CounterSatisfiable
a model like Satisfiable. An inconsistent reading's informativity is not computed.

Most tests need no Vampire binary. VampireTest runs the checks for real and needs the vampire
image (bin/vampire under the working directory); run there, from /vampire:
    python3 -m unittest discover -s /path/to/inference/tests -p 'test_conjecture_checks.py'
or from inference/ on the host for the rest:  python3 -m unittest tests.test_conjecture_checks
"""
import importlib.util
import os
import re
import sys
import tempfile
import unittest

sys.path.insert(0, os.path.dirname(os.path.dirname(os.path.abspath(__file__))))

from vampire_call import (CHECK_ROLES, DiscourseVerdict, discourse_checks, generate_svg_glyph,
                          generate_tptp_files, informativity_needed, input_error)

CHECK_NAMES = ["info_pos_check", "info_neg_check", "cons_pos_check", "cons_neg_check"]
CONJECTURE_CHECKS = {"info_neg_check", "cons_neg_check"}

MODEL = {"SZS Status": "Satisfiable", "Termination Reason": "Satisfiable", "Finite Model Found": "True"}
COUNTER_MODEL = {"SZS Status": "CounterSatisfiable", "Termination Reason": "Satisfiable", "Finite Model Found": "True"}
SATURATED = {"SZS Status": "Satisfiable", "Termination Reason": "Satisfiable", "Finite Model Found": "Unknown"}
UNSAT = {"SZS Status": "Unsatisfiable", "Termination Reason": "Refutation", "Finite Model Found": "Unknown"}
THEOREM = {"SZS Status": "Theorem", "Termination Reason": "Refutation", "Finite Model Found": "Unknown"}
TIMEOUT = {"SZS Status": "Timeout", "Termination Reason": "Time limit", "Finite Model Found": "Unknown"}
CONTRADICTORY = {"SZS Status": "ContradictoryAxioms", "Termination Reason": "Refutation", "Finite Model Found": "Unknown"}
INPUT_ERROR = {"SZS Status": "InputError", "Termination Reason": "Input error", "Finite Model Found": "Unknown",
               "Error": "parse error in \"x.p\", line 10: term or formula expected (text: -6082)"}
# What Vampire printed for arg1(E,pc-6082) (chat, 2026-11-11).
PARSE_ERROR_OUTPUT = """% Running in auto input_syntax mode. Trying TPTP
% Failed with
% parse error in "tmp/x/sem_cons_pos_check.p", line 10: term or formula expected (text: -6082)
% Trying SMTLIB2
Parser exception: unmatched left parenthesis in line 30 at
"""


def results(**statuses):
    return [{"Filename": f"sem_{name}_check.p", **status} for name, status in statuses.items()]


def roles(content):
    return dict(re.findall(r"^\w+\((\w+), (\w+),", content, flags=re.MULTILINE))


class CheckRolesTest(unittest.TestCase):
    def test_validity_checks_are_conjectures(self):
        self.assertEqual({name for name, role in CHECK_ROLES.items() if role == "conjecture"},
                         CONJECTURE_CHECKS)
        self.assertEqual(list(CHECK_ROLES), CHECK_NAMES)

    def test_legacy_writer_uses_the_roles_and_the_formulas(self):
        with tempfile.TemporaryDirectory() as folder:
            generate_tptp_files("dog(a)", "bark(a)", output_folder=folder)
            for name in CHECK_NAMES:
                with open(os.path.join(folder, f"sem_{name}.p")) as file:
                    content = file.read()
                file_roles = roles(content)
                self.assertEqual(file_roles[name], CHECK_ROLES[name], name)
                if name != "cons_pos_check":
                    self.assertEqual(file_roles.get("context"), "axiom", name)
            with open(os.path.join(folder, "sem_info_pos_check.p")) as file:
                self.assertIn("info_pos_check, axiom, ~((dog(a)) => (bark(a))))", file.read())
            with open(os.path.join(folder, "sem_info_neg_check.p")) as file:
                self.assertIn("info_neg_check, conjecture, ((dog(a)) => (bark(a))))", file.read())

    @unittest.skipUnless(importlib.util.find_spec("fastapi"), "run_vampire needs the service deps")
    def test_lfgxdrt_writer_uses_the_roles(self):
        from run_vampire import generate_translated_check_files
        checks = {name: {"tptp": "p(a)"} for name in CHECK_NAMES}
        with tempfile.TemporaryDirectory() as folder:
            generate_translated_check_files(checks, output_folder=folder, context_tptp="q(a)")
            for name in CHECK_NAMES:
                with open(os.path.join(folder, f"sem_{name}.p")) as file:
                    file_roles = roles(file.read())
                self.assertEqual(file_roles[name], CHECK_ROLES[name], name)
                self.assertEqual(file_roles["context"], "axiom", name)


class VerdictTest(unittest.TestCase):
    """The evidence table: what each combination of check outcomes says."""

    def verdict(self, **statuses):
        return discourse_checks(results(**statuses))

    def test_neutral_with_models(self):
        self.assertEqual(self.verdict(cons_pos=MODEL, cons_neg=COUNTER_MODEL, info_pos=MODEL, info_neg=COUNTER_MODEL),
                         DiscourseVerdict(True, True, False, "model", "model"))

    def test_entailment_is_a_refuted_informativity(self):
        self.assertEqual(self.verdict(cons_pos=MODEL, cons_neg=COUNTER_MODEL, info_pos=UNSAT, info_neg=THEOREM),
                         DiscourseVerdict(True, False, False, "model", "refuted"))

    def test_an_inconsistent_reading_skips_informativity(self):
        self.assertEqual(self.verdict(cons_pos=UNSAT, cons_neg=THEOREM),
                         DiscourseVerdict(False, None, False, "refuted", "skipped"))

    def test_either_check_of_a_property_decides_it(self):
        # The two checks search the same clause set: one refutation is a refutation.
        self.assertEqual(self.verdict(cons_pos=TIMEOUT, cons_neg=THEOREM).consistency_evidence, "refuted")
        self.assertFalse(self.verdict(cons_pos=UNSAT, cons_neg=TIMEOUT).consistent)
        verdict = self.verdict(cons_pos=MODEL, cons_neg=COUNTER_MODEL, info_pos=TIMEOUT, info_neg=THEOREM)
        self.assertEqual((verdict.informative, verdict.informativity_evidence), (False, "refuted"))
        verdict = self.verdict(cons_pos=MODEL, cons_neg=COUNTER_MODEL, info_pos=TIMEOUT, info_neg=COUNTER_MODEL)
        self.assertEqual((verdict.informative, verdict.informativity_evidence), (True, "model"))

    def test_satisfiable_without_a_model_is_saturation(self):
        verdict = self.verdict(cons_pos=SATURATED, cons_neg=TIMEOUT, info_pos=SATURATED, info_neg=TIMEOUT)
        self.assertEqual(verdict, DiscourseVerdict(True, True, False, "saturation", "saturation"))

    def test_undecided_is_assumed_consistent_and_informative(self):
        self.assertEqual(self.verdict(cons_pos=TIMEOUT, cons_neg=TIMEOUT, info_pos=TIMEOUT, info_neg=TIMEOUT),
                         DiscourseVerdict(True, True, True, "assumed", "assumed"))

    def test_a_model_and_a_refutation_of_one_clause_set_is_a_logged_conflict(self):
        with self.assertLogs("vampire_call", level="WARNING") as logs:
            verdict = self.verdict(cons_pos=MODEL, cons_neg=THEOREM, info_pos=MODEL, info_neg=THEOREM)
        self.assertEqual(verdict, DiscourseVerdict(True, None, False, "conflict", "conflict"))
        self.assertEqual(sum("disagree" in line for line in logs.output), 2)

    def test_a_contradictory_context_is_its_own_evidence(self):
        with self.assertLogs("vampire_call", level="WARNING") as logs:
            verdict = self.verdict(cons_pos=UNSAT, cons_neg=CONTRADICTORY)
        self.assertEqual(verdict, DiscourseVerdict(False, None, False, "contradictory_context", "skipped"))
        self.assertTrue(any("inconsistent on their own" in line for line in logs.output))

    def test_conjecture_and_axiom_spellings_of_an_outcome_agree(self):
        for satisfiable in (True, False):
            axiom_style = MODEL if satisfiable else UNSAT
            conjecture_style = COUNTER_MODEL if satisfiable else THEOREM
            self.assertEqual(self.verdict(cons_pos=MODEL, cons_neg=COUNTER_MODEL, info_pos=axiom_style, info_neg=axiom_style),
                             self.verdict(cons_pos=MODEL, cons_neg=COUNTER_MODEL, info_pos=axiom_style, info_neg=conjecture_style))

    def test_an_unexpected_status_is_logged(self):
        data = results(cons_pos=MODEL, cons_neg=COUNTER_MODEL, info_pos=MODEL, info_neg=COUNTER_MODEL)
        data[0]["SZS Status"] = "BogusStatus"
        with self.assertLogs("vampire_call", level="WARNING") as logs:
            discourse_checks(data)
        self.assertTrue(any("BogusStatus" in line for line in logs.output))

    def test_an_unreadable_problem_gives_no_verdict_and_is_never_assumed(self):
        verdict = self.verdict(cons_pos=INPUT_ERROR, cons_neg=INPUT_ERROR, info_pos=INPUT_ERROR, info_neg=INPUT_ERROR)
        self.assertEqual(verdict, DiscourseVerdict(None, None, False, "error", "error"))
        # One unreadable check of a property is enough: its partner may be a timeout.
        verdict = self.verdict(cons_pos=MODEL, cons_neg=COUNTER_MODEL, info_pos=TIMEOUT, info_neg=INPUT_ERROR)
        self.assertEqual((verdict.consistent, verdict.informative, verdict.informativity_evidence), (True, None, "error"))
        # An error is no refutation: informativity is still run.
        self.assertTrue(informativity_needed(results(cons_pos=INPUT_ERROR, cons_neg=INPUT_ERROR)))

    def test_vampires_complaint_about_its_input_is_found(self):
        self.assertEqual(input_error(PARSE_ERROR_OUTPUT),
                         'parse error in "tmp/x/sem_cons_pos_check.p", line 10: term or formula expected (text: -6082)')
        self.assertIsNone(input_error("% SZS status Theorem for x\n% Termination reason: Refutation\n"))

    def test_informativity_is_needed_unless_the_reading_is_shown_inconsistent(self):
        self.assertFalse(informativity_needed(results(cons_pos=UNSAT, cons_neg=THEOREM)))
        self.assertFalse(informativity_needed(results(cons_pos=TIMEOUT, cons_neg=CONTRADICTORY)))
        self.assertTrue(informativity_needed(results(cons_pos=MODEL, cons_neg=COUNTER_MODEL)))
        self.assertTrue(informativity_needed(results(cons_pos=TIMEOUT, cons_neg=TIMEOUT)))


class GlyphTest(unittest.TestCase):
    def rows(self, svg):
        return re.findall(r"<g><title>(.*?)</title>(.*?)</g>", svg)

    def test_rows_are_c_plus_c_minus_i_plus_i_minus(self):
        data = results(info_neg=THEOREM, info_pos=UNSAT, cons_neg=COUNTER_MODEL, cons_pos=MODEL)
        svg = generate_svg_glyph(data, discourse_checks(data), style="columns")
        rows = self.rows(svg)
        self.assertEqual([title.split(" ")[0] for title, _ in rows], ["+", "-", "+", "-"])
        self.assertIn("T ∧ h satisfiable?", rows[0][0])
        self.assertIn("T → h valid?", rows[3][0])
        self.assertIn("<title>consistency: model; informativity: refuted</title>", svg)
        self.assertNotIn("?</text>", svg)

    def outcomes(self, **statuses):
        """Per glyph row: '+' if its decided cells all say the test succeeded, '-' if they all
        say it failed, '–' for a check that was not run."""
        data = results(**statuses)
        marks = []
        for _, cells in self.rows(generate_svg_glyph(data, discourse_checks(data), style="columns")):
            symbols = set(re.findall(r">([▲▼●■–])</text>", cells))
            decided = symbols & {"▲", "▼"}
            marks.append("–" if symbols == {"–"} else "+" if decided == {"▲"} else "-" if decided == {"▼"} else "?")
        return "".join(marks)

    def test_each_row_draws_its_own_tests_outcome(self):
        # Rows C+ C- I+ I-. Both checks of a property are decided, so their rows are opposite.
        self.assertEqual(self.outcomes(cons_pos=MODEL, cons_neg=COUNTER_MODEL, info_pos=MODEL, info_neg=COUNTER_MODEL),
                         "+-+-", "neutral")
        self.assertEqual(self.outcomes(cons_pos=MODEL, cons_neg=COUNTER_MODEL, info_pos=UNSAT, info_neg=THEOREM),
                         "+--+", "entailment")
        self.assertEqual(self.outcomes(cons_pos=UNSAT, cons_neg=THEOREM), "-+––", "contradiction")
        data = results(cons_pos=MODEL, cons_neg=COUNTER_MODEL, info_pos=UNSAT, info_neg=THEOREM)
        rows = self.rows(generate_svg_glyph(data, style="columns"))
        self.assertIn('fill="green"', rows[3][1])   # T => h proved: the negative test succeeded
        self.assertNotIn('fill="green"', rows[2][1])

    def test_an_inconsistent_readings_informativity_rows_are_grey_dashes(self):
        data = results(cons_pos=UNSAT, cons_neg=THEOREM)
        rows = self.rows(generate_svg_glyph(data, discourse_checks(data), style="columns"))
        self.assertEqual(len(rows), 4)
        for title, cells in rows[2:]:
            self.assertIn("not checked: inconsistent reading", title)
            self.assertEqual(cells.count("–</text>"), 3)
            self.assertNotIn("▲", cells)
            self.assertNotIn("▼", cells)

    def test_every_status_combination_draws_known_symbols(self):
        statuses = [MODEL, COUNTER_MODEL, SATURATED, UNSAT, THEOREM, TIMEOUT, CONTRADICTORY]
        for status in statuses:
            data = results(cons_pos=status, cons_neg=status, info_pos=status, info_neg=status)
            for style in ("grid", "columns"):
                self.assertNotIn("?</text>", generate_svg_glyph(data, discourse_checks(data), style=style), status)


class GridGlyphTest(unittest.TestCase):
    def cells(self, **statuses):
        data = results(**statuses)
        svg = generate_svg_glyph(data, discourse_checks(data), style="grid")
        return re.findall(r'<g><title>([^<]*)</title>(?:<rect [^>]*/>)?<\w+ data-symbol="(.)"', svg)

    def symbols(self, **statuses):
        return "".join(symbol for _, symbol in self.cells(**statuses))

    def test_cells_are_c_plus_c_minus_i_plus_i_minus_and_each_row_has_one_success(self):
        # Cells C+ C- I+ I-: a success is up, a failure down.
        self.assertEqual(self.symbols(cons_pos=MODEL, cons_neg=COUNTER_MODEL, info_pos=MODEL, info_neg=COUNTER_MODEL),
                         "▲▼▲▼", "neutral")
        self.assertEqual(self.symbols(cons_pos=MODEL, cons_neg=COUNTER_MODEL, info_pos=UNSAT, info_neg=THEOREM),
                         "▲▼▼▲", "entailment")
        self.assertEqual(self.symbols(cons_pos=UNSAT, cons_neg=THEOREM), "▼▲––", "contradiction")
        titles = [title.split(" ")[0] for title, _ in self.cells(cons_pos=MODEL, cons_neg=COUNTER_MODEL,
                                                                 info_pos=MODEL, info_neg=COUNTER_MODEL)]
        self.assertEqual(titles, ["C+", "C-", "I+", "I-"])

    def test_hollow_is_only_a_positive_check_satisfiable_without_a_finite_model(self):
        # Every decisive answer is filled; hollow is the one weak answer: a positive check
        # (one that expects a model) satisfiable without a finite model.
        self.assertEqual(self.symbols(cons_pos=SATURATED, cons_neg=dict(COUNTER_MODEL, **{"Finite Model Found": "Unknown"}),
                                      info_pos=SATURATED, info_neg=TIMEOUT), "△▼△■")
        self.assertEqual(self.symbols(cons_pos=MODEL, cons_neg=COUNTER_MODEL, info_pos=UNSAT, info_neg=THEOREM)[2:], "▼▲")

    def test_a_cell_names_vampires_literal_answer(self):
        title = self.cells(cons_pos=MODEL, cons_neg=COUNTER_MODEL, info_pos=UNSAT, info_neg=THEOREM)[3][0]
        self.assertIn("T → h valid? succeeded (yes, a refutation: uninformative)", title)
        self.assertIn("Theorem / Refutation / finite model: Unknown", title)
        self.assertIn("not run", self.cells(cons_pos=UNSAT, cons_neg=THEOREM)[2][0])

    def test_the_corner_says_whether_model_building_ran(self):
        def corner(**statuses):
            data = results(**statuses)
            svg = generate_svg_glyph(data, style="grid")
            return re.search(r"<g><title>([^<]*)</title><rect[^>]*/>(.*?)</g>", svg).groups()
        fmb = dict(MODEL, Command=["bin/vampire", "x.p", "-sa", "fmb"])
        casc = dict(MODEL, Command=["bin/vampire", "x.p", "--mode", "casc"])
        title, mark = corner(cons_pos=fmb, cons_neg=casc)
        self.assertIn("model building (fmb) ran: C+", title)
        self.assertIn(">M</text>", mark)
        title, mark = corner(cons_pos=casc, cons_neg=casc)
        self.assertEqual((title, mark), ("no model building: casc only", ""))
        # A casc retry of a check fmb left open still counts: fmb ran on it.
        title, _ = corner(cons_pos=dict(casc, **{"FMB Ran": True}), cons_neg=casc)
        self.assertIn("C+", title)

    def test_succeeded_is_blue_not_green(self):
        svg = generate_svg_glyph(results(cons_pos=MODEL, cons_neg=THEOREM), style="grid")
        self.assertIn('fill="#1565c0"', svg)
        self.assertNotIn('fill="green"', svg)

    def test_filled_and_hollow_triangles_have_the_same_geometry(self):
        def points(**statuses):
            svg = generate_svg_glyph(results(**statuses), style="grid")
            return re.findall(r'<polygon data-symbol="(.)" points="([^"]*)"', svg)
        filled, = [p for symbol, p in points(cons_pos=MODEL) if symbol == "▲"]
        hollow, = [p for symbol, p in points(cons_pos=SATURATED) if symbol == "△"]
        self.assertEqual(filled, hollow)

    def test_an_unreadable_check_is_a_red_tinted_dash_naming_the_error(self):
        data = results(cons_pos=INPUT_ERROR, cons_neg=INPUT_ERROR, info_pos=INPUT_ERROR, info_neg=INPUT_ERROR)
        svg = generate_svg_glyph(data, discourse_checks(data), style="grid")
        self.assertEqual(svg.count('fill="#fdd8d8"'), 4)
        self.assertEqual(self.symbols(cons_pos=INPUT_ERROR, cons_neg=INPUT_ERROR), "––––")
        self.assertIn("error: parse error in", self.cells(cons_pos=INPUT_ERROR, cons_neg=MODEL)[0][0])
        self.assertIn("consistency: error", svg)

    def test_the_grid_is_square(self):
        svg = generate_svg_glyph(results(cons_pos=MODEL, cons_neg=COUNTER_MODEL), style="grid")
        width, height = map(int, re.search(r'width="(\d+)" height="(\d+)"', svg).groups())
        self.assertLessEqual(abs(width - height), 3)


VAMPIRE = os.path.join("bin", "vampire")


@unittest.skipUnless(os.path.exists(VAMPIRE) and importlib.util.find_spec("fastapi"),
                     "needs the vampire image (bin/vampire, service deps)")
class VampireTest(unittest.TestCase):
    """The slides' examples through the whole gated path, with real Vampire runs."""

    CASES = [
        # (context, hypothesis, consistent, informative, NLI label)
        ("happy(mia)", "~happy(mia)", False, None, "contradiction"),
        ("happy(mia)", "happy(mia)", True, False, "entailment"),
        ("happy(mia)", "married(mia)", True, True, "neutral"),
        ("(car(peter) | moto(peter)) & money(peter) & (money(peter) => moto(peter))", "moto(peter)",
         True, False, "entailment"),
        ("(car(peter) | moto(peter)) & money(peter)", "moto(peter)", True, True, "neutral"),
        ("![X]: (boxer(X) => slow(X)) & boxer(butch)", "~slow(butch)", False, None, "contradiction"),
    ]

    def test_an_unreadable_problem_is_an_input_error(self):
        import run_vampire
        with tempfile.TemporaryDirectory() as folder:
            _, data = run_vampire.run_vampire_batch("fast(pc-6082)", "fast(pc-6082)", "", "fof",
                                                    run_vampire.CASC, 5, os.path.join(folder, "run"))
        self.assertEqual({r["SZS Status"] for r in data}, {"InputError"})
        self.assertTrue(all("parse error" in r["Error"] for r in data))
        verdict = discourse_checks(data)
        self.assertEqual((verdict.consistent, verdict.informative), (None, None))

    def test_examples(self):
        import run_vampire
        for mode in (run_vampire.FMB, run_vampire.CASC):
            for context, hypothesis, consistent, informative, label in self.CASES:
                with tempfile.TemporaryDirectory() as folder:
                    _, data = run_vampire.run_vampire_batch(context, hypothesis, "", "fof", mode, 5,
                                                            os.path.join(folder, "run"))
                verdict = discourse_checks(data)
                what = f"{mode} {context} / {hypothesis} ({label})"
                self.assertEqual((verdict.consistent, verdict.informative), (consistent, informative), what)
                self.assertEqual(len(data), 4 if consistent else 2, what)
                self.assertNotIn("conflict", (verdict.consistency_evidence, verdict.informativity_evidence), what)


if __name__ == "__main__":
    unittest.main()
