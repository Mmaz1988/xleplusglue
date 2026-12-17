"""The casc retry of fmb-undecided checks, and the folders an item's checks run in.

With VAMPIRE_KEEP_TPTP the check files stay on disk, and every item of a batch used to run in
the same tmp_root/tptp/<bundle index> folders. The retry folder then still held an earlier
item's files; massacer ran every .p file in a folder, and the results were taken over by file
name, so basic-short n10 ("Butch is crazy.") was judged against n9's "All boxers are slow."
(2026-11-07). No Vampire binary is needed: massacer is replaced by a fake that reports what
it ran.

Needs fastapi (run_vampire's imports), so run it where the service runs, from the repo root (/vampire in the image):
    python3 -m unittest inference.tests.test_casc_retry
"""
import os
import shutil
import sys
import tempfile
import unittest
from unittest import mock

sys.path.insert(0, os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__)))))  # the repo root

from inference import run_vampire
from inference.vampire_call import DiscourseVerdict


def decided(filename):
    return {"Filename": filename, "SZS Status": "Theorem", "Termination Reason": "Refutation"}


def undecided(filename):
    return {"Filename": filename, "SZS Status": "Timeout", "Termination Reason": "Time limit"}


def fake_massacer(folder_path, mode=None, timeout=None, vampire_path=None, filenames=None, cleanup=True):
    """One casc result per .p file it is asked to run; its status names the file's content."""
    results = []
    for filename in sorted(os.listdir(folder_path)):
        if filename.endswith(".p") and (filenames is None or filename in filenames):
            with open(os.path.join(folder_path, filename)) as file:
                content = file.read()
            results.append({"Filename": filename, "SZS Status": f"casc:{content}",
                            "Termination Reason": "Refutation"})
    return results


class CascRetryTest(unittest.TestCase):

    def setUp(self):
        self.root = tempfile.mkdtemp()
        self.output_folder = os.path.join(self.root, "tptp", "0")
        os.makedirs(self.output_folder)

    def tearDown(self):
        shutil.rmtree(self.root, ignore_errors=True)

    def retry(self, results, files):
        # Files are removed only with VAMPIRE_KEEP_TPTP off; the live container turns it on.
        with mock.patch.object(run_vampire, "massacer", side_effect=fake_massacer), \
                mock.patch.object(run_vampire, "_ensure_not_cancelled"), \
                mock.patch.object(run_vampire, "KEEP_TPTP_FILES", False):
            return run_vampire._retry_undecided_with_casc(results, files, 3, self.output_folder)

    def test_files_left_by_an_earlier_run_are_not_run_or_taken_over(self):
        retry_folder = self.output_folder + "-casc"
        os.makedirs(retry_folder)
        for name in ("sem_info_neg_check.p", "sem_cons_pos_check.p"):
            with open(os.path.join(retry_folder, name), "w") as file:
                file.write("earlier item")
        results = [undecided("sem_info_pos_check.p"), decided("sem_info_neg_check.p"),
                   decided("sem_cons_pos_check.p")]
        files = {"sem_info_pos_check.p": "this item", "sem_info_neg_check.p": "this item",
                 "sem_cons_pos_check.p": "this item"}

        retried = self.retry(results, files)

        self.assertEqual([r["SZS Status"] for r in retried], ["casc:this item", "Theorem", "Theorem"])
        self.assertEqual(sorted(os.listdir(retry_folder)), ["sem_cons_pos_check.p", "sem_info_neg_check.p"],
                         "only this call's file is removed again; the earlier run's are left alone")

    def test_a_second_retry_into_the_folder_keeps_the_first_ones_result(self):
        # Consistency and informativity are retried in separate calls into one folder.
        first = self.retry([undecided("sem_cons_pos_check.p")], {"sem_cons_pos_check.p": "cons"})
        second = self.retry([undecided("sem_info_pos_check.p")], {"sem_info_pos_check.p": "info"})
        self.assertEqual([r["SZS Status"] for r in first + second], ["casc:cons", "casc:info"])

    def test_nothing_is_retried_when_fmb_decided_everything(self):
        results = [decided("sem_info_pos_check.p")]
        self.assertEqual(self.retry(results, {"sem_info_pos_check.p": "x"}), results)
        self.assertFalse(os.path.exists(self.output_folder + "-casc"))


class ItemFolderTest(unittest.TestCase):

    def test_items_of_one_batch_run_in_separate_folders(self):
        folders = []

        def fake_batch(checks, axioms, logic_type, vampire_mode, max_duration, output_folder,
                       context_tptp="", fallback=True):
            folders.append(output_folder)
            return [], []

        item = {"tptp_checks": [{"checks": {}, "assignmentId": "a0"},
                                {"checks": {}, "assignmentId": "a1"}]}
        with mock.patch.object(run_vampire, "run_tptp_vampire_batch", side_effect=fake_batch), \
                mock.patch.object(run_vampire, "_ensure_not_cancelled"), \
                mock.patch.object(run_vampire, "discourse_checks",
                                  return_value=DiscourseVerdict(True, True, True, "model", "model")), \
                mock.patch.object(run_vampire, "generate_svg_glyph", return_value=""):
            for item_id in ("n9", "n10"):
                run_vampire._run_tptp_item(item, "", "fof", run_vampire.FMB, 3, "tmp/run",
                                           "session", True, item_id=item_id)

        self.assertEqual(folders, [os.path.join("tmp/run", "tptp", "n9", "0"),
                                   os.path.join("tmp/run", "tptp", "n9", "1"),
                                   os.path.join("tmp/run", "tptp", "n10", "0"),
                                   os.path.join("tmp/run", "tptp", "n10", "1")])


if __name__ == "__main__":
    unittest.main()
