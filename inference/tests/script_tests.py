"""Lets a script-style test module (plain test_* functions, run with `python3 <file>`) be run
by unittest too, so every Vampire test runs one way:

    cd inference && python3 -m unittest discover -s tests      (in the vampire image: from /vampire)
"""
import unittest


def as_test_case(namespace):
    """A TestCase with one test per test_* function of `namespace` (a module's globals())."""
    case = type("ScriptTests", (unittest.TestCase,), {})
    for name, test in list(namespace.items()):
        if name.startswith("test_") and callable(test):
            setattr(case, name, lambda self, test=test: test())
    return case
