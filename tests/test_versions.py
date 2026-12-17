"""One set of versions (versions.env, pyproject.toml, constraints.txt) for images and installers.

    python3 -m unittest tests.test_versions      (from the repo root)
"""
import re
import tomllib
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]


def pins(text):
    return dict(re.findall(r"^([A-Za-z0-9_.-]+)==(\S+)$", text, flags=re.M))


class VersionsTest(unittest.TestCase):
    def test_the_dockerfiles_use_the_versions_of_versions_env(self):
        versions = dict(re.findall(r"^(\w+)=(\S+)$", (ROOT / "versions.env").read_text(), flags=re.M))
        used = set()
        for dockerfile in sorted((ROOT / "Docker").glob("Dockerfile-*")):
            for name, value in re.findall(r"^ARG (\w+_VERSION)=(\S+)$", dockerfile.read_text(), flags=re.M):
                self.assertEqual(versions.get(name), value, f"{name} in {dockerfile.name}")
                used.add(name)
        self.assertEqual(set(versions), used)

    def test_every_direct_requirement_is_pinned_as_in_constraints(self):
        project = tomllib.loads((ROOT / "pyproject.toml").read_text())["project"]
        constraints = pins((ROOT / "constraints.txt").read_text())
        for requirement in project["dependencies"] + sum(project["optional-dependencies"].values(), []):
            name, version = re.fullmatch(r"([\w.-]+)(?:\[\w+\])?==(\S+)", requirement).groups()
            self.assertEqual(constraints.get(name), version, name)


if __name__ == "__main__":
    unittest.main()
