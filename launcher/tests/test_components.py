import hashlib
import http.server
import io
import tempfile
import threading
import unittest
import zipfile
from collections import namedtuple
from pathlib import Path
from unittest import mock

from launcher import components as module
from launcher.components import Components, Refused, load_lock
from launcher.tests.test_supervisor import eventually


def zipped(files):
    content = io.BytesIO()
    with zipfile.ZipFile(content, "w") as archive:
        for name, text in files.items():
            archive.writestr(name, text)
    return content.getvalue()


def wheel(name):
    info = f"{name}-1.0.dist-info"
    return zipped({f"{name}/__init__.py": f"NAME = {name!r}\n",
                   f"{info}/METADATA": f"Metadata-Version: 2.1\nName: {name}\nVersion: 1.0\n",
                   f"{info}/WHEEL": "Wheel-Version: 1.0\nGenerator: test\nRoot-Is-Purelib: true\nTag: py3-none-any\n",
                   f"{info}/RECORD": ""})


class Server:
    """Serves `files`. `cut`: names whose next answer ends in the middle; `hold`: names whose answer stops in
    the middle until `go` is set."""

    def __init__(self, files):
        self.files, self.cut, self.hold, self.go, self.asked = files, set(), set(), threading.Event(), []
        server = self

        class Handler(http.server.BaseHTTPRequestHandler):
            def do_GET(self):
                name = self.path[1:]
                content = server.files.get(name)
                if content is None:
                    self.send_error(404)
                    return
                start = int(self.headers.get("Range", "bytes=0-")[6:-1])
                server.asked.append((name, start))
                self.send_response(206 if start else 200)
                self.send_header("Content-Length", str(len(content) - start))
                self.end_headers()
                content = content[start:]
                half = len(content) // 2
                self.wfile.write(content[:half])
                self.wfile.flush()
                if name in server.cut:
                    server.cut.discard(name)
                    return
                if name in server.hold:
                    server.go.wait(20)
                try:
                    self.wfile.write(content[half:])
                except OSError:
                    pass

            def log_message(self, *_):
                pass

        self.http = http.server.ThreadingHTTPServer(("127.0.0.1", 0), Handler)
        self.address = f"http://127.0.0.1:{self.http.server_address[1]}"
        threading.Thread(target=self.http.serve_forever, daemon=True).start()

    def close(self):
        self.go.set()
        self.http.shutdown()
        self.http.server_close()


class ComponentsTest(unittest.TestCase):
    def setUp(self):
        folder = tempfile.TemporaryDirectory(prefix="data folder ")
        self.addCleanup(folder.cleanup)
        self.data = Path(folder.name)
        wheels = {name: f"{name}-1.0-py3-none-any.whl" for name in ("shared", "onlylm", "onlyud")}
        self.server = Server({**{file: wheel(name) for name, file in wheels.items()},
                              "model.bin": b"m" * 400_000, "en.zip": zipped({"pos/en.pt": "a model"})})
        self.addCleanup(self.server.close)

        def file(name, **more):
            content = self.server.files[name]
            return {"url": f"{self.server.address}/{name}", "sha256": hashlib.sha256(content).hexdigest(),
                    "size": len(content), **more}
        self.lock = {
            "packages": {name: file(file_, version="1.0", unpacked=100) for name, file_ in wheels.items()},
            "components": {
                "lm": {"packages": ["onlylm", "shared"], "files": [file("model.bin", path="hub/model.bin")],
                       "texts": {"hub/refs/main": "abc"}},
                "stanza": {"packages": ["onlyud", "shared"], "files": [file("en.zip", path="en", unzip=True)]}}}
        self.events = []
        self.components = self.new()

    def new(self):
        components = Components(self.data, self.lock, started=lambda name: self.events.append(("started", name)),
                                stopping=lambda name: self.events.append(("stopping", name)))
        self.addCleanup(components.close)
        return components

    def state(self, name):
        return next(state for state in self.components.states() if state["name"] == name)

    def finished(self):
        self.assertTrue(eventually(lambda: self.components._busy is None))

    def install(self, name):
        self.components.install(name)
        self.finished()
        self.assertIsNone(self.state(name)["error"])

    def names(self, folder):
        path = self.data / "components" / folder
        return sorted(entry.name for entry in path.iterdir()) if path.is_dir() else []

    def test_install_share_and_remove(self):
        self.install("lm")
        self.assertEqual("installed", self.state("lm")["state"])
        self.assertEqual(["onlylm-1.0", "shared-1.0"], self.names("packages"))
        self.assertTrue((self.components.package_paths("lm")[0] / "onlylm" / "__init__.py").is_file())
        self.assertEqual("abc", (self.components.model_folder("lm") / "hub/refs/main").read_text())
        self.assertEqual([], self.names("downloads"))

        # The shared package is neither counted nor fetched again.
        sizes = {name: len(content) for name, content in self.server.files.items()}
        self.assertEqual(sizes["onlyud-1.0-py3-none-any.whl"] + sizes["en.zip"], self.state("stanza")["download"])
        self.server.asked.clear()
        self.install("stanza")
        self.assertEqual({"onlyud-1.0-py3-none-any.whl", "en.zip"}, {name for name, _ in self.server.asked})
        self.assertEqual("a model", (self.components.model_folder("stanza") / "en/pos/en.pt").read_text())

        self.components.remove("lm")
        self.finished()
        self.assertEqual("absent", self.state("lm")["state"])
        self.assertEqual((["onlyud-1.0", "shared-1.0"], ["stanza"]), (self.names("packages"), self.names("models")))
        self.assertEqual([("started", "lm"), ("started", "stanza"), ("stopping", "lm")], self.events)
        self.assertTrue(self.new().installed("stanza"))

    def test_a_broken_connection_is_gone_on_with(self):
        self.server.cut.add("model.bin")
        with mock.patch.object(self.components._cancel, "wait", lambda seconds: False):
            self.install("lm")
        self.assertEqual([0, 200_000], [start for name, start in self.server.asked if name == "model.bin"])

    def test_cancel_leaves_nothing_and_it_can_be_started_again(self):
        self.server.hold.add("model.bin")
        self.components.install("lm")
        self.assertTrue(eventually(lambda: self.state("lm")["done"] > 100_000))
        self.assertEqual("downloading", self.state("lm")["state"])
        with self.assertRaises(Refused):
            self.components.install("stanza")
        self.components.cancel()
        self.server.go.set()
        self.finished()
        self.assertEqual(("absent", None), (self.state("lm")["state"], self.state("lm")["error"]))
        self.assertEqual(([], [], []), tuple(map(self.names, ("packages", "models", "downloads"))))
        self.assertEqual([], self.events)
        self.install("lm")

    def test_quitting_keeps_what_is_downloaded(self):
        self.server.hold.add("model.bin")
        self.components.install("lm")
        self.assertTrue(eventually(lambda: self.state("lm")["done"] > 100_000))
        self.server.go.set()
        self.components.close()
        self.assertFalse(self.components.installed("lm"))
        with self.assertRaises(Refused):
            self.components.install("lm")
        self.assertTrue(self.names("downloads"))
        self.components = self.new()
        self.install("lm")

    def test_another_file_than_expected_is_refused(self):
        self.server.files["model.bin"] = b"x" * 400_000
        self.components.install("lm")
        self.finished()
        self.assertIn("checksum", self.state("lm")["error"])
        self.assertEqual("absent", self.state("lm")["state"])

    def test_a_full_disk_is_said_before_the_download(self):
        usage = namedtuple("usage", "total used free")(0, 0, 1000)
        with mock.patch.object(module.shutil, "disk_usage", lambda _: usage):
            self.components.install("lm")
            self.finished()
        self.assertIn("Not enough space", self.state("lm")["error"])
        self.assertEqual([], self.server.asked)

    def test_after_an_update_it_is_outdated(self):
        self.install("lm")
        self.lock["packages"]["onlylm"]["version"] = "2.0"
        self.assertEqual("outdated", self.state("lm")["state"])
        self.assertFalse(self.components.installed("lm"))


class LockTest(unittest.TestCase):
    def test_every_file_of_the_lock_is_exact(self):
        lock = load_lock()
        if lock is None:
            self.skipTest("no components for this system")
        for name, component in lock["components"].items():
            for file in component["files"] + [lock["packages"][package] for package in component["packages"]]:
                self.assertRegex(file["sha256"], "^[0-9a-f]{64}$")
                self.assertTrue(file["url"].startswith("https://") and file["size"] > 0)
        constraints = (Path(__file__).parents[2] / "constraints.txt").read_text()
        pinned = {module.canonical(line.split("==")[0]): line.split("==")[1].split()[0]
                  for line in constraints.splitlines() if "==" in line and not line.startswith("#")}
        for package, entry in lock["packages"].items():
            self.assertEqual(pinned.get(package), entry["version"], f"{package}: run app/lock-components.py")


if __name__ == "__main__":
    unittest.main()
