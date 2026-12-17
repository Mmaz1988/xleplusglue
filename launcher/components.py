"""The optional components, LM and Stanza: downloaded on request into the data folder, and removed again.

components-<platform>.json (app/lock-components.py) names their exact files. On disk, under components/:

    packages/<name>-<version>/   one Python package each, so that the components share them
    models/<component>/          its language model
    downloads/<sha256>           what is being downloaded; kept after a failure, to go on from there
    installed.json               {component: {packages: [folder], size}}; only what is named here counts

Everything is made beside its place and then renamed into it, so an interruption leaves nothing half done."""
import hashlib
import json
import os
import platform
import re
import shutil
import subprocess
import sys
import threading
import time
import urllib.error
import urllib.request
import zipfile
from pathlib import Path

NAMES = ("lm", "stanza")
CHUNK = 1 << 18
TIMEOUT = 60
ATTEMPTS = 4


class Refused(Exception):
    """Not possible now; the message says why."""


class Cancelled(Exception):
    pass


def canonical(name):
    return re.sub(r"[-_.]+", "-", name).lower()


def platform_key():
    system = {"darwin": "macos", "win32": "windows"}.get(sys.platform, sys.platform)
    machine = {"aarch64": "arm64", "amd64": "x86_64"}.get(platform.machine().lower(), platform.machine().lower())
    return f"{system}-{machine}-py{sys.version_info.major}{sys.version_info.minor}"


def load_lock():
    """None where the components are not offered."""
    try:
        return json.loads((Path(__file__).parent / f"components-{platform_key()}.json").read_text(encoding="utf-8"))
    except FileNotFoundError:
        return None


class Components:
    """`started` and `stopping` are called with a component's name once it is installed, and before it
    is removed: they start and stop its service."""

    def __init__(self, data, lock, started=lambda name: None, stopping=lambda name: None):
        self.folder = Path(data) / "components"
        self.lock = lock
        self._started = started
        self._stopping = stopping
        self._mutex = threading.Lock()  # for everything below
        self._thread = None
        self._cancel = threading.Event()
        self._busy = None      # the component being installed or removed
        self._progress = None  # {phase, done, total}
        self._errors = {}      # component -> why its last installation failed

    # --- what is there ----------------------------------------------------------------------

    def _packages(self, name):
        packages = self.lock["packages"]
        return {f"{package}-{packages[package]['version']}": packages[package]
                for package in self.lock["components"][name]["packages"]}

    def _recorded(self):
        try:
            return json.loads((self.folder / "installed.json").read_text(encoding="utf-8"))
        except (FileNotFoundError, ValueError):
            return {}

    def _record(self, installed):
        new = self.folder / "installed.new"
        new.write_text(json.dumps(installed, indent=1), encoding="utf-8")
        os.replace(new, self.folder / "installed.json")

    def installed(self, name):
        """As this version of the launcher wants it: after an update with other versions it is not."""
        record = self._recorded().get(name)
        return bool(self.lock and record and record.get("model") == self._model_id(name)
                    and set(self._packages(name)) == set(record["packages"])
                    and all((self.folder / "packages" / package).is_dir() for package in record["packages"]))

    def package_paths(self, name):
        return [self.folder / "packages" / package for package in sorted(self._packages(name))]

    def model_folder(self, name):
        return self.folder / "models" / name

    def _model_id(self, name):
        return [file["sha256"] for file in self.lock["components"][name]["files"]]

    def _missing(self, name):
        """(packages to install, whether the model is missing)"""
        packages = {folder: package for folder, package in self._packages(name).items()
                    if not (self.folder / "packages" / folder).is_dir()}
        marker = self.model_folder(name) / ".complete"
        try:
            model = json.loads(marker.read_text(encoding="utf-8")) != self._model_id(name)
        except (FileNotFoundError, ValueError):
            model = True
        return packages, model

    def states(self):
        """For the page. `download`: what installing it would fetch, `size`: what removing it would free,
        or in an installation its whole size."""
        if not self.lock:
            return []
        with self._mutex:
            busy, progress, errors = self._busy, dict(self._progress or {}), dict(self._errors)
        result = []
        for name in NAMES:
            files = self.lock["components"][name]["files"]
            packages, model = self._missing(name)
            installed = self.installed(name)
            result.append({
                "name": name,
                "state": progress["phase"] if busy == name else "installed" if installed
                         else "outdated" if name in self._recorded() else "absent",
                "done": progress.get("done", 0) if busy == name else 0,
                "total": progress.get("total", 0) if busy == name else 0,
                "download": sum(p["size"] for p in packages.values()) + (sum(f["size"] for f in files) if model else 0),
                "size": sum(p["unpacked"] for p in self._packages(name).values()) + sum(f["size"] for f in files),
                "error": errors.get(name),
            })
        return result

    # --- install, cancel, remove --------------------------------------------------------------

    def install(self, name):
        self._begin(name, "downloading", self._install)

    def remove(self, name):
        self._begin(name, "removing", self._remove)

    def cancel(self):
        self._cancel.set()

    def close(self, seconds=10):
        """When the launcher ends. What is downloaded so far is kept."""
        self._closing = True
        self._cancel.set()
        thread = self._thread
        if thread:
            thread.join(seconds)

    _closing = False

    def _begin(self, name, phase, work):
        if not self.lock or name not in NAMES:
            raise Refused(f"There is no component {name} for this system.")
        with self._mutex:
            if self._busy:
                raise Refused("Another component is being installed or removed.")
            if self._closing:
                raise Refused("XLE+Glue is being quit.")
            self._busy = name
            self._progress = {"phase": phase, "done": 0, "total": 0}
            self._errors.pop(name, None)
            self._cancel.clear()
            self._thread = threading.Thread(target=self._run, args=(name, work), name=f"components-{name}", daemon=True)
            self._thread.start()

    def _run(self, name, work):
        error = None
        try:
            work(name)
        except Cancelled:
            if not self._closing:
                shutil.rmtree(self.folder / "downloads", ignore_errors=True)
                self._sweep()
        except Exception as failure:  # noqa: BLE001 -- whatever it is, the page has to say it
            error = describe(failure)
        with self._mutex:
            self._busy = self._progress = None
            if error:
                self._errors[name] = error

    def _set(self, **progress):
        with self._mutex:
            self._progress.update(progress)

    def _check_cancel(self):
        if self._cancel.is_set():
            raise Cancelled

    def _install(self, name):
        for folder in ("packages", "models", "downloads"):
            (self.folder / folder).mkdir(parents=True, exist_ok=True)
        packages, model = self._missing(name)
        component = self.lock["components"][name]
        files = component["files"] if model else []
        wanted = list(packages.values()) + files
        total = sum(file["size"] for file in wanted)
        # Downloads and what they become are there at the same time; a model file is only moved.
        space = total + sum(p["unpacked"] for p in packages.values()) + sum(f["size"] for f in files if f.get("unzip"))
        space -= sum(self._partial(file) for file in wanted)
        free = shutil.disk_usage(self.folder).free
        if free < space * 1.05:
            raise Refused(f"Not enough space on the disk: {gigabytes(space * 1.05)} are needed, {gigabytes(free)} are free.")
        self._set(total=total)
        before = 0
        for file in wanted:
            self._download(file, before)
            before += file["size"]
        self._set(phase="unpacking", done=0, total=len(packages) + len(files))
        for number, (folder, package) in enumerate(packages.items()):
            self._check_cancel()
            self._unpack_package(folder, package)
            self._set(done=number + 1)
        if files:
            self._place_model(name, files, component.get("texts", {}), len(packages))
        self._check_cancel()
        self._record({**self._recorded(), name: {"packages": list(self._packages(name)), "model": self._model_id(name)}})
        self._sweep()
        self._set(phase="starting")
        self._started(name)

    def _remove(self, name):
        self._stopping(name)
        self._record({other: entry for other, entry in self._recorded().items() if other != name})
        self._sweep()

    def _sweep(self):
        """Deletes what no installed component needs."""
        recorded = self._recorded()
        needed = {package for entry in recorded.values() for package in entry["packages"]}
        # Of another version of the launcher, or of a component given up.
        files = [*self.lock["packages"].values(), *(f for c in self.lock["components"].values() for f in c["files"])]
        downloads = self.folder / "downloads"
        for entry in downloads.iterdir() if downloads.is_dir() else ():
            if entry.is_file() and entry.name not in {file["sha256"] for file in files}:
                entry.unlink()
        for parent, keep in (("packages", needed), ("models", set(recorded))):
            folder = self.folder / parent
            for entry in folder.iterdir() if folder.is_dir() else ():
                if entry.name not in keep:
                    shutil.rmtree(entry, ignore_errors=True)

    # --- the steps ------------------------------------------------------------------------------

    def _partial(self, file):
        try:
            return (self.folder / "downloads" / file["sha256"]).stat().st_size
        except FileNotFoundError:
            return 0

    def _download(self, file, before):
        """Into downloads/<sha256>, going on from what is there; retried when the connection breaks."""
        target = self.folder / "downloads" / file["sha256"]
        failures = 0
        while self._partial(file) < file["size"]:
            had = self._partial(file)
            try:
                self._fetch(file, target, before)
            except (OSError, urllib.error.URLError) as error:
                if isinstance(error, urllib.error.HTTPError) and error.code < 500:
                    raise
                failures = 1 if self._partial(file) > had else failures + 1
                if failures == ATTEMPTS:
                    raise
                if self._cancel.wait(2 ** failures):
                    raise Cancelled from None
        self._check_cancel()
        checksum = hashlib.sha256()
        with open(target, "rb") as content:
            while chunk := content.read(1 << 20):
                checksum.update(chunk)
        if checksum.hexdigest() != file["sha256"]:
            target.unlink()
            raise ValueError(f"{file['url']} is not the expected file (its checksum differs). Try again.")
        self._set(done=before + file["size"])

    def _fetch(self, file, target, before):
        have = self._partial(file)
        request = urllib.request.Request(file["url"], headers={"Range": f"bytes={have}-"} if have else {})
        with urllib.request.urlopen(request, timeout=TIMEOUT) as response:
            if response.status != 206:
                have = 0
            with open(target, "ab" if have else "wb") as output:
                while True:
                    self._check_cancel()
                    # read1: what has arrived, so that a slow line shows progress and can be cancelled.
                    chunk = response.read1(CHUNK)
                    if not chunk:
                        break
                    output.write(chunk)
                    have += len(chunk)
                    if have > file["size"]:
                        raise ValueError(f"{file['url']} is larger than expected.")
                    self._set(done=before + have)
        if have < file["size"]:
            raise ConnectionError("The connection was closed too early.")

    def _unpack_package(self, folder, package):
        """By pip, which knows the parts of a wheel that do not simply lie in it."""
        downloaded = self.folder / "downloads" / package["sha256"]
        wheels = self.folder / "downloads" / "wheel"
        shutil.rmtree(wheels, ignore_errors=True)
        wheels.mkdir()
        wheel = wheels / package["url"].rsplit("/", 1)[-1]  # pip reads the name
        downloaded.rename(wheel)
        new = self.folder / "packages" / f".{folder}.new"
        shutil.rmtree(new, ignore_errors=True)
        result = subprocess.run([sys.executable, "-m", "pip", "install", "--quiet", "--no-deps", "--no-index",
                                 "--no-compile", "--disable-pip-version-check", "--target", str(new), str(wheel)],
                                stdin=subprocess.DEVNULL, stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True)
        if result.returncode:
            raise RuntimeError(f"{folder} could not be installed: {result.stdout.strip()[-500:]}")
        new.rename(self.folder / "packages" / folder)
        shutil.rmtree(wheels)

    def _place_model(self, name, files, texts, finished):
        new = self.folder / "models" / f".{name}.new"
        shutil.rmtree(new, ignore_errors=True)
        for number, file in enumerate(files):
            self._check_cancel()
            downloaded, target = self.folder / "downloads" / file["sha256"], new / file["path"]
            target.parent.mkdir(parents=True, exist_ok=True)
            if file.get("unzip"):
                with zipfile.ZipFile(downloaded) as archive:
                    for member in archive.infolist():
                        self._check_cancel()
                        archive.extract(member, target)
                downloaded.unlink()
            else:
                downloaded.rename(target)
            self._set(done=finished + number + 1)
        for path, text in texts.items():
            (new / path).parent.mkdir(parents=True, exist_ok=True)
            (new / path).write_text(text, encoding="utf-8")
        (new / ".complete").write_text(json.dumps(self._model_id(name)), encoding="utf-8")
        place = self.model_folder(name)
        shutil.rmtree(place, ignore_errors=True)
        new.rename(place)


def gigabytes(size):
    return f"{size / 1e9:.1f} GB"


def describe(failure):
    if isinstance(failure, urllib.error.HTTPError):
        return f"The download failed: {failure.url} answered with {failure.code}."
    if isinstance(failure, (urllib.error.URLError, ConnectionError, TimeoutError)):
        return f"The download failed: {getattr(failure, 'reason', None) or failure}. What was downloaded is kept; " \
               "Install goes on from there."
    return str(failure) or type(failure).__name__
