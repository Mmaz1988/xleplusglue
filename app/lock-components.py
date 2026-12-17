#!/usr/bin/env python3
"""Writes launcher/components-<platform>.json: the exact files of the optional components (LM, Stanza),
which launcher/components.py downloads. Run it for this platform after a version changed in pyproject.toml
or constraints.txt, with the Python of versions.env:

    build/venv/bin/python app/lock-components.py

The wheels are downloaded to build/wheels, for their unpacked sizes. They fit this machine's system and
every later one, so run it on the oldest macOS to be supported."""
import hashlib
import json
import re
import subprocess
import sys
import tomllib
import urllib.request
import zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT))
from launcher.components import canonical, platform_key  # noqa: E402

HF = "https://huggingface.co"
LM_MODEL = "FacebookAI/roberta-large"  # lm/span_embedder.py
LM_FILES = ("config.json", "merges.txt", "model.safetensors", "tokenizer.json", "tokenizer_config.json", "vocab.json")
STANZA_MODEL = "stanfordnlp/stanza-en"
STANZA_RESOURCES = "stanfordnlp/stanza-resources"


def fetch_json(url):
    with urllib.request.urlopen(url, timeout=60) as response:
        return json.load(response)


def resolve(requirements):
    """{name: {version, url, sha256}} of the requirements and all they need."""
    report = subprocess.run([sys.executable, "-m", "pip", "install", "--dry-run", "--ignore-installed", "--quiet",
                             "--report", "-", "--only-binary", ":all:", "-c", str(ROOT / "constraints.txt"),
                             *requirements], stdout=subprocess.PIPE, check=True).stdout
    return {canonical(item["metadata"]["name"]): {
                "version": item["metadata"]["version"], "url": item["download_info"]["url"],
                "sha256": item["download_info"]["archive_info"]["hashes"]["sha256"]}
            for item in json.loads(report)["install"]}


def download(url):
    target = ROOT / "build" / "wheels" / url.rsplit("/", 1)[-1]
    if not target.exists():
        target.parent.mkdir(parents=True, exist_ok=True)
        partial = target.with_suffix(".part")
        urllib.request.urlretrieve(url, partial)
        partial.replace(target)
    return target


def small_file(url):
    with urllib.request.urlopen(url, timeout=60) as response:
        content = response.read()
    return {"url": url, "sha256": hashlib.sha256(content).hexdigest(), "size": len(content)}


def stanza_resources_version(wheel):
    """The release of the models that this Stanza reads; those of another release have other file names."""
    with zipfile.ZipFile(wheel) as archive:
        version = archive.read("stanza/_version.py").decode()
    return re.search(r"__resources_version__ = ['\"]([^'\"]+)", version).group(1)


def hf_files(model, names, revision="main"):
    """The files at the revision's present commit, which is part of their addresses."""
    info = fetch_json(f"{HF}/api/models/{model}/revision/{revision}?blobs=true")
    listed = {entry["rfilename"]: entry for entry in info["siblings"]}
    files = {}
    for name in names:
        url, large = f"{HF}/{model}/resolve/{info['sha']}/{name}", listed[name].get("lfs")
        files[name] = {"url": url, "sha256": large["sha256"], "size": listed[name]["size"]} if large else small_file(url)
    return info["sha"], files


def main():
    project = tomllib.loads((ROOT / "pyproject.toml").read_text())["project"]
    base = resolve(project["dependencies"])
    packages, components = {}, {}
    for name, extra in (("lm", "lm"), ("stanza", "ud")):
        needed = {package: entry for package, entry in
                  resolve(project["dependencies"] + project["optional-dependencies"][extra]).items() if package not in base}
        for package, entry in needed.items():
            wheel = download(entry["url"])
            with zipfile.ZipFile(wheel) as archive:
                unpacked = sum(member.file_size for member in archive.infolist())
            packages[package] = {**entry, "size": wheel.stat().st_size, "unpacked": unpacked}
        components[name] = {"packages": sorted(needed)}

    commit, files = hf_files(LM_MODEL, LM_FILES)
    folder = f"hub/models--{LM_MODEL.replace('/', '--')}"  # Hugging Face's cache, as HF_HOME
    components["lm"]["files"] = [{"path": f"{folder}/snapshots/{commit}/{name}", **file} for name, file in files.items()]
    components["lm"]["texts"] = {f"{folder}/refs/main": commit}

    release = stanza_resources_version(download(packages["stanza"]["url"]))
    archive = next(iter(hf_files(STANZA_MODEL, ["models/default.zip"], f"v{release}")[1].values()))
    repository, name = STANZA_RESOURCES, f"resources_{release}.json"
    commit = fetch_json(f"https://api.github.com/repos/{repository}/commits/main")["sha"]
    components["stanza"]["files"] = [
        {"path": "en", "unzip": True, **archive},
        {"path": "resources.json", **small_file(f"https://raw.githubusercontent.com/{repository}/{commit}/{name}")}]

    target = ROOT / "launcher" / f"components-{platform_key()}.json"
    target.write_text(json.dumps({"packages": packages, "components": components}, indent=1, sort_keys=True) + "\n")
    print(f"{target}: {len(packages)} packages")


if __name__ == "__main__":
    main()
