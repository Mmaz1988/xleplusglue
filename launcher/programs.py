"""Where the programs the launcher starts are. In a checkout: Java and SWI-Prolog from the PATH, the
jar from app/build.sh, Vampire from app/fetch-vampire.sh."""
import os
import shutil
import sys
from dataclasses import dataclass, field
from pathlib import Path


@dataclass
class Programs:
    python_path: Path  # the folder with the packages Redis and inference
    jar: Path
    vampire_dir: Path  # the folder with the `vampire` program
    client: Path       # the built client, with index.html
    boxer: Path        # BB-DRT: lambdaDRT.pl and boxer/
    transfer: Path     # liger_resources/xle_glue_transfer
    python: str = sys.executable
    java: str = "java"
    path: list = field(default_factory=list)  # folders to put in front of the PATH

    def missing(self, path):
        """A sentence for each thing that is not there, `path` being the PATH. Not checked: XLE, which is
        optional."""
        search = os.pathsep.join([*map(str, self.path), path])
        vampire = "vampire.exe" if os.name == "nt" else "vampire"
        problems = []
        if not shutil.which(self.java, path=search):
            problems.append(f"Java was not found ({self.java}).")
        if not shutil.which("swipl", path=search):
            problems.append("SWI-Prolog was not found (swipl).")
        for path, advice in ((self.jar, "app/build.sh makes it"),
                             (self.vampire_dir / vampire, "app/fetch-vampire.sh downloads it"),
                             (self.client / "index.html", None),
                             (self.boxer / "lambdaDRT.pl", None), (self.transfer, None)):
            if not path.exists():
                problems.append(f"{path} is missing{f': {advice}' if advice else ''}.")
        return problems


def from_checkout(root=None):
    root = Path(root or Path(__file__).resolve().parents[1])
    return Programs(
        python_path=root,
        jar=root / "app" / "target" / "xleplusglue.jar",
        vampire_dir=root / "build" / "runtime" / "vampire",
        client=root / "frontend" / "xleplusglue-client",
        boxer=root / "BB-DRT",
        transfer=root / "liger_resources" / "xle_glue_transfer",
    )
