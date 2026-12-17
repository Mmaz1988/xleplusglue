"""The PATH a terminal has. XLE is expected to be installed so that `xle` runs in one; its PATH entry is
in a file like ~/.zshrc, which a program started by a double click never reads."""
import os
import shutil
import subprocess

SECONDS = 10
MARK = "----launcher----"


def shell_path(shell=None):
    """Asks the user's shell; "" if it does not answer."""
    shell = shell or os.environ.get("SHELL") or "/bin/zsh"
    try:
        # Login and interactive, as in a terminal. A session of its own, or an interactive shell would
        # take the launcher's terminal from it. What the user's files print is outside the marks.
        output = subprocess.run([shell, "-l", "-i", "-c", f"echo {MARK}; /usr/bin/env; echo {MARK}"],
                                stdin=subprocess.DEVNULL, stdout=subprocess.PIPE, stderr=subprocess.DEVNULL,
                                timeout=SECONDS, start_new_session=True).stdout.decode(errors="replace")
    except (OSError, subprocess.TimeoutExpired):
        return ""
    parts = output.split(f"{MARK}\n")
    if len(parts) < 3:
        return ""
    return next((line[len("PATH="):] for line in parts[1].splitlines() if line.startswith("PATH=")), "")


def complete_path(path, ask=shell_path):
    """The shell's PATH and then what else is in `path`, so that programs are found as in a terminal. `path`
    as it is when `xle` is on it, as in one."""
    if os.name == "nt" or shutil.which("xle", path=path):
        return path
    folders = [folder for folder in (ask() + os.pathsep + path).split(os.pathsep) if folder]
    return os.pathsep.join(dict.fromkeys(folders))
