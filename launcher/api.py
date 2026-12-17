"""What the client's Services page asks the launcher, under /launcher/ on the client's own address:

    GET  state      services, settings, data folder
    GET  log?name=  the end of a log
    PUT  settings   saved for the next start
    POST quit
    POST install?name=, remove?name=    an optional component; `state` shows how far it is
    POST cancel     the installation that is going on

The launcher starts and stops programs, so only its own client may ask: client.py checks the address
asked for (Host), where the page is from (Origin) and a token that is new at every start.
"""
import os

from launcher.components import Refused
from launcher.settings import JAVA_MEMORY_MB, LOG_LEVELS, InvalidSettings

LOG_BYTES = 100_000


def folder_size(folder):
    total = 0
    for parent, _, names in os.walk(folder):
        for name in names:
            try:
                total += os.lstat(os.path.join(parent, name)).st_size
            except OSError:
                pass  # gone meanwhile
    return total


class LauncherApi:
    def __init__(self, supervisor, settings, components):
        self.supervisor = supervisor
        self.settings = settings
        self.components = components

    def answer(self, method, path, query, body):
        """(HTTP status, JSON)"""
        if (method, path) == ("GET", "state"):
            return 200, self._state()
        if (method, path) == ("GET", "log"):
            return self._log(query.get("name", ""))
        if (method, path) == ("PUT", "settings"):
            try:
                self.settings.change(body)
            except InvalidSettings as error:
                return 422, {"message": str(error)}
            except OSError as error:
                return 500, {"message": f"The settings could not be saved: {error}"}
            return 200, self._state()
        if method == "POST" and path in ("install", "remove"):
            try:
                getattr(self.components, path)(query.get("name", ""))
            except Refused as error:
                return 409, {"message": str(error)}
            return 202, self._state()
        if (method, path) == ("POST", "cancel"):
            self.components.cancel()
            return 202, self._state()
        if (method, path) == ("POST", "quit"):
            self.supervisor.stopping.set()
            return 202, {}
        return 404, {"message": f"The launcher has no {method} {path}."}

    def _state(self):
        data = self.supervisor.data
        return {
            "programs": self.supervisor.states(),
            "components": self.components.states(),
            "settings": self.settings.saved,
            "applied": self.settings.applied,
            "choices": {"logLevel": LOG_LEVELS, "javaMemoryMb": JAVA_MEMORY_MB},
            "dataFolder": str(data),
            "dataFolderBytes": folder_size(data),
        }

    def _log(self, name):
        if name not in [program["name"] for program in self.supervisor.states()]:
            return 404, {"message": f"There is no log {name}."}
        path = self.supervisor.log_path(name)
        try:
            with open(path, "rb") as log:
                size = log.seek(0, os.SEEK_END)
                log.seek(max(0, size - LOG_BYTES))
                text = log.read().decode(errors="replace")
        except FileNotFoundError:
            return 200, {"text": "", "path": str(path), "cut": False}
        cut = size > LOG_BYTES
        return 200, {"text": text.partition("\n")[2] if cut else text, "path": str(path), "cut": cut}
