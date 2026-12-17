"""settings.json in the data folder. The page changes what is in DEFAULTS; also read, for unusual
set-ups, are "xle" (XLE's folder, the one with bin/xle) and "ports" ({service: port}). Read once, at
the start: a change applies from the next start on, so it never reaches a running analysis."""
import json
import os

DEFAULTS = {
    "javaMemoryMb": 1536,
    "logLevel": "INFO",
    "keepProofFiles": False,
}
LOG_LEVELS = ("INFO", "DEBUG")
JAVA_MEMORY_MB = (512, 16384)


class InvalidSettings(ValueError):
    pass


def _check(name, value):
    if name == "javaMemoryMb":
        low, high = JAVA_MEMORY_MB
        if type(value) is not int or not low <= value <= high:
            raise InvalidSettings(f"The Java memory must be a whole number of MB from {low} to {high}.")
    elif name == "logLevel":
        if value not in LOG_LEVELS:
            raise InvalidSettings(f"The log level must be {' or '.join(LOG_LEVELS)}.")
    elif name == "keepProofFiles":
        if type(value) is not bool:
            raise InvalidSettings("keepProofFiles must be true or false.")
    else:
        raise InvalidSettings(f"There is no setting {name}.")


class Settings:
    def __init__(self, data):
        self.path = data / "settings.json"
        self._file = self._read()
        for name in DEFAULTS:
            if name in self._file:
                _check(name, self._file[name])
        self.xle = self._file.get("xle")
        self.ports = self._file.get("ports", {})
        self.applied = self.saved  # what this start uses

    def _read(self):
        try:
            content = json.loads(self.path.read_text(encoding="utf-8"))
        except FileNotFoundError:
            return {}
        except ValueError as error:
            raise InvalidSettings(f"it is not valid JSON ({error})") from None
        if not isinstance(content, dict):
            raise InvalidSettings("it is not a JSON object")
        return content

    @property
    def saved(self):
        return {name: self._file.get(name, default) for name, default in DEFAULTS.items()}

    def change(self, changes):
        """Saves them all, or, if one is invalid, none."""
        if not isinstance(changes, dict):
            raise InvalidSettings("The settings must be a JSON object.")
        for name, value in changes.items():
            _check(name, value)
        content = {**self._file, **changes}
        new = self.path.with_suffix(".new")
        new.write_text(json.dumps(content, indent=2) + "\n", encoding="utf-8")
        os.replace(new, self.path)
        self._file = content
