"""Starts the services, watches them and stops them."""
import errno
import fcntl
import json
import os
import signal
import socket
import subprocess
import sys
import threading
import time
import urllib.request
from pathlib import Path

from launcher import reaper

REAPER = str(Path(reaper.__file__).resolve())
START_SECONDS = 120
KEPT_LOGS = 3


class AlreadyRunning(RuntimeError):
    def __init__(self, data, pid, address):
        super().__init__(f"XLE+Glue already runs on {data}" + (f" (process {pid})." if pid else "."))
        self.address = address  # of its client, or None while it is starting


def is_free(port):
    """Whether nothing listens on the port, on any of the machine's addresses. Binding alone would not
    tell: macOS lets 127.0.0.1:<port> be taken from under a program listening on all addresses."""
    for family, address in ((socket.AF_INET, "127.0.0.1"), (socket.AF_INET6, "::1")):
        try:
            with socket.socket(family, socket.SOCK_STREAM) as probe:
                probe.settimeout(0.5)
                if probe.connect_ex((address, port)) == 0:
                    return False
        except OSError:
            pass  # no IPv6
    with socket.socket(socket.AF_INET, socket.SOCK_STREAM) as probe:
        probe.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)  # as the services do
        try:
            probe.bind(("127.0.0.1", port))
        except OSError:
            return False
    return True


def choose_ports(wanted, free=is_free):
    """The wanted ports, or for one that is taken the next free one."""
    chosen = {}
    for name, port in wanted.items():
        for candidate in range(port, port + 1000):
            if candidate not in chosen.values() and (candidate == port or candidate not in wanted.values()) \
                    and free(candidate):
                chosen[name] = candidate
                break
        else:
            raise OSError(errno.EADDRINUSE, f"No free port for {name} from {port} on")
    return chosen


class Supervisor:
    """One set of services on one data folder."""

    def __init__(self, data, groups, report=print):
        self.data = Path(data)
        self.groups = groups
        self.report = report
        self.running = {}    # process name -> Popen
        self.failed = {}     # process name -> what happened
        self.ready = set()   # process names whose services have all answered
        self.stopping = threading.Event()
        self._lock_file = None
        self._reaper = None
        # Starting and stopping come from the main thread and, for the optional components, from theirs.
        self._mutex = threading.RLock()

    # --- one launcher per data folder -------------------------------------------------------

    def lock(self, seconds=reaper.STOP_SECONDS + 4):
        """The lock is shared with the reaper, so after a launcher that was killed it stays until
        its services are gone; hence the wait."""
        self.data.mkdir(parents=True, exist_ok=True)
        lock = open(self.data / "launcher.lock", "a+")
        deadline = time.monotonic() + seconds
        while True:
            try:
                fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
                break
            except OSError:
                pid, address = _holder(lock)
                if _is_running(pid) or time.monotonic() > deadline:
                    lock.close()
                    raise AlreadyRunning(self.data, pid, address)
                time.sleep(0.2)
        self._lock_file = lock
        self.announce(None)

    def announce(self, address):
        """Notes in the lock file who holds it and where its client is, for a second start."""
        self._lock_file.truncate(0)
        self._lock_file.write(json.dumps({"pid": os.getpid(), "address": address}))
        self._lock_file.flush()

    # --- start ------------------------------------------------------------------------------

    def start(self, seconds=START_SECONDS):
        """Starts everything; True if every service answers. One that does not is in `failed`, and
        the others are started nevertheless."""
        if self._lock_file is None:
            self.lock()
        (self.data / "logs").mkdir(exist_ok=True)
        self._reaper = subprocess.Popen([sys.executable, "-I", REAPER], stdin=subprocess.PIPE,
                                        start_new_session=True, cwd="/", pass_fds=[self._lock_file.fileno()])
        for group in self.groups:
            self._start_group(group, seconds)
            if self.stopping.is_set():
                return False
        return not self.failed

    def _start_group(self, group, seconds):
        with self._mutex:
            if self.stopping.is_set():
                return
            for process in group:
                self._launch(process)
        waits = [threading.Thread(target=self._wait_for, args=(process, seconds)) for process in group]
        for wait in waits:
            wait.start()
        for wait in waits:
            wait.join()

    def add(self, process, seconds=START_SECONDS):
        """Starts one more program beside those that run, and waits until it answers."""
        with self._mutex:
            self.groups = [*self.groups, [process]]
        self._start_group([process], seconds)

    def remove(self, name):
        """Stops a program that was added."""
        with self._mutex:
            for group in self.groups:
                if [process.name for process in group] == [name]:
                    self._stop_group(group)
                    self.groups = [other for other in self.groups if other is not group]
                    break
            self.failed.pop(name, None)
            self.ready.discard(name)

    def log_path(self, name):
        return self.data / "logs" / f"{name}.log"

    def _launch(self, process):
        path = self.log_path(process.name)
        for number in range(KEPT_LOGS - 1, 0, -1):  # storage.log -> storage.1.log -> storage.2.log
            older = path.with_suffix(f".{number - 1}.log") if number > 1 else path
            if older.exists():
                older.replace(path.with_suffix(f".{number}.log"))
        pipe = self._reaper.stdin.fileno()
        with open(path, "wb") as log:
            self.running[process.name] = subprocess.Popen(
                [sys.executable, "-I", REAPER, "exec", str(pipe), *process.command],
                stdin=subprocess.DEVNULL, stdout=log, stderr=subprocess.STDOUT,
                cwd=self.data, env=process.env, pass_fds=[pipe],
                start_new_session=True)  # so Ctrl-C in the terminal reaches the launcher only

    def _wait_for(self, process, seconds):
        started = time.monotonic()
        popen = self.running[process.name]
        waiting = dict(process.addresses)
        while waiting and not self.stopping.is_set():
            if popen.poll() is not None:
                self._fail(process.name, f"ended with code {popen.returncode} while starting")
                return
            if time.monotonic() - started > seconds:
                self._fail(process.name, f"{' and '.join(waiting)} did not answer within {seconds} s")
                return
            for service, address in list(waiting.items()):
                answer = health(address)
                if answer is None:
                    continue
                del waiting[service]
                self.report(f"{service}: ready after {time.monotonic() - started:.1f} s, {address}"
                            + (f"\n    {answer['message']}" if answer.get("message") else ""))
            time.sleep(0.2)
        if not waiting:
            self.ready.add(process.name)

    def states(self):
        """Every program: {name, services, state: waiting|starting|running|failed, message}."""
        def state(name):
            if name in self.failed:
                return "failed"
            return "running" if name in self.ready else "starting" if name in self.running else "waiting"
        return [{"name": process.name, "services": list(process.addresses), "state": state(process.name),
                 "message": self.failed.get(process.name)} for group in self.groups for process in group]

    def _fail(self, name, what):
        self.failed[name] = what
        self.report(f"{name}: {what}. Its log: {self.log_path(name)}")

    # --- while running ----------------------------------------------------------------------

    def check(self):
        """Notices a process that ended by itself. It is reported and not started again: a run
        must not go on unnoticed with a service that has lost its state."""
        with self._mutex:
            for name, popen in list(self.running.items()):
                if popen.poll() is not None:
                    self._end(name)
                    if name not in self.failed:
                        self._fail(name, f"ended with code {popen.returncode}")

    def _end(self, name):
        """After a process ended: also what it had started."""
        popen = self.running.pop(name)
        reaper.stop_groups([popen.pid], seconds=2)
        try:
            self._reaper.stdin.write(f"ended {popen.pid}\n".encode())
            self._reaper.stdin.flush()
        except OSError:
            pass

    # --- stop -------------------------------------------------------------------------------

    def stop(self):
        """In reverse order, so that the storage API is there until the others have ended."""
        self.stopping.set()
        with self._mutex:
            for group in reversed(self.groups):
                self._stop_group(group)
        if self._reaper:
            self._reaper.stdin.close()
            self._reaper.wait()
            self._reaper = None
        if self._lock_file:
            self._lock_file.close()
            self._lock_file = None

    def _stop_group(self, group):
        popens = [self.running[process.name] for process in group if process.name in self.running]
        # First only the services themselves: they end what they started.
        for popen in popens:
            popen.terminate()
        deadline = time.monotonic() + reaper.STOP_SECONDS
        for popen in popens:
            try:
                popen.wait(max(0.1, deadline - time.monotonic()))
            except subprocess.TimeoutExpired:
                popen.kill()
                popen.wait()
        for process in group:
            if process.name in self.running:
                self._end(process.name)


def _holder(lock):
    lock.seek(0)
    try:
        holder = json.loads(lock.read())
        return holder["pid"], holder["address"]
    except (ValueError, KeyError, TypeError):  # just being written
        return None, None


def _is_running(pid):
    try:
        os.kill(int(pid), 0)
        return True
    except (TypeError, OSError):
        return False


def health(address):
    """The service's /health answer, or None while there is none."""
    try:
        with urllib.request.urlopen(f"{address}/health", timeout=2) as response:
            return json.load(response)
    except (OSError, ValueError):
        return None
