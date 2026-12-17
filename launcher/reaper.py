"""Ends the services when the launcher is gone, however it went (also `kill -9`).

A process of its own, started by the launcher with a pipe as its standard input. Every service is
started through this file too (`exec`), which puts the service's process group on that pipe before
the service exists. When the launcher ends, the system closes the pipe, and what is left
is stopped: whole groups, so also the XLE, Prolog and Vampire programs the services started.

Standard library only, and no import of the package: it runs as a plain script. macOS and Linux;
Windows has job objects for this (Stage 9).
"""
import os
import signal
import sys
import time

STOP_SECONDS = 8


def alive(group):
    try:
        os.killpg(group, 0)
        return True
    except ProcessLookupError:
        return False
    except PermissionError:  # macOS, for a group with nothing but zombies
        return False


def send(group, signum):
    try:
        os.killpg(group, signum)
    except (ProcessLookupError, PermissionError):
        pass


def stop_groups(groups, seconds=STOP_SECONDS):
    """Asks the groups to end, then makes them."""
    for group in groups:
        send(group, signal.SIGTERM)
    deadline = time.monotonic() + seconds
    while any(map(alive, groups)) and time.monotonic() < deadline:
        time.sleep(0.1)
    for group in groups:
        send(group, signal.SIGKILL)


def watch(pipe):
    groups = []
    for line in pipe:
        what, group = line.split()
        if what == "started":
            groups.append(int(group))
        elif int(group) in groups:  # "ended"
            groups.remove(int(group))
    stop_groups(groups)


def start(pipe_fd, command):
    """Becomes `command`, in a process group the watcher knows of."""
    os.write(pipe_fd, f"started {os.getpid()}\n".encode())
    os.close(pipe_fd)  # the launcher must be the only one holding it open
    os.execvpe(command[0], command, os.environ)


if __name__ == "__main__":
    if sys.argv[1:2] == ["exec"]:
        start(int(sys.argv[2]), sys.argv[3:])
    else:
        watch(sys.stdin)
