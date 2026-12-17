"""python3 -m launcher --data <folder>: runs XLE+Glue until Ctrl-C and opens it in the browser. A second
start opens the one that runs."""
import argparse
import os
import signal
import sys
import threading
import time
import webbrowser
from pathlib import Path

from launcher import programs, services
from launcher.api import LauncherApi
from launcher.client import ClientServer
from launcher.components import NAMES, Components, load_lock
from launcher.settings import InvalidSettings, Settings
from launcher.shell_path import complete_path
from launcher.supervisor import AlreadyRunning, Supervisor, choose_ports

if sys.platform == "darwin":
    DATA = Path.home() / "Library" / "Application Support" / "XLE+Glue"
else:
    DATA = Path.home() / ".local" / "share" / "xleplusglue"


OPEN_SECONDS = 15


def show(address, only_print):
    print(f"XLE+Glue: {address}", flush=True)
    if not only_print and not webbrowser.open(address):
        print("No browser could be opened; open the address yourself.", flush=True)


def main():
    parser = argparse.ArgumentParser(prog="launcher", description="Runs XLE+Glue without Docker.")
    parser.add_argument("--data", type=Path, default=DATA,
                        help=f"folder for the database, logs and settings (default: {DATA})")
    parser.add_argument("--xle", help="XLE's folder, the one with bin/xle (default: the xle a terminal finds)")
    parser.add_argument("--client", type=Path, help="another build of the client, for development")
    parser.add_argument("--no-browser", action="store_true", help="only print the client's address")
    arguments = parser.parse_args()
    data = arguments.data.expanduser().resolve()

    installed = programs.from_checkout()
    if arguments.client:
        installed.client = arguments.client.expanduser().resolve()
    path = complete_path(os.environ.get("PATH", ""))
    if problems := installed.missing(path):
        sys.exit("\n".join(problems))
    try:
        settings = Settings(data)
    except InvalidSettings as error:
        sys.exit(f"{data / 'settings.json'} cannot be used: {error}")
    supervisor = Supervisor(data, [], report=lambda line: print(line, flush=True))
    try:
        supervisor.lock()
    except AlreadyRunning as error:
        print(error)
        if error.address is None:
            sys.exit("It is still starting.")
        show(error.address, arguments.no_browser)
        return

    # Closing the terminal window and `kill` end it as Ctrl-C does.
    def quit_(*_):
        supervisor.stopping.set()
    for name in (signal.SIGINT, signal.SIGTERM, signal.SIGHUP):
        signal.signal(name, quit_)

    client = components = None
    try:
        ports = choose_ports({**services.PORTS, **settings.ports})
        services.prepare_data_folder(installed, data)
        supervisor.groups = services.processes(installed, data, ports, path, settings.applied,
                                               arguments.xle or settings.xle)
        print(f"Starting XLE+Glue. Data and logs: {data}", flush=True)

        def start_component(name):
            supervisor.add(services.component(name, installed, ports, path, settings.applied,
                                              components.package_paths(name), components.model_folder(name)))
        components = Components(data, load_lock(), started=start_component, stopping=supervisor.remove)
        client = ClientServer(installed.client, ports["client"],
                              {name: services.url(ports, name) for name in ports if name != "client"},
                              LauncherApi(supervisor, settings, components))
        client.start()
        supervisor.announce(client.address)
        # Opened when everything answers, but also when something does not: the client shows what.
        opening = threading.Timer(OPEN_SECONDS, show, (client.address, arguments.no_browser))
        opening.daemon = True
        opening.start()
        started = supervisor.start()
        if opening.is_alive() and not supervisor.stopping.is_set():
            opening.cancel()
            opening.function(*opening.args)
        if started:
            print("Everything runs. Ctrl-C stops it.", flush=True)
        elif not supervisor.stopping.is_set():
            print(f"Runs without {', '.join(supervisor.failed)}. Ctrl-C stops it.", flush=True)
        # After the rest, which does not need them.
        for name in NAMES:
            if components.installed(name):
                threading.Thread(target=start_component, args=(name,), daemon=True).start()
        while not supervisor.stopping.wait(1):
            supervisor.check()
    finally:
        print("Stopping.", flush=True)
        started = time.monotonic()
        if components:
            components.close()
        supervisor.stop()
        if client:
            client.stop()
        print(f"Stopped after {time.monotonic() - started:.1f} s.", flush=True)


if __name__ == "__main__":
    main()
