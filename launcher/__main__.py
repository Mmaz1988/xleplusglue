"""python3 -m launcher --data <folder>: runs XLE+Glue until Ctrl-C and opens it in the browser. A second
start opens the one that runs."""
import argparse
import json
import signal
import sys
import threading
import time
import webbrowser
from pathlib import Path

from launcher import programs, services
from launcher.client import ClientServer
from launcher.supervisor import AlreadyRunning, Supervisor, choose_ports

if sys.platform == "darwin":
    DATA = Path.home() / "Library" / "Application Support" / "XLE+Glue"
else:
    DATA = Path.home() / ".local" / "share" / "xleplusglue"


OPEN_SECONDS = 15


def load_settings(data):
    """settings.json: {"xle": folder, "ports": {service: port}}; both optional."""
    path = data / "settings.json"
    try:
        settings = json.loads(path.read_text(encoding="utf-8"))
        if not isinstance(settings, dict):
            raise ValueError("not an object")
        return settings
    except FileNotFoundError:
        return {}
    except ValueError as error:
        sys.exit(f"{path} cannot be read: {error}")


def show(address, only_print):
    print(f"XLE+Glue: {address}", flush=True)
    if not only_print and not webbrowser.open(address):
        print("No browser could be opened; open the address yourself.", flush=True)


def main():
    parser = argparse.ArgumentParser(prog="launcher", description="Runs XLE+Glue without Docker.")
    parser.add_argument("--data", type=Path, default=DATA,
                        help=f"folder for the database, logs and settings (default: {DATA})")
    parser.add_argument("--xle", help="XLE's folder, the one with bin/xle (default: settings.json, else LiGER looks)")
    parser.add_argument("--no-browser", action="store_true", help="only print the client's address")
    arguments = parser.parse_args()
    data = arguments.data.expanduser().resolve()

    installed = programs.from_checkout()
    if problems := installed.missing():
        sys.exit("\n".join(problems))
    settings = load_settings(data)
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

    client = None
    try:
        ports = choose_ports({**services.PORTS, **settings.get("ports", {})})
        services.prepare_data_folder(installed, data)
        supervisor.groups = services.processes(installed, data, ports, arguments.xle or settings.get("xle"))
        print(f"Starting XLE+Glue. Data and logs: {data}", flush=True)
        client = ClientServer(installed.client, ports["client"],
                              {name: services.url(ports, name) for name in ports if name != "client"})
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
        while not supervisor.stopping.wait(1):
            supervisor.check()
    finally:
        print("Stopping.", flush=True)
        started = time.monotonic()
        supervisor.stop()
        if client:
            client.stop()
        print(f"Stopped after {time.monotonic() - started:.1f} s.", flush=True)


if __name__ == "__main__":
    main()
