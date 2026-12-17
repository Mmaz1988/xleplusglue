"""Starting, watching and stopping, with small stand-ins for the services.

    build/venv/bin/python -m unittest discover -s launcher/tests -t .      (from the repo root)
"""
import os
import signal
import socket
import subprocess
import sys
import tempfile
import textwrap
import time
import unittest
from pathlib import Path

from launcher import services
from launcher.supervisor import AlreadyRunning, Supervisor, choose_ports, is_free

ROOT = Path(__file__).resolve().parents[2]

# Answers /health; has a child that ignores SIGTERM, as a stuck program would; notes both pids.
SERVICE = textwrap.dedent("""
    import http.server, json, os, subprocess, sys
    child = subprocess.Popen([sys.executable, "-c",
        "import signal, time; signal.signal(signal.SIGTERM, signal.SIG_IGN); print('set', flush=True); time.sleep(300)"],
        stdout=subprocess.PIPE)
    child.stdout.readline()
    open(sys.argv[2], "w").write(f"{os.getpid()} {child.pid}")
    class Handler(http.server.BaseHTTPRequestHandler):
        def do_GET(self):
            self.send_response(200); self.end_headers()
            self.wfile.write(json.dumps({"status": "ok", "message": None}).encode())
        def log_message(self, *_): pass
    print("serving", flush=True)
    http.server.HTTPServer(("127.0.0.1", int(sys.argv[1])), Handler).serve_forever()
""")


def running(pid):
    state = subprocess.run(["ps", "-o", "stat=", "-p", str(pid)], capture_output=True, text=True).stdout.strip()
    return bool(state) and not state.startswith("Z")


def eventually(condition, seconds=15):
    deadline = time.monotonic() + seconds
    while time.monotonic() < deadline:
        if condition():
            return True
        time.sleep(0.1)
    return False


def free_port():
    with socket.socket() as probe:
        probe.bind(("127.0.0.1", 0))
        return probe.getsockname()[1]


def service(data, name):
    port = free_port()
    return services.Process(name, [sys.executable, "-c", SERVICE, str(port), str(Path(data) / f"{name}.pids")],
                            {name: f"http://127.0.0.1:{port}"}, dict(os.environ))


class SupervisorTest(unittest.TestCase):
    def setUp(self):
        folder = tempfile.TemporaryDirectory(prefix="data folder ")
        self.addCleanup(folder.cleanup)
        self.data = Path(folder.name)
        self.lines = []

    def supervisor(self, *groups):
        supervisor = Supervisor(self.data, list(groups), report=self.lines.append)
        self.addCleanup(supervisor.stop)
        return supervisor

    def pids(self, name):
        return [int(pid) for pid in (self.data / f"{name}.pids").read_text().split()]

    def test_stop_leaves_nothing_behind(self):
        supervisor = self.supervisor([service(self.data, "a")], [service(self.data, "b")])
        self.assertTrue(supervisor.start())
        pids = self.pids("a") + self.pids("b")
        self.assertTrue(all(map(running, pids)))
        self.assertIn("serving", supervisor.log_path("a").read_text())
        supervisor.stop()
        self.assertEqual([], [pid for pid in pids if running(pid)])

    def test_a_service_that_fails_is_reported_and_the_others_run(self):
        broken = services.Process("broken", [sys.executable, "-c", "print('why'); raise SystemExit(3)"],
                                  {"broken": f"http://127.0.0.1:{free_port()}"}, dict(os.environ))
        supervisor = self.supervisor([broken], [service(self.data, "b")])
        self.assertFalse(supervisor.start())
        self.assertEqual({"broken": "ended with code 3 while starting"}, supervisor.failed)
        self.assertIn("why", supervisor.log_path("broken").read_text())
        self.assertTrue(running(self.pids("b")[0]))

    def test_a_service_that_ends_later_is_reported_not_restarted_and_its_programs_end(self):
        supervisor = self.supervisor([service(self.data, "a")])
        self.assertTrue(supervisor.start())
        leader, child = self.pids("a")
        os.kill(leader, signal.SIGKILL)
        self.assertTrue(eventually(lambda: supervisor.check() or supervisor.failed))
        self.assertEqual({"a": "ended with code -9"}, supervisor.failed)
        self.assertFalse(running(child))
        self.assertEqual({}, supervisor.running)

    def test_a_program_that_cannot_be_started_is_reported(self):
        missing = services.Process("missing", ["/no/such/program"], {"missing": "http://127.0.0.1:9"}, dict(os.environ))
        supervisor = self.supervisor([missing])
        self.assertFalse(supervisor.start())
        self.assertIn("missing", supervisor.failed)

    def test_one_launcher_per_data_folder(self):
        first = self.supervisor()
        first.lock()
        with self.assertRaises(AlreadyRunning) as starting:
            self.supervisor().lock()
        self.assertIsNone(starting.exception.address)
        first.announce("http://127.0.0.1:1")
        with self.assertRaises(AlreadyRunning) as running_:
            self.supervisor().lock()
        self.assertEqual("http://127.0.0.1:1", running_.exception.address)

    def test_a_killed_launcher_takes_everything_with_it(self):
        pids_file = self.data / "a.pids"
        program = textwrap.dedent(f"""
            import sys, time
            sys.path.insert(0, {str(ROOT)!r})
            from launcher.tests.test_supervisor import service
            from launcher.supervisor import Supervisor
            supervisor = Supervisor({str(self.data)!r}, [[service({str(self.data)!r}, "a")]])
            supervisor.start()
            print("started", flush=True)
            time.sleep(300)
        """)
        launcher = subprocess.Popen([sys.executable, "-c", program], stdout=subprocess.PIPE, text=True)
        while launcher.stdout.readline() not in ("started\n", ""):
            pass
        launcher.stdout.close()
        pids = [int(pid) for pid in pids_file.read_text().split()]
        self.assertTrue(all(map(running, pids)))
        launcher.kill()
        launcher.wait()
        # A new one waits for the old services to be gone, then has the folder.
        self.supervisor().lock()
        self.assertEqual([], [pid for pid in pids if running(pid)])


class PortsTest(unittest.TestCase):
    def test_a_taken_port_is_replaced_by_the_next_that_nobody_wants(self):
        taken = {100}
        self.assertEqual({"a": 102, "b": 101}, choose_ports({"a": 100, "b": 101}, lambda port: port not in taken))

    def test_a_port_in_use_on_all_addresses_is_not_free(self):
        with socket.socket() as other:
            other.bind(("0.0.0.0", 0))
            other.listen()
            self.assertFalse(is_free(other.getsockname()[1]))


if __name__ == "__main__":
    unittest.main()
