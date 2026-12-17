import http.client
import json
import os
import stat
import tempfile
import unittest
from pathlib import Path

from launcher import programs, services
from launcher.api import LauncherApi
from launcher.client import ClientServer
from launcher.components import Components
from launcher.settings import DEFAULTS, InvalidSettings, Settings
from launcher.shell_path import complete_path, shell_path
from launcher.supervisor import Supervisor
from launcher.tests.test_supervisor import free_port


class DataFolderTest(unittest.TestCase):
    def setUp(self):
        folder = tempfile.TemporaryDirectory(prefix="data folder ")
        self.addCleanup(folder.cleanup)
        self.data = Path(folder.name)


class ApiTest(DataFolderTest):
    def setUp(self):
        super().setUp()
        (self.data / "index.html").write_text("the client")
        (self.data / "logs").mkdir()
        process = services.Process("storage", [], {"storage": "http://127.0.0.1:1"})
        self.supervisor = Supervisor(self.data, [[process]])
        self.port = free_port()
        self.server = ClientServer(self.data, self.port, {}, LauncherApi(self.supervisor, Settings(self.data), Components(self.data, None)))
        self.server.start()
        self.addCleanup(self.server.stop)
        self.token = self.ask("GET", "/config.json")[1]["launcher"]["token"]

    def ask(self, method, path, body=None, **headers):
        connection = http.client.HTTPConnection("127.0.0.1", self.port, timeout=10)
        self.addCleanup(connection.close)
        headers = {name.replace("_", "-"): value for name, value in headers.items() if value is not None}
        connection.request(method, path, None if body is None else json.dumps(body), headers)
        response = connection.getresponse()
        text = response.read()
        self.assertIsNone(response.getheader("Access-Control-Allow-Origin"))
        return response.status, json.loads(text) if response.getheader("Content-Type") == "application/json" else None

    def launcher(self, method, path, body=None, **headers):
        return self.ask(method, f"/launcher/{path}", body, **{"X_Launcher_Token": self.token, **headers})

    def test_only_its_own_page_is_answered(self):
        own = f"http://127.0.0.1:{self.port}"
        self.assertEqual(200, self.launcher("GET", "state", Origin=own)[0])
        for what, headers in {"no token": {"X_Launcher_Token": None}, "a wrong token": {"X_Launcher_Token": "x"},
                              "another site": {"Origin": "https://example.org"},
                              "a name made to lead here": {"Host": f"example.org:{self.port}"}}.items():
            self.assertEqual(403, self.launcher("POST", "quit", **headers)[0], what)
        self.assertFalse(self.supervisor.stopping.is_set())
        self.assertEqual(403, self.ask("GET", "/config.json", Host="example.org")[0])

    def test_quit(self):
        self.assertEqual(202, self.launcher("POST", "quit")[0])
        self.assertTrue(self.supervisor.stopping.is_set())

    def test_settings_are_saved_for_the_next_start(self):
        status, state = self.launcher("PUT", "settings", {"javaMemoryMb": 2048})
        self.assertEqual((200, 2048, 1536), (status, state["settings"]["javaMemoryMb"], state["applied"]["javaMemoryMb"]))
        self.assertEqual(2048, Settings(self.data).applied["javaMemoryMb"])
        status, answer = self.launcher("PUT", "settings", {"javaMemoryMb": 3000, "logLevel": "LOUD"})
        self.assertEqual(422, status)
        self.assertIn("log level", answer["message"])
        self.assertEqual(2048, Settings(self.data).applied["javaMemoryMb"])

    def test_the_end_of_a_log(self):
        self.assertEqual("", self.launcher("GET", "log?name=storage")[1]["text"])
        self.supervisor.log_path("storage").write_text("old line\n" * 20_000 + "last\n")
        answer = self.launcher("GET", "log?name=storage")[1]
        self.assertTrue(answer["cut"])
        self.assertTrue(answer["text"].startswith("old line\n") and answer["text"].endswith("last\n"))
        self.assertEqual(404, self.launcher("GET", "log?name=../settings")[0])

    def test_what_is_unknown_is_refused(self):
        self.assertEqual(404, self.launcher("POST", "restart")[0])
        self.assertEqual(404, self.ask("POST", "/index.html")[0])


class SettingsTest(DataFolderTest):
    def test_a_change_keeps_what_the_page_does_not_show(self):
        (self.data / "settings.json").write_text('{"ports": {"liger": 8090}, "xle": "/opt/x"}')
        Settings(self.data).change({"keepProofFiles": True})
        again = Settings(self.data)
        self.assertEqual(({"liger": 8090}, "/opt/x", True), (again.ports, again.xle, again.applied["keepProofFiles"]))

    def test_a_file_that_cannot_be_used_is_reported(self):
        for content in ("{", "[]", '{"javaMemoryMb": "much"}'):
            (self.data / "settings.json").write_text(content)
            with self.assertRaises(InvalidSettings, msg=content):
                Settings(self.data)

    def test_they_reach_the_services(self):
        groups = services.processes(programs.from_checkout(), self.data, services.PORTS, "/bin",
                                    {**DEFAULTS, "javaMemoryMb": 900, "logLevel": "DEBUG", "keepProofFiles": True})
        java, vampire = groups[1]
        self.assertIn("-Xmx900m", java.command)
        self.assertEqual("DEBUG", java.env["LIGER_LOG_LEVEL"])
        self.assertEqual("true", vampire.env["VAMPIRE_KEEP_TPTP"])


class ShellPathTest(DataFolderTest):
    def program(self, name, text):
        path = self.data / name
        path.write_text(text)
        path.chmod(path.stat().st_mode | stat.S_IXUSR)
        return str(path)

    def test_the_shells_path_is_read_between_what_its_files_print(self):
        shell = self.program("shell", '#!/bin/sh\necho "PATH=/wrong"\nexport PATH="/my xle:$PATH"\n'
                                      'while [ "$1" != -c ]; do shift; done\neval "$2"\necho bye\n')
        self.assertEqual("/my xle", shell_path(shell).split(":")[0])
        self.assertEqual("", shell_path("/no/such/shell"))

    def test_only_asked_when_xle_is_not_found(self):
        self.assertEqual("/my xle:/bin:/usr/bin", complete_path("/bin:/usr/bin", lambda: "/my xle:/bin"))
        self.assertEqual("/bin", complete_path("/bin", lambda: ""))
        self.program("xle", "")
        path = os.pathsep.join(["/bin", str(self.data)])
        self.assertEqual(path, complete_path(path, lambda: self.fail("asked")))


if __name__ == "__main__":
    unittest.main()
