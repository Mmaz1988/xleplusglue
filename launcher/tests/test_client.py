import json
import tempfile
import unittest
import urllib.error
import urllib.request
from pathlib import Path

from launcher.client import ClientServer
from launcher.tests.test_supervisor import free_port


class ClientServerTest(unittest.TestCase):
    def setUp(self):
        folder = tempfile.TemporaryDirectory()
        self.addCleanup(folder.cleanup)
        bundle = Path(folder.name, "client")
        (bundle / "assets").mkdir(parents=True)
        (bundle / "index.html").write_text("the client")
        (bundle / "main.1a.js").write_text("code")
        (bundle / "config.json").write_text("the one for Docker")
        Path(folder.name, "secret.txt").write_text("outside")
        self.server = ClientServer(bundle, free_port(), {"liger": "http://127.0.0.1:1"})
        self.server.start()
        self.addCleanup(self.server.stop)

    def get(self, path):
        with urllib.request.urlopen(self.server.address + path) as response:
            return response.read().decode(), response.headers

    def test_the_config_names_this_installations_addresses(self):
        body, headers = self.get("/config.json")
        self.assertEqual({"services": {"liger": "http://127.0.0.1:1"}}, json.loads(body))
        self.assertEqual("no-store", headers["Cache-Control"])

    def test_every_page_of_the_client_is_the_client(self):
        for path in ("/", "/chat", "/regression?session=a.b", "/index.html"):
            body, headers = self.get(path)
            self.assertEqual("the client", body, path)
            self.assertEqual("no-store", headers["Cache-Control"], path)

    def test_scripts_have_their_type(self):
        self.assertEqual("text/javascript", self.get("/main.1a.js")[1]["Content-Type"])

    def test_a_missing_file_and_anything_outside_is_not_found(self):
        for path in ("/old.2b.js", "/assets/", "/../secret.txt", "/%2e%2e/secret.txt"):
            with self.assertRaises(urllib.error.HTTPError, msg=path) as raised:
                self.get(path)
            self.assertEqual(404, raised.exception.code)
            raised.exception.close()


if __name__ == "__main__":
    unittest.main()
