"""Serves the client, as nginx does in Docker (frontend/nginx.conf): the files of the bundle, with a
config.json that names this installation's service addresses. And passes on what the page asks the
launcher (api.py)."""
import http.server
import io
import json
import secrets
import threading
from pathlib import PurePosixPath
from urllib.parse import parse_qsl, unquote, urlsplit

from launcher.services import HOST


MAX_BODY = 100_000


class ClientServer:
    def __init__(self, folder, port, addresses, api=None):
        self.address = f"http://{HOST}:{port}"
        address, host = self.address, f"{HOST}:{port}"
        token = secrets.token_urlsafe(32)
        config = json.dumps({"services": addresses, **({"launcher": {"token": token}} if api else {})},
                            indent=2).encode()

        class Handler(http.server.SimpleHTTPRequestHandler):
            # Not from the system, where an installed program may have changed them (Windows).
            extensions_map = {**http.server.SimpleHTTPRequestHandler.extensions_map,
                              ".js": "text/javascript", ".css": "text/css", ".json": "application/json",
                              ".svg": "image/svg+xml", ".ico": "image/x-icon", ".woff2": "font/woff2"}

            def __init__(self, *args):
                super().__init__(*args, directory=str(folder))

            def send_head(self):
                path = unquote(urlsplit(self.path).path)
                self.fresh = False
                if path == "/config.json":
                    # It holds the token. Another site whose name was made to lead here (DNS rebinding)
                    # would be allowed to read it, but asks for that name.
                    if self.headers.get("Host") != host:
                        self.send_error(403)
                        return None
                    return io.BytesIO(self._start_json(200, config))
                # A page of the client, such as /chat: the client itself finds the page.
                if path == "/index.html" or not PurePosixPath(path).suffix and not path.startswith("/assets/"):
                    self.path = "/index.html"
                    self.fresh = True
                return super().send_head()

            def _start_json(self, status, content):
                self.fresh = True
                self.send_response(status)
                self.send_header("Content-Type", "application/json")
                self.send_header("Content-Length", str(len(content)))
                self.end_headers()
                return content

            def do_GET(self):
                if urlsplit(self.path).path.startswith("/launcher/"):
                    self._ask_launcher()
                else:
                    super().do_GET()

            def do_PUT(self):
                self._ask_launcher()

            def do_POST(self):
                self._ask_launcher()

            def _ask_launcher(self):
                self.fresh = True
                url = urlsplit(self.path)
                if api is None or not url.path.startswith("/launcher/"):
                    self.send_error(404)
                    return
                if (self.headers.get("Host") != host or self.headers.get("Origin", address) != address
                        or not secrets.compare_digest(self.headers.get("X-Launcher-Token", "").encode(),
                                                      token.encode())):
                    self.send_error(403)
                    return
                try:
                    length = int(self.headers.get("Content-Length") or 0)
                    if not 0 <= length <= MAX_BODY:
                        raise ValueError
                    body = json.loads(self.rfile.read(length)) if length else None
                except ValueError:
                    self.send_error(400)
                    return
                status, answer = api.answer(self.command, url.path.removeprefix("/launcher/"),
                                            dict(parse_qsl(url.query)), body)
                self.wfile.write(self._start_json(status, json.dumps(answer).encode()))

            def end_headers(self):
                # The names of the other files change with their content.
                if self.fresh:
                    self.send_header("Cache-Control", "no-store")
                super().end_headers()

            def list_directory(self, path):
                self.send_error(404)

            def log_message(self, *_):
                pass

        self._server = http.server.ThreadingHTTPServer((HOST, port), Handler)

    def start(self):
        threading.Thread(target=self._server.serve_forever, name="client", daemon=True).start()

    def stop(self):
        self._server.shutdown()
        self._server.server_close()
