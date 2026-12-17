"""Serves the client, as nginx does in Docker (frontend/nginx.conf): the files of the bundle, with a
config.json that names this installation's service addresses."""
import http.server
import io
import json
import threading
from pathlib import PurePosixPath
from urllib.parse import unquote, urlsplit

from launcher.services import HOST


class ClientServer:
    def __init__(self, folder, port, addresses):
        config = json.dumps({"services": addresses}, indent=2).encode()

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
                    self.fresh = True
                    return self._send_config()
                # A page of the client, such as /chat: the client itself finds the page.
                if path == "/index.html" or not PurePosixPath(path).suffix and not path.startswith("/assets/"):
                    self.path = "/index.html"
                    self.fresh = True
                return super().send_head()

            def _send_config(self):
                self.send_response(200)
                self.send_header("Content-Type", "application/json")
                self.send_header("Content-Length", str(len(config)))
                self.end_headers()
                return io.BytesIO(config)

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
        self.address = f"http://{HOST}:{port}"

    def start(self):
        threading.Thread(target=self._server.serve_forever, name="client", daemon=True).start()

    def stop(self):
        self._server.shutdown()
        self._server.server_close()
