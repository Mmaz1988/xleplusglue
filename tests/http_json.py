"""JSON over HTTP for the test and probe scripts: one place for the request and for what a
failure says (clean-up D8). Each script keeps only what is its own: its timeout, and what it
does with a failure."""
import json
import urllib.error
import urllib.request


class HttpJsonError(RuntimeError):
    """The service answered with an error status."""

    def __init__(self, url, status, body):
        super().__init__(f"{url}: HTTP {status}: {body[:300]}")
        self.url = url
        self.status = status
        self.body = body


def request_json(method, url, payload=None, timeout=120):
    """Sends `payload` as JSON (None: no body) and returns the parsed answer, None for an empty
    one. An error status raises HttpJsonError; an unreachable service a RuntimeError saying so."""
    data = None if payload is None else json.dumps(payload).encode("utf-8")
    request = urllib.request.Request(url, data=data, headers={"Content-Type": "application/json"}, method=method)
    try:
        with urllib.request.urlopen(request, timeout=timeout) as response:
            body = response.read().decode("utf-8")
    except urllib.error.HTTPError as error:
        raise HttpJsonError(url, error.code, error.read().decode("utf-8", errors="replace")) from None
    except urllib.error.URLError as error:
        raise RuntimeError(f"{url}: cannot reach the service ({error.reason})") from None
    return json.loads(body) if body else None


def post_json(url, payload, timeout=120):
    return request_json("POST", url, payload, timeout)


def get_json(url, timeout=120):
    return request_json("GET", url, None, timeout)
