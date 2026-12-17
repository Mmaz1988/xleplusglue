"""/health for the Python services, in the one shape every XLE+Glue service answers with
(docs/plans/INSTALLER_PLAN.md, Stage 3); the client's status page reads it.

    status   "ok", or "incomplete" when something the service needs is missing
    version  when the image's code was built; "development" outside an image
    needs    {name: whether it was found}
    message  what is missing and what to do about it, or null

Shared by every image: the Dockerfiles copy this file beside each service's own code.
"""
import logging
import os

# Written by the Dockerfiles right after the code is copied, so it changes when the code does.
BUILD_FILE = "build.txt"


def version():
    path = os.path.join(os.path.dirname(os.path.abspath(__file__)), BUILD_FILE)
    try:
        with open(path, encoding="utf-8") as file:
            return f"built {file.read().strip()}"
    except OSError:
        return "development"


def health(needs=None, problems=()):
    """`problems`: a sentence for each thing missing."""
    needs = dict(needs or {})
    return {
        "status": "ok" if all(needs.values()) else "incomplete",
        "version": version(),
        "needs": needs,
        "message": " ".join(problems) or None,
    }


class _NoHealthyChecks(logging.Filter):
    """Drops uvicorn's line for an answered GET /health: it is asked every few seconds."""

    def filter(self, record):
        # uvicorn.access logs (client, method, path, http version, status).
        args = record.args
        return not (isinstance(args, tuple) and len(args) == 5 and args[1] == "GET"
                    and str(args[2]).split("?")[0] == "/health" and args[4] == 200)


def quiet_health_log():
    """Call at start-up: uvicorn sets up its loggers before it imports the app."""
    logging.getLogger("uvicorn.access").addFilter(_NoHealthyChecks())
