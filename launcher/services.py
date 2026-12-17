"""What to start: one Process per program, with the environment it gets. The counterpart of
Docker/docker-compose.yaml; a variable a service gains belongs in both."""
import os
import shutil
from dataclasses import dataclass, field

HOST = "127.0.0.1"  # this machine only

# Not those of Docker and IntelliJ (8080-8085), so that an installation runs beside them. Below the
# ranges from which systems hand out ports by themselves.
PORTS = {"client": 18000, "liger": 18080, "gswb": 18081, "vampire": 18082, "storage": 18083,
         # The optional components. Named also when they are not installed, or the client and LiGER
         # would ask ports 8084 and 8085, where a development LM and Stanza may be.
         "lm": 18084, "stanza": 18085}

# Variables of the services that must not come from the shell the launcher was started in.
OWN_VARIABLES = ("REDIS_API_URL", "GRAMMAR_STORE_URL", "LIGER_API_URL", "LIGER_URL", "STANZA_URL",
                 "LIGER_GRAMMAR", "LIGER_NAME", "HF_HOME", "LM_MODEL", "LM_RANK_METHOD", "STANZA_MODELS_DIR", "LOG_DIR", "JAVA_TOOL_OPTIONS", "PYTHONHOME")


@dataclass
class Process:
    name: str
    command: list
    addresses: dict  # service -> where it answers /health
    env: dict = field(default_factory=dict)


def url(ports, service):
    return f"http://{HOST}:{ports[service]}"


def base_environment(programs, path, settings, xle=None):
    env = {name: value for name, value in os.environ.items() if name not in OWN_VARIABLES}
    env["PATH"] = os.pathsep.join([*map(str, programs.path), path])
    env["PYTHONPATH"] = str(programs.python_path)
    env["PYTHONDONTWRITEBYTECODE"] = "1"  # the program folder may be read-only
    env["PYTHONUNBUFFERED"] = "1"
    for variable in ("LOG_LEVEL", "LIGER_LOG_LEVEL", "GSWB_LOG_LEVEL"):
        env[variable] = settings["logLevel"]
    if xle:
        env["XLEPATH"] = str(xle)
    return env


def _python(programs, ports, env, name, module, **variables):
    return Process(name, [programs.python, "-m", "uvicorn", module, "--host", HOST, "--port", str(ports[name]),
                          # A running request, such as a long Vampire batch, does not hold up quitting.
                          "--timeout-graceful-shutdown", "3"],
                   {name: url(ports, name)}, {**env, **variables})


def component(name, programs, ports, path, settings, package_paths, model_folder):
    """The service of an optional component (components.py): "lm" or "stanza"."""
    env = base_environment(programs, path, settings)
    env["PYTHONPATH"] = os.pathsep.join(map(str, [programs.python_path, *package_paths]))
    if name == "lm":
        return _python(programs, ports, env, name, "lm.lm_endpoints:app",
                       HF_HOME=str(model_folder),
                       HF_HUB_OFFLINE="1",  # the model is there; or it would look for a newer one
                       LM_MODEL="FacebookAI/roberta-large",
                       LIGER_URL=url(ports, "liger"))
    # In a checkout the package `ud` is the folder Stanza (pyproject.toml).
    package = "ud" if (programs.python_path / "ud").is_dir() else "Stanza"
    return _python(programs, ports, env, name, f"{package}.main:app", STANZA_MODELS_DIR=str(model_folder))


def processes(programs, data, ports, path, settings, xle=None):
    """In groups: each group is started when the one before it answers. `path`: the PATH, with XLE on it;
    `settings`: launcher/settings.py, with every DEFAULTS entry."""
    env = base_environment(programs, path, settings, xle)

    def python(name, module, **variables):
        return _python(programs, ports, env, name, module, **variables)

    storage = python("storage", "Redis.redis_endpoints:app", STORAGE_DB_PATH=str(data / "xleplusglue.sqlite3"))
    vampire = python("vampire", "inference.vampire_endpoints:app",
                     REDIS_API_URL=url(ports, "storage"),
                     # Relative to the data folder: the path goes into a Prolog term, unquoted.
                     BOXER_PATH="gswb_resources/boxer",
                     VAMPIRE_DIR=str(programs.vampire_dir),
                     VAMPIRE_KEEP_TPTP=str(settings["keepProofFiles"]).lower())
    java = Process("liger-gswb",
                   [programs.java, f"-Xmx{settings['javaMemoryMb']}m", "-jar", str(programs.jar), f"--server.address={HOST}"],
                   {name: url(ports, name) for name in ("liger", "gswb")},
                   {**env,
                    "LIGER_PORT": str(ports["liger"]),
                    "GSWB_PORT": str(ports["gswb"]),
                    "LIGER_API_URL": url(ports, "liger"),
                    "GRAMMAR_STORE_URL": url(ports, "storage"),
                    "REDIS_API_URL": url(ports, "storage"),
                    "STANZA_URL": url(ports, "stanza")})
    return [[storage], [java, vampire]]


def prepare_data_folder(programs, data):
    """The services read these beside their working directory, the data folder. Replaced at every
    start, so that they are the installed version's."""
    data.mkdir(parents=True, exist_ok=True)
    for source, target in ((programs.boxer / "boxer", data / "gswb_resources" / "boxer"),
                           (programs.transfer, data / "liger_resources" / "xle_glue_transfer")):
        shutil.rmtree(target, ignore_errors=True)
        shutil.copytree(source, target)
    shutil.copyfile(programs.boxer / "lambdaDRT.pl", data / "gswb_resources" / "lambdaDRT.pl")
