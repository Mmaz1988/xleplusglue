# XLE+Glue with inference capabilities

This branch contains the XLE+Glue tools required for inference based experiments and receives corresponding updates before they are added to the main branch.

# Branches

The three following branches provide access to three main variants of XLE+Glue. 

 - [XLE+Glue with Inference](https://github.com/Mmaz1988/xleplusglue/tree/lfg2026_pragmatic_parsing) (CURRENT) 
 - [UD+Glue](https://github.com/Mmaz1988/xleplusglue/tree/2025_udplusglue)
 - [Local XLE+Glue](https://github.com/Mmaz1988/xleplusglue/tree/2025_xlepluglue_local)

The _XLE+Glue with Inference_ branch corresponds to the main branch of this repository providing the most comprehensive demonstration of the XLE+Glue toolset including inference. The _UD+Glue_ branch substitutes the XLE for Stanza's Universal Dependency parser which is couched in a Docker container. Thus, no extra installation is needed. The _Local XLE+Glue_ is a more compact version of XLE+Glue that ommits the reasoning component (adding support for this is a future goal), and the Docker architecture including the Web interface. It is designed to allow users to use XLE+Glue within the original user interface of the XLE. 

The corresponding branches contain sub-branches with demos for specific events/papers. From these, substantial updates are incorporated into the main braches regularly.


## Intro

This repository serves to provide a toolset for working with XLE+Glue. Furthermore, it provides the means to create a Docker container for running the components in a virtual environment.
This repository contains:
- XLE+Glue: A simple user interface for using the Glue Semantics Workbench with XLE
- The latest version of the Glue Semantics Workbench
- The latest version of LiGER (Linguistic Graph Expansion and Rewriting) 
- XLE+Glue_web: A browser-based user interface for the GSWB and LiGER
- Sample Grammars for XLE+Glue (There are two encoding styles for grammars, an avm-based encoding and a "literal" encoding)
- An interface to the Vampire theorem prover that is integrated in the web interface
- A storage service (an HTTP API over one SQLite file) for shared session data across modules
- A docker compose file for running the system on a local docker container

## Requirements

- Access to the XLE binaries (distributed via the **[University of Konstanz](https://ling.sprachwiss.uni-konstanz.de/pages/xle/index.html)**, requires signing a license with PARC)
- **[Docker](https://www.docker.com/)**

### For running local version

- Java (jars are compiled at version 17; available at **[OpenJDK](https://jdk.java.net/13/)**
- **[SWI-Prolog](https://www.swi-prolog.org/) (version > v6.xx)**

## Installation -- XLE+Glue_web

For the system to work properly, you need access to the XLE binaries for Linux. These need to be stored in a folder called _xle_ in the root directory of this repository. The Dockerfile-liger specifies where to copy the XLE binaries from if you want to store them elsewhere.

Grammars are loaded from the grammar store. Upload a grammar folder in the _Grammar explorer_, or fill the store with the grammars of this repository (`python3 tools/grammar_sync.py sync`, while the system runs). No restart is needed, and LiGER loads its last grammar again when it starts.

When LiGER runs outside Docker, it looks for XLE in the folder named by the environment variable `XLEPATH`, then in `/Applications/xle`, `/xle`, `/opt/xle` and `/usr/local/xle`, and last on the `PATH`.

## Running the system 

The system can be started from the command line by navigating to the _./Docker_ folder within the repository. There you need to execute the following command:

```
docker compose up --build
```
This will start the system and provide access to the browser-based user interface. It is hosted on _http://localhost:80_ 
The _Services_ page there shows which services run, in which version, and whether XLE works.

The browser finds the services through `config.json` beside `index.html` (in `frontend/xleplusglue-client/`). Change it when they are not on this machine or not on their usual ports: an address is a URL or a path that your web server forwards, e.g. `/api/liger`.

The system has been tested with Firefox and Chrome. 

Sessions, documents and the grammar store are kept by the `storage` service in one SQLite file on the Docker volume `storage-data`, so session state survives container rebuilds. `docker compose down -v` deletes that volume, and with it all sessions and stored grammars.

The storage API is exposed on `http://localhost:8083`, including `GET /last_session`, `PUT /last_session`, and `GET /last_session_summary` for the default session.

Earlier versions kept this data in Redis, in the host folder `./redis-data`. `Redis/migrate_from_redis.py` copies it into the SQLite file: run it in the storage image against a running Redis that holds the old data (its help text explains the options).

The system can be shut down by using the keyboard command _ctrl+c_ in the command line where the docker container is running.

For further details, a documentation document will be made available soon. 

## Recommended settings for testing grammars (to be set in the xlerc file)

We demonstrate two groups of grammars: Those using the avm-based encoding and those using the "literal" encoding. The avm-based grammars can be found in grammars-fstr-notation and the grammars using the literal notation are found in grammars-literal-notation. These grammars are stored in separate folders as they produce auxiliary files which would clutter the folder otherwise. We recommend using this approach for all literal-notation grammars.
Some branches might contain an additional demo folder containing a grammar demonstrating the capabilities of the respective branch. Here, we demonstrate the inference grammar with additional TAM rules (i.e., a hybrid grammar).

F-structure encoding

| Grammar                  | Prover | semParser | processDRT | mcEncoding | transfer |
|--------------------------|--------|-----------|------------|------------|----------|
| glue-basic               | 0      | 0         | 0          | 0          | 0        |
| glue-basic-semparser     | 0      | 1         | 0          | 0          | 0        |
| glue-basic-semstr        | 0      | 0         | 0          | 0          | 0        |
| glue-basic-flat-encoding | 0      | 0         | 0          | 0          | 0        |

Literal encoding


| Grammar                  | Prover | semParser | processDRT | mcEncoding | transfer |
|--------------------------|--------|-----------|------------|------------|----------|
| glue-basic               | 0      | 0         | 0          | 1          | 0        |
| glue-basic-drt           | 0      | 2         | 1          | 1          | 0        |


Demo


| Grammar             | Prover | semParser | processDRT | mcEncoding | transfer |
|---------------------|--------|-----------|------------|------------|----------|
| main_fracas_grammar | 1      | 2         | 1          | 1          | 1        |



These are the settings intended for the different grammars. Using different settings might cause problems.
Generally, the HEPPLE prover (0) allows for linear quantification, while the LEV prover allows for more efficient solving, including the noscope flag.

## Known issues

- Due to XLE's and Vampire's architecture, the Docker-based XLE interface and the inference interface are a bit slow on ARM machines.
