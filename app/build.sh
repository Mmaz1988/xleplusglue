#!/usr/bin/env bash
# Builds app/target/xleplusglue.jar (LiGER and GSWB in one program) from the repos LFGxDRT,
# GlueSemWorkbench_v2 and liger, as committed: uncommitted changes are not in it.
#
#   app/build.sh           # the repos' own tests are not run; app/'s are
#   app/build.sh --jars    # also jars/liger.jar and jars/gswb.jar for Docker, from the same commits
#
# It builds temporary clones, so services that run from the repos' target/classes (IntelliJ) are
# left alone, and installs the three into the local Maven repository (~/.m2).
# Needs git, Maven and a JDK (17 or newer).
set -euo pipefail

APP="$(cd "$(dirname "$0")" && pwd)"

# ---- Configuration --------------------------------------------------------------------------
# Where the three repos are. By default beside xleplusglue, under their GitHub names. Change it
# here, or leave the file alone and set the variable for one call:
#   LIGER_REPO=~/code/liger app/build.sh
PROJECTS="$(cd "$APP/../.." && pwd)"
LFGXDRT_REPO="${LFGXDRT_REPO:-$PROJECTS/LFGxDRT}"
GSWB_REPO="${GSWB_REPO:-$PROJECTS/GlueSemWorkbench_v2}"
LIGER_REPO="${LIGER_REPO:-$PROJECTS/liger}"
# ---------------------------------------------------------------------------------------------

case "${1:-}" in ''|--jars) ;; *) echo "usage: $0 [--jars]" >&2; exit 2 ;; esac

missing=0
for name in LFGXDRT_REPO GSWB_REPO LIGER_REPO; do
  if [ ! -f "${!name}/pom.xml" ] || ! git -C "${!name}" rev-parse HEAD >/dev/null 2>&1; then
    echo "$name: no git repo with a pom.xml at ${!name}" >&2
    missing=1
  fi
done
if [ "$missing" = 1 ]; then
  echo "Clone it there, or say where it is (see the configuration in $0)." >&2
  exit 1
fi

WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT

install() {  # $1 repo, $2 name of its clone
  if [ -n "$(git -C "$1" status --porcelain -- pom.xml src)" ]; then
    echo "note: $1 has uncommitted changes, which are left out" >&2
  fi
  git clone -q "$1" "$WORK/$2"
  echo "installing $2 $(git -C "$WORK/$2" rev-parse --short HEAD) ..."
  (cd "$WORK/$2" && mvn -q install -DskipTests)
}

executable_jar() {  # $1 name of the clone; its other jar is the library
  find "$WORK/$1/target" -maxdepth 1 -name '*.jar' ! -name '*-plain.jar'
}

# In this order: GSWB uses LFGxDRT, app/ uses both others.
install "$LFGXDRT_REPO" LFGxDRT
install "$GSWB_REPO" GSWB
install "$LIGER_REPO" LiGER
echo "building app ..."
(cd "$APP" && mvn -q clean package)
if [ "${1:-}" = --jars ]; then
  cp "$(executable_jar LiGER)" "$APP/../jars/liger.jar"
  cp "$(executable_jar GSWB)" "$APP/../jars/gswb.jar"
fi
ls -lh "$APP/target/xleplusglue.jar"
