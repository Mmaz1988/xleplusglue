#!/usr/bin/env bash
# Builds app/target/xleplusglue.jar (LiGER and GSWB in one program) from the sibling repos LFGxDRT,
# GlueSemWorkbench_v2 and liger, as committed: uncommitted changes are not in it.
#
#   app/build.sh           # the repos' own tests are not run; app/'s are
#   app/build.sh --jars    # also jars/liger.jar and jars/gswb.jar for Docker, from the same commits
#
# It builds temporary clones, so services that run from the repos' target/classes (IntelliJ) are
# left alone, and installs the three into the local Maven repository (~/.m2).
set -euo pipefail

case "${1:-}" in ''|--jars) ;; *) echo "usage: $0 [--jars]" >&2; exit 2 ;; esac
APP="$(cd "$(dirname "$0")" && pwd)"
REPOS="$(cd "$APP/../.." && pwd)"
WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT

# In this order: GSWB uses LFGxDRT, app/ uses both others.
for repo in LFGxDRT GlueSemWorkbench_v2 liger; do
  if [ -n "$(git -C "$REPOS/$repo" status --porcelain -- pom.xml src)" ]; then
    echo "note: $repo has uncommitted changes, which are left out" >&2
  fi
  git clone -q "$REPOS/$repo" "$WORK/$repo"
  echo "installing $repo $(git -C "$WORK/$repo" rev-parse --short HEAD) ..."
  (cd "$WORK/$repo" && mvn -q install -DskipTests)
done
echo "building app ..."
(cd "$APP" && mvn -q clean package)
if [ "${1:-}" = --jars ]; then
  cp "$WORK/liger/target/liger-20250303.jar" "$APP/../jars/liger.jar"
  cp "$WORK/GlueSemWorkbench_v2/target/GlueSemWorkbench-1.0-SNAPSHOT.jar" "$APP/../jars/gswb.jar"
fi
ls -lh "$APP/target/xleplusglue.jar"
