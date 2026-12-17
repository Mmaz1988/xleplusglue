#!/usr/bin/env bash
# Builds app/target/xleplusglue.jar (LiGER and GSWB in one program) from the sibling repos LFGxDRT,
# GlueSemWorkbench_v2 and liger, as committed: uncommitted changes are not in it.
#
#   app/build.sh        # the repos' own tests are not run; app/'s are
#
# It builds temporary clones, so services that run from the repos' target/classes (IntelliJ) are
# left alone, and installs the three into the local Maven repository (~/.m2).
set -euo pipefail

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
ls -lh "$APP/target/xleplusglue.jar"
