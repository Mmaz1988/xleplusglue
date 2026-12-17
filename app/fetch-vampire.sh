#!/usr/bin/env bash
# Downloads the Vampire of versions.env for this machine into build/runtime/vampire/, for the
# launcher and the installers. Docker's image fetches its own (Docker/Dockerfile-vampire).
set -euo pipefail
cd "$(dirname "$0")/.."
source versions.env

case "$(uname -s)-$(uname -m)" in
  Darwin-arm64)  arch=macOS-ARM64; sum=02d88d0669813909e7838e0d05c278fade6e1125f48c68b75e107ce0456cd21b ;;
  Darwin-x86_64) arch=macOS-X64;   sum=2a23e57f4f65019f32f4cc13f38588e9e9668090b057d030cc94f505a6d0b6a3 ;;
  *) echo "No Vampire for $(uname -sm) listed here" >&2; exit 1 ;;
esac

target=build/runtime/vampire
mkdir -p "$target"
zip=$(mktemp)
trap 'rm -f "$zip"' EXIT
curl -fsSL -o "$zip" "https://github.com/vprover/vampire/releases/download/$VAMPIRE_VERSION/vampire-$arch.zip"
# The sums are those of v5.1.0: a new version needs new ones (the release page lists them).
echo "$sum  $zip" | shasum -a 256 -c - >/dev/null
unzip -qojd "$target" "$zip" vampire
chmod +x "$target/vampire"
"$target/vampire" --version | head -1
