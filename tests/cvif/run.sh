#!/usr/bin/env bash
set -euo pipefail

DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
CVIF_SRC="${CVIF_SRC:?Run inside nix develop (CVIF_SRC missing)}"
LINKS="$DIR/build/links"

mkdir -p "$LINKS"
rm -f "$LINKS"/*.ads "$LINKS"/*.adb
ln -sf "$CVIF_SRC/src/cvif.ads" "$LINKS/"
ln -sf "$CVIF_SRC/src/cvif.adb" "$LINKS/"
ln -sf "$CVIF_SRC/src/cvif-codec.ads" "$LINKS/"
ln -sf "$CVIF_SRC/src/cvif-codec.adb" "$LINKS/"

echo "=== [1/2] SPARK proof (gnatprove --level=2) on CVIF & CVIF.Codec ==="
gnatprove -P "$DIR/prove.gpr" --output=brief

echo "=== [2/2] Hosted Ada tests & adversarial fuzz suite for CVIF v1 ==="
gprbuild -q -P "$DIR/tests.gpr"
"$DIR/build/cvif_tests"
