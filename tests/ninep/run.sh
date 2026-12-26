#!/usr/bin/env bash
set -euo pipefail

DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
ROOT="$(cd "$DIR/../.." && pwd)"
LINKS="$DIR/build/links"

mkdir -p "$LINKS"
rm -f "$LINKS"/*.ads "$LINKS"/*.adb
ln -sf "$ROOT/userspace/runtime/gnat/cubit.ads" "$LINKS/"
ln -sf "$ROOT/userspace/lib/ninep/cubit-ninep_codec.ads" "$LINKS/"
ln -sf "$ROOT/userspace/lib/ninep/cubit-ninep_codec.adb" "$LINKS/"

echo "=== [1/2] SPARK proof (gnatprove --level=2) on CuBit.NineP_Codec ==="
gnatprove -P "$DIR/prove.gpr" --output=brief

echo "=== [2/2] Hosted Ada unit & adversarial fuzz tests for 9P2000.L ==="
gprbuild -q -P "$DIR/tests.gpr"
"$DIR/build/ninep_tests"
