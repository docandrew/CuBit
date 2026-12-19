#!/usr/bin/env bash
set -euo pipefail

DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
ROOT="$(cd "$DIR/../.." && pwd)"
LINKS="$DIR/build/links"

mkdir -p "$LINKS"
ln -sf "$ROOT/userspace/runtime/gnat/cubit.ads" "$LINKS/"
ln -sf "$ROOT/userspace/lib/ui/cubit-cvif.ads" "$LINKS/"
ln -sf "$ROOT/userspace/lib/ui/cubit-cvif.adb" "$LINKS/"
ln -sf "$ROOT/userspace/lib/ui/cubit-cvif-codec.ads" "$LINKS/"
ln -sf "$ROOT/userspace/lib/ui/cubit-cvif-codec.adb" "$LINKS/"

echo "=== [1/2] SPARK proof (gnatprove --level=2) on CuBit.CVIF & CuBit.CVIF.Codec ==="
gnatprove -P "$DIR/prove.gpr" --output=brief

echo "=== [2/2] Hosted Ada tests & adversarial fuzz suite for CVIF v1 ==="
gprbuild -q -P "$DIR/tests.gpr"
"$DIR/build/cvif_tests"
