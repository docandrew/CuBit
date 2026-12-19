#!/usr/bin/env bash
set -euo pipefail

DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
ROOT="$(cd "$DIR/../.." && pwd)"
LINKS="$DIR/build/links"

mkdir -p "$LINKS"
ln -sf "$ROOT/userspace/services/filesystem/fs_path_checks.ads" "$LINKS/"
ln -sf "$ROOT/userspace/services/filesystem/fs_path_checks.adb" "$LINKS/"
ln -sf "$ROOT/userspace/services/filesystem/fs_home_alias.ads" "$LINKS/"
ln -sf "$ROOT/userspace/services/filesystem/fs_home_alias.adb" "$LINKS/"
ln -sf "$ROOT/userspace/services/filesystem/volume_lists.ads" "$LINKS/"
ln -sf "$ROOT/userspace/services/filesystem/volume_lists.adb" "$LINKS/"

echo "=== [1/2] SPARK proof (gnatprove --level=2) on Fs_Path_Checks, Fs_Home_Alias & Volume_Lists ==="
gnatprove -P "$DIR/prove.gpr" --output=brief

echo "=== [2/2] Hosted Ada tests for Fs_Home_Alias & Volume_Lists ==="
gprbuild -q -P "$DIR/tests.gpr"
"$DIR/build/fs_home_alias_tests"
