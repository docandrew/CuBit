#!/usr/bin/env bash
# The last-words guest test: last-words.app (C) into $1 (default
# kernel/isodir/boot). Run in the Nix shell after
# `make -C kernel libc ccl-manifest`.
set -euo pipefail
export NIX_HARDENING_ENABLE=""
here=$(cd "$(dirname "$0")" && pwd)
repo=$(cd "$here/../.." && pwd)
out=${1:-$repo/kernel/isodir/boot}
b=$here/build
mkdir -p "$b" "$out"
"$repo/userspace/ccl/build/manifest/ccl-manifest" \
    "$repo/userspace/ccl/catalogs/native-runtime-services.ccl" "$here/last-words.ccl" \
    --schema "$repo/userspace/ccl/interfaces/executable-manifest.ccl" > "$b/last-words.S"
as --64 "$b/last-words.S" -o "$b/last-words.o"
"$repo/userspace/libc/cubit-cc" -O2 -Wall -Wextra -Werror -o "$out/last-words.app" \
    "$here/last-words.c" --manifest "$b/last-words.o"
echo "last-words test: $out"
