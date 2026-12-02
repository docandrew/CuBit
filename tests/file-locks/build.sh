#!/usr/bin/env bash
# The file-locks guest test: file-locks.app (C) into $1 (default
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
    "$repo/userspace/ccl/catalogs/native-runtime-services.ccl" "$here/file-locks.ccl" \
    --schema "$repo/userspace/ccl/interfaces/executable-manifest.ccl" > "$b/file-locks.S"
as --64 "$b/file-locks.S" -o "$b/file-locks.o"
"$repo/userspace/libc/cubit-cc" -O2 -Wall -Wextra -Werror -o "$out/file-locks.app" \
    "$here/file-locks.c" --manifest "$b/file-locks.o"
echo "file-locks test: $out"
