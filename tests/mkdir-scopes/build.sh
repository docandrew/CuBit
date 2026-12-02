#!/usr/bin/env bash
# The mkdir-scopes guest test: mkdir-scopes.app (C) into $1 (default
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
    "$repo/userspace/ccl/catalogs/native-runtime-services.ccl" "$here/mkdir-scopes.ccl" \
    --schema "$repo/userspace/ccl/interfaces/executable-manifest.ccl" > "$b/mkdir-scopes.S"
as --64 "$b/mkdir-scopes.S" -o "$b/mkdir-scopes.o"
"$repo/userspace/libc/cubit-cc" -O2 -Wall -Wextra -Werror -o "$out/mkdir-scopes.app" \
    "$here/mkdir-scopes.c" --manifest "$b/mkdir-scopes.o"
echo "mkdir-scopes test: $out"
