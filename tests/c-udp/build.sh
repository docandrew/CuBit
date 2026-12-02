#!/usr/bin/env bash
# The c-udp guest test (NET-002): udp-check.app, C, into $1 (default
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
    "$repo/userspace/ccl/catalogs/native-runtime-services.ccl" "$here/udp-check.ccl" \
    --schema "$repo/userspace/ccl/interfaces/executable-manifest.ccl" > "$b/udp-check.S"
as --64 "$b/udp-check.S" -o "$b/udp-check.o"
"$repo/userspace/libc/cubit-cc" -O2 -Wall -Wextra -Werror -o "$out/udp-check.app" \
    "$here/udp-check.c" --manifest "$b/udp-check.o" -lpthread
echo "c-udp test: $out"
