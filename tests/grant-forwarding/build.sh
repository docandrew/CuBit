#!/usr/bin/env bash
# The grant-forwarding guest test (<cubit/channels.h>): forward-origin.app,
# forward-relay.app and forward-reader.app, all C, into $1 (default
# kernel/isodir/boot). Run in the Nix shell, under the shared build lock,
# after `make -C kernel libc ccl-manifest`.
set -euo pipefail
export NIX_HARDENING_ENABLE=""
here=$(cd "$(dirname "$0")" && pwd)
repo=$(cd "$here/../.." && pwd)
out=${1:-$repo/kernel/isodir/boot}
b=$here/build
mkdir -p "$b" "$out"
for program in forward-origin forward-relay forward-reader; do
    "$repo/userspace/ccl/build/manifest/ccl-manifest" \
        "$repo/userspace/ccl/catalogs/native-runtime-services.ccl" "$here/$program.ccl" \
        --schema "$repo/userspace/ccl/interfaces/executable-manifest.ccl" > "$b/$program.S"
    as --64 "$b/$program.S" -o "$b/$program.o"
    "$repo/userspace/libc/cubit-cc" -O2 -Wall -Wextra -Werror -o "$out/$program.app" \
        "$here/$program.c" --manifest "$b/$program.o"
done
echo "grant-forwarding test: $out"
