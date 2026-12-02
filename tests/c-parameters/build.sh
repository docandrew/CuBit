#!/usr/bin/env bash
# The c-parameters guest test: param-check.app (a C program with typed
# parameters) and its launcher into $1 (default kernel/isodir/boot). Run in
# the Nix shell, under the shared build lock, after
# `make -C kernel libc user_runtime ccl-manifest`.
set -euo pipefail
# Resolved before any cd, while a relative $0 still names this script.
gprbuild_config=${CUBIT_NATIVE_GPRBUILD_CONFIG:-$(make -s --no-print-directory -C "$(git -C "$(dirname "$0")" rev-parse --show-toplevel)/kernel" print-native-gprbuild-config)}
export NIX_HARDENING_ENABLE=""
here=$(cd "$(dirname "$0")" && pwd)
repo=$(cd "$here/../.." && pwd)
out=${1:-$repo/kernel/isodir/boot}
b=$here/build
mkdir -p "$b" "$out"
"$repo/userspace/ccl/build/manifest/ccl-manifest" \
    "$repo/userspace/ccl/catalogs/native-runtime-services.ccl" "$here/manifest.ccl" \
    --schema "$repo/userspace/ccl/interfaces/executable-manifest.ccl" --c-output "$b/startup.h" > "$b/param-check.S"
as --64 "$b/param-check.S" -o "$b/param-check.o"
"$repo/userspace/libc/cubit-cc" -O2 -Wall -Wextra -Werror -I"$b" -I"$repo/userspace/c" -o "$out/param-check.app" \
    "$here/param-check.c" --manifest "$b/param-check.o"
# The same with declared defaults: every field (param-defaults.app), and
# all but one (param-partial.app, never started: refused).
for program in defaults partial; do
    mkdir -p "$b/$program"
    "$repo/userspace/ccl/build/manifest/ccl-manifest" \
        "$repo/userspace/ccl/catalogs/native-runtime-services.ccl" "$here/$program.ccl" \
        --schema "$repo/userspace/ccl/interfaces/executable-manifest.ccl" --c-output "$b/$program/startup.h" > "$b/$program/manifest.S"
    as --64 "$b/$program/manifest.S" -o "$b/$program/manifest.o"
done
"$repo/userspace/libc/cubit-cc" -O2 -Wall -Wextra -Werror -I"$b/defaults" -I"$repo/userspace/c" -o "$out/param-defaults.app" \
    "$here/param-defaults.c" --manifest "$b/defaults/manifest.o"
"$repo/userspace/libc/cubit-cc" -O2 -Wall -Wextra -Werror -I"$b/partial" -I"$repo/userspace/c" -o "$out/param-partial.app" \
    "$here/param-defaults.c" --manifest "$b/partial/manifest.o"
mkdir -p "$here/check/build/generated"
"$repo/userspace/ccl/build/manifest/ccl-manifest" \
    "$repo/userspace/ccl/catalogs/native-runtime-services.ccl" "$here/check/manifest.ccl" \
    --schema "$repo/userspace/ccl/interfaces/executable-manifest.ccl" \
    --startup-output "$here/check/build/generated/startup.ads" > "$here/check/build/manifest.S"
as --64 "$here/check/build/manifest.S" -o "$here/check/build/manifest.o"
rm -f "$here/check/build/c-parameters-check.app"
(cd "$repo/kernel" && alr exec -- gprbuild $gprbuild_config -q -P "$here/check/c_parameters_check.gpr")
cp "$here/check/build/c-parameters-check.app" "$out/c-parameters-check.app"
echo "c-parameters test: $out"
