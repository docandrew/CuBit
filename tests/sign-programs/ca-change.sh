#!/usr/bin/env bash
# SPDX-License-Identifier: GPL-3.0-or-later
# BUILD-023: the sign step (tools/sign_programs.py) after CUBIT_SIGNING
# names another CA. A staged program is copied again only when its source
# changes, so the copy this step signed under CA A is still there, signed
# under A, when the next build signs with CA B. That copy must be signed
# again under B; it used to stop the build with
#   refused: UNTRUSTED_BUILDER (NO_ANCHOR)
# Anything else signed under another CA still stops it: a file this step
# never signed, and one replaced since this step signed it.
#
# Run inside `nix develop` from the repository root, after ccl-sign is
# built (make -C kernel ccl-sign):
#   TMPDIR=... nix develop -c bash tests/sign-programs/ca-change.sh
# Makes its own keys and staging directory under TMPDIR.
set -euo pipefail
root=$(cd "$(dirname "$0")/../.." && pwd)
: "${TMPDIR:?set TMPDIR outside /tmp}"
: "${CUBIT_GNAT:?run inside nix develop}"
: "${CUBIT_BINUTILS:?run inside nix develop}"
sign=$root/userspace/ccl/build/sign/ccl-sign
scratch=$(mktemp -d "$TMPDIR/sign-programs-ca.XXXXXX")
trap 'rm -rf "$scratch"' EXIT
for key in A B C; do
    "$sign" init --signing "$scratch/$key" --name "sign-programs-ca-test-$key" >/dev/null
done

# The staged program: a static, non-PIE executable with debug information
# and a build-id, as make stages one before the sign step. It is never run,
# so it needs no C library.
printf 'void _start(void) { for (;;) { } }\n' >"$scratch/program.c"
"$CUBIT_GNAT/bin/x86_64-unknown-linux-musl-gcc" -B"$CUBIT_BINUTILS/bin/" -g -ffreestanding -nostdlib \
    -static -no-pie -Wl,--build-id -o "$scratch/program" "$scratch/program.c"
boot=$scratch/boot
mkdir -p "$boot"
cp "$scratch/program" "$boot/program.app"

# step KEY: the sign step over the staging directory with KEY.
step() {
    python3 "$root/tools/sign_programs.py" "$boot" --signing "$scratch/$1" --sign-tool "$sign" \
        --debug-dir "$scratch/debug" >"$scratch/step.log" 2>&1
}
verifies() {  # verifies CA FILE
    "$sign" verify --anchor "$scratch/$1/builder-ca.der" "$2" >/dev/null 2>&1
}
failures=0
expect() {  # expect DESCRIPTION COMMAND...
    if "${@:2}"; then echo "ok    $1"; else
        echo "FAIL  $1"; sed 's/^/        /' "$scratch/step.log"; failures=$((failures + 1)); fi
}

expect "signed under A" step A
expect "A's signature verifies" verifies A "$boot/program.app"
expect "A again signs nothing" step A
expect "A again counts it already signed" grep -q ' 0 signed, 1 already signed' "$scratch/step.log"
expect "the copy signed under A is signed again under B" step B
expect "it verifies under B" verifies B "$boot/program.app"
expect "it no longer verifies under A" eval '! verifies A "$boot/program.app"'
expect "B again signs nothing" step B
expect "B again counts it already signed" grep -q ' 0 signed, 1 already signed' "$scratch/step.log"

# Replaced since this step signed it: the earlier record no longer matches.
expect "signed under A once more" step A
"$sign" sign --signing "$scratch/C" "$scratch/program" "$scratch/foreign.app"
cp "$scratch/foreign.app" "$boot/program.app"
expect "a file replaced by one signed under C is refused under B" eval '! step B'
expect "the refusal names the anchor" grep -q 'does not verify under' "$scratch/step.log"

# Never signed by this step: a fresh staging directory, no record.
rm -rf "$boot" "$scratch/debug"
mkdir -p "$boot"
cp "$scratch/foreign.app" "$boot/program.app"
expect "a file signed under C that this step never signed is refused" eval '! step B'

if [[ $failures != 0 ]]; then echo "sign-programs ca-change: $failures failed"; exit 1; fi
echo "sign-programs ca-change: passed"
