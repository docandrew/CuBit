#!/usr/bin/env bash
# SPDX-License-Identifier: GPL-3.0-or-later
# BUILD-023: the Storehouse never answers across signing CAs. One small
# component (userspace/apps/sleep) is built with signing key A and then
# with signing key B, sharing one private Storehouse; B's executable must
# be signed again and verify under B's CA, never A's. Then both at once,
# in one TMPDIR, again and again: each build signs in a work directory of
# its own, so neither stores, exports or deletes the other's signed file
# (the shared name TMPDIR/ccl-build-signed-<unsigned digest> did, and
# failed about one build in eight).
#
# Run inside `nix develop` from the repository root, after ccl-build,
# ccl-sign, the user runtime and ccl-manifest are built
# (make -C kernel ccl-build ccl-sign user_runtime ccl-manifest):
#   TMPDIR=... nix develop -c bash tests/ccl-build/signing-ca.sh
# Uses its own Storehouse and keys under TMPDIR; never the user's.
set -euo pipefail
root=$(cd "$(dirname "$0")/../.." && pwd)
: "${TMPDIR:?set TMPDIR outside /tmp}"
: "${CUBIT_GNAT:?run inside nix develop}"
: "${CUBIT_BINUTILS:?run inside nix develop}"
build=$root/userspace/ccl/build/ccl-build/ccl-build
sign=$root/userspace/ccl/build/sign/ccl-sign
component=userspace/apps/sleep
program=$component/build/sleep.app
scratch=$(mktemp -d "$TMPDIR/signing-ca.XXXXXX")
trap 'chmod -R u+w "$scratch" 2>/dev/null; rm -rf "$scratch"' EXIT
store=$scratch/store

"$sign" init --signing "$scratch/A" --name signing-ca-test-a >/dev/null
"$sign" init --signing "$scratch/B" --name signing-ca-test-b >/dev/null

# build KEY: the component signed with KEY, exported to $scratch/out-KEY.
build_with() {
    "$build" build --store "$store" --source-root "$root" \
        --import "gnat-15.3.0-x86_64-linux-musl=$CUBIT_GNAT" --import "binutils-2.46=$CUBIT_BINUTILS" \
        --signing "$scratch/$1" --out "$scratch/out-$1" "$root/$component/component.ccl" \
        >"$scratch/build-$1.log" 2>&1 || { tail -20 "$scratch/build-$1.log"; echo "signing-ca: FAIL: build with $1"; exit 1; }
}
# verifies KEY CA: the KEY build's executable verifies under CA's certificate.
verifies() {
    "$sign" verify --anchor "$scratch/$2/builder-ca.der" "$scratch/out-$1/$program" >/dev/null 2>&1
}

failures=0
expect() {  # expect DESCRIPTION COMMAND...
    if "${@:2}"; then echo "ok    $1"; else echo "FAIL  $1"; failures=$((failures + 1)); fi
}

build_with A
build_with B
expect "A's build verifies under A's CA" verifies A A
expect "B's build verifies under B's CA" verifies B B
expect "B's build does not verify under A's CA" eval '! verifies B A'
expect "A's and B's executables differ" eval '! cmp -s "$scratch/out-A/$program" "$scratch/out-B/$program"'
# The compile and link steps are shared: only signed outputs depend on the CA.
expect "B's build answered its unsigned steps from the cache" \
    grep -Eq '^ccl-build: .*[1-9][0-9]* answered by the cache' "$scratch/build-B.log"
# A again, after B: answered by the cache, and A's signature, not B's.
build_with A
expect "A's rebuild verifies under A's CA" verifies A A
expect "A's rebuild does not verify under B's CA" eval '! verifies A B'

# Both keys at once, sharing the store and TMPDIR.
rounds=20
concurrent_failures=0
for _ in $(seq "$rounds"); do
    (build_with A) >/dev/null & first=$!
    (build_with B) >/dev/null & second=$!
    wait "$first" || concurrent_failures=$((concurrent_failures + 1))
    wait "$second" || concurrent_failures=$((concurrent_failures + 1))
    verifies A A || concurrent_failures=$((concurrent_failures + 1))
    verifies B B || concurrent_failures=$((concurrent_failures + 1))
done
expect "$rounds concurrent A and B builds all built and verified under their own CA" \
    test "$concurrent_failures" = 0
[[ $concurrent_failures == 0 ]] || echo "      $concurrent_failures failed or misverified"

if [[ $failures != 0 ]]; then
    echo "signing-ca: $failures failed"; sed 's/^/  B: /' "$scratch/build-B.log" | tail -8; exit 1
fi
echo "signing-ca: passed"
