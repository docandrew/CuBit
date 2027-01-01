#!/usr/bin/env bash
# Prepare a patched local checkout of pinned upstream bcachefs-tools (v1.40.2)
# for the CuBit x86_64-unknown-cubit spike.
set -euo pipefail
cd "$(dirname "$0")"

UPSTREAM_URL="https://github.com/koverstreet/bcachefs-tools.git"
UPSTREAM_REV="44e3d2be544f68fc94e9c237864f0c13f6a7c106"
prepared="target/bcachefs-src"
key=$(sha256sum cubit.patch | cut -d' ' -f1)

if [ -f "$prepared/.cubit-patch" ]; then
    test "$(< "$prepared/.cubit-patch")" = "$key" && exit 0
    echo "cubit.patch changed; remove $prepared and rerun." >&2
    exit 1
fi

if [ -e "$prepared" ]; then
    echo "Incomplete $prepared directory; remove it and rerun." >&2
    exit 1
fi

mkdir -p target
if [ -n "${BCACHEFS_UPSTREAM_DIR:-}" ]; then
    cp -a "$BCACHEFS_UPSTREAM_DIR" "$prepared"
else
    git clone --depth 1 --branch v1.40.2 "$UPSTREAM_URL" "$prepared"
fi

actual_rev=$(git -C "$prepared" rev-parse HEAD)
if [ "$actual_rev" != "$UPSTREAM_REV" ]; then
    echo "Warning: expected upstream rev $UPSTREAM_REV, got $actual_rev" >&2
fi

patch --batch --fuzz=0 -p1 -d "$prepared" < cubit.patch
printf '%s\n' "$key" > "$prepared/.cubit-patch"
echo "Prepared $prepared (patch $key)"
