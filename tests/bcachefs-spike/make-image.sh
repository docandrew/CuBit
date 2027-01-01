#!/usr/bin/env bash
# Format an uncompressed 128 MiB bcachefs image for CuBit Stage 2 tests.
# Usage: make-image.sh <output-image> [source-dir]
#
# When [source-dir] is omitted, creates a clean temporary staging directory
# containing hello.txt with exact ASCII contents:
#   "Hello from CuBit bcachefs Stage 2!\n"
set -euo pipefail

if [ "$#" -lt 1 ] || [ "$#" -gt 2 ] || [ -z "$1" ]; then
    echo "Usage: $0 <output-image> [source-dir]" >&2
    exit 2
fi

OUT_IMG="$1"
SOURCE_DIR="${2:-}"

if command -v bcachefs >/dev/null 2>&1; then
    BCACHEFS_CMD=(bcachefs)
elif [ -n "${BCACHEFS_CLI:-}" ] && command -v "$BCACHEFS_CLI" >/dev/null 2>&1; then
    BCACHEFS_CMD=("$BCACHEFS_CLI")
elif command -v nix >/dev/null 2>&1; then
    BCACHEFS_CMD=(nix shell nixpkgs#bcachefs-tools -c bcachefs)
else
    echo "make-image.sh: missing bcachefs CLI (not in PATH, BCACHEFS_CLI unset, nix unavailable)" >&2
    exit 127
fi

TEMP_STAGE=""
TEMP_IMG=""
cleanup() {
    if [ -n "$TEMP_STAGE" ]; then
        rm -rf "$TEMP_STAGE"
    fi
    if [ -n "$TEMP_IMG" ]; then
        rm -f "$TEMP_IMG"
    fi
}
trap cleanup EXIT INT TERM

if [ -n "$SOURCE_DIR" ]; then
    if [ ! -d "$SOURCE_DIR" ]; then
        echo "make-image.sh: source directory does not exist: $SOURCE_DIR" >&2
        exit 2
    fi
    STAGE_DIR="$SOURCE_DIR"
else
    TEMP_STAGE="$(mktemp -d "${TMPDIR:-/tmp}/cubit-bcachefs-stage.XXXXXX")"
    STAGE_DIR="$TEMP_STAGE"
    printf 'Hello from CuBit bcachefs Stage 2!\n' > "$STAGE_DIR/hello.txt"
fi

OUT_DIR="$(dirname "$OUT_IMG")"
mkdir -p "$OUT_DIR"
TEMP_IMG="$(mktemp "$OUT_DIR/.$(basename "$OUT_IMG").XXXXXX.tmp")"
truncate -s 128M "$TEMP_IMG"

"${BCACHEFS_CMD[@]}" format \
    --force \
    --compression=none \
    --background_compression=none \
    --fs_size=128M \
    --source="$STAGE_DIR" \
    "$TEMP_IMG"

mv -f "$TEMP_IMG" "$OUT_IMG"
TEMP_IMG=""
