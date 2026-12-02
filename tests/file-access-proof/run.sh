#!/usr/bin/env bash
# gnatprove of CuBit.File_Access at level 2, every check an error. Run in
# CuBit's Nix shell; memory-capped by the caller (systemd-run MemoryMax).
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
gnat=$here/../../userspace/runtime/gnat
mkdir -p "$here/build/source"
cp "$gnat/cubit.ads" "$gnat/cubit-file_access.ads" "$gnat/cubit-file_access.adb" "$here/build/source/"
cd "$here/../../kernel"
alr exec -- gnatprove -P "$here/proof.gpr" -u cubit-file_access.adb \
    --level=2 --report=fail --checks-as-errors=on -j2
echo "FILE-ACCESS-PROOF: PASS"
