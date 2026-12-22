#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")"

PROVE=0
for arg in "$@"; do
  case "$arg" in
    --prove) PROVE=1 ;;
  esac
done

echo "==> Building hosted desktop-icons test suite"
gprbuild -p -P desktop_icons_tests.gpr -j"$(nproc)"
echo "==> Running desktop-icons tests"
./build/desktop_icons_tests

if [ "$PROVE" -eq 1 ]; then
  echo "==> Proving Desktop_Icon_Grid with GNATprove level 2"
  gnatprove -P desktop_icons_proof.gpr --clean
  gnatprove -P desktop_icons_proof.gpr -j"$(nproc)"
fi
