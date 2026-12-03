#!/usr/bin/env bash
#  CuBit.ACPI_IO_Regions: the SystemIO regions the launcher grants acpi.svc
#  (fixture.asl), whole and read in overlapping chunks; --prove also proves
#  the unit (level 2). Run in the Nix shell: run.sh IASL [--prove].
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
iasl=$1
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
(cd "$work" && "$iasl" -p fixture "$here/fixture.asl" > /dev/null)
gprbuild -q -p -P "$here/io_regions.gpr"
got=$("$here/bin/scan_main" "$work/fixture.aml")
expected='whole regions 6 refused 1 dropped 0
  0402 + 1
  0400 + 16
  AE00 + 20
  AF00 + 32
  0800 + 128
  0000 + 8
chunked regions 6 refused 1 dropped 0
  0402 + 1
  0400 + 16
  AE00 + 20
  AF00 + 32
  0800 + 128
  0000 + 8'
if [ "$got" = "$expected" ]; then
    echo "PASS acpi-io-regions: constant SystemIO regions taken; computed, memory, too long and PCI config not"
else
    echo "FAIL acpi-io-regions"; diff <(echo "$expected") <(echo "$got") | sed 's/^/    /'; exit 1
fi
if [ "${2:-}" = --prove ]; then
    gnatprove -P "$here/io_regions.gpr" -u cubit-acpi_io_regions.adb -j2
fi
