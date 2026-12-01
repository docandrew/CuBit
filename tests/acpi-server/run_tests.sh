#!/usr/bin/env bash
# Hosted tests of acpi.svc's service core and platform (Linux-hosted, over
# the simulated devices in acpi_server_platform-devices.adb): EC fields at
# three EC speeds (Busy and resume), \_GL and a LockRule field while
# firmware holds the FACS lock, a PCI_Config region that waits for its
# route. Run inside `nix develop` with TMPDIR set, after
# gprbuild -P tests/acpi-server/server.gpr.
# Usage: tests/acpi-server/run_tests.sh IASL
set -u
iasl=$1
here=$(cd "$(dirname "$0")" && pwd)
out=${TMPDIR:?}/acpi-server-fixtures
mkdir -p "$out"
fail=0

compile() {   # name [iasl flags]: the fixture's AML in $out
    "$iasl" "${@:2}" -p "$out/$1" "$here/fixtures/$1.asl" > "$out/$1.iasl.log" 2>&1 \
        || { echo "FAIL $1: iasl (see $out/$1.iasl.log)"; fail=1; }
}

check() {   # label expected-file args...
    local label=$1 expected=$2; shift 2
    local got
    got=$(systemd-run --user --scope --quiet -p MemoryMax=4G -p MemorySwapMax=0 \
          timeout 60 "$here/bin/server_smoke" "$@" 2>&1 | grep -E '^\\|^loaded|^firmware')
    if [ "$got" = "$expected" ]; then
        echo "PASS $label"
    else
        echo "FAIL $label"; diff <(echo "$expected") <(echo "$got") | sed 's/^/    /'; fail=1
    fi
}

compile ec_fields -f   # forced: its WordAcc/QWordAcc EC fields break the spec on purpose
compile lock_and_pci

ec_expected='loaded: AE_OK
\TBYT: AE_OK INTEGER_KIND 0x0000000000005AA5
\TWRD: AE_OK INTEGER_KIND 0x000000001234BEEF
\TQWD: AE_OK INTEGER_KIND 0x0102030405060708'
for slow in 0 3 40; do
    check "ec_fields slow $slow" "$ec_expected
firmware releases: 0, routes given: 0, GBL_RLS signals: 0, lock word: 0, EC writes: 14" --ec --slow "$slow" "$out/ec_fields.aml" '\TBYT' '\TWRD' '\TQWD'
done

for slow in 0 5; do
    check "ec_fields together, slow $slow" 'loaded: AE_OK
\TCC1: AE_OK INTEGER_KIND 0x00000000000000C1
\TCC2: AE_OK INTEGER_KIND 0x00000000000000C2
\TCC3: AE_OK INTEGER_KIND 0x00000000000000C3
firmware releases: 0, routes given: 0, GBL_RLS signals: 0, lock word: 0, EC writes: 32' \
        --ec --slow "$slow" --together "$out/ec_fields.aml" '\TCC1' '\TCC2' '\TCC3'
done

for slow in 0 5; do
    check "ec_fields same writes together, slow $slow" 'loaded: AE_OK
\TSW1: AE_OK INTEGER_KIND 0x0000000000000051
\TSW2: AE_OK INTEGER_KIND 0x0000000000000052
firmware releases: 0, routes given: 0, GBL_RLS signals: 0, lock word: 0, EC writes: 16' \
        --ec --slow "$slow" --together "$out/ec_fields.aml" '\TSW1' '\TSW2'
done

check "ec_fields without an EC" 'loaded: AE_OK
\TBYT: AE_NOT_EXIST UNINITIALIZED 0x0000000000000000
firmware releases: 0, routes given: 0, GBL_RLS signals: 0, lock word: 0, EC writes: 0' "$out/ec_fields.aml" '\TBYT'

lock_expected='loaded: AE_OK
\TGLK: AE_OK INTEGER_KIND 0x0000000000000000
\TGLF: AE_OK INTEGER_KIND 0x0000000000000077
\TPCI: AE_OK INTEGER_KIND 0x000000001C1B1A19'
check "lock_and_pci, lock free" "$lock_expected
firmware releases: 0, routes given: 1, GBL_RLS signals: 0, lock word: 0, EC writes: 0" \
    "$out/lock_and_pci.aml" '\TGLK' '\TGLF' '\TPCI'
check "lock_and_pci, firmware holds the lock" "$lock_expected
firmware releases: 1, routes given: 1, GBL_RLS signals: 0, lock word: 0, EC writes: 0" \
    --firmware-lock 50 "$out/lock_and_pci.aml" '\TGLK' '\TGLF' '\TPCI'

exit $fail
