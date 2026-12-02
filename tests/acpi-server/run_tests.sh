#!/usr/bin/env bash
# Hosted tests of acpi.svc's service core and platform (Linux-hosted, over
# the simulated devices in acpi_server_platform-devices.adb): EC fields at
# three EC speeds (Busy and resume), \_GL and a LockRule field while
# firmware holds the FACS lock, a PCI_Config region that waits for its
# route; the startup walk's order against acpiexec's own initialization of
# the same table. Run inside `nix develop` with TMPDIR set, after
# gprbuild -P tests/acpi-server/server.gpr.
# Usage: tests/acpi-server/run_tests.sh IASL (acpiexec beside it)
set -u
iasl=$1
acpiexec=$(dirname "$iasl")/acpiexec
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
          timeout 60 "$here/bin/server_smoke" "$@" 2>&1 | grep -E '^\\|^loaded|^firmware|^EC0|^RTC0|^cmos')
    if [ "$got" = "$expected" ]; then
        echo "PASS $label"
    else
        echo "FAIL $label"; diff <(echo "$expected") <(echo "$got") | sed 's/^/    /'; fail=1
    fi
}

compile ec_fields -f   # forced: its WordAcc/QWordAcc EC fields break the spec on purpose
compile lock_and_pci
compile init_order
compile routes
compile ec_startup
compile ec_orphan
compile ec_glk
compile devices
compile events
compile ec_events
compile ec_events_glk
compile cmos
compile power
compile bridges
compile gpio
compile hid
compile routes_irq -f   # forced: one _PRT row is malformed on purpose
compile sleep
compile requests

ec_expected='loaded: AE_OK
\TBYT: AE_OK INTEGER_KIND 0x0000000000005AA5
\TWRD: AE_OK INTEGER_KIND 0x000000001234BEEF
\TQWD: AE_OK INTEGER_KIND 0x0102030405060708'
for slow in 0 3 40; do
    check "ec_fields slow $slow" "$ec_expected
firmware releases: 0, GBL_RLS signals: 0, lock word: 0, EC writes: 14" --ec --slow "$slow" "$out/ec_fields.aml" '\TBYT' '\TWRD' '\TQWD'
done

for slow in 0 5; do
    check "ec_fields together, slow $slow" 'loaded: AE_OK
\TCC1: AE_OK INTEGER_KIND 0x00000000000000C1
\TCC2: AE_OK INTEGER_KIND 0x00000000000000C2
\TCC3: AE_OK INTEGER_KIND 0x00000000000000C3
firmware releases: 0, GBL_RLS signals: 0, lock word: 0, EC writes: 32' \
        --ec --slow "$slow" --together "$out/ec_fields.aml" '\TCC1' '\TCC2' '\TCC3'
done

for slow in 0 5; do
    check "ec_fields same writes together, slow $slow" 'loaded: AE_OK
\TSW1: AE_OK INTEGER_KIND 0x0000000000000051
\TSW2: AE_OK INTEGER_KIND 0x0000000000000052
firmware releases: 0, GBL_RLS signals: 0, lock word: 0, EC writes: 16' \
        --ec --slow "$slow" --together "$out/ec_fields.aml" '\TSW1' '\TSW2'
done

check "ec_fields without an EC" 'loaded: AE_OK
\TBYT: AE_NOT_EXIST UNINITIALIZED 0x0000000000000000
firmware releases: 0, GBL_RLS signals: 0, lock word: 0, EC writes: 0' "$out/ec_fields.aml" '\TBYT'

lock_expected='loaded: AE_OK
\TGLK: AE_OK INTEGER_KIND 0x0000000000000000
\TGLF: AE_OK INTEGER_KIND 0x0000000000000077
\TPCI: AE_OK INTEGER_KIND 0x0000000003010300'
check "lock_and_pci, lock free" "$lock_expected
firmware releases: 0, GBL_RLS signals: 0, lock word: 0, EC writes: 0" \
    "$out/lock_and_pci.aml" '\TGLK' '\TGLF' '\TPCI'
check "lock_and_pci, firmware holds the lock" "loaded: AE_OK
firmware: lets the lock go to its waiter
${lock_expected#loaded: AE_OK
}
firmware releases: 1, GBL_RLS signals: 0, lock word: 0, EC writes: 0" \
    --firmware-lock 50 "$out/lock_and_pci.aml" '\TGLK' '\TGLF' '\TPCI'

check "routes: root bridges, a bridge, no root bridge" 'loaded: AE_OK
\TVD1: AE_OK INTEGER_KIND 0x0000000003030510
\TVD2: AE_OK INTEGER_KIND 0x0000000003020020
\TVD7: AE_OK INTEGER_KIND 0x0000000003000730
\TVD8: AE_OK INTEGER_KIND 0x0000000003010840
\TVD9: AE_OK INTEGER_KIND 0x0000000003000900
firmware releases: 0, GBL_RLS signals: 0, lock word: 0, EC writes: 0' \
    "$out/routes.aml" '\TVD1' '\TVD2' '\TVD7' '\TVD8' '\TVD9'
check "routes: a method's region on a reused node" 'loaded: AE_OK
\TLR1: AE_OK INTEGER_KIND 0x0000000003030510
\TLR2: AE_OK INTEGER_KIND 0x0000000003000730
firmware releases: 0, GBL_RLS signals: 0, lock word: 0, EC writes: 0' "$out/routes.aml" '\TLR1' '\TLR2'

check "ec_startup: EC by _HID, ports by _CRS, _REG after the walk" 'EC0 _INI ECON 0x0
EC0 _REG 0x3
loaded: AE_OK
\TECR: AE_OK INTEGER_KIND 0x0000000000000042
firmware releases: 0, GBL_RLS signals: 0, lock word: 0, EC writes: 1' --startup "$out/ec_startup.aml" '\TECR'
# Firmware holds the FACS lock for longer than the startup takes: an EC
# access that needs \_GL (the EC's _GLK) waits for firmware's release, one
# that does not goes ahead.
check "ec_startup: no _GLK, the EC goes ahead of firmware's lock" 'EC0 _INI ECON 0x0
EC0 _REG 0x3
loaded: AE_OK
\TECR: AE_OK INTEGER_KIND 0x0000000000000042
firmware releases: 0, GBL_RLS signals: 0, lock word: 2, EC writes: 1' --startup --firmware-lock 500 \
    "$out/ec_startup.aml" '\TECR'
check "ec_glk: _GLK, the EC waits for firmware's lock" 'EC0 _INI ECON 0x0
EC0 _REG 0x3
loaded: AE_OK
firmware: lets the lock go to its waiter
\TECR: AE_OK INTEGER_KIND 0x0000000000000042
firmware releases: 1, GBL_RLS signals: 0, lock word: 0, EC writes: 1' --startup --firmware-lock 500 \
    "$out/ec_glk.aml" '\TECR'
check "ec_orphan: method _HID, Fixed IO, the EC device's own _REG" 'EC0 orphan _REG 0x3
loaded: AE_OK
\TECR: AE_OK INTEGER_KIND 0x0000000000000024
firmware releases: 0, GBL_RLS signals: 0, lock word: 0, EC writes: 1' --startup "$out/ec_orphan.aml" '\TECR'

devices_got=$(systemd-run --user --scope --quiet -p MemoryMax=4G -p MemorySwapMax=0 \
              timeout 60 "$here/bin/server_smoke" --startup --devices "$out/devices.aml" 2>&1 | grep '^device')
devices_expected='device CPU0 PROCESSOR_KIND hid=ACPI0007 uid= sta= 0x000000000000000F
device _SB_ DEVICE_KIND hid= uid= sta= 0x000000000000000F
device PCI0 DEVICE_KIND hid=PNP0A08 cid=PNP0A03 uid=0 sta= 0x000000000000000F
device GFX0 DEVICE_KIND hid= uid= adr= 0x0000000000020000 sta= 0x000000000000000F
device BAT0 DEVICE_KIND hid=PNP0C0A uid=BAT-1 sta= 0x000000000000001F
device TPD0 DEVICE_KIND hid=ELAN0001 cid=PNP0C50 cid=ACPI0C50 uid=42 sta= 0x000000000000000F
device MHID DEVICE_KIND hid=CUBT0001 uid= sta= 0x0000000000000000
device _SI_ DEVICE_KIND hid= uid= sta= 0x000000000000000F
device _TZ_ DEVICE_KIND hid= uid= sta= 0x000000000000000F
device TZ00 THERMAL_ZONE_KIND hid= uid=7 sta= 0x000000000000000F'
if [ "$devices_got" = "$devices_expected" ]; then
    echo "PASS devices: the table, each kind of ID"
else
    echo "FAIL devices"; diff <(echo "$devices_expected") <(echo "$devices_got") | sed 's/^/    /'; fail=1
fi

events_got=$(systemd-run --user --scope --quiet -p MemoryMax=4G -p MemorySwapMax=0 \
             timeout 60 "$here/bin/server_smoke" --startup --events "$out/events.aml" 2>&1 \
             | grep -E '^(enabled|wake|L|E0|event|rebuild|gpe)')
events_expected='enabled: 03 05 1A
wake: 07 0D
L03
E05
event POWER_BUTTON 0x0000000000000000
event NOTIFY BAT0 0x0000000000000080
event NOTIFY _SB_ 0x0000000000000000
rebuild: TRUE
gpe status: 0x0000000000000080, enables: 0x0000000000000028, pm1 status: 0x0000000000000000'
if [ "$events_got" = "$events_expected" ]; then
    echo "PASS events: GPEs armed and run, wake GPEs left, fixed events, Notify"
else
    echo "FAIL events"; diff <(echo "$events_expected") <(echo "$events_got") | sed 's/^/    /'; fail=1
fi

ec_events_got=$(systemd-run --user --scope --quiet -p MemoryMax=4G -p MemorySwapMax=0 \
                timeout 60 "$here/bin/server_smoke" --startup --events --ec-events "$out/ec_events.aml" 2>&1 \
                | grep -E '^(enabled|Q|event|ec:)')
ec_events_expected='enabled: 16
Q20
Q31
event POWER_BUTTON 0x0000000000000000
event NOTIFY BAT0 0x0000000000000081
ec: queries left 0, gpe 16 enabled TRUE, gpe 16 status 0x0000000000000000'
if [ "$ec_events_got" = "$ec_events_expected" ]; then
    echo "PASS ec_events: the EC's GPE, QR_EC until none, each _Qxx"
else
    echo "FAIL ec_events"; diff <(echo "$ec_events_expected") <(echo "$ec_events_got") | sed 's/^/    /'; fail=1
fi

# The same with _GLK, firmware holding the FACS lock a while: the queries
# wait for it, then run as before; the lock ends free.
ec_glk_got=$(systemd-run --user --scope --quiet -p MemoryMax=4G -p MemorySwapMax=0 \
             timeout 60 "$here/bin/server_smoke" --firmware-lock 500 --startup --events --ec-events \
                 "$out/ec_events_glk.aml" 2>&1 | grep -E '^(enabled|Q|event|ec:|firmware)')
ec_glk_expected="enabled: 16
firmware: lets the lock go to its waiter
Q20
Q31
event POWER_BUTTON 0x0000000000000000
event NOTIFY BAT0 0x0000000000000081
ec: queries left 0, gpe 16 enabled TRUE, gpe 16 status 0x0000000000000000
firmware releases: 1, GBL_RLS signals: 0, lock word: 0, EC writes: 0"
if [ "$ec_glk_got" = "$ec_glk_expected" ]; then
    echo "PASS ec_events_glk: with _GLK the queries wait for firmware's lock"
else
    echo "FAIL ec_events_glk"; diff <(echo "$ec_glk_expected") <(echo "$ec_glk_got") | sed 's/^/    /'; fail=1
fi

check "cmos: the RTC's _REG, NVRAM read and written, RTC and century cells read only" 'cmos: served
RTC0 _REG 0x5
loaded: AE_OK
\TCRD: AE_OK INTEGER_KIND 0x0000000000013711
\TCWR: AE_OK INTEGER_KIND 0x00000000005ABEEF
\TCSS: AE_NOT_EXIST UNINITIALIZED 0x0000000000000000
\TCCE: AE_NOT_EXIST UNINITIALIZED 0x0000000000000000
firmware releases: 0, GBL_RLS signals: 0, lock word: 0, EC writes: 0' --cmos --startup "$out/cmos.aml" '\TCRD' '\TCWR' '\TCSS' '\TCCE'

gpio_got=$(systemd-run --user --scope --quiet -p MemoryMax=4G -p MemorySwapMax=0 \
            timeout 60 "$here/bin/server_smoke" --gpio "$out/gpio.aml" 2>&1 \
            | grep -E '^(gpio|  span|TPD0)')
gpio_expected='gpio INTC1057 path \_SB_\GPI0 table DSDT GPIOADMT uid STRING_UID 810111047 sta DEFAULT_STA 15 spans 2 irq TRUE 14 LEVEL ACTIVE_LOW
  span 0x00000000FD6E0000 0x0000000000010000 MEMORY32_FIXED writable TRUE
  span 0x00000000FD6D0000 0x0000000000010000 MEMORY32_FIXED writable TRUE
TPD0 _INI'
if [ "$gpio_got" = "$gpio_expected" ]; then
    echo "PASS gpio: the GPIO controller observed before any _INI (method _HID, string _UID, default _STA, spans, IRQ)"
else
    echo "FAIL gpio"; diff <(echo "$gpio_expected") <(echo "$gpio_got") | sed 's/^/    /'; fail=1
fi

hid_got=$(systemd-run --user --scope --quiet -p MemoryMax=4G -p MemorySwapMax=0 \
            timeout 60 "$here/bin/server_smoke" --hid "$out/hid.aml" 2>&1 \
            | grep -E '^(hid|  i2c|  gpio|ACPI: a HID)')
hid_expected='ACPI: a HID-over-I2C device'"'"'s resources are not one I2C connection, one GPIO interrupt and controllers devmgr knows; not offered
ACPI: a HID-over-I2C device'"'"'s resources are not one I2C connection, one GPIO interrupt and controllers devmgr knows; not offered
hid offers 2
hid \_SB_\PCI0\I2C0\TPD0 valid TRUE seq 1 table SSDT HIDOFFRT descriptor 32
  i2c \_SB_\PCI0\I2C0 source \_SB.PCI0.I2C0. addr 21 SEVEN_BIT hz 400000 rev 2 pci TRUE 0 TRUE 0 TRUE 0x0000000000150000
  gpio \_SB_\GPI0 source \_SB.GPI0. hid INTC1057 uid INTEGER_UID 1 pin 23 LEVEL ACTIVE_LOW wake TRUE
hid \_SB_\PCI0\I2C1\TPD1 valid TRUE seq 2 table SSDT HIDOFFRT descriptor 1
  i2c \_SB_\PCI0\I2C1 source I2C1. addr 44 SEVEN_BIT hz 1000000 rev 2 pci TRUE 0 TRUE 0 TRUE 0x0000000000150001
  gpio \_SB_\GPI0 source GPI0. hid INTC1057 uid INTEGER_UID 1 pin 5 EDGE ACTIVE_HIGH wake FALSE'
if [ "$hid_got" = "$hid_expected" ]; then
    echo "PASS hid: HID-over-I2C offers (absolute and searched sources, one connection each, the admitted GPIO controller)"
else
    echo "FAIL hid"; diff <(echo "$hid_expected") <(echo "$hid_got") | sed 's/^/    /'; fail=1
fi

bridges_got=$(systemd-run --user --scope --quiet -p MemoryMax=4G -p MemorySwapMax=0 \
               timeout 60 "$here/bin/server_smoke" --startup --bridges "$out/bridges.aml" 2>&1 \
               | grep -E '^(bridge|  window)')
bridges_expected='bridge PCI0 root 1 COMPLETE NO_FAILURE seg 0 bus 0 rows 3 source 60
  window kind 3 0x0000000000000000 0x00000000000000FF length 0x0000000000000100
  window kind 2 0x0000000000000D00 0x000000000000FFFF length 0x000000000000F300
  window kind 1 0x00000000C0000000 0x00000000FEBFFFFF length 0x000000003EC00000
bridge PCI1 root 2 FAILED MISSING_RESOURCES seg 1 bus 128 rows 0 source 0'
if [ "$bridges_got" = "$bridges_expected" ]; then
    echo "PASS bridges: root bridges' _SEG, _BBN and _CRS windows (bus, I/O, memory); a root without _CRS"
else
    echo "FAIL bridges"; diff <(echo "$bridges_expected") <(echo "$bridges_got") | sed 's/^/    /'; fail=1
fi

power_got=$(systemd-run --user --scope --quiet -p MemoryMax=4G -p MemorySwapMax=0 \
             timeout 60 "$here/bin/server_smoke" --startup --power "$out/power.aml" 2>&1 \
             | grep -E '^(power|lid|ac |batter)')
power_expected='power generation 1
lid AVAILABLE OPEN
ac AVAILABLE ONLINE path \_SB_.ADP1
batteries AVAILABLE 3
battery 1 SAMPLED NO_FAILURE EXTENDED_REPORTED ENERGY_AND_POWER design 50000 full 48000 DISCHARGING remaining 36500 rate 10000 path \_SB_.BAT0
battery 2 KNOWN_ABSENT ABSENT NONE_REPORTED UNSPECIFIED_UNIT design 0 full 0 NEITHER remaining 0 rate 0 path \_SB_.BAT1
battery 3 SAMPLED NO_FAILURE LEGACY_REPORTED CHARGE_AND_CURRENT design 4000 full 3900 CHARGING remaining 3000 rate 500 path \_SB_.BAT2'
if [ "$power_got" = "$power_expected" ]; then
    echo "PASS power: lid, AC, batteries (_BIX, absent, _BIF), one pass"
else
    echo "FAIL power"; diff <(echo "$power_expected") <(echo "$power_got") | sed 's/^/    /'; fail=1
fi

routes_got=$(systemd-run --user --scope --quiet -p MemoryMax=4G -p MemorySwapMax=0 \
              timeout 60 "$here/bin/server_smoke" --startup --routes "$out/routes_irq.aml" 2>&1 \
              | grep -E '^(_PIC|route)')
routes_expected='_PIC 0x1
route PCI0 dev 0x0000000000000001 INTA fixed gsi 0x0000000000000017 level low shared
route PCI0 dev 0x0000000000000002 INTB link LNKA gsi 0x0000000000000010 level low shared
route PCI0 dev 0x0000000000000003 INTC link LNKB gsi 0x0000000000000015 edge high
route PCI0 dev 0x0000000000000004 INTD link LNKC gsi 0x000000000000000B edge high
route PCI0 dev 0x0000000000000005 INTA link LNKD unresolved
route RP01 dev 0x0000000000000000 INTA link LNKA gsi 0x0000000000000010 level low shared
routes dropped: 0'
if [ "$routes_got" = "$routes_expected" ]; then
    echo "PASS routes_irq: _PIC (1), _PRT rows, link _CRS (extended, index, small IRQ, none), a bridge's _PRT"
else
    echo "FAIL routes_irq"; diff <(echo "$routes_expected") <(echo "$routes_got") | sed 's/^/    /'; fail=1
fi

sleep_check() {   # state expected
    local got
    got=$(systemd-run --user --scope --quiet -p MemoryMax=4G -p MemorySwapMax=0 \
          timeout 60 "$here/bin/server_smoke" --startup --events --sleep "$1" "$out/sleep.aml" 2>&1 \
          | grep -E '^(TTS|PTS|prepare|entered|pm1 control|enabled after)')
    if [ "$got" = "$2" ]; then
        echo "PASS sleep S$1"
    else
        echo "FAIL sleep S$1"; diff <(echo "$2") <(echo "$got") | sed 's/^/    /'; fail=1
    fi
}
sleep_check 5 'TTS 0x5
PTS 0x5
prepare: READY
entered: TRUE
pm1 control write 0x0000000000000404 0x0000000000001400
pm1 control write 0x0000000000000404 0x0000000000003400
enabled after:'
sleep_check 3 'prepare: NOT_SUPPORTED
entered: FALSE
enabled after: 03'

requests_got=$(systemd-run --user --scope --quiet -p MemoryMax=4G -p MemorySwapMax=0 \
               timeout 60 "$here/bin/server_smoke" --request Inspect "$out/requests.aml" '\NINT' '\NSTR' '\NBUF' \
               '\NPKG' '\_SB_.BAT0._BST' '\_SB_.BAT0._ON_' 2>&1 | grep '^request')
requests_expected='request \NINT: AE_OK 012211000000000000
request \NINT (stale): STALE
request \NSTR: AE_OK 02020000004142
request \NSTR (stale): STALE
request \NBUF: AE_OK 0302000000DEAD
request \NBUF (stale): STALE
request \NPKG: AE_OK 0402000000010700000000000000040100000002010000005A
request \NPKG (stale): STALE
request \_SB_.BAT0._BST: AE_OK 0404000000010100000000000000010200000000000000010300000000000000010400000000000000
request \_SB_.BAT0._BST (stale): STALE
request \_SB_.BAT0._ON_: NOT_ALLOWED
request \_SB_.BAT0._ON_ (stale): STALE'
if [ "$requests_got" = "$requests_expected" ]; then
    echo "PASS requests: encodings, the Inspect role, stale generations"
else
    echo "FAIL requests"; diff <(echo "$requests_expected") <(echo "$requests_got") | sed 's/^/    /'; fail=1
fi

# Startup order. The oracle is acpiexec's own device initialization (its
# Debug lines between "Initializing Device" and "Executed"), less _REG:
# acpiexec replaces the default PCI_Config handler with its own, so ACPICA
# runs no _REG for it there, where under an OS's default handlers it runs
# right after \_SB._INI (AcpiEvInitializeOpRegions), as ours does.
oracle=$(cd "$out" && timeout 60 "$acpiexec" -b quit init_order.aml < /dev/null 2>&1 \
         | sed -n '/^Initializing Device/,/Executed .* _INI methods/p' \
         | sed -n -E 's/^ACPI Debug:  "(.*)"$/\1/p')
ours=$(systemd-run --user --scope --quiet -p MemoryMax=4G -p MemorySwapMax=0 \
       timeout 60 "$here/bin/server_smoke" --startup "$out/init_order.aml" 2>&1 \
       | grep -vE '^(installed|loaded|polls|firmware)')
if [ -n "$oracle" ] && [ "$(grep -v '_REG' <<< "$ours")" = "$oracle" ]; then
    echo "PASS init_order: the device walk as acpiexec's ($(wc -l <<< "$oracle") lines)"
else
    echo "FAIL init_order: the device walk"; diff <(echo "$oracle") <(grep -v '_REG' <<< "$ours") | sed 's/^/    /'; fail=1
fi
if [ "$(sed -n 3p <<< "$ours")" = "PCI0 _REG 0x2" ] && [ "$(grep -c '_REG' <<< "$ours")" = 1 ]; then
    echo "PASS init_order: _REG (PCI_Config) once, after \_SB._INI"
else
    echo "FAIL init_order: _REG"; echo "$ours" | head -4 | sed 's/^/    /'; fail=1
fi

exit $fail
