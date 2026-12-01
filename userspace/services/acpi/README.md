# acpi.svc

acpi.svc runs the platform's ACPI firmware (AML) in user space on CuBit's own
interpreter, and serves what it learns to power.svc, devmgr and inspection
clients. The design, its decisions and its open questions are in
[SERVICE-DESIGN.md](SERVICE-DESIGN.md).

## Layout

| Directory | What it holds |
|---|---|
| `aml/` | The AML machine (`AML.Core.*`): namespace, objects, code, the interpreter, field access. SPARK, proved at level 2 ([aml/README.md](aml/README.md)). |
| `server/` | The service on the machine (`ACPI_Server.*`): startup walk, executions, device table, events (SCI, GPEs, Notify), EC, power sources, sleep, PCI interrupt routes, host bridges, GPIO admission, HID-over-I2C offers, client requests. SPARK, proved. |
| `server/native/` | The CuBit process: the component, its manifest, and the glue to the runtime (handles, IPC, memory windows, ports). Not yet SPARK. |
| `ec/` | The embedded-controller transaction engine, its types, and the ECDT boot-EC decoder. |
| `power/` | Battery and power-source values, codecs and pages read by power.svc. |
| `resource-data/` | Resource descriptor decoders (ACPI 6.5, 6.4), proved; one document per descriptor family. |
| `resource-consumer/` | Host-bridge resource collection and projection over the decoders. |
| `lib/` | The FADT decoders, the CMOS rules, the Global Lock policy, and AML helpers (names, integers, BCD) the service reuses. |
| `hid-i2c/` | HID-over-I2C wire and descriptor units shared with the HID driver. |
| `backend/native/` | The PCI configuration window client the check applications use. |

## Tests

- `tests/aml-machine`: AML fixtures on the machine (`run_fixtures.sh`) and
  the machine's proof (`prove.gpr`).
- `tests/acpi-server`: the service's units on hosted firmware fixtures
  (`run_tests.sh`) and their proof (`prove.gpr`).
- `tests/acpi-aslts-corpus`: ACPICA's ASLTS suite on the machine and on
  `acpiexec`, scored per test.
- `tests/aml-bench`: the speed suite against ACPICA.
- `tests/headless`: `acpi-one-service`, `acpi-sci`, `acpi-shutdown`,
  `acpi-pci-config` and others run the service on QEMU.

All of these run on Linux except `tests/headless`, which boots CuBit.
