# acpi.svc on the new AML core (design draft 1, 2026-11-30)

User decisions (2026-11-30): leaf server (clients pull after a Wake; no
calls from acpi.svc to devmgr/power/procmgr); EC accesses yield the AML
context while the EC is busy; the Inspect role reads the namespace and
evaluates a policy-listed set of side-effect-free methods.
Concurrency (user, 2026-11-30): one thread; executions interleave only at
blocking points (Sleep, Wait, Acquire of a held Mutex, a busy Serialized
method, an EC transaction), as ACPICA's interpreter lock does; never by time
slice. A Running execution whose turn ended is resumed before any other
(scheduler rule, proved). Name-creating NotSerialized methods are
auto-serialized at load (ACPICA AcpiDsAutoSerializeMethod); node references
carry generations so a reference to a returned method's node never names a
reused one.

Goal (user, 2026-11-29/30): the userspace ACPI service, rewritten as needed, at
least as correct as ACPICA (ASLTS parity or better), 100% SPARK AoRTE (no
`pragma Assume`, no `SPARK_Mode => Off` except direct hardware access through
Import/Address), and at least as fast as ACPICA, natively. Services reach it
only through the standard library, on IPC revision 2 (rendezvous endpoints,
badged notifications, memory objects; PLAN-V2, CUTOVER.md).

## Status (2026-12-01)

- The service runs on the new core natively (`server/native`); the old
  interpreter, facade and service (`lib/aml_*`, `ACPI_Service_Core`,
  `native/`, `backend/`, `field-client/`, `passive/` and the rest) are
  deleted, with their tests. Section 1 describes the deleted service.
- Done and proved: startup walk, device table, events (SCI, GPEs, Notify,
  power button), EC with _GLK, CMOS, power sources, sleep (S5), PCI
  interrupt routes, host bridges, GPIO admission, HID-over-I2C offers,
  client requests.
- The leaf-server pull of section 2 is in place for devmgr's startup facts
  (2026-12-01): procmgr offers devmgr acpi.svc's endpoint badged for the
  Devices role (`CuBit.ACPI_Devices`); devmgr subscribes with a waker and
  pulls the GPIO controller (then releases it before any device _INI), the
  host-bridge roots, the HID-over-I2C offers and the setup phase, each into
  a page it lends with the call. acpi.svc calls no other service. The push
  exchanges' message layouts are gone; their decision vocabularies
  (`GPIO_Bootstrap_Exchange.Disposition`, `HID_Offer_Exchange.Disposition`,
  `Consumer_Initialization_Exchange.Phase_Status`) remain devmgr's.
- Open: SPARK for `server/native` beyond its hardware-access leaves; the
  native benchmark against ACPICA (`tests/aml-bench` is hosted); the I/O
  port and PCI-write capability rules (decided 2026-12-01: ranges granted
  statically at launch from a scan of the tables' OperationRegions; AML
  writes to a driver-held PCI function limited to its PMCSR).

## 1. What is wrong with the current service

- **The facade is built on the old interpreter's types.** `ACPI_Service_Core`
  (86 operations) exposes `Node_Descriptor` (147 files), `Access_Status`
  (122), `Namespace.Node_ID` (80), `AML_Execute.Execution_Status` (73),
  `AML_Identity` (50), retained-result handles, storage capacities and
  import phases. Most of the consumer code (about 60k lines across native/,
  backend/, ec/, power/, hid-i2c/, passive/, resource-consumer/,
  field-client/) exists to manage that interpreter's lifetimes: freshness
  checks on descriptors (`Current_Node` 135 sites, `Current_Binding` 19),
  retained roots, context keys, admission phases. The new core's nodes are
  stable until their table is unloaded, and a result is an owned `Value`,
  so almost none of that is needed.
- **Evaluation is synchronous and can stall the service.** EC field access
  polls the EC in line (`ec/acpi_local_ec_field_provider.adb`); a client read
  waits behind GPE and query work; Sleep and Stall block the only thread.
- **The IPC graph points up.** acpi.svc calls devmgr (GPIO bootstrap
  admission, consumer-initialization report, HID offers, host bridges):
  against [[ipc-dag]]. About a dozen bespoke runtime exchanges carry what is
  one service's protocol.
- **Proof stops at the facade.** Runtime checks are on (`checks =>
  Checks.Enabled`), and the generic layers crash GNATprove.

## 2. Shape

```
             devmgr   procmgr   power.svc   CCL/agents (inspection)
                \        |        /            /
                 Call (badged send capabilities; replies may be saved)
                                 |
   +------------------------- acpi.svc ---------------------------------+
   | Service loop (one thread): ReplyRecv + bound notification          |
   |   (SCI line, EC, timer).  Requests -> Work; Work -> Machine turns.  |
   |                                                                    |
   | Machine: AML.Core.Machine, one instance, N execution contexts      |
   |   (client evaluations, GPE _Lxx/_Exx, EC _Qxx, init walk).         |
   |   Blocked contexts (Sleep, Wait, Acquire, EC wait) yield.           |
   |                                                                    |
   | Platform: region dispatch by space (SystemMemory, SystemIO,         |
   |   PCI_Config, EmbeddedControl, CMOS, table data); fixed hardware   |
   |   (PM1/GPE blocks, SCI, Global Lock in FACS, PM timer, sleep entry)|
   |                                                                    |
   | Devices: built once after _INI: path, _HID/_CID/_UID/_ADR/_STA,    |
   |   _CRS decoded (resource-data), _DEP; refreshed on Notify/Bus Check |
   | Power: AC/battery/lid/buttons/sleep objects (power/ decoders kept)  |
   +--------------------------------------------------------------------+
                 Wake (badged notification) to subscribers
```

acpi.svc becomes a **leaf server**: everything it needs from above (I/O
windows, firmware data, ECAM, the SCI line, platform-pool memory) arrives in
its bootstrap meeting; afterwards it only answers calls and wakes
subscribers. It never calls another service, so the graph stays a DAG.

## 3. The protocol (one runtime package, `CuBit.ACPI`)

Replaces the query client, field client and the ACPI-to-devmgr/power
exchanges (`hid_offer_exchange`, `gpio_bootstrap_exchange`,
`consumer_initialization_exchange`, `host_bridge_windows` publication,
`power_event_exchange`'s ACPI half). The launch-time hardware handoffs
(`acpi_window_exchange`, `acpi_fixed_windows`, `acpi_sci_route`,
`firmware_data_exchange`) stay as the bootstrap meeting's contents.

- **Authority is the badge.** Each client holds a send capability minted from
  acpi.svc's receive right, with a badge naming its role, granted by the
  manifest: `Devices` (devmgr: enumerate, resources, _STA, _DSM for drivers
  it binds, GPIO/HID facts), `Power` (power.svc: battery, AC, lid, buttons,
  Prepare_To_Sleep, Enter_Sleep_State), `Inspect` (CCL/agents: read-only
  namespace walk, evaluate methods marked side-effect-free by policy),
  `Platform` (procmgr: S5/reboot). A request outside its badge's role is
  refused, typed.
- **Calls.** Requests are synchronous `Call`s with words: a node id + generation
  or a path, an operation, up to 7 typed arguments. Small results come back in
  the reply words; larger ones (`_CRS`, `_BIX`, device lists, packages) are
  written into a memory object the client lends with the call
  (`Memory_Loans.Call_Lending`), length and type in the reply. acpi.svc never
  maps client memory except for the duration of the call that lent it.
- **Slow evaluations don't hold the loop.** A request whose AML blocks
  (Sleep, EC transaction, Acquire with timeout) saves its reply; the loop
  serves other clients and events and answers when the context finishes.
  Each client has at most K outstanding requests (a manifest bound); the
  client's deadline covers the whole call.
- **Events.** A client subscribes with a `Waker` (its badge bit says
  "acpi") and a mask (Notify on devices it names, power-button, lid, AC,
  battery, device-check). acpi.svc queues records per subscriber in a
  bounded ring it owns and Wakes; the client fetches with a `Call`
  (`Take_Events`). Nothing is lost silently: a full ring coalesces by
  (device, value) and counts what it merged; the count is in the next fetch.
- **Devices.** `Enumerate (from, max)` returns device records (node id,
  path, HID/CID/UID/ADR, STA, flags) in the lent buffer; `Resources (node)`
  returns the decoded `_CRS`; device-check/bus-check Notify refreshes them
  and raises an event. devmgr pulls; acpi.svc never pushes.

## 4. Inside

- **Machine.** One `AML.Core.Machine` instance, capacities fixed at launch
  from the manifest. Execution contexts (synchronization plan step 2): each
  is a control state (pending/blocks/frames/position) over the shared data.
  Scheduling: event contexts before client contexts, then round robin; a
  turn is bounded by fuel, so a client's long method can't starve GPEs.
- **Regions.** `Read_Region`/`Write_Region` dispatch by space to the
  platform providers (kept from backend/, restyled): named registers and
  NVS, ports from the launch grant, ECAM, CMOS, table data. **EC** becomes a
  state machine: an EC access that must wait yields the context (Blocked on
  the EC), and the EC's GPE wakes it, instead of polling in line. This needs
  a core change: region access that may return "pending" and is retried on
  resume (the core already retries Sleep/Wait the same way).
- **Global Lock.** `\_GL` is a mutex in the core plus the FACS lock through
  the platform (pending bit, GBL_RLS), contexts block on it like any mutex.
- **Notify.** The core queues (node, value) in order (bounded; a full queue
  blocks the notifying context rather than dropping); the service routes them
  to subscribers and to its own device/power models.
- **Startup.** Load DSDT + SSDTs (from firmware data), `_REG` for the spaces
  provided, `\_INI`, `\_SB._INI`, `_STA`/`_INI` walk (ACPICA order), build
  the device table, arm SCI, then serve. Each step is a context, so a stuck
  `_INI` times out (AE_AML_LOOP_TIMEOUT, Stall bounds) instead of hanging
  the boot.

### 4.1 Region access that waits (EC, Global Lock)

User decision (2026-11-30): "whatever is safest and most correct": a field
access resumes where it stopped, as ACPICA's does; nothing is re-run.

What ACPICA does: it calls a region handler once per datum, synchronously,
releasing its interpreter lock around any non-default handler
(evregion.c, AcpiEvAddressSpaceDispatch), so the calling thread blocks in the
EC handler while other threads run AML; the field access's state lives on
that thread's stack and it carries on from the same datum. A LockRule=Lock
field takes the Global Lock before its first datum and gives it back after
its last (exfield.c), holding it across any EC waits in between.

Here, with one thread:

- **A provider may answer Busy** for a datum (the EC is mid-transaction; the
  FACS Global Lock is held by firmware): it has not performed that datum, and
  will tell the service when the space is ready.
- **The field access keeps a cursor** in its execution: which field, reading
  or writing, the next datum, the value built so far (a read) or the source
  (a write), and whether it took the Global Lock. On Busy the execution
  waits (Blocked) on that space; on Resume the same field access goes on from
  that datum. Datums already done are never done again.
- **Operators never touch a region while they compute.** An operator's
  evaluation is split as ACPICA orders it: operands read (an operand that is
  a field unit is read in its own step); then, for an operator that needs a
  field's current value (Increment/Decrement of a field, DerefOf of a
  reference to one, Load from a region), a reading phase, one field per
  step; then the evaluation itself, which touches no region and so never
  runs twice; then a storing phase, one field target per step (Divide has
  two), after which the result goes to the waiting operator. Stores to
  Locals, Args and plain named objects stay in line; only field targets pay
  for the extra steps. Every hardware access is thus the last thing its step
  does, and the cursor makes each resumable.
- **The Global Lock** is `\_GL`, a Mutex, plus the FACS lock through the
  platform (pending bit, GBL_RLS). Held by another execution: the mutex wait.
  Held by firmware: Busy on the lock, resumed on GBL_RLS. Acquire (\_GL)
  takes both too.

## 5. What is kept, what goes

- **Kept, restyled as touched:** `Firmware_Tables.*` (MADT, DMAR, SRAT, MCFG,
  SLIT, FADT), `acpi_fadt*`, PCI ECAM/config readers, CMOS, `resource-data/`
  decoders, the EC command engine (as a state machine), power decoders
  (`_BST`/`_BIX`/`_BIF`/`_PSR`/`_LID`/sleep objects), HID-I2C `_DSM` and GPIO
  identification logic, backend hardware windows and sleep entry.
- **Deleted:** `acpi_service_core*`, `lib/aml_*` (old interpreter, about 37k
  lines), the old field provider stack (field-client/, the pooled-field
  bindings), `passive/`, the query client, the retained-result/descriptor
  machinery in every consumer, the ACPI exchanges listed in section 3, and
  the tests that exist only for those (`tests/acpi-*` that instantiate the
  facade; each regression they hold is re-expressed against the new service
  first if it still applies).

## 6. Verification

- Hosted: the whole service (machine + platform providers mocked + protocol
  codec + loop logic) runs on Linux against recorded tables: ASLTS corpus,
  QEMU/NUC/laptop DSDTs (private ones stay private), a hosted scheduler for
  the mt collection.
- Proof: every unit SPARK level 2, AoRTE, 0 unproved; native build with
  checks off once the reached units are proved. Hardware access only in the
  platform's Import/Address leaf units.
- Native: startup-health, acpi-one-service, acpi-hardware, acpi-sci,
  acpi-shutdown, acpi-firmware-data, acpi-pci-config (rewritten against the
  new protocol where they speak it), on Chungus with KVM; laptop and NUC
  boots.
- Performance: native table load + `_INI` walk, `_BST` poll round trip,
  GPE-to-handler latency, EC field read, against Linux's in-kernel ACPICA on
  the same machine (dmesg timings, `/sys` reads) and acpiexec hosted.

## 6a. What the existing providers give (survey, 2026-12-01)

- **Composition today:** one mux stack (backend/native/acpi_local_hardware-
  pooled_fields: named registers, PCI, NVS, platform pool, then EC, then
  CMOS), addressed by opaque targets resolved per whole region through the
  old interpreter's Field_IO hooks (Resolve_*, Authorize, Describe,
  Begin_Field/End_Field). Every provider's types come from the old
  interpreter (AML_Field_Access, AML_Field_Layout, AML_Identity): the
  per-space access code is reusable, the plumbing is not.
- **Per space:** SystemMemory through the platform pool (MMIO mapped at
  setup), named WB-NVS records, or an ECAM alias; SystemIO only through the
  named-register catalog, which holds just the PM timer (arbitrary AML
  SystemIO fields are refused today: a policy to settle, see below); PCI
  config read-only through ECAM windows devmgr grants at startup; EC through
  the SPARK EC engine (ec/acpi_ec_transactions: one register access a step,
  already resumable, but driven in line with stalls today); CMOS through the
  SPARK transaction protocol (read-only RTC/century cells, NMI bit kept).
- **PCI routes:** the old interpreter computed (segment, bus, device,
  function) from _SEG/_BBN/_ADR inside itself. The new core passes the
  region's node; the service routes per node, answering Busy until it has
  evaluated those (separate executions), as ACPICA sets a region up on first
  use.
- **Global Lock:** ACPI_Global_Lock_Owner (SPARK) already answers "held by
  firmware" without spinning (it sets pending); nothing handles GBL_STS on
  the SCI today, so nothing would wake a waiter: the service must.
- **_REG:** sent for PCI_Config, EC (when the EC is ready) and CMOS (when
  ready), after each group's nearest ancestor with _INI.

Open policy (for the user when the dispatch lands): arbitrary SystemIO
fields. ACPICA allows any port but a fixed list of legacy ones
(AcpiHwValidateIoRequest); today's service allows none but the PM timer.
The jerk posture suggests: allowed only within the launch grant's IO
windows (procmgr computes them from the tables), refused otherwise.

## 6c. What consumers take today (survey, 2026-12-01)

Only power.svc calls acpi.svc; everything else is acpi.svc *pushing*
facts it evaluated to devmgr, which hands them to drivers at launch:

- devmgr GPIO admission (before any _INI): the device whose _HID is
  INTC1057/INTC1055; its _STA, _UID, path, table, _CRS memory spans and
  one Extended IRQ (`GPIO_Bootstrap_Payload.Request`).
- devmgr HID offer: each _CID PNP0C50 device: _STA, _DSM (HID-I2C UUID,
  rev 1, fn 1: descriptor register), _CRS one I2CSerialBus + one GpioInt;
  the I2C controller's _SEG/_BBN/_ADR and root bridge; paths
  (`HID_Offer_Payload.Request`).
- devmgr host-bridge windows: each PNP0A03/08 root's _SEG, _BBN and raw
  _CRS plus decoded address/IO/memory rows (`ACPI_Host_Bridge_Wire.Row`).
- devmgr consumer-initialization complete: a phase status per epoch.
- power.svc: button watch (PM1 PWRBTN, PNP0C0C Notify 0x80, INTC1070
  0xCE), Prepare_To_Sleep (\_TTS, \_PTS, \_S5), Enter_Sleep_State,
  sources (ACPI0003 _PSR; PNP0C0A _STA/_BIX/_BIF/_BST; paths), and a
  watch on Notify for them.
- The passive query client (find by ID/ADR, describe, resources) and lid
  (_LID) have no production consumer.

The resource-data/ decoders and the power value decoders are SPARK over
raw bytes or raw values: they carry over as they are; only their glue
(generics over ACPI_Service_Core) is rewritten on the new machine. So the
device table keeps per device: node and generation, _HID, _CIDs, _UID,
_ADR, _STA; and the service evaluates on demand _CRS (raw bytes),
_DSM, _SEG/_BBN, and the power objects.

## 6b. Build steps for the service core (hosted first, SPARK)

1. **Executions** (ACPI_Executions): the service's set of executions over one
   machine data (client, GPE, EC query, init walk, route setup), each with a
   kind and priority; the scheduler rule (a Running one resumes first; event
   executions before client ones; FIFO among waiters on one object; region
   waits resumed when their provider says ready). Proved.
2. **Platform** (ACPI_Server_Platform): Read_Region/Write_Region/Global_Lock
   by space onto the existing per-space access code (CMOS protocol, EC engine
   stepped with Busy, ECAM reads, pool MMIO, NVS, IO within the grant), each
   check of section 2 kept; PCI routes per region node. Hosted: a simulated
   platform.
   *Landed (2026-12-01), hosted:* the platform body is shared and SPARK
   (proved, level 2, nothing unproved); below it ACPI_Server_Platform.Devices
   moves data only (ports, physical memory, ECAM reads, the FACS word, GBL_RLS,
   the log), a body per build (hosted: tests/acpi-server simulates them,
   including an EC). SystemMemory/SystemIO go where Devices reaches (natively:
   the launch grant's windows, which the kernel enforces); PCI_Config reads
   wait (Busy) until the service gives the region's route (Wanted_Route,
   Set_Route), writes are refused (read-only ECAM grant); the EC runs one
   transaction at a time through ACPI_EC_Engine (ACPI_EC_Transactions made an
   object whose invariant is its type's), a byte a transaction, Busy until
   done and collected only by the execution that started it (Forget lets an
   ended one's go); the FACS lock per ACPI 5.2.10.1, firmware holding it
   making \_GL Busy until GBL_STS (Firmware_Released), an exchange of unknown
   outcome making every later take wait (no guessing). A refused access is
   AE_NOT_EXIST, as ACPICA without a handler. Region callbacks carry the
   execution (Who). Tests: tests/acpi-server/run_tests.sh (EC at three
   speeds, interleaved executions, \_GL and a LockRule field while firmware
   holds the lock, a PCI region waiting for its route); mutants of the
   GBL_STS gate, the firmware-held check and the route wait are caught (the
   EC owner check is observably equivalent under replay: same cell, same
   value). *Since landed (2026-12-01):* _GLK (each EC transaction holds
   \_GL: AML's EC field accesses through the machine's locked space, which
   takes \_GL as a LockRule Lock field does; the service's QR_EC queries
   in the platform, which knows whether its query or AML holds the FACS
   lock; tests ec_glk, ec_events_glk) and CMOS (below); the native Devices
   body (step 6).
3. **Startup** (ACPI_Startup): tables from the firmware snapshot, _REG per
   space as handlers become ready, \_INI, \_SB._INI, the _STA/_INI walk
   (ACPICA's order), each a normal evaluation that can wait. Hosted test:
   the q35 DSDT (tests capture), and the user's machines privately.
   *Landed (2026-12-01), hosted:* ACPI_Server.Startup (proved, level 2):
   tables loaded in order, then ACPICA's AcpiNsInitializeDevices order
   exactly: \_INI, \_SB._INI, _REG (PCI_Config, connect) once per
   PCI_Config region from its scope (none for SystemMemory, SystemIO,
   DataTable), then the device walk (subtrees without an _INI skipped
   whole; _STA absent = present; failing = children walked, no _INI; not
   present but functioning = children only; neither = skipped; \_SB's _INI
   not again). Each step an ordinary Setup_Work execution that can wait;
   Advance collects and starts the next; a node removed under the walk ends
   it (logged). Test: fixtures/init_order.asl against acpiexec's own
   initialization of the same table (identical order, 13 lines; acpiexec
   runs no PCI_Config _REG because its test handler replaces the default
   one, so _REG is checked on its own); five mutants of the rules caught;
   the q35 DSDT starts up.
   *EC setup landed (2026-12-01), hosted:* after the walk (as Linux's DSDT
   EC probe), the first Device whose _HID (data or method) is PNP0C09; its
   ports from its _CRS (the first two IO or Fixed IO descriptors: data,
   then command); then _REG (EmbeddedControl, connect) for each EC region
   below it and, with no EC region directly in its scope, its own _REG
   (ACPICA's AcpiEvExecuteRegMethods at the EC device, and
   AcpiEvExecuteOrphanRegMethod). Until then an EC access is AE_NOT_EXIST,
   as ACPICA without a handler. Tests: fixtures/ec_startup.asl (its _INI
   sees ECON 0, its _REG connects, AML then reaches the EC),
   fixtures/ec_orphan.asl (method _HID, Fixed IO, orphan _REG); mutants of
   the orphan rule, the port order and the region walk caught.
   *Since landed (2026-12-01):* the ECDT (natively: its two byte I/O ports
   go to Set_EC before the walk, so an _INI can reach the EC, as Linux's
   acpi_ec_ecdt_probe; the DSDT EC's _CRS sets its ports after; no hosted
   test); _GLK evaluated after the EC's _CRS; CMOS: the walk's last step
   runs _REG (SystemCMOS, connect) for each CMOS region in an RTC device's
   scope (data _HID PNP0B00/01/02), as Linux's acpi_cmos_rtc; the platform
   owns the CMOS through ACPI_CMOS_Transactions (declared layout, FADT
   century, NMI mask as handed over; RTC time/control cells and the century
   read only to AML; an unknown outcome pins it); natively the launch's
   io-ports "cmos" grant (test: fixtures/cmos.asl). Dynamic _REG: once the
   tables are loaded (ACPICA's AcpiGbl_NamespaceInitialized), an
   OperationRegion a method creates in a space with a handler runs its
   scope's _REG (space, connect) in place (AcpiEvInitializeRegion).
   *3b landed (2026-12-01), hosted:* ACPI_Server.Routes (proved, level 2)
   gives a waiting PCI_Config region its function as ACPICA's
   AcpiEvPciConfigRegionSetup and AcpiHwDerivePciId do: the nearest
   ancestor whose _HID, or (_HID evaluated but not matching) one of whose
   _CIDs, is PNP0A03/PNP0A08 is the root bridge (none: the namespace root);
   _SEG and _BBN from it; device and function from the region's nearest
   Device's _ADR; then down each Device with an _ADR between, following
   PCI and CardBus bridges' primary and secondary buses read from their
   configuration headers. Every evaluation an Event_Work execution.
   Routes are kept per region node *and generation*: a method-local region
   freed on return leaves its node to the next region, which must not take
   its route (a wrong device's configuration space): tested, and a mutant
   ignoring the generation is caught. Tests: fixtures/routes.asl (a root by
   EISA _HID with a method _BBN, by a _CID package's string, a PCI bridge,
   no root bridge, the reused node) over a configuration space whose bytes
   name the function read; four mutants of the derivation caught.

4. **Devices** (ACPI_Devices): the device table (path, _HID/_CID/_UID/_ADR,
   _STA, decoded _CRS), refreshed on Bus/Device Check.
   *Landed (2026-12-01), hosted:* ACPI_Server.Devices (proved, level 2):
   every Device, Processor and Thermal zone with _HID, up to four _CIDs,
   _UID, _ADR and _STA, IDs as text as ACPICA gives them (EISA integers as
   "PNP0C09", integer _UIDs in decimal, strings as they are, cut and
   marked past 16), data objects read in place, methods run as
   executions; Rebuild for a Bus Check. The namespace reading shared by
   the walks is ACPI_Server.Walks. Test: fixtures/devices.asl (each ID
   form, _STA absent/method/failing). *Not yet:* the _CRS and _DSM reads
   the protocol serves (step 6), refresh on Notify (step 5).

5. **Events**: SCI dispatch (GPE _Lxx/_Exx, EC _Qxx through the stepped
   engine, fixed events incl. GBL_STS and power button), Notify routing to
   subscribers' rings; power models (battery, AC, lid, buttons, sleep).
   *5a landed (2026-12-01), hosted:* ACPI_Server.Events (proved, level 2),
   as ACPICA's evgpe.c/evgpeblk.c/evevent.c: arming clears every status and
   enable, then enables the fixed events the FADT says are fixed hardware
   (power, sleep button; GBL with a FACS lock) and each GPE with a \_GPE
   _Lxx/_Exx method that no _PRW names (wake GPEs: _PRW data or method,
   integer form). On an SCI a fixed event is cleared and recorded (GBL_STS
   releases the platform's Global Lock wait); a GPE is disabled, an edge
   one cleared at once, its method run as Event_Work one at a time, a level
   one cleared after, then enabled again; one with no method stays
   disabled. Notify goes into a 256-record ring (merging same kind, node,
   value when full, counting what it cannot), a Bus or Device Check asks
   for a device table rebuild. Platform: Set_Event_Block and byte access
   to the FADT's PM1 and GPE blocks (SystemIO or SystemMemory).
   Executions.Take_Notice keeps the scheduler's invariant. Test:
   fixtures/events.asl over simulated write-1-to-clear registers; four
   mutants caught.
   *5b landed (2026-12-01), hosted:* EC events: the EC's GPE (its _GPE, a
   data integer) is enabled at arming and taken as edge (as Linux's EC
   driver); when it fires, QR_EC through the same one-transaction engine
   (Platform.Query_EC: Busy while an AML access is under way), the EC
   device's _Qxx as Event_Work, again until QR_EC answers 0, then the GPE
   is enabled again. An answered query whose method cannot start yet is
   held, never dropped (QR_EC consumed it). Test: fixtures/ec_events.asl
   with the simulated EC holding two events; two mutants caught.
   *Sleep entry landed (2026-12-01), hosted:* ACPI_Server.Sleep (proved):
   \_Sn read first (absent: not supported, nothing runs), then \_TTS (n)
   and \_PTS (n) if present; entering arms events for sleep (statuses
   cleared, every GPE off: a _PRW GPE only can wake; none is armed, as
   ACPICA without AcpiSetGpeWakeMask and Linux by default:
   Events.Arm_For_Sleep) and writes PM1a/b
   control twice, SLP_TYP then SLP_TYP with SLP_EN (ACPICA's
   AcpiHwLegacySleep); platform PM1 control blocks and 16-bit register
   access. Tests: S5 (method order, the two writes, no GPE left on) and S3
   (no \_S3: not supported).
   *Not yet:* GPE block devices (_PRW package form, a method _GPE); the
   power objects (_PSR, _BST, _BIX/_BIF) are plain evaluations the protocol
   serves, decoded by the kept power/ decoders.

6. **Protocol + loop** (CuBit.ACPI, the native loop on IPC revision 2).
   *6a landed (2026-12-01), hosted:* the transport-independent half.
   ACPI_Server.Encoding (proved): a value as tag + little-endian payload
   (integer, string, buffer, nested package to depth 8, node reference
   with generation, none), written into what the client lent; too small:
   nothing written, the size needed returned. ACPI_Server.Requests
   (proved): an evaluation is a ticket on a Client_Work execution (32 open
   at most), answered when it ends; authority by role (Devices: any;
   Power: data and the power methods; Inspect: data and the side-effect-
   free methods; Platform: none); a node named with a stale generation is
   refused, never run on the node that reused its slot. Test:
   fixtures/requests.asl. *Native survey (2026-12-01):* one binary acpi.svc
   (native/component.ccl, ccl-build, checks still on); its Startup package
   gives Tables (firmware snapshot), Hardware (CuBit.ACPI_Windows.Grant:
   IO and memory windows, the SCI line), Hardware_Data and Pci_Windows
   (devmgr endpoints), Registration, Power; ports are capability calls
   (CuBit.Handles.Devices.In_/Out_); mapping by Map_Device; the SCI a
   thread-bound notification (Device_Interrupts.Open/Poll, Lines.Acknowledge);
   the loop polls events and requests, then Wait_For_Activity_Until; replies
   saved with Save_Reply/Answer. Headless checks (acpi-one-service,
   acpi-sci, acpi-shutdown) key on acpi: stage markers that the new loop
   must emit anew.

7. Cutover: consumers moved, old service deleted, Chungus gates.

## 7. Order

1. Core: execution contexts; Notify queue; blocking mutex/event across
   contexts; Global Lock; loop timeout; region access that can be pending.
   (Hosted, proved, ASLTS + mt.)
2. Service core, hosted: machine + region dispatch + startup walk + device
   table + power models + event routing + protocol codec, against mocked
   platform. Regression fixtures from today's tests/acpi-* re-expressed.
3. `CuBit.ACPI` client library and the native loop, on the post-cutover
   runtime (Handles.IPC ReplyRecv/Save_Reply, Notifications, Memory_Loans),
   after ipc-cutover lands.
4. Consumers move (devmgr, procmgr, power.svc, desktop/CCL), the old service
   and its exchanges are deleted in the same series; native gates; checks
   off.
5. Benchmarks native vs. Linux ACPICA; AoRTE sweep closed.
