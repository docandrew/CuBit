![Build](https://github.com/docandrew/CuBit/workflows/CuBit%20CI/badge.svg)

CuBitOS
=======
CuBit is a multi-processor, 64-bit capability microkernel operating system for
x86-64, written in Ada and SPARK, with formally verified (proved) components.
Drivers and services run in user space and talk over typed capability IPC and
shared-memory grants. It boots to a graphical desktop with a CCL (CuBit Control
Language) workbench and console, a log viewer, ported apps (DOOM, a Game Boy
emulator, Ladybird) and a native toolchain (binutils, GCC).

CuBit is very much a work in progress, but it runs well in QEMU: please give it
a spin. Contributors welcome!

Quick start: run CuBit in QEMU
==============================

You need Linux (or WSL2) with [Nix](https://nixos.org/download/) installed.
The Nix development shell provides everything else: the Ada toolchain (through
Alire), GRUB and image tools, and QEMU.

On NixOS, enable [nix-ld](https://github.com/nix-community/nix-ld)
(`programs.nix-ld.enable = true;`). Alire's GNAT is a prebuilt Linux
toolchain, and it and the tools it builds run through it. The development
shell points that GNAT at Nix's C library itself.

1. **Get the source.**

        git clone https://github.com/docandrew/CuBit.git
        cd CuBit

2. **Add the DOOM shareware data file.** The development disk image includes
   DOOM, and the build stops with `No rule to make target '../doom1.wad'` if it
   is missing. Put the freely distributable shareware `doom1.wad` in the
   repository root (next to this README). To keep it elsewhere, pass
   `DOOM_WAD=/path/to/doom1.wad` to `make`.

3. **Enter the development shell.** If flakes aren't enabled in your Nix
   configuration, add `--extra-experimental-features 'nix-command flakes'`.

        nix develop

   **Every command below runs inside this shell.** The first `nix develop`
   downloads the toolchain and takes a while; later ones start in seconds.
   Next time, run `cd CuBit && nix develop` again, and repeat the `export`
   from step 4. To run one command without entering the shell, use
   `nix develop -c <command>`, for example `nix develop -c make -C kernel world`.

4. **Make a development signing key.** CuBit runs only signed programs, so
   the build signs everything it puts on an image. Make a key for this
   machine once; it lives outside the repository, in
   `~/.config/cubit/signing`. Then name it for the headless tests, which never
   fall back to a default key:

        make -C kernel signing-key
        export CUBIT_SIGNING=~/.config/cubit/signing

   The key is made once per machine. The `export` lasts only for this shell;
   to make it permanent, add it to your shell's startup file.

5. **Build and boot the desktop.**

        make -C kernel world
        make -C kernel run-desktop

   The first build takes a while: it builds the Ada toolchain and a native Mesa
   (the desktop's renderer). It took about 25 minutes from a fresh clone on a
   16-core machine (2026-11-23). Allow plenty of disk space; the Mesa build
   directory alone grows to several gigabytes. Later builds are incremental.

`run-desktop` boots a 4-CPU, 2 GiB q35 machine in a GTK window, with an NVMe
disk, virtio networking, HDA audio, a virtio-vga display and a virtio tablet.
The kernel's serial output goes to `kernel/serial_output.log`.

The mouse is never grabbed: the tablet reports where the host pointer is, so
the pointer moves in and out of the window freely, and CuBit's arrow is
drawn as the host's own pointer. The desktop starts at 1024x768 and follows
the window when you resize it. See [docs/vm-guide.md](docs/vm-guide.md) for
the QEMU options, the limits and what to check.

What you'll see
---------------
The desktop comes up with a boot-diagnostics window, a taskbar and an **Apps**
menu (click it, or press the Windows/Super key). From there you can launch
DOOM, the CCL Workbench and console, the Logs viewer, Files, Settings and more.
The Logs viewer shows the typed records every service publishes; it is the
quickest way to see what the system is doing.

No KVM?
-------
The run targets use KVM by default. On a host without KVM (some VMs, WSL
without nested virtualization), use QEMU's software emulator. It's slower but
works:

    make -C kernel run-desktop QEMU_ACCEL=

macOS (Apple Silicon / `aarch64-darwin`)
----------------------------------------
`nix develop` supports `aarch64-darwin` natively using Determinate Nix (or Nix
with flakes enabled), providing the `x86_64-unknown-linux-musl` cross toolchain
and building `cubit-boot`, the kernel, userspace, and Mesa natively on macOS.
Inside `nix develop`, the same workflow applies:

    make -C kernel signing-key
    export CUBIT_SIGNING=~/.config/cubit/signing
    make -C kernel world
    make -C kernel run          # or: make -C kernel run-desktop

On Apple Silicon macOS, `run` and `run-desktop` default to QEMU's Cocoa display
(`cocoa`), CoreAudio (`coreaudio`), and multi-threaded TCG software emulation
(`tcg,thread=multi`, without `+invtsc`), so guest execution is slower than
native x86-64 KVM. `gnatprove` (`make -C kernel prove` / SPARK proofs) remains
Linux-only.

AArch64 (ARM64) on Apple Silicon HVF / QEMU `virt`
--------------------------------------------------
`nix develop` also provides the `aarch64-unknown-linux-musl` cross toolchain
for building native AArch64 CuBit. On Apple Silicon macOS, AArch64 targets run
hardware-accelerated under Apple's Hypervisor Framework (`-accel hvf -cpu host`);
on Linux they default to multi-threaded TCG (`cortex-a72`):

    make -C kernel signing-key
    export CUBIT_SIGNING=~/.config/cubit/signing
    make -C kernel run-shell-aarch64      # AArch64 microkernel + EL0 shell
    make -C kernel run-desktop-aarch64    # Full AArch64 graphical desktop + ports

`run-desktop-aarch64` boots a 4-CPU `virt,gic-version=3,msi=gicv2m,iommu=smmuv3`
machine (or `its=on` under TCG/KVM/hardware ITS, plus optional `-device sbsa-gwdt`
for live hot-swap watchdog) with `virtio-gpu-pci`, `virtio-tablet-pci`,
`virtio-keyboard-pci`, NVMe, `virtio-net-pci`, and HDA audio, writing serial
output to `kernel/serial_aarch64_output.log`. Use `make -C kernel run-desktop-fast-aarch64`
to relaunch without rebuilding. Automated AArch64 boot, SMMUv3/MSI, and live
kernel hot-swap checks run via `make -C kernel headless-test-aarch64`,
`tests/kernel-handoff/run_qemu_probe_aarch64.sh`, and
`tests/kernel-handoff/run_qemu_live_swap_aarch64.sh`.

AArch64 caveats
~~~~~~~~~~~~~~~
* **No hardware VM hypervisor (`CAP_VM` / `ccl-vm`):** `kernel/src/arch/aarch64/vm_objects.adb`
  and `vmx_run.adb` are stubs because the CuBit AArch64 kernel boots at EL1 (not
  EL2) and Apple HVF guests do not expose nested EL2 virtualization.
* **Software-rendered graphics:** desktop compositing and Vulkan apps
  (`teapots.app`, `neon-blast.app`) run on Mesa `softpipe` (CPU rendering)
  rather than hardware GPU acceleration.
* **Portable scalar crypto and counter-jitter entropy:** `sparktlscrypto` uses
  its portable scalar tier (FIPS 140-3 approved algorithms, without ARMv8
  Crypto Extensions AES/SHA2/PMULL acceleration yet). Userspace entropy uses
  FIPS 140-3 `HMAC_DRBG(SHA-256)` seeded from `cntvct_el0` timing jitter rather
  than ARMv8.5 `RNDR` (`FEAT_RNG` is not exposed by Apple HVF / QEMU `virt`).
* **Virtual-only verification and HVF GICv2m vs. GICv3 ITS split:** verified on
  QEMU under Apple Silicon HVF (`gicv2m` + `smmuv3` + `sbsa-gwdt`) and QEMU TCG
  (`its=on` + `smmuv3`), not yet on bare-metal ARM64 boards/servers (where SoC
  UARTs, PCIe/ACPI quirks, or DeviceTree-only firmware may differ). Apple HVF's
  hardware vGICv3 rejects GICv3 ITS, so HVF automatically falls back to GICv2m
  while GICv3 ITS LPIs are used on platforms exposing MADT ITS + IORT.
* **SPARK `gnatprove` proofs:** `gnatprove` in `flake.nix` is `x86_64-linux`-only;
  on Apple Silicon macOS it can be run locally via Determinate Nix's built-in
  `x86_64-linux` external builder (as well as Colima with Rosetta 2 +
  `nixos/nix`, or Linux CI). Under `x86_64` emulation, prover calls run slower
  than on native `x86_64`, so tight `--timeout` limits may need to be raised.

Other ways to run it
--------------------

| Command (from the repository root) | What it does |
|---|---|
| `make -C kernel run-desktop` | Rebuild what changed, then boot the desktop |
| `make -C kernel run-desktop-fast` | Boot the desktop again without rebuilding |
| `make -C kernel run-desktop-dual` | Desktop across two virtual monitors |
| `make -C kernel run` | Boot to the NVMe profile with a 128 MiB guest |
| `make -C kernel run-shell-aarch64` | Build and boot AArch64 kernel + EL0 shell (`QEMU virt`) |
| `make -C kernel run-desktop-aarch64` | Build and boot the AArch64 graphical desktop (`QEMU virt`) |
| `make -C kernel usb-live-uefi-iso` | Build the UEFI live image used on real hardware (`kernel/cubit_live_uefi.img`) |

Automated tests
---------------
Headless tests boot QEMU without a window and check the serial log for pass
markers, for example:

    tests/headless/run.sh --test multi-instance --accel kvm
    tests/headless/run.sh --test acpi-shutdown --accel kvm
    tests/headless/run.sh --help          # the full list

They need `CUBIT_SIGNING` (step 4) and run inside the development shell. A
few tests have known failures that are being tracked; if one fails, check the
serial log it names before assuming your setup is wrong.

The live image has its own runner, which drives the real desktop through USB
input (here behind an emulated USB hub):

    python3 tests/usb-optical/run-live.py --uefi --usb-flash --without-ps2 \
        --usb-hub --usb-hub-ports 8 --quiet-xhci

Hosted unit tests and SPARK proofs live under `tests/`, one directory per
component, each with a README or `run.sh`.

Troubleshooting
---------------
* **`No rule to make target '../doom1.wad'`:** see step 2.
* **QEMU fails with a KVM permission error:** add yourself to the `kvm` group,
  or run without KVM (above).
* **The desktop build refuses its temporary directory:** the desktop builder
  will not work in a `TMPDIR` inside the repository. Leave `TMPDIR` unset, or
  point it outside the checkout *before* running `nix develop`.
* **Something hangs or crashes:** `kernel/serial_output.log` has the kernel and
  service output. Bug reports with that log attached are very welcome.

Debugging with GDB
------------------
After `run-desktop` has built `kernel/cubit_run.iso` and
`kernel/nvme_disk.img`, start QEMU paused, with a GDB stub on port 1234:

    cd kernel
    qemu-system-x86_64 -accel kvm -machine q35 -cpu Broadwell -smp 4 -m 2G \
        -cdrom cubit_run.iso -serial stdio -vga none -device virtio-vga \
        -drive file=nvme_disk.img,if=none,id=nvme0,format=raw \
        -device nvme,serial=cubitnvme,drive=nvme0 -s -S

Then load the kernel ELF (not the ISO; the ELF has the debug symbols):

    gdb cubit_kernel
    (gdb) target remote localhost:1234
    (gdb) continue

Documentation
-------------
The documentation is being organized as [The CuBit Book](docs/README.md). Good
starting points are the [CCL platform architecture](docs/ccl-platform-architecture.md), the
[security and verification ledger](docs/security-hardening.md), the
[AI agent security design](docs/agent-security.md) and the
[development backlog](docs/development-backlog.md).

|  Task                                 |   Command    |
|---------------------------------------|--------------|
| Create documentation (in build/docs)  | `make docs`  |
| Run provers                           | `make prove` |
| Build html documentation              | `make html`  |

|  Task                                |   Command   |
|--------------------------------------|-------------|
| Create documentation (in build/docs) | `make docs` |
| Run provers                          | `make prove`|
| Build html documentation             | `make html` |

Contributor Notes
=================
Ada is case-insensitive (which is kind of nice,
honestly), but it makes all exported symbols lower-case, so anything in .asm
files that references that symbol needs to use the lower-cased version, OR
specify the External_Name for the symbol in an aspect.

Enumerated types containing "holes" cause GNAT to insert run-time checks for
valid values when assigning these. I couldn't find a pragma to disable these
checks. Eventually we'll write exception handler functions that can either
perform the checks or cause a kernel panic, but for now, fill the holes with
obvious values like BAD_1, BAD_2, etc.

Please ensure proofs are run (using `make prove`) before submitting Pull
Requests. Be very cautious about Pragma Annotate to disable warnings.
`gnatprove` will give some spurious warnings like `statement has no effect`
or `unused assignment` that are clearly incorrect, but please double-check
these.

Variant records appear to insert some extra cruft in the underlying record,
even if pragma Pack is used. Do not use these as "overlays" on top of existing
memory, for example the ACPI tables. You'll have alignment issues with some of
the fields and end up with junk data. The same is true even for non-variant
records that use discriminants.

Some things that might be confusing:
====================================

The MAX_PHYS_ constants
-----------------------
* MAX_PHYS_ALLOC - set in config.ads, this is the max physical memory that CuBit
  supports. There only limit here is practical, since the boot mem allocator is
  set up to create bitmaps for all of this memory (128 GiB), which takes up a fair
  amount of space. (We may consider just setting aside a small linear-mapped heap 
  section for kernel use and build a better allocator so this limit is not a factor
  anymore.)

* MAX_PHYS_ADDRESS - the maximum _theoretical_ physical memory that our hardware
  supports (if we use linear mapping). In the case of x86-64, we have canonical 
  48-bit virtual addresses, so if we want all of physical memory to be mapped in
  virtual memory, we're left with about 280TB, which we need to split to use in
  the higher-half, so 128TiB. Note that Intel is looking at 56-bit addressing with
  a five-level page table, so this number may change soon for x86-64.

* MAX_PHYS_ADDRESSABLE - the top physical memory address _on our system_ that we
  detect at runtime. We linear-map memory areas up to this point
  (starting at 0xFFFF_8000_0000_0000).

* MAX_PHYS_USABLE - the top usable RAM address _on our system_. There may be
  holes inside this, so we can't blindly allocate memory from beneath this
  limit, but a physical allocator would be expected to handle addresses up to
  this point.

"Bootstrap" vs "Boot" vs "Kernel"
---------------------------------
Some of the structures used, like the GDT and Page Tables, have to be set up in
`boot.asm` before switching to long mode. These are referred to as the
"bootstrap" GDT and Page Tables, respectively. There's also the "boot"
physical memory allocator. Later on, we re-map
the entirety of physical memory into the higher-half of the kernel along with
a new GDT in `segment.adb`. These are called the "kernel page tables" and
"kernel GDT."

The bootstrap page tables identity-map the first 1G of memory, and then map
it again into the higher-half, starting at 0xFFFF_8000_0000_0000. So the P2V
and V2P (physical-to-virtual, virtual-to-physical) work by simple addition and
subtraction because you can access the physical memory at, for example, 
0x0000_0000_DEAD_BEEF at the virtual addresses 0x0000_0000_DEAD_BEEF and also
0xFFFF_8000_DEAD_BEEF.

When we switch to the kernel map, we can no longer address memory using direct
physical addresses. Instead, a specific physical address must be accessed using
the linear-mapped address at 0xFFFF_8000_0000_0000. We linear-map all physical
memory in 0xFFFF_8000_0000_0000 to 0xFFFF_8FFF_FFFF_FFFF.


CuBit Memory Map
----------------

CPU virtual addresses below use the current 48-bit canonical address model.
Boundaries in this diagram are exclusive upper bounds; sizes are not to scale.
Gaps are omitted, and named regions are not necessarily fully backed by RAM.

```text
                       CPU VIRTUAL ADDRESS SPACE
  0xFFFF_FFFF_FFFF_FFFF +-----------------------------------------------+
                        | Kernel image (top 2 GiB)                     |
  0xFFFF_FFFF_8000_0000 +-----------------------------------------------+
                        : Other higher-half space                     :
  0xFFFF_9000_0000_0000 +-----------------------------------------------+
                        | Physical direct-map window (16 TiB)         |
                        | Kernel bootstrap stack is within this map   |
  0xFFFF_8000_0000_0000 +-----------------------------------------------+
                        | Noncanonical hole (not usable addresses)    |
  0x0000_8000_0000_0000 +-----------------------------------------------+
                        | User stacks grow downward from this bound   |
                        : Other user-space regions / gaps             :
  0x0000_7800_0000_0000 +-----------------------------------------------+
                        | PROPOSED device-driver aperture (8 TiB)     |
                        | Per-process; GPU and other device mappings  |
                        | Separate MMIO / DMA RAM / framebuffer areas |
                        | Guards and explicit cache policies required |
  0x0000_7000_0000_0000 +-----------------------------------------------+
                        :                                             :
  0x0000_5900_0000_0000 +-----------------------------------------------+
                        | Owned anonymous memory (1 TiB)              |
  0x0000_5800_0000_0000 +-----------------------------------------------+
                        :                                             :
  0x0000_5000_0000_0000 +-----------------------------------------------+
                        | Received memory grants (16 TiB reserved)    |
                        | One 16 MiB window per received grant        |
  0x0000_4000_0000_0000 +-----------------------------------------------+
                        : Application images, heaps, legacy mappings  :
  0x0000_0000_0000_0000 +-----------------------------------------------+
```

The device-driver aperture is **proposed, not yet kernel-enforced**. The Intel
bootstrap buffer arena already starts at its lower boundary; register and
firmware mappings still use legacy low addresses. Adoption requires a shared
layout contract and reservation checks in ELF loading and mapping/allocation
paths. Reserving virtual space allocates no RAM and grants no device authority.
Separate driver processes can use the same layout; multiple devices in one
process need disjoint suballocations.

This diagram is not the GPU or IOMMU address map. GPU GGTT/PPGTT addresses and
device DMA addresses are independent of CPU virtual addresses. Contiguous
virtual buffers may use scattered physical blocks, including aligned 2 MiB
blocks; large-page mappings require support and suitable alignment on each
side. See [GPU device lifecycle](docs/intel-gpu-device-lifecycle.md) for the
mapping, backing-lifetime and migration requirements.

Note that due to the x86-64 ABI, the kernel must be linked in the top 2GiB of
memory when using mcmodel=kernel. Therefore, our page tables also
need a mapping for 0xFFFF_FFFF_8XXX_XXXX -> 0x0000_0000_0XXX_XXXX.

Can I Help?
===========
Yes! I've tried to make the code very friendly to those unfamiliar with
CuBitOS, Ada or SPARK. Please try it out on a VM and let me know what you
think. Negative feedback and constructive criticism are useful too.

It's heavily-documented, and contributors are welcome!

Things that I could really use help with:
-----------------------------------------

* Drivers
* Drivers
* Adding more contracts and SPARK verification conditions
* Porting apps or writing new ones
* Testing, especially developing an automated test framework
* Drivers
* A proper CI/CD pipeline. As the time to prove CuBitOS grows, being able to have
  this done automatically or overnight would be great.
* Articles, documentation.
* Did I mention Drivers?

Other avenues for exploration
-----------------------------
CuBitOS may be a good starting point for academic research. SPARK has an
escape hatch to perform proofs in Coq, so for the more mathematically-minded
contributors that want a good challenge, see what you can prove about CuBitOS!

SPARK uses the Why3 framework and Z3 SMT solver. Good, fast SMT solvers
are always an area of interest, and CuBitOS might be a good way to benchmark
them for other real-world uses.

Ancillary Ideas / Research Interest:
------------------------------------
* GPU-accelerated SMT solving
* FPGA-accelerated SMT solver
* SMT proofs as part of a CI/CD pipeline

Coding Conventions
==================

| Code element                                   | Convention               |
|------------------------------------------------|--------------------------|
|Ada keywords (type, for, loop, etc.)            | all lowercase            |
|Types (MultibootStruct, PageTableEntry, etc.)   | Capitalized CamelCase    |
|Package names                                   | Capitalized CamelCase    |
|Variables, functions (kmain, toHexString, etc.) | uncapitalized camelCase  |
|Constants (LT_GRAY, KERN_BASE, etc.)            | ALL CAPS                 |
|Filenames                                       | all lower or snake_case  |

NOTE: if interfacing to an external component, say Multiboot, then
variable names should use the same convention as that component's API.
For instance, the Multiboot info struct has fields like mem_lower, etc.

We'll use those names verbatim here for ease of documentation reference.
This is not a hard-and-fast rule. If the API names are overly-terse,
confusing, use a strange Hungarian notation, or are otherwise flat-out
dumb, then feel free to rename them in the Ada code.

Avoid overly-terse abbreviations. Common terms like "kern" for "kernel",
or "mem" for memory, are OK if there's no ambiguity. "VM" for virtual
memory can be confused with "virtual machine", so prefer "virtmem" or just
spell it out completely. Acronyms should only be used if they are widely
used or a convention of the underlying hardware, like ACPI, 

Please convert tabs to _four_ spaces.

Commits should be LF line endings.

Avoid "use" clauses unless otherwise necessary for operators, and then,
limit their use to specific subprograms where needed or use the "use type"
clause. This forces the package of a type to be explicitly spelled out,
and so the package can be easily referenced and jumped to in an editor.
Exceptions to this rule are: 
* Textmode or printing, logging functions.
* The following standard library packages: System; Interfaces;
System.Storage_Elements;

Use the term "frame" when referring to physical memory, and "page" when
discussing virtual memory.

Please use descriptive names for variables, types, etc. We don't lack for
hard drive space to store the source code, so use longer
names (within reason) if they help to foster understanding of the code.

Try to keep lines less than 80 chars wide for the most part, but if
it negatively affects readability to break a line, then it's OK to bust the
80-wide limit. End of line comments can go past 80 if it hurts the flow of the
code to put them on their own line.

If SPARK Mode is disabled on a subprogram body, please add a comment why. This
may be perfectly valid, i.e. inline asm. However, try and restructure the code
to enable SPARK Mode - ESPECIALLY subprogram specifications. Sometimes this can
be a little painful, i.e. changing functions to procedures with multiple "out"
params.

Celebrate whitespace. Let the code breathe. Use two newlines after each
subprogram body. One newline after a subprogram body is appropriate if the
subprograms are minor variations of one another, i.e. overloaded arguments,
and they are closely grouped together for clarifying their relationship.

Use lots of comments, in gnatdoc format. This is obviously an area where
opinions differ, but I believe that treating the OS like a library with
thorough documentation encourages correctness and makes it friendlier to
new contributors. This also makes it easier to auto-generate documentation,
rather than maintain documentation separately. We all know a good API when
we see one.

"But the code will change and the comments will be out of date!" 

So... uh... just update the comments!

Notes, Cautions, Warnings
-------------------------
Borrowing a page from aircraft operator manuals:

* NOTE - Denotes information that is considered important to emphasize

* CAUTION - Denotes information that, if not considered, may result in system
  crashes or incorrect operation.

* WARNING - Denotes information that, if not considered, may result in loss
  of user data or damage to the underlying hardware.

Data Sizes/Types:
-----------------

|   Term used         |    Size   |
|---------------------|-----------|
|Nibble               |   4 bits  |
|Byte                 |   8 bits  |
|Word                 |   16 bits |
|Dword (double-word)  |   32 bits |
|Qword (quad-word)    |   64 bits |

This is included here to avoid the confusion used when describing interfaces
or hardware components where "Word" may mean something other than 16 bits. We
always mean 16-bits in the CuBit code when using "word" in comments, etc.

Generally speaking, we'll explicitly state the length of a data type using
the Ada Interfaces package, i.e. Unsigned_8, Unsigned_32, etc. The terms above
may be used in comments rather than spelling out "32-bit value", for instance.

SPARK-isms
----------
SPARK functions are not allowed to have any side-effects, so many times,
a procedure is used instead, and an out parameter for the result is required,
rather than just returning the result. It's a bit painful to assign temporaries
for all the procedure results.

Potential Pitfalls for Contributors
===================================

Duplicated Constants
--------------------
Definitions of constants can't be (easily) shared between the Ada code and
assembly files, so some of them are duplicated. I've tried to get all the
constants used by the assembly files in cubit.inc, along with a note of where
it might be duplicated in Ada code. Please make sure that if you change any of
these values, that they are changed in both places. If you introduce your own
constant that's shared between assembly and Ada code - make sure they USE THE
SAME NAME!

Stack & Secondary Stack Implementation
--------------------------------------
CuBit divides the static stack area into per-CPU chunks, each of which
is split into the primary and secondary stacks for that CPU. The primary
stack grows down, the secondary stack grows up. The primary stack pointer is
set for the main CPU in boot.asm, and set for each additional CPU when they
boot up in boot_ap.asm.
```
       STACK_TOP    +-----------------------+
                    |                       |
                    | CPU 0 Primary Stack   |
                    |                       |
                    +-----------------------+
                    | CPU 0 Secondary Stack |
                    +-----------------------+
                    |                       |
                    | CPU 1 Primary Stack   |
                    |                       |
                    +-----------------------+
                    | CPU 1 Secondary Stack |
                    +-----------------------+
                    |           .           |
                    |           .           |
                    |           .           |
                    +-----------------------+
                    |                       |
                    | CPU N Primary Stack   |
                    |                       |
                    +-----------------------+
                    | CPU N Secondary Stack |
    STACK_BOTTOM    +-----------------------+
```
The secondary stack SS_Init call is made during each CPU boot-up. Secondary
stack overflows should be detected at runtime, however use caution. During
syscalls and interrupts, the process' kernel stack may be in use, which does
NOT have a secondary stack.

Status and known issues
=======================
CuBit is under active development. Current defects, limitations and planned
work are tracked in the [development backlog](docs/development-backlog.md);
the [security and verification ledger](docs/security-hardening.md) records
what is proved, what is tested and what is assumed.
