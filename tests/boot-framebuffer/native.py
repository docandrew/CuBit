#!/usr/bin/env python3
"""Mutate real UEFI CuBit_Boot_Info handoffs at the Ada entry, never the production kernel.

Requires Nix tools, KVM, OVMF and GDB. Uses private staging and Unix debug sockets.
RAM-backed fixtures deliberately don't represent a physical monitor: they test
reservation/mapping and reaching a working emergency renderer without a device.
"""
from pathlib import Path
import subprocess
import sys
import tempfile
import time

root = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(root / "tools"))
import make_cubit_esp

run = Path(tempfile.mkdtemp(prefix="cubit-fb.", dir="/tmp"))
print(f"Framebuffer fixtures: {run}", flush=True)
ovmf = make_cubit_esp.find_ovmf_code()
boot_img = run / "esp.img"
make_cubit_esp.build_esp(
    efi=root / "boot/build/BOOTX64.EFI",
    kernel=root / "kernel/cubit_kernel",
    initrd=None,
    video_mode=(1024, 768),
    output=boot_img,
)
# CuBit_Boot_Info.Raw_Block offsets (Framebuffer starts at +64, Flags at +16).
base = {16: ("unsigned int", 0x03),  # Flag_Has_Framebuffer | Flag_Has_ACPI_RSDP
        64: ("unsigned long long", 0x18000000),
        72: ("unsigned int", 2560), 76: ("unsigned int", 640),
        80: ("unsigned int", 480), 84: ("unsigned char", 32),
        85: ("unsigned char", 16), 86: ("unsigned char", 8),
        87: ("unsigned char", 8), 88: ("unsigned char", 8),
        89: ("unsigned char", 0), 90: ("unsigned char", 8)}
cases = (
    ("zero-pitch", {72: 0}, "Invalid boot framebuffer geometry", False),
    ("short-pitch", {72: 2556}, "Invalid boot framebuffer geometry", False),
    ("bad-masks", {85: 0}, "Unsupported boot framebuffer format", False),
    ("wrapping-base", {64: 0xfffffffffffff000}, "Invalid boot framebuffer mapping extent", False),
    ("cpu-width-overflow", {64: 1 << 36}, "Invalid boot framebuffer mapping extent", False),
    ("budget", {80: 65535}, "Boot framebuffer exceeds backend budget", False),
    ("kernel-overlap", {64: 0x100000}, "Boot framebuffer overlaps retained boot memory", False),
    ("low-memory-overlap", {64: 0x9f001}, "Boot framebuffer overlaps retained boot memory", False),
    ("ram-backed", {}, "[ OK ] ACPI tables loaded", True),
    ("pitched-unaligned-ram", {64: 0x18000001, 72: 2576}, "[ OK ] ACPI tables loaded", True),
)
for name, changes, expected, accepted in cases:
    case = run / name
    case.mkdir()
    debug = case / "gdb.sock"
    serial = case / "serial.log"
    with (case / "qemu.log").open("w") as log:
        vm = subprocess.Popen([
            "qemu-system-x86_64", "-accel", "kvm", "-machine", "q35",
            "-cpu", ("host,host-phys-bits=off,phys-bits=36" if name == "cpu-width-overflow" else "host"),
            "-smp", "2", "-m", "512", "-display", "none",
            "-nic", "none",
            "-drive", f"if=pflash,format=raw,unit=0,readonly=on,file={ovmf}",
            "-drive", f"file={boot_img},if=none,id=esp,format=raw,readonly=on",
            "-device", "virtio-blk-pci,drive=esp,bootindex=0",
            "-serial", f"file:{serial}", "-no-reboot", "-S",
            "-gdb", f"unix:{debug},server=on,wait=off"],
            stdout=log, stderr=subprocess.STDOUT)
        try:
            deadline = time.monotonic() + 10
            while not debug.exists():
                if vm.poll() is not None or time.monotonic() > deadline:
                    raise RuntimeError(f"No GDB socket: {case}")
                time.sleep(0.05)
            commands = ["set pagination off", "set confirm off", "set language c",
                        f"file {root / 'kernel/cubit_kernel'}",
                        f"target remote {debug}", "hbreak *kmain", "continue",
                        "set $fb = (unsigned long long)$rsi"]
            for offset, (ctype, value) in base.items():
                if offset == 16:
                    commands.append("set *(unsigned int*)($fb + 16) = (*(unsigned int*)($fb + 16)) | 1")
                else:
                    commands.append(f"set *({ctype}*)($fb + {offset}) = {changes.get(offset, value)}")
            commands += ["detach", "quit"]
            script = case / "inject.gdb"
            script.write_text("\n".join(commands) + "\n")
            with (case / "gdb.log").open("w") as gdb_log:
                subprocess.run(["gdb", "-q", "-nx", "-batch", "-x", str(script)],
                               stdout=gdb_log, stderr=subprocess.STDOUT, check=True, timeout=30)
            deadline = time.monotonic() + 20
            while time.monotonic() < deadline:
                output = serial.read_text(errors="replace") if serial.exists() else ""
                if expected in output:
                    if not accepted:
                        assert "EARLY: bootstrap allocator" not in output, output
                        # Wait for a complete, stable terminal panic diagnostic.
                        if "Stack trace unavailable; halting this CPU.\n" not in output:
                            time.sleep(0.05)
                            continue
                        time.sleep(0.5)
                        assert vm.poll() is None, output
                        assert serial.read_text(errors="replace") == output, output
                        assert output.count("CUBIT KERNEL PANIC") == 1, output
                    print(f"PASS {name}", flush=True)
                    break
                if vm.poll() is not None:
                    raise RuntimeError(f"QEMU exited: {case}")
                time.sleep(0.05)
            else:
                raise RuntimeError(f"Missing {expected!r}: {case}")
        finally:
            vm.terminate()
            try:
                vm.wait(timeout=5)
            except subprocess.TimeoutExpired:
                vm.kill()
                vm.wait()
