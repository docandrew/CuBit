#!/usr/bin/env python3
"""Build a zero-GRUB FAT32 UEFI EFI System Partition image for booting CuBit
under QEMU + TianoCore OVMF via cubit-boot (direct 64-bit long mode).
"""

from __future__ import annotations

import argparse
import math
import os
import shutil
import subprocess
import sys
import tempfile
from pathlib import Path


def find_ovmf_code(arch: str = "x86_64") -> Path:
    if arch == "x86_64":
        qemu = shutil.which(os.environ.get("QEMU_BIN", "qemu-system-x86_64"))
        if not qemu:
            raise FileNotFoundError("qemu-system-x86_64 not found in PATH")
        share = Path(qemu).resolve().parent.parent / "share" / "qemu"
        cand = share / "edk2-x86_64-code.fd"
        if cand.is_file():
            return cand
        for fallback in (
            Path("/usr/share/OVMF/OVMF_CODE_4M.fd"),
            Path("/usr/share/OVMF/OVMF_CODE.fd"),
            Path("/usr/share/edk2/ovmf/OVMF_CODE.fd"),
            Path("/usr/share/qemu/edk2-x86_64-code.fd"),
        ):
            if fallback.is_file():
                return fallback
        raise FileNotFoundError(f"edk2-x86_64-code.fd not found near {share}")

    if arch == "aarch64":
        qemu_names: list[str] = []
        env_qemu = os.environ.get("QEMU_BIN")
        if env_qemu:
            qemu_names.append(env_qemu)
        qemu_names.extend(["qemu-system-aarch64", "qemu-system-x86_64"])

        shares: list[Path] = []
        for name in qemu_names:
            qemu = shutil.which(name)
            if not qemu:
                continue
            share = Path(qemu).resolve().parent.parent / "share" / "qemu"
            if share not in shares:
                shares.append(share)
            cand = share / "edk2-aarch64-code.fd"
            if cand.is_file():
                return cand
        for fallback in (
            Path("/usr/share/AAVMF/AAVMF_CODE.fd"),
            Path("/usr/share/qemu-efi-aarch64/QEMU_EFI.fd"),
            Path("/usr/share/edk2/aarch64/QEMU_EFI.fd"),
            Path("/usr/share/qemu/edk2-aarch64-code.fd"),
        ):
            if fallback.is_file():
                return fallback
        if shares:
            raise FileNotFoundError(f"edk2-aarch64-code.fd not found near {shares[0]}")
        raise FileNotFoundError("qemu-system-aarch64 or qemu-system-x86_64 not found in PATH")

    raise ValueError(f"unsupported arch: {arch!r}")


def build_esp(
    *,
    efi: Path,
    kernel: Path,
    initrd: Path | None,
    output: Path,
    arch: str = "x86_64",
    extra_module: tuple[Path, str] | None = None,
    boot_ccl_path: Path | None = None,
    video_mode: tuple[int, int] | None = None,
    timeout: int = 0,
    fast_boot: bool = True,
    label: str = "CuBitOS (UEFI 64-bit)",
    secureboot_keys: Path | None = None,
) -> None:
    if arch == "x86_64":
        efi_dest = "::/EFI/BOOT/BOOTX64.EFI"
    elif arch == "aarch64":
        efi_dest = "::/EFI/BOOT/BOOTAA64.EFI"
    else:
        raise ValueError(f"unsupported arch: {arch!r}")
    if not efi.is_file():
        raise FileNotFoundError(f"cubit-boot EFI binary not found: {efi}")
    if not kernel.is_file():
        raise FileNotFoundError(f"kernel binary not found: {kernel}")
    if initrd is not None and not initrd.is_file():
        raise FileNotFoundError(f"initrd binary not found: {initrd}")
    if extra_module is not None and not extra_module[0].is_file():
        raise FileNotFoundError(f"extra module not found: {extra_module[0]}")
    if boot_ccl_path is not None and not boot_ccl_path.is_file():
        raise FileNotFoundError(f"boot manifest not found: {boot_ccl_path}")

    payload_bytes = efi.stat().st_size + kernel.stat().st_size
    if initrd is not None:
        payload_bytes += initrd.stat().st_size
    if extra_module is not None:
        payload_bytes += extra_module[0].stat().st_size

    # Minimum 40 MiB for clean FAT32 cluster geometry across OVMF and real UEFI.
    esp_mib = max(40, math.ceil((payload_bytes + 8 * 1024 * 1024) / (1024 * 1024)))

    with tempfile.TemporaryDirectory(prefix="cubit-esp-") as tmpdir:
        tmp = Path(tmpdir)
        initrd_path = initrd
        if initrd_path is None:
            # Boot_Config requires a non-empty initrd entry; supply an empty CPIO.
            initrd_path = tmp / "empty-initrd.img"
            subprocess.run(
                ["cpio", "--reproducible", "--owner=0:0", "-o", "-H", "newc"],
                input=b"",
                stdout=initrd_path.open("wb"),
                stderr=subprocess.DEVNULL,
                check=True,
            )

        if boot_ccl_path is not None:
            boot_ccl = boot_ccl_path
        else:
            lines = [
                "(cubit-boot v1",
                "  (default 1)",
                f"  (timeout {timeout})",
                "  (mode normal)",
            ]
            if fast_boot:
                lines.append("  (fast-boot true)")
            if video_mode is not None:
                lines.append(f"  (video-mode {video_mode[0]} {video_mode[1]})")
            lines.append("  (generation 1")
            lines.append('    (kernel "\\\\BOOT\\\\KERNEL")')
            lines.append('    (initrd "\\\\BOOT\\\\INITRD.IMG")')
            if extra_module is not None:
                lines.append(f'    (extra-module "\\\\BOOT\\\\EXTRA.MOD" "{extra_module[1]}")')
            lines.append(f'    (label "{label}")))')
            boot_ccl = tmp / "BOOT.CCL"
            boot_ccl.write_text("\n".join(lines) + "\n", encoding="ascii")

        img_tmp = tmp / "esp.img"
        with img_tmp.open("wb") as f:
            f.truncate(esp_mib * 1024 * 1024)

        subprocess.run(
            ["mformat", "-i", str(img_tmp), "-F", "-v", "CUBITESP", "::"],
            check=True,
            stdout=subprocess.DEVNULL,
        )
        subprocess.run(
            ["mmd", "-i", str(img_tmp), "::/EFI", "::/EFI/BOOT", "::/EFI/CUBIT", "::/BOOT"],
            check=True,
        )
        subprocess.run(
            ["mcopy", "-i", str(img_tmp), str(efi), efi_dest],
            check=True,
        )
        subprocess.run(
            ["mcopy", "-i", str(img_tmp), str(kernel), "::/BOOT/KERNEL"],
            check=True,
        )
        subprocess.run(
            ["mcopy", "-i", str(img_tmp), str(initrd_path), "::/BOOT/INITRD.IMG"],
            check=True,
        )
        if extra_module is not None:
            subprocess.run(
                ["mcopy", "-i", str(img_tmp), str(extra_module[0]), "::/BOOT/EXTRA.MOD"],
                check=True,
            )
        subprocess.run(
            ["mcopy", "-i", str(img_tmp), str(boot_ccl), "::/EFI/CUBIT/BOOT.CCL"],
            check=True,
        )
        if secureboot_keys is not None:
            subprocess.run(
                ["mmd", "-i", str(img_tmp), "::/EFI/CUBIT/KEYS"],
                check=True,
            )
            for fname in ("DB.AUT", "KEK.AUT", "PK.AUT", "CA.FPR"):
                src = secureboot_keys / fname
                if not src.is_file():
                    raise FileNotFoundError(f"Secure Boot enrollment artifact missing: {src}")
                subprocess.run(
                    ["mcopy", "-i", str(img_tmp), str(src), f"::/EFI/CUBIT/KEYS/{fname}"],
                    check=True,
                )

        output.parent.mkdir(parents=True, exist_ok=True)
        staged = output.with_name(output.name + f".{os.getpid()}.tmp")
        shutil.copyfile(img_tmp, staged)
        os.replace(staged, output)


def main() -> int:
    parser = argparse.ArgumentParser(description="Build a cubit-boot UEFI ESP image.")
    parser.add_argument(
        "--arch",
        choices=("x86_64", "aarch64"),
        default="x86_64",
        help="Target UEFI architecture (default: x86_64).",
    )
    parser.add_argument("--print-ovmf", action="store_true", help="Print OVMF code path and exit.")
    parser.add_argument("--efi", type=Path, help="Path to BOOTX64.EFI / BOOTAA64.EFI (cubit-boot).")
    parser.add_argument("--kernel", type=Path, help="Path to cubit_kernel ELF64.")
    parser.add_argument("--initrd", type=Path, default=None, help="Optional initrd CPIO.")
    parser.add_argument(
        "--extra-module",
        nargs=2,
        metavar=("PATH", "NAME"),
        default=None,
        help="Optional extra boot module placed before init.img.",
    )
    parser.add_argument(
        "--boot-ccl",
        type=Path,
        default=None,
        help="Optional explicit BOOT.CCL manifest copied verbatim onto the ESP.",
    )
    parser.add_argument(
        "--video-mode",
        default=None,
        help="Optional exact GOP mode WxH (e.g. 1024x768, 1920x1080).",
    )
    parser.add_argument("--timeout", type=int, default=0)
    parser.add_argument("--no-fast-boot", action="store_true")
    parser.add_argument("--label", default="CuBitOS (UEFI 64-bit)")
    parser.add_argument(
        "--secureboot-keys",
        type=Path,
        default=None,
        help="Optional directory containing DB.AUT, KEK.AUT, PK.AUT, CA.FPR to stage in ::/EFI/CUBIT/KEYS.",
    )
    parser.add_argument("--output", type=Path, help="Output FAT32 ESP image path.")
    args = parser.parse_args()

    if args.print_ovmf:
        print(find_ovmf_code(arch=args.arch))
        return 0

    if not args.efi or not args.kernel or not args.output:
        parser.error("--efi, --kernel, and --output are required unless --print-ovmf is set")

    vm = None
    if args.video_mode:
        parts = args.video_mode.lower().split("x")
        if len(parts) != 2:
            parser.error(f"invalid --video-mode {args.video_mode!r}; expected WxH")
        vm = (int(parts[0]), int(parts[1]))

    extra = None
    if args.extra_module:
        extra = (Path(args.extra_module[0]), args.extra_module[1])

    build_esp(
        efi=args.efi,
        kernel=args.kernel,
        initrd=args.initrd,
        output=args.output,
        arch=args.arch,
        extra_module=extra,
        boot_ccl_path=args.boot_ccl,
        video_mode=vm,
        timeout=args.timeout,
        fast_boot=not args.no_fast_boot,
        label=args.label,
        secureboot_keys=args.secureboot_keys,
    )
    return 0


if __name__ == "__main__":
    sys.exit(main())
