#!/usr/bin/env python3
"""Build a partitioned MBR + FAT32 SD/USB boot image for Raspberry Pi 5 (UEFI).

Unlike QEMU's raw FAT32 superfloppy ESP, the Raspberry Pi 5 BootROM requires a
partition table (MBR with a FAT32 LBA partition at 1 MiB). When --uefi-dir is
supplied (pointing to an extracted rpi5-uefi release containing RPI_EFI.fd,
config.txt, bcm2712-rpi-5-b.dtb, etc.), those firmware files are copied onto
the boot partition alongside CuBit's BOOTAA64.EFI, BOOT.CCL, KERNEL, and
INITRD.IMG so the resulting .img can be flashed directly to an SD card or USB
drive with `dd`.
"""

from __future__ import annotations

import argparse
import math
import os
import shutil
import struct
import subprocess
import sys
import tempfile
import zlib
from pathlib import Path


SECTOR_SIZE = 512
PART_START_LBA = 2048  # 1 MiB alignment


def write_mbr(img: Path, part_sectors: int) -> None:
    """Write a minimal MBR with a single active FAT32 LBA (0x0C) partition."""
    mbr = bytearray(SECTOR_SIZE)
    # Partition 1 entry at offset 446 (16 bytes):
    #   status=0x80 (active), CHS start/end=0xFE/0xFF/0xFF, type=0x0C (FAT32 LBA)
    struct.pack_into(
        "<BBBBBBBBII",
        mbr,
        446,
        0x80,
        0xFE,
        0xFF,
        0xFF,
        0x0C,
        0xFE,
        0xFF,
        0xFF,
        PART_START_LBA,
        part_sectors,
    )
    struct.pack_into("<H", mbr, 510, 0xAA55)
    with img.open("r+b") as f:
        f.seek(0)
        f.write(mbr)


def copy_tree_to_fat(img_spec: str, src_dir: Path) -> None:
    """Recursively copy a host directory's contents to the FAT32 root."""
    for root, dirs, files in os.walk(src_dir):
        rel_root = Path(root).relative_to(src_dir)
        for d in sorted(dirs):
            rel = (rel_root / d).as_posix()
            subprocess.run(
                ["mmd", "-D", "s", "-i", img_spec, f"::/{rel}"],
                check=False,
                stdout=subprocess.DEVNULL,
                stderr=subprocess.DEVNULL,
            )
        for fn in sorted(files):
            host_path = Path(root) / fn
            rel = (rel_root / fn).as_posix()
            subprocess.run(
                ["mcopy", "-o", "-i", img_spec, str(host_path), f"::/{rel}"],
                check=True,
            )


def compact_ext2_image(src: Path, dst: Path, tmp: Path, headroom_mib: int = 32) -> Path:
    """Repack an oversized sparse ext2 disk into a tight writable live-rw.ext2."""
    if src.stat().st_size <= 160 * 1024 * 1024:
        shutil.copyfile(src, dst)
        return dst

    dump_dir = tmp / "ext2-dump"
    dump_dir.mkdir()
    subprocess.run(
        ["debugfs", "-R", f"rdump / {dump_dir}", str(src)],
        check=True,
        stdout=subprocess.DEVNULL,
        stderr=subprocess.DEVNULL,
    )
    lost_found = dump_dir / "lost+found"
    if lost_found.is_dir():
        shutil.rmtree(lost_found)

    used_bytes = sum(p.stat().st_size for p in dump_dir.rglob("*") if p.is_file())
    # 15% ext2 metadata overhead + writable headroom, rounded up to 4 MiB.
    target_mib = math.ceil((used_bytes * 1.15) / (1024 * 1024)) + headroom_mib
    target_mib = ((target_mib + 3) // 4) * 4
    with dst.open("wb") as f:
        f.truncate(target_mib * 1024 * 1024)
    subprocess.run(
        ["mke2fs", "-q", "-t", "ext2", "-b", "4096", "-F", "-d", str(dump_dir), str(dst)],
        check=True,
    )
    subprocess.run(
        ["e2fsck", "-fn", str(dst)],
        check=True,
        stdout=subprocess.DEVNULL,
    )
    print(
        f"Compacted live ext2 disk: {src.stat().st_size // (1024 * 1024)} MiB -> "
        f"{target_mib} MiB ({used_bytes // (1024 * 1024)} MiB payload)"
    )
    return dst


def build_rpi5_image(
    *,
    efi: Path,
    kernel: Path,
    initrd: Path | None,
    live_disk: Path | None = None,
    compress_initrd: bool | None = None,
    uefi_dir: Path | None,
    output: Path,
    timeout: int = 3,
    fast_boot: bool = False,
    label: str = "CuBitOS (Raspberry Pi 5 UEFI)",
) -> None:
    if not efi.is_file():
        raise FileNotFoundError(f"BOOTAA64.EFI not found: {efi}")
    if not kernel.is_file():
        raise FileNotFoundError(f"AArch64 kernel not found: {kernel}")
    if initrd is not None and not initrd.is_file():
        raise FileNotFoundError(f"initrd not found: {initrd}")
    if live_disk is not None and not live_disk.is_file():
        raise FileNotFoundError(f"live disk image not found: {live_disk}")
    if live_disk is not None and initrd is None:
        raise ValueError("--live-disk requires --initrd")
    if uefi_dir is not None and not uefi_dir.is_dir():
        raise FileNotFoundError(f"rpi5-uefi directory not found: {uefi_dir}")

    if compress_initrd is None:
        compress_initrd = live_disk is not None

    with tempfile.TemporaryDirectory(prefix="cubit-rpi5-") as tmpdir:
        tmp = Path(tmpdir)
        initrd_path = initrd
        if initrd_path is None:
            initrd_path = tmp / "empty-initrd.img"
            subprocess.run(
                ["cpio", "--reproducible", "--owner=0:0", "-o", "-H", "newc"],
                input=b"",
                stdout=initrd_path.open("wb"),
                stderr=subprocess.DEVNULL,
                check=True,
            )
        elif live_disk is not None:
            unpack_dir = tmp / "initrd-unpack"
            unpack_dir.mkdir()
            subprocess.run(
                ["cpio", "-idmu", "--quiet"],
                input=initrd_path.read_bytes(),
                cwd=unpack_dir,
                check=True,
            )
            compact_ext2_image(live_disk, unpack_dir / "live-rw.ext2", tmp)
            names = sorted(
                p.relative_to(unpack_dir).as_posix() for p in unpack_dir.rglob("*")
            )
            initrd_path = tmp / "live-initrd.img"
            with initrd_path.open("wb") as out_f:
                subprocess.run(
                    [
                        "cpio",
                        "--null",
                        "--reproducible",
                        "--owner=0:0",
                        "-o",
                        "-H",
                        "newc",
                        "--quiet",
                    ],
                    input=("\0".join(names) + "\0").encode("ascii"),
                    cwd=unpack_dir,
                    stdout=out_f,
                    check=True,
                )

        if compress_initrd and initrd_path is not None:
            raw_bytes = initrd_path.read_bytes()
            z_bytes = zlib.compress(raw_bytes, level=6)
            z_path = tmp / "initrd.img.zlib"
            z_path.write_bytes(z_bytes)
            print(
                f"Compressed initrd: {len(raw_bytes) // 1024} KiB -> {len(z_bytes) // 1024} KiB (zlib)"
            )
            initrd_path = z_path

        payload_bytes = efi.stat().st_size + kernel.stat().st_size + initrd_path.stat().st_size
        if uefi_dir is not None:
            for p in uefi_dir.rglob("*"):
                if p.is_file():
                    payload_bytes += p.stat().st_size

        # Minimum 64 MiB FAT32 partition (plenty of room for rpi5-uefi + CuBit).
        part_mib = max(64, math.ceil((payload_bytes + 16 * 1024 * 1024) / (1024 * 1024)))
        total_mib = 1 + part_mib  # 1 MiB MBR gap + FAT32 partition
        part_sectors = (part_mib * 1024 * 1024) // SECTOR_SIZE

        lines = [
            "(cubit-boot v1",
            "  (default 1)",
            f"  (timeout {timeout})",
            "  (mode normal)",
        ]
        if fast_boot:
            lines.append("  (fast-boot true)")
        lines.extend(
            [
                "  (generation 1",
                '    (kernel "\\\\BOOT\\\\KERNEL")',
                '    (initrd "\\\\BOOT\\\\INITRD.IMG")',
                f'    (label "{label}")))',
            ]
        )
        boot_ccl = tmp / "BOOT.CCL"
        boot_ccl.write_text("\n".join(lines) + "\n", encoding="ascii")

        img_tmp = tmp / "rpi5.img"
        with img_tmp.open("wb") as f:
            f.truncate(total_mib * 1024 * 1024)
        write_mbr(img_tmp, part_sectors)

        img_spec = f"{img_tmp}@@{PART_START_LBA * SECTOR_SIZE}"
        subprocess.run(
            ["mformat", "-i", img_spec, "-F", "-v", "CUBITRPI5", "::"],
            check=True,
            stdout=subprocess.DEVNULL,
        )

        if uefi_dir is not None:
            copy_tree_to_fat(img_spec, uefi_dir)

        for d in ("::/EFI", "::/EFI/BOOT", "::/EFI/CUBIT", "::/BOOT"):
            subprocess.run(
                ["mmd", "-D", "s", "-i", img_spec, d],
                check=False,
                stdout=subprocess.DEVNULL,
                stderr=subprocess.DEVNULL,
            )

        subprocess.run(
            ["mcopy", "-o", "-i", img_spec, str(efi), "::/EFI/BOOT/BOOTAA64.EFI"],
            check=True,
        )
        subprocess.run(
            ["mcopy", "-o", "-i", img_spec, str(kernel), "::/BOOT/KERNEL"],
            check=True,
        )
        subprocess.run(
            ["mcopy", "-o", "-i", img_spec, str(initrd_path), "::/BOOT/INITRD.IMG"],
            check=True,
        )
        subprocess.run(
            ["mcopy", "-o", "-i", img_spec, str(boot_ccl), "::/EFI/CUBIT/BOOT.CCL"],
            check=True,
        )

        output.parent.mkdir(parents=True, exist_ok=True)
        staged = output.with_name(output.name + f".{os.getpid()}.tmp")
        shutil.copyfile(img_tmp, staged)
        os.replace(staged, output)
        print(
            f"Built Raspberry Pi 5 UEFI image: {output} ({total_mib} MiB"
            + (f", overlaid {uefi_dir}" if uefi_dir else ", add rpi5-uefi files to root")
            + ")"
        )


def main() -> int:
    parser = argparse.ArgumentParser(
        description="Build a partitioned MBR+FAT32 UEFI image for Raspberry Pi 5."
    )
    parser.add_argument("--efi", type=Path, required=True, help="Path to BOOTAA64.EFI")
    parser.add_argument("--kernel", type=Path, required=True, help="Path to cubit_kernel_aarch64")
    parser.add_argument("--initrd", type=Path, default=None, help="Optional initrd CPIO")
    parser.add_argument(
        "--live-disk",
        type=Path,
        default=None,
        help="Optional ext2 root disk image packed into initrd as live-rw.ext2 for ramdisk.drv",
    )
    parser.add_argument(
        "--uefi-dir",
        type=Path,
        default=None,
        help="Optional directory with extracted rpi5-uefi firmware files (RPI_EFI.fd, config.txt, etc.)",
    )
    parser.add_argument("--timeout", type=int, default=3, help="Boot picker timeout seconds")
    parser.add_argument("--fast-boot", action="store_true", help="Skip splash delay")
    parser.add_argument("--output", type=Path, required=True, help="Output .img path")
    args = parser.parse_args()

    build_rpi5_image(
        efi=args.efi,
        kernel=args.kernel,
        initrd=args.initrd,
        live_disk=args.live_disk,
        uefi_dir=args.uefi_dir,
        output=args.output,
        timeout=args.timeout,
        fast_boot=args.fast_boot,
    )
    return 0


if __name__ == "__main__":
    sys.exit(main())
