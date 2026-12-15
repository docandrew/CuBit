#!/usr/bin/env python3
"""Build a zero-GRUB hybrid UEFI GPT + ISO9660 live / installer USB image powered by cubit-boot.

Extracts the signed optical desktop payload (@cd:0/apps, licenses, etc.) plus
cubit_kernel and initrd.img from an existing CuBit live image, optionally injects
install.app + installer.svc + a deduplicated @cd:0/install payload (with
compressed cubit-boot KERNEL.Z/INITRD.Z and Ed25519-signed BOOT.CCL for the
target SSD), compresses the live kernel & initrd with RFC 1950 zlib, generates
a signed EFI/CUBIT/BOOT.CCL with dual compressed + raw SHA-256 pins, packs a
clean FAT32 EFI System Partition containing cubit-boot (BOOTX64.EFI), and
builds a hybrid GPT + El Torito UEFI ISO9660 image using pure xorriso (zero
GRUB anywhere on the live USB or installed disk).
"""

from __future__ import annotations

import argparse
import hashlib
import math
import shutil
import stat
import struct
import subprocess
import sys
import tempfile
import zlib
from pathlib import Path

TOOLS_DIR = Path(__file__).resolve().parent
sys.path.insert(0, str(TOOLS_DIR))
import install_payload  # noqa: E402


def sha256_hex(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()


def run(cmd: list[str], **kwargs) -> None:
    subprocess.run(cmd, check=True, **kwargs)


def list_ext2_files(ext2_path: Path) -> tuple[list[tuple[str, bool]], list[str]]:
    """List all regular files (with executable bit) and directories inside an ext2 image via debugfs."""
    names: list[tuple[str, bool]] = []
    directories: list[str] = []
    pending = [""]
    exec_bits = stat.S_IXUSR | stat.S_IXGRP | stat.S_IXOTH
    while pending:
        parent = pending.pop()
        listing = subprocess.run(
            ["debugfs", "-R", f"ls -p /{parent}", str(ext2_path)],
            capture_output=True,
            text=True,
            timeout=60,
            check=True,
        )
        for line in listing.stdout.splitlines():
            fields = line.split("/")
            if len(fields) < 7 or fields[5] in ("", ".", "..", "lost+found"):
                continue
            mode, name = int(fields[2], 8), fields[5]
            path = f"{parent}/{name}" if parent else name
            if stat.S_ISDIR(mode):
                pending.append(path)
                directories.append(path)
            elif stat.S_ISREG(mode):
                names.append((path, bool(mode & exec_bits)))
    return sorted(names), sorted(directories)


def verify_iso9660_index(iso_path: Path) -> None:
    """Verify every file in /apps/install/INDEX is resolvable via raw ISO9660
    directory records (matching CuBit filesystem.svc ISO_Records rules)."""
    with iso_path.open("rb") as f:
        def read_sec(lba: int) -> bytes:
            f.seek(lba * 2048)
            return f.read(2048)

        def decode_rec(data: bytes, off: int):
            length = data[off]
            if length == 0:
                return None
            names = data[off + 32]
            flags = data[off + 25]
            ext = struct.unpack_from("<I", data, off + 2)[0]
            size = struct.unpack_from("<I", data, off + 10)[0]
            name = data[off + 33 : off + 33 + names].decode("latin1")
            if length < 34 or length > 2048 - off or not (1 <= names <= 207) or 33 + names > length:
                raise RuntimeError(f"invalid ISO9660 record: {name!r}")
            if (flags & ~3) != 0:
                raise RuntimeError(f"unsupported ISO9660 flags {flags:#x} on {name!r}")
            return (length, ext, size, bool(flags & 2), name)

        def list_dir(ext: int, size: int):
            items = []
            for pos in range(0, size, 2048):
                sec = read_sec(ext + pos // 2048)
                off = 0
                while off < 2048:
                    rec = decode_rec(sec, off)
                    if rec is None:
                        break
                    items.append(rec)
                    off += rec[0]
            return items

        def norm(n: str) -> str:
            if n.endswith(";1"):
                n = n[:-2]
            if n.endswith("."):
                n = n[:-1]
            return n.upper()

        def lookup(root_ext: int, root_size: int, path: str):
            cur_ext, cur_size, is_dir = root_ext, root_size, True
            for part in path.split("/"):
                if not is_dir:
                    return None
                found = None
                for r in list_dir(cur_ext, cur_size):
                    if norm(r[4]) == part.upper():
                        found = r
                        break
                if found is None:
                    return None
                cur_ext, cur_size, is_dir = found[1], found[2], found[3]
            return (cur_ext, cur_size, is_dir)

        pvd = read_sec(16)
        if pvd[1:6] != b"CD001" or pvd[0] != 1 or pvd[881] != 1:
            raise RuntimeError(f"ISO9660 PVD header mismatch (type={pvd[0]}, ver={pvd[881]})")
        root_rec = decode_rec(pvd, 156)
        apps = lookup(root_rec[1], root_rec[2], "apps")
        if apps is None:
            raise RuntimeError("raw ISO9660 lookup failed for /apps")
        idx = lookup(apps[0], apps[1], "install/INDEX")
        if idx is None:
            raise RuntimeError("raw ISO9660 lookup failed for /apps/install/INDEX")
        f.seek(idx[0] * 2048)
        index_txt = f.read(idx[1]).decode("ascii")
        checked = 0
        for ln in index_txt.splitlines():
            parts = ln.split("\t")
            p = parts[0]
            if p.endswith("/"):
                continue
            where = parts[1] if len(parts) > 1 and parts[1] else None
            rel = where if where else f"install/{p}"
            if lookup(apps[0], apps[1], rel) is None:
                raise RuntimeError(f"raw ISO9660 lookup failed for @cd:0/{rel}")
            checked += 1
        print(f"=== Verified {checked}/{checked} @cd:0/install/INDEX entries via raw ISO9660 ===")


def build_image(
    source_iso: Path,
    efi_bin: Path,
    enroll_bin: Path,
    output_img: Path,
    timeout_sec: int,
    label: str,
    compress_level: int,
    install_app: Path | None = None,
    installer_svc: Path | None = None,
    installed_initrd: Path | None = None,
    live_init: Path | None = None,
    installed_init: Path | None = None,
    install_live_root: bool = False,
    overlay_apps: list[Path] | None = None,
    secureboot_pki: Path | None = None,
) -> None:
    if not source_iso.is_file():
        sys.exit(f"ERROR: source live image not found: {source_iso}")
    if not efi_bin.is_file():
        sys.exit(f"ERROR: cubit-boot EFI binary not found: {efi_bin}")
    if not enroll_bin.is_file():
        sys.exit(f"ERROR: cubit-enroll binary not found: {enroll_bin}")

    with tempfile.TemporaryDirectory(prefix="cubit-live-boot.") as td:
        work = Path(td)
        optical_dir = work / "optical"
        optical_dir.mkdir()

        print(f"=== Extracting optical payload from {source_iso} ===")
        run(
            [
                "xorriso",
                "-osirrox",
                "on",
                "-indev",
                str(source_iso),
                "-extract",
                "/",
                str(optical_dir),
            ],
            stdout=subprocess.DEVNULL,
            stderr=subprocess.DEVNULL,
        )
        run(["chmod", "-R", "u+w", str(optical_dir)])

        kernel_path = optical_dir / "boot" / "cubit_kernel"
        initrd_path = optical_dir / "boot" / "initrd.img"
        if not kernel_path.is_file() or not initrd_path.is_file():
            sys.exit("ERROR: source ISO missing /boot/cubit_kernel or /boot/initrd.img")

        kernel_raw = kernel_path.read_bytes()
        initrd_raw = initrd_path.read_bytes()

        # Optional: collect Secure Boot enrollment bundle from persistent PKI.
        # Each BOOTX64.EFI (installed SSD and live USB) gets its corresponding
        # Ed25519 trust anchor stamped into .rodata BEFORE Authenticode sbsign
        # so the key is cryptographically bound to UEFI Secure Boot.
        effective_efi_bin = efi_bin
        sb_tool = Path(__file__).resolve().parent / "cubit_secureboot.py"
        sb_extra_esp: dict[str, bytes] = {}
        if secureboot_pki is not None:
            for fname in ("DB.AUT", "KEK.AUT", "PK.AUT", "CA.FPR"):
                src_f = secureboot_pki / fname
                if not src_f.is_file():
                    sys.exit(f"ERROR: Secure Boot PKI missing {src_f}")
                sb_extra_esp[f"EFI/CUBIT/KEYS/{fname}"] = src_f.read_bytes()
            print(f"  Staged Secure Boot enrollment bundle ({len(sb_extra_esp)} files) for installed ESP")

        # Optional: inject install.app and installer.svc into /apps/
        apps_dir = optical_dir / "apps"
        if install_app is not None:
            print(f"=== Staging {install_app.name} into /apps/ ===")
            shutil.copy2(install_app, apps_dir / "install.app")
        if installer_svc is not None:
            print(f"=== Staging {installer_svc.name} into /apps/ ===")
            shutil.copy2(installer_svc, apps_dir / "installer.svc")
        for app_path in overlay_apps or []:
            print(f"=== Overlaying {app_path.name} into /apps/ ===")
            shutil.copy2(app_path, apps_dir / app_path.name)

        # Unpack live initrd if we need to update live init.ccl, inspect live-rw.ext2,
        # or overlay any updated boot drivers/services (e.g., ufs.drv) present in initrd.
        live_rw_path: Path | None = None
        if live_init is not None or install_live_root or overlay_apps:
            initrd_unpack = work / "initrd_unpack"
            initrd_unpack.mkdir()
            subprocess.run(
                ["cpio", "-idmu", "--quiet"],
                input=initrd_raw,
                cwd=initrd_unpack,
                check=True,
            )
            if (initrd_unpack / "live-rw.ext2").is_file():
                live_rw_path = initrd_unpack / "live-rw.ext2"
            live_initrd_dirty = False
            if live_init is not None:
                print(f"=== Updating live initrd init.ccl from {live_init} ===")
                shutil.copy2(live_init, initrd_unpack / "init.ccl")
                live_initrd_dirty = True
            for app_path in overlay_apps or []:
                for target in (initrd_unpack / app_path.name, initrd_unpack / "apps" / app_path.name):
                    if target.is_file():
                        print(f"=== Updating {target.relative_to(initrd_unpack)} inside live initrd ===")
                        shutil.copy2(app_path, target)
                        live_initrd_dirty = True
            if live_initrd_dirty:
                names = sorted(
                    p.relative_to(initrd_unpack).as_posix()
                    for p in initrd_unpack.rglob("*")
                )
                repacked = work / "initrd-repacked.img"
                with repacked.open("wb") as out_f:
                    subprocess.run(
                        ["cpio", "--null", "--reproducible", "--owner=0:0", "-o", "-H", "newc", "--quiet"],
                        input=("\0".join(names) + "\0").encode("ascii"),
                        cwd=initrd_unpack,
                        stdout=out_f,
                        check=True,
                    )
                initrd_raw = repacked.read_bytes()

        # Optional: build deduplicated /apps/install/ (@cd:0/install) payload for installer.svc
        if installed_initrd is not None and installed_init is not None:
            print("=== Building deduplicated @cd:0/install payload (cubit-boot + compressed ESP) ===")
            install_dir = apps_dir / "install"
            if install_dir.exists():
                shutil.rmtree(install_dir)

            on_medium: dict[str, str] = {}
            digests: dict[str, str] = {}
            executable: set[str] = set()
            directories: set[str] = set()

            for p in sorted(apps_dir.rglob("*")):
                if not p.is_file():
                    continue
                rel = p.relative_to(apps_dir).as_posix()
                if rel == "install" or rel.startswith("install/"):
                    continue
                # Do not carry the live-only installer service or wizard onto the installed SSD
                if rel in ("installer.svc", "install.app"):
                    continue
                on_medium[rel] = rel
                data = p.read_bytes()
                if install_payload.is_component(data):
                    digests[rel] = sha256_hex(data)

            installed_init_bytes = installed_init.read_bytes()
            root_files: dict[str, bytes] = {"init.ccl": installed_init_bytes}
            if install_live_root and live_rw_path is not None:
                live_dump = work / "live_rw_dump"
                live_dump.mkdir()
                run(
                    ["debugfs", "-R", f"rdump / {live_dump}", str(live_rw_path)],
                    stdout=subprocess.DEVNULL,
                    stderr=subprocess.DEVNULL,
                )
                for p in sorted(live_dump.rglob("*")):
                    rel = p.relative_to(live_dump).as_posix()
                    if rel == "lost+found" or rel.startswith("lost+found/"):
                        continue
                    if p.is_dir():
                        directories.add(rel)
                    elif p.is_file():
                        if rel in on_medium or rel == "init.ccl":
                            continue
                        # Place live-rw files directly in @cd:0/install/root/ so
                        # installer.svc reads everything via its existing @cd:0/ scope.
                        root_files[rel] = p.read_bytes()

            efi_bytes = effective_efi_bin.read_bytes()
            installed_initrd_bytes = installed_initrd.read_bytes()
            if overlay_apps:
                inst_unpack = work / "inst_initrd_unpack"
                inst_unpack.mkdir()
                subprocess.run(
                    ["cpio", "-idmu", "--quiet"],
                    input=installed_initrd_bytes,
                    cwd=inst_unpack,
                    check=True,
                )
                inst_dirty = False
                for app_path in overlay_apps:
                    for target in (inst_unpack / app_path.name, inst_unpack / "apps" / app_path.name):
                        if target.is_file():
                            print(f"=== Updating {target.relative_to(inst_unpack)} inside installed initrd ===")
                            shutil.copy2(app_path, target)
                            inst_dirty = True
                if inst_dirty:
                    inst_names = sorted(
                        p.relative_to(inst_unpack).as_posix()
                        for p in inst_unpack.rglob("*")
                    )
                    inst_repacked = work / "inst-initrd-repacked.img"
                    with inst_repacked.open("wb") as out_f:
                        subprocess.run(
                            ["cpio", "--null", "--reproducible", "--owner=0:0", "-o", "-H", "newc", "--quiet"],
                            input=("\0".join(inst_names) + "\0").encode("ascii"),
                            cwd=inst_unpack,
                            stdout=out_f,
                            check=True,
                        )
                    installed_initrd_bytes = inst_repacked.read_bytes()

            # Generate Ed25519 boot signing keypair for the installed SSD's BOOT.CCL
            inst_key_prefix = work / "installed_boot"
            run([str(enroll_bin), "keygen", str(inst_key_prefix)])

            inst_efi_bytes = efi_bytes
            if secureboot_pki is not None:
                inst_signed_efi = work / "BOOTX64.INSTALLED.SIGNED.EFI"
                print(f"=== Stamping Ed25519 anchor & Authenticode-signing installed BOOTX64.EFI ({secureboot_pki}) ===")
                run(
                    [
                        "python3",
                        str(sb_tool),
                        "sign-efi",
                        str(secureboot_pki),
                        str(efi_bin),
                        str(inst_signed_efi),
                        "--ed25519-pub",
                        str(work / "installed_boot.pub"),
                    ]
                )
                inst_efi_bytes = inst_signed_efi.read_bytes()

            pre_entries = install_payload.entries(
                efi=inst_efi_bytes,
                kernel=kernel_raw,
                initrd=installed_initrd_bytes,
                root=root_files,
                on_medium=on_medium,
                executable=frozenset(executable),
                directories=frozenset(directories),
                digests=digests,
                compress=True,
            )
            inst_boot_ccl_file = work / "INSTALLED-BOOT.CCL"
            inst_boot_ccl_file.write_bytes(pre_entries["esp/EFI/CUBIT/BOOT.CCL"])
            inst_boot_sig_file = work / "INSTALLED-BOOT.SIG"
            run(
                [
                    str(enroll_bin),
                    "sign-boot",
                    str(work / "installed_boot.key"),
                    str(inst_boot_ccl_file),
                    str(inst_boot_sig_file),
                ]
            )
            extra_esp_map = {
                "EFI/CUBIT/BOOT.PUB": (work / "installed_boot.pub").read_bytes(),
                "EFI/CUBIT/BOOT.SIG": inst_boot_sig_file.read_bytes(),
                **sb_extra_esp,
            }
            final_entries = install_payload.entries(
                efi=inst_efi_bytes,
                kernel=kernel_raw,
                initrd=installed_initrd_bytes,
                root=root_files,
                on_medium=on_medium,
                executable=frozenset(executable),
                directories=frozenset(directories),
                digests=digests,
                extra_esp=extra_esp_map,
                compress=True,
            )
            for rel, data in final_entries.items():
                dst = install_dir / rel
                dst.parent.mkdir(parents=True, exist_ok=True)
                dst.write_bytes(data)
            print(
                f"  @cd:0/install staged: {len(on_medium)} on-medium files + "
                f"compressed KERNEL.Z ({len(final_entries['esp/BOOT/KERNEL.Z']):,} B) + "
                f"INITRD.Z ({len(final_entries['esp/BOOT/INITRD.Z']):,} B) + Ed25519 BOOT.SIG"
            )

        print("=== Compressing live kernel & initrd with RFC 1950 zlib ===")
        kernel_z = zlib.compress(kernel_raw, level=compress_level)
        initrd_z = zlib.compress(initrd_raw, level=compress_level)
        print(
            f"  cubit_kernel: {len(kernel_raw):,} -> {len(kernel_z):,} bytes "
            f"({100.0 * (1.0 - len(kernel_z) / len(kernel_raw)):.1f}% smaller)"
        )
        print(
            f"  initrd.img:   {len(initrd_raw):,} -> {len(initrd_z):,} bytes "
            f"({100.0 * (1.0 - len(initrd_z) / len(initrd_raw)):.1f}% smaller)"
        )

        # Strip legacy GRUB / Apple / duplicate boot files from the ISO9660 volume
        for stale in [
            optical_dir / "boot",
            optical_dir / "efi.img",
            optical_dir / "efi",
            optical_dir / "EFI",
            optical_dir / "System",
            optical_dir / "mach_kernel",
            optical_dir / "boot.catalog",
        ]:
            if stale.is_dir():
                shutil.rmtree(stale)
            elif stale.exists():
                stale.unlink()

        # Write compressed artifacts & sign live BOOT.CCL with Ed25519 + dual SHA-256
        kernel_z_file = work / "KERNEL.Z"
        initrd_z_file = work / "INITRD.Z"
        kernel_z_file.write_bytes(kernel_z)
        initrd_z_file.write_bytes(initrd_z)

        key_prefix = work / "live_boot"
        run([str(enroll_bin), "keygen", str(key_prefix)])

        if secureboot_pki is not None:
            live_signed_efi = work / "BOOTX64.LIVE.SIGNED.EFI"
            print(f"=== Stamping Ed25519 anchor & Authenticode-signing live BOOTX64.EFI ({secureboot_pki}) ===")
            run(
                [
                    "python3",
                    str(sb_tool),
                    "sign-efi",
                    str(secureboot_pki),
                    str(efi_bin),
                    str(live_signed_efi),
                    "--ed25519-pub",
                    str(work / "live_boot.pub"),
                ]
            )
            effective_efi_bin = live_signed_efi

        boot_ccl = (
            "(cubit-boot v1\n"
            "  (default 1)\n"
            f"  (timeout {timeout_sec})\n"
            "  (mode normal)\n"
            "  (require-digests true)\n"
            "  (generation 1\n"
            '    (kernel "\\\\BOOT\\\\KERNEL.Z")\n'
            '    (initrd "\\\\BOOT\\\\INITRD.Z")\n'
            f'    (kernel-sha256 "{sha256_hex(kernel_z)}")\n'
            f'    (kernel-raw-sha256 "{sha256_hex(kernel_raw)}")\n'
            f'    (initrd-sha256 "{sha256_hex(initrd_z)}")\n'
            f'    (initrd-raw-sha256 "{sha256_hex(initrd_raw)}")\n'
            f'    (label "{label}")))\n'
        )
        boot_ccl_file = work / "BOOT.CCL"
        boot_ccl_file.write_text(boot_ccl, encoding="ascii")

        boot_sig_file = work / "BOOT.SIG"
        run(
            [
                str(enroll_bin),
                "sign-boot",
                str(work / "live_boot.key"),
                str(boot_ccl_file),
                str(boot_sig_file),
            ]
        )

        # Size FAT32 ESP tightly (minimum 40 MiB for clean FAT32 cluster geometry on all UEFIs)
        esp_payload_bytes = (
            effective_efi_bin.stat().st_size
            + len(kernel_z)
            + len(initrd_z)
            + boot_ccl_file.stat().st_size
            + (work / "live_boot.pub").stat().st_size
            + boot_sig_file.stat().st_size
        )
        esp_mib = max(40, math.ceil((esp_payload_bytes + 8 * 1024 * 1024) / (1024 * 1024)))
        esp_img = work / "efi.img"
        print(f"=== Building {esp_mib} MiB FAT32 EFI System Partition (cubit-boot, zero GRUB) ===")
        with esp_img.open("wb") as f:
            f.truncate(esp_mib * 1024 * 1024)
        run(["mformat", "-i", str(esp_img), "-F", "-v", "CUBITESP", "::"])
        run(["mmd", "-i", str(esp_img), "::/EFI", "::/EFI/BOOT", "::/EFI/CUBIT", "::/BOOT"])
        run(["mcopy", "-i", str(esp_img), str(effective_efi_bin), "::/EFI/BOOT/BOOTX64.EFI"])
        run(["mcopy", "-i", str(esp_img), str(kernel_z_file), "::/BOOT/KERNEL.Z"])
        run(["mcopy", "-i", str(esp_img), str(initrd_z_file), "::/BOOT/INITRD.Z"])
        run(["mcopy", "-i", str(esp_img), str(boot_ccl_file), "::/EFI/CUBIT/BOOT.CCL"])
        run(["mcopy", "-i", str(esp_img), str(work / "live_boot.pub"), "::/EFI/CUBIT/BOOT.PUB"])
        run(["mcopy", "-i", str(esp_img), str(boot_sig_file), "::/EFI/CUBIT/BOOT.SIG"])

        # Assemble hybrid GPT + El Torito UEFI ISO9660 image using pure xorriso
        output_img.parent.mkdir(parents=True, exist_ok=True)
        tmp_out = output_img.with_suffix(".img.tmp")
        if tmp_out.exists():
            tmp_out.unlink()

        print(f"=== Assembling pure xorriso hybrid UEFI + ISO9660 image -> {output_img} ===")
        run(
            [
                "xorriso",
                "-as",
                "mkisofs",
                "-V",
                "CUBIT_LIVE",
                "-iso-level",
                "3",
                "-untranslated_name_len",
                "96",
                "-D",
                "-allow-lowercase",
                "-allow-multidot",
                "-relaxed-filenames",
                "-append_partition",
                "2",
                "0xef",
                str(esp_img),
                "-appended_part_as_gpt",
                "-iso_mbr_part_type",
                "0x00",
                "-e",
                "--interval:appended_partition_2:all::",
                "-no-emul-boot",
                "-o",
                str(tmp_out),
                str(optical_dir),
            ]
        )
        tmp_out.replace(output_img)
        if installed_initrd is not None and installed_init is not None:
            verify_iso9660_index(output_img)

        orig_mib = source_iso.stat().st_size / (1024 * 1024)
        new_mib = output_img.stat().st_size / (1024 * 1024)
        print(
            f"DONE: {output_img} ({new_mib:.1f} MiB vs {orig_mib:.1f} MiB GRUB image, "
            f"{orig_mib - new_mib:.1f} MiB smaller!)"
        )


def main() -> None:
    parser = argparse.ArgumentParser(description="Build a zero-GRUB cubit-boot live/install UEFI USB image.")
    parser.add_argument("--source-iso", type=Path, required=True)
    parser.add_argument("--efi", type=Path, required=True)
    parser.add_argument("--enroll", type=Path, required=True)
    parser.add_argument("--output", type=Path, required=True)
    parser.add_argument("--timeout", type=int, default=5)
    parser.add_argument("--label", default="CuBitOS Live Desktop (cubit-boot)")
    parser.add_argument("--level", type=int, default=6)
    parser.add_argument("--install-app", type=Path, default=None)
    parser.add_argument("--installer-svc", type=Path, default=None)
    parser.add_argument("--installed-initrd", type=Path, default=None)
    parser.add_argument("--live-init", type=Path, default=None)
    parser.add_argument("--installed-init", type=Path, default=None)
    parser.add_argument("--install-live-root", action="store_true")
    parser.add_argument("--overlay-app", type=Path, action="append", default=[])
    parser.add_argument("--secureboot-pki", type=Path, default=None,
                        help="Persistent CuBit Secure Boot PKI directory (Authenticode-signs BOOTX64.EFI & stages KEYS/*.AUT)")
    args = parser.parse_args()
    build_image(
        source_iso=args.source_iso,
        efi_bin=args.efi,
        enroll_bin=args.enroll,
        output_img=args.output,
        timeout_sec=args.timeout,
        label=args.label,
        compress_level=args.level,
        install_app=args.install_app,
        installer_svc=args.installer_svc,
        installed_initrd=args.installed_initrd,
        live_init=args.live_init,
        installed_init=args.installed_init,
        install_live_root=args.install_live_root,
        overlay_apps=args.overlay_app,
        secureboot_pki=args.secureboot_pki,
    )


if __name__ == "__main__":
    main()
