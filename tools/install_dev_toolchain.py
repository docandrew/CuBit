#!/usr/bin/env python3
"""Install the native CuBit self-hosting toolchain onto an ext2 desktop disk.

Usage:
  install_dev_toolchain.py REPO_ROOT DISK_IMG [--min-size-gib 4]

Installs onto DISK_IMG so CuBit can build itself inside a QEMU VM with the host
repository mounted read-only at @vmhost (VirtIO-9P):
  - /ccl-build.app          (native ccl-build)
  - /tools/ccl-manifest.app (native manifest compiler)
  - /toolchain/             (GCC/GNAT 15.3.0 + binutils as/ld + libgnat/libgcc)
  - /storehouse/            (content-addressed build cache)
  - /work/remote/out/       (exported build products)
"""
from __future__ import annotations

import argparse
import os
import shutil
import subprocess
import sys
import tempfile
from pathlib import Path

SIGN_MAGIC = b"CUBITSIG"


def is_signed(path: Path) -> bool:
    data = path.read_bytes()
    return len(data) >= 16 and data[-16:-8] == SIGN_MAGIC


def is_elf_exec(path: Path) -> bool:
    try:
        with open(path, "rb") as f:
            hdr = f.read(18)
        return len(hdr) >= 18 and hdr[:4] == b"\x7fELF" and hdr[16] == 2 and hdr[17] == 0
    except OSError:
        return False


def maybe_sign(src: Path, tmpdir: Path, signing: Path | None, sign_tool: Path) -> Path:
    """Return a SIGN-001 signed copy of an ELF executable without stripping
    (preserving the payload hash), or src unchanged if already signed or non-ELF."""
    if signing is None or not is_elf_exec(src) or is_signed(src):
        return src
    if not sign_tool.is_file():
        raise SystemExit(f"install_dev_toolchain: missing ccl-sign at {sign_tool}")
    dst = tmpdir / f"{src.name}.{abs(hash(str(src))) & 0xFFFFFFFF:08x}"
    run([str(sign_tool), "sign", "--signing", str(signing), str(src), str(dst)])
    return dst


def run(cmd: list[str], *, input_text: str | None = None, check: bool = True) -> subprocess.CompletedProcess[str]:
    result = subprocess.run(cmd, input=input_text, text=True, capture_output=True)
    if check and result.returncode != 0:
        sys.stderr.write(f"install_dev_toolchain: {' '.join(cmd)} failed (exit {result.returncode})\n")
        if result.stdout:
            sys.stderr.write(result.stdout)
        if result.stderr:
            sys.stderr.write(result.stderr)
        raise SystemExit(result.returncode)
    return result


def main() -> int:
    parser = argparse.ArgumentParser(description="Install native CuBit self-hosting toolchain onto an ext2 disk.")
    parser.add_argument("repo", type=Path, help="CuBit repository root")
    parser.add_argument("disk", type=Path, help="Target ext2 disk image")
    parser.add_argument("--min-size-gib", type=int, default=4, help="Minimum ext2 disk image size in GiB (default: 4)")
    parser.add_argument("--signing", type=Path, default=None, help="Signing directory (defaults to $CUBIT_SIGNING)")
    args = parser.parse_args()

    repo = args.repo.resolve()
    disk = args.disk.resolve()
    signing_raw = args.signing or (Path(os.environ["CUBIT_SIGNING"]) if os.environ.get("CUBIT_SIGNING") else None)
    signing = signing_raw.resolve() if signing_raw else None
    sign_tool = repo / "userspace/ccl/build/sign/ccl-sign"

    ccl_build = repo / "kernel/isodir/boot/ccl-build.app"
    ccl_manifest = repo / "userspace/ccl/build/manifest-cubit/ccl-manifest.app"
    toolchain_dir = repo / "userspace/ports/gcc/build/toolchain"
    as_app = repo / "userspace/ports/binutils/build/out/as.app"
    if not as_app.exists():
        as_app = repo / "kernel/isodir/boot/as.app"
    ld_app = repo / "userspace/ports/binutils/build/out/ld.app"
    if not ld_app.exists():
        ld_app = repo / "kernel/isodir/boot/ld.app"

    missing = [p for p in (ccl_build, ccl_manifest, toolchain_dir, as_app, ld_app) if not p.exists()]
    if missing:
        sys.stderr.write(
            "install_dev_toolchain: missing built native toolchain artifacts:\n"
            + "\n".join(f"  - {p}" for p in missing)
            + "\nBuild them first with: make -C kernel ccl-build-app ccl-manifest-app && "
            "bash tests/binutils/build.sh kernel/isodir/boot && bash userspace/ports/gcc/build.sh kernel/isodir/boot\n"
        )
        return 2

    min_bytes = args.min_size_gib * 1024 * 1024 * 1024
    if disk.stat().st_size < min_bytes:
        os.truncate(disk, min_bytes)
        fsck = run(["e2fsck", "-fy", str(disk)], check=False)
        if fsck.returncode not in (0, 1):
            sys.stderr.write(fsck.stdout + fsck.stderr)
            return fsck.returncode
        run(["resize2fs", str(disk)])

    with tempfile.TemporaryDirectory(prefix="cubit-dev-tc-") as td:
        tmpdir = Path(td)
        signed_ccl_build = maybe_sign(ccl_build, tmpdir, signing, sign_tool)
        signed_ccl_manifest = maybe_sign(ccl_manifest, tmpdir, signing, sign_tool)
        signed_as = maybe_sign(as_app, tmpdir, signing, sign_tool)
        signed_ld = maybe_sign(ld_app, tmpdir, signing, sign_tool)

        cmds: list[str] = [
            "rm ccl-build.app",
            f"write {signed_ccl_build} ccl-build.app",
            "mkdir tools",
            "rm tools/ccl-manifest.app",
            f"write {signed_ccl_manifest} tools/ccl-manifest.app",
            "mkdir storehouse",
            "mkdir work",
            "mkdir work/remote",
            "mkdir work/remote/out",
        ]

        for root, dirs, files in os.walk(toolchain_dir):
            dirs.sort()
            files.sort()
            rel_dir = Path(root).relative_to(toolchain_dir.parent).as_posix()
            cmds.append(f"mkdir {rel_dir}")
            for name in files:
                src = Path(root) / name
                staged = maybe_sign(src, tmpdir, signing, sign_tool)
                dst = f"{rel_dir}/{name}"
                cmds.append(f"rm {dst}")
                cmds.append(f"write {staged} {dst}")

        cmds.extend([
            "mkdir toolchain/x86_64-linux-musl",
            "mkdir toolchain/x86_64-linux-musl/bin",
            "rm toolchain/x86_64-linux-musl/bin/as",
            f"write {signed_as} toolchain/x86_64-linux-musl/bin/as",
            "rm toolchain/x86_64-linux-musl/bin/ld",
            f"write {signed_ld} toolchain/x86_64-linux-musl/bin/ld",
        ])

        run(["debugfs", "-w", str(disk)], input_text="\n".join(cmds) + "\n")
    print(f"Dev toolchain: installed signed ccl-build.app, tools/ccl-manifest.app, and /toolchain/ into {disk.name}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
