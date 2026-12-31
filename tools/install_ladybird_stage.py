#!/usr/bin/env python3
"""Install a staged cubit-ladybird frontend bundle onto an ext2 desktop disk.

Usage:
  install_ladybird_stage.py STAGE_DIR DISK_IMG [--start-html FILE] [--min-size-gib 2]

Expects STAGE_DIR from cubit-ladybird/scripts/stage-frontend.sh:
  - ladybird-*.app (signed executables)
  - ladybird/      (ICU data, certs, share/Lagom, fonts)
"""
from __future__ import annotations

import argparse
import os
import subprocess
import sys
from pathlib import Path


def run(cmd: list[str], *, input_text: str | None = None, check: bool = True) -> subprocess.CompletedProcess[str]:
    result = subprocess.run(cmd, input=input_text, text=True, capture_output=True)
    if check and result.returncode != 0:
        sys.stderr.write(f"install_ladybird_stage: {' '.join(cmd)} failed (exit {result.returncode})\n")
        if result.stdout:
            sys.stderr.write(result.stdout)
        if result.stderr:
            sys.stderr.write(result.stderr)
        raise SystemExit(result.returncode)
    return result


def main() -> int:
    parser = argparse.ArgumentParser(description="Install staged Ladybird bundle onto an ext2 disk image.")
    parser.add_argument("stage", type=Path, help="Stage directory produced by cubit-ladybird/scripts/stage-frontend.sh")
    parser.add_argument("disk", type=Path, help="Target ext2 disk image")
    parser.add_argument("--start-html", type=Path, default=None, help="Optional start.html for /ladybird-profile/start.html")
    parser.add_argument("--min-size-gib", type=int, default=3, help="Minimum ext2 disk image size in GiB (default: 3)")
    parser.add_argument("--min-size-mib", type=int, default=None, help="Minimum ext2 disk image size in MiB (overrides --min-size-gib)")
    parser.add_argument("--data-only", action="store_true",
                        help="Install only /ladybird/ and /ladybird-profile/ (skip ladybird-*.app, e.g. for optical live RAM roots)")
    args = parser.parse_args()

    stage = args.stage.resolve()
    disk = args.disk.resolve()

    if not stage.is_dir() or not (stage / "ladybird").is_dir() or (
        not args.data_only and not (stage / "ladybird-browser.app").is_file()
    ):
        sys.stderr.write(
            f"install_ladybird_stage: '{stage}' does not look like a cubit-ladybird stage "
            f"(missing ladybird-browser.app or ladybird/; run cubit-ladybird/scripts/stage-frontend.sh)\n"
        )
        return 2

    test_only_apps = {
        "ladybird-cubit-browser-smoke.app",
        "ladybird-sandbox-check.app",
        "ladybird-webcontent-network.app",
    }
    apps: list[Path] = []
    if not args.data_only:
        apps = sorted(
            p for p in stage.iterdir()
            if p.is_file()
            and p.name.startswith("ladybird-")
            and p.name.endswith(".app")
            and p.name not in test_only_apps
        )
        if not apps:
            sys.stderr.write(f"install_ladybird_stage: no ladybird-*.app files found in '{stage}'\n")
            return 2

    if args.min_size_mib is not None:
        min_bytes = args.min_size_mib * 1024 * 1024
    else:
        min_bytes = args.min_size_gib * 1024 * 1024 * 1024
    if disk.stat().st_size < min_bytes:
        os.truncate(disk, min_bytes)
        # e2fsck returns 0 (clean) or 1 (corrected minor issues); >=4 is fatal.
        fsck = run(["e2fsck", "-fy", str(disk)], check=False)
        if fsck.returncode not in (0, 1):
            sys.stderr.write(fsck.stdout + fsck.stderr)
            return fsck.returncode
        run(["resize2fs", str(disk)])

    # Remove any prior top-level .app copies before writing fresh ones so re-runs stay clean.
    cmds: list[str] = []
    for app in apps:
        cmds.append(f"rm {app.name}")
        cmds.append(f"write {app} {app.name}")

    ladybird_root = stage / "ladybird"
    for root, dirs, files in os.walk(ladybird_root):
        dirs.sort()
        files.sort()
        rel_dir = Path(root).relative_to(stage).as_posix()
        cmds.append(f"mkdir {rel_dir}")
        for name in files:
            src = Path(root) / name
            dst = f"{rel_dir}/{name}"
            cmds.append(f"rm {dst}")
            cmds.append(f"write {src} {dst}")

    cmds.append("mkdir ladybird-profile")
    cmds.append("mkdir ladybird-profile/cache")
    if args.start_html is not None and args.start_html.is_file():
        cmds.append("rm ladybird-profile/start.html")
        cmds.append(f"write {args.start_html.resolve()} ladybird-profile/start.html")
    # Pin font directory mtimes to match stage-time pre-built fontconfig caches
    # (FONTCONFIG_CACHE_MTIME=1700000000 in cubit-ladybird/scripts/package-lib.sh).
    cmds.append("set_inode_field ladybird/fonts mtime @1700000000")
    if (ladybird_root / "share" / "Lagom" / "fonts").is_dir():
        cmds.append("set_inode_field ladybird/share/Lagom/fonts mtime @1700000000")

    run(["debugfs", "-w", str(disk)], input_text="\n".join(cmds) + "\n")
    print(f"Ladybird stage: installed {len(apps)} apps and /ladybird/ from {stage} into {disk.name}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
