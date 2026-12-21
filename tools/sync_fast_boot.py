#!/usr/bin/env python3
"""Keep staged boot images (initrd.img and cubit_boot.img) in sync with
already-staged binaries without triggering compiler builds.

Used by fast desktop launchers (`run-desktop-fast`, `run-desktop-inspect`,
`run-desktop-fast-aarch64`) so rebuilding a single stage-1 service (such as
`procmgr.svc`, `filesystem.svc`, `xhci.drv`) or the kernel can NEVER silently
boot a stale `cubit_boot.img` or `initrd.img`.
"""

from __future__ import annotations

import argparse
import hashlib
import json
import os
import shutil
import subprocess
import sys
import tempfile
from pathlib import Path


def sha256_file(path: Path) -> str:
    h = hashlib.sha256()
    with path.open("rb") as f:
        while True:
            chunk = f.read(1024 * 1024)
            if not chunk:
                break
            h.update(chunk)
    return h.hexdigest()


def parse_depfile(depfile: Path) -> list[str]:
    """Parse prerequisite paths from the first rule in a Makefile .d depfile."""
    if not depfile.is_file():
        return []
    text = depfile.read_text(encoding="utf-8", errors="replace")
    # Join backslash-newline continuations.
    text = text.replace("\\\n", " ")
    for line in text.splitlines():
        line = line.strip()
        if not line or line.startswith("#") or ":" not in line:
            continue
        _, rhs = line.split(":", 1)
        deps = [tok.strip() for tok in rhs.split() if tok.strip()]
        if deps:
            return deps
    return []


def diff_digests(old: dict[str, str], new: dict[str, str]) -> list[str]:
    changed: list[str] = []
    for k, v in new.items():
        if old.get(k) != v:
            changed.append(k)
    for k in old:
        if k not in new:
            changed.append(f"removed:{k}")
    return changed


def load_stamp(path: Path) -> dict:
    if not path.is_file():
        return {}
    try:
        data = json.loads(path.read_text(encoding="utf-8"))
        return data if isinstance(data, dict) else {}
    except (OSError, json.JSONDecodeError):
        return {}


def save_stamp(path: Path, data: dict) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    tmp = path.with_suffix(path.suffix + ".tmp")
    tmp.write_text(json.dumps(data, indent=2, sort_keys=True) + "\n", encoding="utf-8")
    os.replace(tmp, path)


def file_stat_sig(path: Path) -> dict[str, int]:
    st = path.stat()
    return {"size": st.st_size, "mtime_ns": st.st_mtime_ns}


def stage_kernel_if_changed(src: Path | None, staged: Path) -> bool:
    if src is None or not src.is_file():
        return False
    if staged.is_file() and sha256_file(src) == sha256_file(staged):
        return False
    staged.parent.mkdir(parents=True, exist_ok=True)
    tmp = staged.with_suffix(staged.suffix + ".tmp")
    shutil.copy2(src, tmp)
    os.replace(tmp, staged)
    print(f"sync-fast-boot: staged {src} -> {staged}", flush=True)
    return True


def sync_initrd(
    *,
    initrd: Path,
    depfile: Path,
    stamp_path: Path,
    plan: Path,
    realizer: Path,
    signing_ca: Path,
    sign_tool: Path,
    debug_dir: Path,
    extra_inputs: list[Path],
    realize_cmd_prefix: list[str],
) -> bool:
    deps = parse_depfile(depfile)
    input_paths: list[Path] = []
    seen: set[str] = set()
    for p_str in deps + [str(plan)] + [str(p) for p in extra_inputs]:
        if p_str not in seen:
            seen.add(p_str)
            input_paths.append(Path(p_str))

    missing = [str(p) for p in input_paths if not p.is_file()]
    old_stamp = load_stamp(stamp_path)
    old_inputs = old_stamp.get("inputs", {}) if isinstance(old_stamp.get("inputs"), dict) else {}

    need_repack = False
    reasons: list[str] = []
    if not initrd.is_file():
        need_repack = True
        reasons.append(f"missing {initrd}")
    elif not deps:
        need_repack = True
        reasons.append(f"missing depfile {depfile}")
    elif missing:
        need_repack = True
        reasons.extend(f"missing:{m}" for m in missing)
    else:
        cur_inputs = {str(p): sha256_file(p) for p in input_paths}
        changed = diff_digests(old_inputs, cur_inputs)
        if changed:
            need_repack = True
            reasons.extend(changed)
        elif old_stamp.get("output_stat") != file_stat_sig(initrd):
            # Output file changed externally (e.g. rewritten by another target);
            # verify its recorded hash before deciding whether to repack.
            if old_stamp.get("output_sha256") != sha256_file(initrd):
                need_repack = True
                reasons.append(f"output changed:{initrd}")

    if not need_repack:
        return False

    summary = ", ".join(reasons[:4]) + (f" (+{len(reasons) - 4} more)" if len(reasons) > 4 else "")
    print(f"sync-fast-boot: repacking {initrd} ({summary})", flush=True)
    cmd = realize_cmd_prefix + [
        sys.executable,
        str(realizer),
        str(plan),
        "--import",
        f"cubit-signing-ca={signing_ca}",
        "--sign-tool",
        str(sign_tool),
        "--debug-dir",
        str(debug_dir),
        "--output",
        str(initrd),
        "--depfile",
        str(depfile),
    ]
    subprocess.run(cmd, check=True)

    # Re-read depfile after realize.py updates it and record exact input digests.
    new_deps = parse_depfile(depfile)
    final_paths: list[Path] = []
    seen_final: set[str] = set()
    for p_str in new_deps + [str(plan)] + [str(p) for p in extra_inputs]:
        if p_str not in seen_final and Path(p_str).is_file():
            seen_final.add(p_str)
            final_paths.append(Path(p_str))

    save_stamp(
        stamp_path,
        {
            "inputs": {str(p): sha256_file(p) for p in final_paths},
            "output_stat": file_stat_sig(initrd),
            "output_sha256": sha256_file(initrd),
        },
    )
    return True


def sync_boot_img(
    *,
    boot_img: Path,
    stamp_path: Path,
    makefile_stamp: Path | None,
    make_esp: Path,
    efi: Path,
    kernel_staged: Path,
    initrd: Path,
    arch: str,
    video_mode: str | None,
) -> bool:
    for req in (efi, kernel_staged, initrd):
        if not req.is_file():
            raise FileNotFoundError(f"sync-fast-boot: required boot input missing: {req}")

    cur_inputs = {
        str(efi): sha256_file(efi),
        str(kernel_staged): sha256_file(kernel_staged),
        str(initrd): sha256_file(initrd),
    }
    old_stamp = load_stamp(stamp_path)
    old_inputs = old_stamp.get("inputs", {}) if isinstance(old_stamp.get("inputs"), dict) else {}

    need_repack = False
    reasons: list[str] = []
    if not boot_img.is_file():
        need_repack = True
        reasons.append(f"missing {boot_img}")
    else:
        changed = diff_digests(old_inputs, cur_inputs)
        if changed:
            need_repack = True
            reasons.extend(changed)
        elif old_stamp.get("output_stat") != file_stat_sig(boot_img):
            # Boot image was recreated outside sync_fast_boot (e.g. `make run-desktop`);
            # if Makefile's boot-img.stamp matches our current inputs, adopt it without
            # repacking; otherwise repack so it cannot be stale.
            expected_combined = hashlib.sha256()
            for p in (efi, kernel_staged, initrd):
                expected_combined.update(p.read_bytes())
            expected_hex = expected_combined.hexdigest() + "\n"
            if (
                makefile_stamp is not None
                and makefile_stamp.is_file()
                and makefile_stamp.read_text(encoding="utf-8", errors="replace") == expected_hex
            ):
                save_stamp(
                    stamp_path,
                    {
                        "inputs": cur_inputs,
                        "output_stat": file_stat_sig(boot_img),
                    },
                )
                return False
            need_repack = True
            reasons.append(f"unverified {boot_img}")

    if not need_repack:
        return False

    summary = ", ".join(reasons[:4])
    print(f"sync-fast-boot: repacking {boot_img} ({summary})", flush=True)
    cmd = [
        sys.executable,
        str(make_esp),
        "--arch",
        arch,
        "--efi",
        str(efi),
        "--kernel",
        str(kernel_staged),
        "--initrd",
        str(initrd),
        "--output",
        str(boot_img),
    ]
    if video_mode:
        cmd.extend(["--video-mode", video_mode])
    subprocess.run(cmd, check=True)

    if makefile_stamp is not None:
        combined = hashlib.sha256()
        for p in (efi, kernel_staged, initrd):
            combined.update(p.read_bytes())
        makefile_stamp.parent.mkdir(parents=True, exist_ok=True)
        makefile_stamp.write_text(combined.hexdigest() + "\n", encoding="utf-8")

    save_stamp(
        stamp_path,
        {
            "inputs": cur_inputs,
            "output_stat": file_stat_sig(boot_img),
        },
    )
    return True


def run_self_test() -> int:
    with tempfile.TemporaryDirectory(prefix="sync-fast-boot-test-") as td:
        root = Path(td)
        efi = root / "BOOTX64.EFI"
        k_src = root / "cubit_kernel"
        k_staged = root / "isodir" / "boot" / "cubit_kernel"
        svc = root / "isodir" / "boot" / "procmgr.svc"
        plan = root / "development-initrd.ccl"
        initrd = root / "isodir" / "boot" / "initrd.img"
        depfile = root / "build" / "initrd.img.d"
        initrd_stamp = root / "build" / "initrd-fast.sha256"
        boot_img = root / "cubit_boot.img"
        boot_stamp = root / "build" / "boot-img-fast.sha256"
        mk_stamp = root / "build" / "boot-img.stamp"
        fake_realizer = root / "realize.py"
        fake_esp = root / "make_cubit_esp.py"
        ca = root / "ca.der"
        sign_tool = root / "ccl-sign"

        svc.parent.mkdir(parents=True, exist_ok=True)
        depfile.parent.mkdir(parents=True, exist_ok=True)
        efi.write_bytes(b"EFI-v1")
        k_src.write_bytes(b"KERNEL-v1")
        svc.write_bytes(b"PROCMGR-v1")
        plan.write_text("(image)\n", encoding="utf-8")
        ca.write_bytes(b"CA")
        sign_tool.write_bytes(b"SIGN")

        fake_realizer.write_text(
            "import argparse, pathlib\n"
            "ap = argparse.ArgumentParser()\n"
            "ap.add_argument('plan')\n"
            "ap.add_argument('--import', dest='imp')\n"
            "ap.add_argument('--sign-tool')\n"
            "ap.add_argument('--debug-dir')\n"
            "ap.add_argument('--output')\n"
            "ap.add_argument('--depfile')\n"
            "a = ap.parse_args()\n"
            f"svc = pathlib.Path({str(svc)!r})\n"
            "out = pathlib.Path(a.output)\n"
            "out.write_bytes(b'INITRD:' + svc.read_bytes())\n"
            "pathlib.Path(a.depfile).write_text(f'{a.output}: {svc} {a.plan}\\n')\n",
            encoding="utf-8",
        )
        fake_esp.write_text(
            "import argparse, pathlib\n"
            "ap = argparse.ArgumentParser()\n"
            "ap.add_argument('--arch')\n"
            "ap.add_argument('--efi')\n"
            "ap.add_argument('--kernel')\n"
            "ap.add_argument('--initrd')\n"
            "ap.add_argument('--video-mode', default=None)\n"
            "ap.add_argument('--output')\n"
            "a = ap.parse_args()\n"
            "data = b'|'.join(pathlib.Path(p).read_bytes() for p in (a.efi, a.kernel, a.initrd))\n"
            "pathlib.Path(a.output).write_bytes(data)\n",
            encoding="utf-8",
        )

        # 1. Cold build: stages kernel, packs initrd, packs boot_img.
        assert stage_kernel_if_changed(k_src, k_staged)
        assert sync_initrd(
            initrd=initrd, depfile=depfile, stamp_path=initrd_stamp, plan=plan,
            realizer=fake_realizer, signing_ca=ca, sign_tool=sign_tool,
            debug_dir=root / "debug", extra_inputs=[], realize_cmd_prefix=[],
        )
        assert sync_boot_img(
            boot_img=boot_img, stamp_path=boot_stamp, makefile_stamp=mk_stamp,
            make_esp=fake_esp, efi=efi, kernel_staged=k_staged, initrd=initrd,
            arch="x86_64", video_mode="1024x768",
        )
        assert b"PROCMGR-v1" in boot_img.read_bytes()

        # 2. Second run with no changes: strict no-op.
        assert not stage_kernel_if_changed(k_src, k_staged)
        assert not sync_initrd(
            initrd=initrd, depfile=depfile, stamp_path=initrd_stamp, plan=plan,
            realizer=fake_realizer, signing_ca=ca, sign_tool=sign_tool,
            debug_dir=root / "debug", extra_inputs=[], realize_cmd_prefix=[],
        )
        assert not sync_boot_img(
            boot_img=boot_img, stamp_path=boot_stamp, makefile_stamp=mk_stamp,
            make_esp=fake_esp, efi=efi, kernel_staged=k_staged, initrd=initrd,
            arch="x86_64", video_mode="1024x768",
        )

        # 3. Updating procmgr.svc forces BOTH initrd and boot_img to repack!
        svc.write_bytes(b"PROCMGR-v2")
        assert sync_initrd(
            initrd=initrd, depfile=depfile, stamp_path=initrd_stamp, plan=plan,
            realizer=fake_realizer, signing_ca=ca, sign_tool=sign_tool,
            debug_dir=root / "debug", extra_inputs=[], realize_cmd_prefix=[],
        )
        assert sync_boot_img(
            boot_img=boot_img, stamp_path=boot_stamp, makefile_stamp=mk_stamp,
            make_esp=fake_esp, efi=efi, kernel_staged=k_staged, initrd=initrd,
            arch="x86_64", video_mode="1024x768",
        )
        assert b"PROCMGR-v2" in boot_img.read_bytes()

        # 4. Updating cubit_kernel repacks boot_img WITHOUT repacking initrd!
        k_src.write_bytes(b"KERNEL-v2")
        assert stage_kernel_if_changed(k_src, k_staged)
        assert not sync_initrd(
            initrd=initrd, depfile=depfile, stamp_path=initrd_stamp, plan=plan,
            realizer=fake_realizer, signing_ca=ca, sign_tool=sign_tool,
            debug_dir=root / "debug", extra_inputs=[], realize_cmd_prefix=[],
        )
        assert sync_boot_img(
            boot_img=boot_img, stamp_path=boot_stamp, makefile_stamp=mk_stamp,
            make_esp=fake_esp, efi=efi, kernel_staged=k_staged, initrd=initrd,
            arch="x86_64", video_mode="1024x768",
        )
        assert b"KERNEL-v2" in boot_img.read_bytes()

    print("sync_fast_boot: self-test PASS")
    return 0


def main() -> int:
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--self-test", action="store_true")
    ap.add_argument("--arch", default="x86_64")
    ap.add_argument("--efi", type=Path)
    ap.add_argument("--kernel-src", type=Path)
    ap.add_argument("--kernel-staged", type=Path)
    ap.add_argument("--initrd", type=Path)
    ap.add_argument("--initrd-depfile", type=Path)
    ap.add_argument("--initrd-stamp", type=Path)
    ap.add_argument("--initrd-plan", type=Path)
    ap.add_argument("--realizer", type=Path)
    ap.add_argument("--signing-ca", type=Path)
    ap.add_argument("--sign-tool", type=Path)
    ap.add_argument("--debug-dir", type=Path)
    ap.add_argument("--boot-img", type=Path)
    ap.add_argument("--boot-stamp", type=Path)
    ap.add_argument("--makefile-boot-stamp", type=Path, default=None)
    ap.add_argument("--make-esp", type=Path)
    ap.add_argument("--video-mode", default=None)
    ap.add_argument("--extra-input", type=Path, action="append", default=[])
    ap.add_argument("--alr-exec", action="store_true")
    args = ap.parse_args()

    if args.self_test:
        return run_self_test()

    stage_kernel_if_changed(args.kernel_src, args.kernel_staged)
    prefix = ["alr", "exec", "--"] if args.alr_exec else []
    sync_initrd(
        initrd=args.initrd,
        depfile=args.initrd_depfile,
        stamp_path=args.initrd_stamp,
        plan=args.initrd_plan,
        realizer=args.realizer,
        signing_ca=args.signing_ca,
        sign_tool=args.sign_tool,
        debug_dir=args.debug_dir,
        extra_inputs=args.extra_input,
        realize_cmd_prefix=prefix,
    )
    sync_boot_img(
        boot_img=args.boot_img,
        stamp_path=args.boot_stamp,
        makefile_stamp=args.makefile_boot_stamp,
        make_esp=args.make_esp,
        efi=args.efi,
        kernel_staged=args.kernel_staged,
        initrd=args.initrd,
        arch=args.arch,
        video_mode=args.video_mode,
    )
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
