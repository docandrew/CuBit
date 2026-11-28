#!/usr/bin/env python3
"""Static lint guard for UI-049 / UI-052 (tests/ui-keys):
Prevents new raw scancode/modifier constants, raw payload0 hex key checks,
or stale CuBit.UI.Keys / Neon_Keys references from entering UI code.

Files in key_constants_allowlist.txt are legacy sites pending per-app
migration. The ratchet fails both on:
  - any unlisted file with a match (regression), and
  - any listed file with zero remaining matches (must shrink the allowlist).
"""

from __future__ import annotations

import os
import re
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
ALLOWLIST_PATH = Path(__file__).resolve().parent / "key_constants_allowlist.txt"

SCAN_ROOTS = (
    "userspace/lib/ui",
    "userspace/services/desktop",
    "userspace/apps",
    "userspace/ccl",
    "userspace/servo",
)

PATTERNS = (
    (
        "raw scancode constant",
        re.compile(r"\b(?:KEY|SCAN)_[A-Z0-9_]*\s*:\s*constant[^;]*:=\s*16#[0-9A-Fa-f]{1,2}#"),
    ),
    (
        "raw keymod constant",
        re.compile(r"\b(?:KEYMOD_[A-Z0-9_]*|MOD_(?:SHIFT|CTRL|ALT|SUPER|CAPS))\s*:\s*constant\b"),
    ),
    ("raw payload0 hex compare", re.compile(r"\bpayload0\s*(?:=|/=|\bin\b)\s*16#")),
    ("retired key package", re.compile(r"\b(?:CuBit\.UI\.Keys|Neon_Keys)\b")),
)


def strip_ada_comment(line: str) -> str:
    idx = line.find("--")
    return line if idx == -1 else line[:idx]


def scan_files() -> dict[str, list[tuple[int, str, str]]]:
    findings: dict[str, list[tuple[int, str, str]]] = {}
    for rel_root in SCAN_ROOTS:
        base = ROOT / rel_root
        if not base.is_dir():
            continue
        for dirpath, dirnames, filenames in os.walk(base):
            dirnames[:] = [d for d in dirnames if d not in ("build", "obj", ".git")]
            for name in sorted(filenames):
                if not name.endswith((".ads", ".adb")):
                    continue
                path = Path(dirpath) / name
                rel = path.relative_to(ROOT).as_posix()
                try:
                    lines = path.read_text(encoding="utf-8", errors="replace").splitlines()
                except OSError:
                    continue
                for lineno, raw in enumerate(lines, start=1):
                    code = strip_ada_comment(raw)
                    for label, rx in PATTERNS:
                        if rx.search(code):
                            findings.setdefault(rel, []).append((lineno, label, raw.strip()))
                            break
    return findings


def load_allowlist() -> set[str]:
    allowed: set[str] = set()
    if not ALLOWLIST_PATH.is_file():
        return allowed
    for line in ALLOWLIST_PATH.read_text(encoding="utf-8").splitlines():
        entry = line.split("#", 1)[0].strip()
        if entry:
            allowed.add(entry)
    return allowed


def main() -> int:
    findings = scan_files()
    if "--print-allowlist" in sys.argv:
        for rel in sorted(findings):
            print(rel)
        return 0

    allowlist = load_allowlist()
    found_set = set(findings)

    unexpected = sorted(found_set - allowlist)
    stale = sorted(allowlist - found_set)

    if unexpected:
        print("FAIL: raw key/scancode constants or retired key packages in unlisted files:")
        for rel in unexpected:
            for lineno, label, text in findings[rel][:5]:
                print(f"  {rel}:{lineno}: [{label}] {text}")
    if stale:
        print("FAIL: allowlist contains clean files (remove them to tighten the ratchet):")
        for rel in stale:
            print(f"  {rel}")

    if unexpected or stale:
        return 1

    print(
        f"PASS: key-constant lint clean ({len(allowlist)} legacy file(s) remaining on allowlist)"
    )
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
