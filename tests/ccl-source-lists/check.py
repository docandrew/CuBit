#!/usr/bin/env python3
"""A project that lists CCL sources by name must list what they `with`.

Several native programs (devmgr, the setting-codec proof) compile a chosen
subset of userspace/ccl/src through an explicit Source_Files list rather
than the whole directory. When a shared unit such as ccl-setting_kinds.ads
gains a `with` (a new interface unit), every such list must gain that unit
too, or the program fails only at bind time in a full world build (the
User-Agent change in 63b38a425 broke devmgr this way).

The hazard is the shared catalogue units every setting codec depends on
(ccl-setting_kinds.ads and friends), which grow a `with` whenever a typed
setting is added. For every .gpr whose explicit list names one of them,
follow that unit's `with` clauses (transitively, within userspace/ccl/src)
and require each one to be named too. Units a project gets from a `with`ed
project are out of scope; this is about explicit lists only. Exit 1 listing
every gap.
"""
import os
import pathlib
import re
import sys

ROOT = pathlib.Path(__file__).resolve().parents[2]
CUBIT_CCL_SRC = ROOT / "userspace" / "ccl" / "src"
_DEFAULT_SIBLING = ROOT.parent / "ccl" / "src"
CORE_CCL_SRC = pathlib.Path(os.environ.get("CCL_SRC") or str(_DEFAULT_SIBLING))
WITH = re.compile(r"^\s*(?:limited\s+|private\s+)*with\s+([A-Za-z0-9_.,\s]+);", re.M | re.I)
SKIP_PARTS = {"build", "build-graphics-tests", "obj", ".build-workspaces", "node_modules", "target"}
# The shared units whose `with` lists grow with the settings catalogue.
SHARED = {"ccl-setting_kinds.ads", "ccl-setting_codecs.ads"}


def build_unit_index() -> dict[str, pathlib.Path]:
    index: dict[str, pathlib.Path] = {}
    if CORE_CCL_SRC.exists():
        for spec in CORE_CCL_SRC.rglob("*.ads"):
            index[spec.name] = spec
    if CUBIT_CCL_SRC.exists():
        for spec in CUBIT_CCL_SRC.glob("*.ads"):
            index[spec.name] = spec
    return index


UNIT_INDEX = build_unit_index()


def unit_file(unit: str) -> pathlib.Path | None:
    return UNIT_INDEX.get(unit.lower().replace(".", "-") + ".ads")


def ccl_withs(spec: pathlib.Path) -> set[str]:
    text = spec.read_text(errors="replace")
    names = set()
    for group in WITH.findall(text):
        for name in group.split(","):
            name = name.strip()
            if name.lower().startswith("ccl."):
                target = unit_file(name)
                if target is not None:
                    names.add(target.name)
    return names


def closure(start: set[str]) -> set[str]:
    seen, work = set(), list(start)
    while work:
        name = work.pop()
        if name in seen or name not in UNIT_INDEX:
            continue
        seen.add(name)
        work.extend(ccl_withs(UNIT_INDEX[name]))
    return seen


def main() -> int:
    gaps = []
    checked = 0
    for gpr in sorted(ROOT.rglob("*.gpr")):
        if SKIP_PARTS & set(gpr.relative_to(ROOT).parts):
            continue
        listed = set(re.findall(r'"(ccl-[A-Za-z0-9_\-]+\.ads)"', gpr.read_text(errors="replace")))
        listed = {n for n in listed if n in UNIT_INDEX}
        if not listed:
            continue
        roots = listed & SHARED
        if not roots:
            continue
        checked += 1
        missing = sorted(closure(roots) - listed)
        for name in missing:
            gaps.append(f"{gpr.relative_to(ROOT)}: missing {name}")
    for gap in gaps:
        print(f"CCL-SOURCE-LISTS: {gap}")
    print(f"CCL-SOURCE-LISTS: {'FAIL' if gaps else 'PASS'} {checked} projects, {len(gaps)} gaps")
    return 1 if gaps else 0


if __name__ == "__main__":
    sys.exit(main())
