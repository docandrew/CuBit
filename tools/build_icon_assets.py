#!/usr/bin/env python3
"""Build the Assets/cubit-icons/<version>/ package (docs/assets.md).

applications.cvif is Desktop's CVIF v1 vector icon pack containing every icon
listed in tools/generate_desktop_icons.py, packed from the standalone editable
CVIF files in the external github.com/cubit-os/cvif repository (CVIF_SRC).
Zero raster PNGs, zero Pillow, zero rsvg-convert.
"""
import argparse
import os
from pathlib import Path
import sys

CVIF_SRC = Path(os.environ.get("CVIF_SRC", ""))
if not CVIF_SRC.is_dir():
    raise SystemExit("CVIF_SRC is unset or missing: run inside nix develop")

sys.path.insert(0, str(CVIF_SRC / "python"))
sys.path.insert(0, str(Path(__file__).resolve().parent))
import cvif  # noqa: E402
import generate_desktop_icons as icons  # noqa: E402


def build_pack_bytes() -> bytes:
    entries = []
    for _, pack_name, _ in icons.ICONS:
        src = icons.cvif_source(pack_name)
        if not src.is_file():
            raise SystemExit(f"missing CVIF icon source: {src} (check CVIF_SRC)")
        rec, tintable = cvif.extract_icon_record_from_single_file(src.read_bytes())
        entries.append((pack_name, rec, 0, tintable))
    return cvif.build_pack(entries)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("output", type=Path, help="package directory, e.g. build/Assets/cubit-icons/9")
    args = parser.parse_args()
    if args.output.name != str(icons.ICON_PACKAGE_VERSION) or args.output.parent.name != icons.ICON_PACKAGE:
        raise SystemExit(f"output must be .../{icons.ICON_PACKAGE}/{icons.ICON_PACKAGE_VERSION}")

    blob = build_pack_bytes()
    args.output.mkdir(parents=True, exist_ok=True)
    target = args.output / icons.ATLAS_FILE
    temporary = target.with_suffix(".cvif.tmp")
    temporary.write_bytes(blob)
    temporary.replace(target)
    print(f"{target}: {len(icons.ICONS)} CVIF v1 vector icons, {len(blob)} bytes")


if __name__ == "__main__":
    main()
