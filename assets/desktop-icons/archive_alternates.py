"""Generate the uncompressed TAR artwork separately from the desktop ZIP icon."""

from pathlib import Path

from make import archive, cvif, icon_to_cvif_commands


if __name__ == "__main__":
    output = Path(__file__).resolve().parent / "cvif" / "alternates"
    output.mkdir(parents=True, exist_ok=True)
    icon = archive(zipped=False)
    data = cvif.encode_single_icon(icon_to_cvif_commands(icon), ink=icon.ink, tintable=False)
    (output / f"{icon.name}.cvif").write_bytes(data)
