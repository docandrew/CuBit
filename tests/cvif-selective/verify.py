"""Inspect the linked result independently of the test application's assertions."""
import os
from pathlib import Path
import subprocess
import sys
import tempfile

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "tools"))
from select_stock_icons import records, generate

root = Path("build")
full = (Path(os.environ["CVIF_SRC"]) / "icons/packs/stock.cvif").read_bytes()
stock = {row[0]: row for row in records(full).values()}
play = {"media-" + op for op in ("prev", "next", "play", "pause", "stop", "record")}
files = {"sheet-" + suffix for suffix in
    ("audio", "code", "grid", "lines", "md", "path", "photo", "play", "term", "zip")}

for mode, app, names in [("full", "playback", set(stock)),
                         ("full", "file_preview", set(stock)),
                         ("playback", "playback", play),
                         ("file_preview", "file_preview", files),
                         ("extra", "playback", play | {"sweep"})]:
    binary = root / mode / app
    data = binary.read_bytes()
    pack = (root / mode / "art/stock.cvif").read_bytes()
    items = {row[0]: row for row in records(pack).values()}
    assert items == {name: stock[name] for name in names}
    assert data.count(pack) == 1
    if mode != "full":
        assert full not in data
        assert stock["thesaurus"][1] not in data
        assert binary.stat().st_size < (root / "full" / app).stat().st_size
    resource = [line.split() for line in subprocess.check_output(
        ["nm", "-S", binary], text=True).splitlines()
        if line.endswith(" cubit__ui__symbols__resource")]
    assert len(resource) == 1 and resource[0][2] == "R"
    assert int(resource[0][1], 16) == len(pack)
    print(f"{mode}/{app}: {len(items)} icons, {len(pack):,} read-only bytes, "
          f"{len(data):,} bytes in ELF")

with tempfile.TemporaryDirectory() as tmp:
    folder = Path(tmp)
    bad = folder / "bad.adb"
    bad.write_text("not a binder")
    for binder, extra in [(bad, []), (root / "full/obj/b__playback.adb", ["no-such-name"])]:
        try:
            generate(folder / "unexpected", binder, extra)
        except ValueError:
            pass
        else:
            raise AssertionError("bad selection accepted")
        assert not (folder / "unexpected").exists()
print("PASS same pixels, stable decode count, dynamic lookup, private read-only packs")
