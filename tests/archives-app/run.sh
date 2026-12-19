#!/usr/bin/env bash
# Hosted tests for Archive Manager (archives.app, APP-010.8).
set -euo pipefail
here="$(cd "$(dirname "$0")" && pwd)"
root="$(cd "$here/../.." && pwd)"
shots="${ARCHIVES_SCREENSHOTS:-$here/build/screenshots}"
mkdir -p "$here/build/source" "$shots"

for unit in cubit.ads cubit-locale.ads cubit-locale.adb; do
  cmp -s "$root/userspace/runtime/gnat/$unit" "$here/build/source/$unit" ||
    cp "$root/userspace/runtime/gnat/$unit" "$here/build/source/"
done

# Generate real Python DEFLATE .zip and .tar.gz interop fixtures (including hostile ../evil.txt)
python3 - "$here/build" <<'PY'
import io, os, sys, tarfile, zipfile
out = sys.argv[1]

with zipfile.ZipFile(os.path.join(out, "py_deflate.zip"), "w", compression=zipfile.ZIP_DEFLATED) as zf:
    zf.writestr("hello/greeting.txt", "Hello from Python DEFLATE ZIP! " * 12)
    zf.writestr("hello/meta.ccl", "(Archive ok => true)\n")
    zf.writestr("../evil.txt", "hostile zip-slip payload\n")

with tarfile.open(os.path.join(out, "py_deflate.tar.gz"), "w:gz", format=tarfile.USTAR_FORMAT) as tf:
    data = b"Hello from Python TAR.GZ via SPARK Inflate_Streams!\n" * 6
    ti = tarfile.TarInfo("pkg/notes.txt")
    ti.size = len(data)
    tf.addfile(ti, io.BytesIO(data))
    data2 = b"config = alloy\n"
    ti2 = tarfile.TarInfo("pkg/config.ini")
    ti2.size = len(data2)
    tf.addfile(ti2, io.BytesIO(data2))
PY

make -C "$root/userspace/rust" fonts-host >/dev/null
(cd "$root/kernel" && alr exec -- gprbuild -p -q -j8 -P "$here/archives_tests.gpr")

rm -f "$here"/build/*.ppm
cd "$here"
build/archives_tests "$@"

# Independently verify Ada-generated .zip and .tar.gz using Python's zipfile & tarfile!
python3 - "$here/build" <<'PY'
import os, sys, tarfile, zipfile
out = sys.argv[1]

with zipfile.ZipFile(os.path.join(out, "ada_out.zip"), "r") as zf:
    assert zf.testzip() is None, "Ada ZIP CRC check failed!"
    names = zf.namelist()
    assert "cubit-release/src/main.adb" in names, names
    assert b"CuBit.Archive.Verify_All" in zf.read("cubit-release/src/main.adb")
print("  [PASS] Python zipfile independently verified Ada-written ZIP + CRC-32")

with tarfile.open(os.path.join(out, "ada_out.tar.gz"), "r:gz") as tf:
    names = tf.getnames()
    assert "cubit-release/src/main.adb" in names, names
    body = tf.extractfile("cubit-release/src/main.adb").read()
    assert b"CuBit.Archive.Verify_All" in body
print("  [PASS] Python tarfile independently verified Ada-written TAR.GZ")
PY

for f in "$here"/build/*.ppm; do
  python3 -c "import sys; from PIL import Image; Image.open(sys.argv[1]).save(sys.argv[2])" \
    "$f" "$shots/$(basename "${f%.ppm}").png"
  echo "screenshot: $shots/$(basename "${f%.ppm}").png"
done
