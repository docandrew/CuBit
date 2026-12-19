#!/usr/bin/env bash
# Hosted tests for Document & PDF Viewer (docs.app, APP-010.13).
set -euo pipefail
here="$(cd "$(dirname "$0")" && pwd)"
root="$(cd "$here/../.." && pwd)"
shots="${DOCS_SCREENSHOTS:-$here/build/screenshots}"
mkdir -p "$here/build/source" "$shots"

for unit in cubit.ads cubit-locale.ads cubit-locale.adb; do
  cmp -s "$root/userspace/runtime/gnat/$unit" "$here/build/source/$unit" ||
    cp "$root/userspace/runtime/gnat/$unit" "$here/build/source/"
done

# Generate independent Python zlib-compressed PDF 1.7 + Python DEFLATE EPUB 3 (with zip-slip test)
python3 - "$here/build" <<'PY'
import os, sys, zipfile, zlib
out = sys.argv[1]

# 1. Real zlib-compressed (/FlateDecode) 2-page PDF
s1 = zlib.compress(b"BT /F1 16 Tf (1. Independent Python PDF) Tj /F1 11 Tf (Compressed with Python zlib and decoded by SPARK Inflate_Streams.) Tj ET")
s2 = zlib.compress(b"BT /F1 16 Tf (2. Page Two) Tj /F1 11 Tf (Second page verified cleanly.) Tj ET")
pdf = (
    b"%PDF-1.7\n"
    b"1 0 obj\n<< /Type /Catalog /Pages 2 0 R /Info 3 0 R >>\nendobj\n"
    b"2 0 obj\n<< /Type /Pages /Count 2 /Kids [4 0 R 5 0 R] >>\nendobj\n"
    b"3 0 obj\n<< /Title (Python Zlib PDF Test) /Author (Python Interop) >>\nendobj\n"
    b"4 0 obj\n<< /Type /Page /Parent 2 0 R /Contents 6 0 R >>\nendobj\n"
    b"5 0 obj\n<< /Type /Page /Parent 2 0 R /Contents 7 0 R >>\nendobj\n"
    + f"6 0 obj\n<< /Filter /FlateDecode /Length {len(s1)} >>\nstream\n".encode() + s1 + b"\nendstream\nendobj\n"
    + f"7 0 obj\n<< /Filter /FlateDecode /Length {len(s2)} >>\nstream\n".encode() + s2 + b"\nendstream\nendobj\n"
    + b"trailer\n<< /Root 1 0 R /Info 3 0 R >>\n%%EOF\n"
)
with open(os.path.join(out, "py_flate.pdf"), "wb") as f:
    f.write(pdf)

# 2. Real EPUB 3 ZIP with DEFLATE chapters + hostile ../evil.xhtml zip-slip entry
with zipfile.ZipFile(os.path.join(out, "py_book.epub"), "w", compression=zipfile.ZIP_DEFLATED) as zf:
    zf.writestr("OEBPS/content.opf", "<package><metadata><dc:title>CuBit Field Guide</dc:title><dc:creator>Doc</dc:creator></metadata></package>")
    zf.writestr("OEBPS/ch1.xhtml", "<html><body><h1>Chapter 1: Field Guide</h1><p>Safe EPUB extraction over CuBit.Archive.</p></body></html>")
    zf.writestr("OEBPS/ch2.xhtml", "<html><body><h1>Chapter 2: Next Steps</h1><p>Ready for Stage 2 SPARK PAdES signing.</p></body></html>")
    zf.writestr("../evil.xhtml", "<html><body><p>hostile payload must be blocked</p></body></html>")
PY

make -C "$root/userspace/rust" fonts-host >/dev/null
(cd "$root/kernel" && alr exec -- gprbuild -p -q -j8 -P "$here/docs_tests.gpr")

rm -f "$here"/build/*.ppm
cd "$here"
build/docs_tests "$@"

for f in "$here"/build/*.ppm; do
  python3 -c "import sys; from PIL import Image; Image.open(sys.argv[1]).save(sys.argv[2])" \
    "$f" "$shots/$(basename "${f%.ppm}").png"
  echo "screenshot: $shots/$(basename "${f%.ppm}").png"
done
