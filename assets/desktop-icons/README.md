# CuBit desktop icons

Icons for the desktop's Apps menu, its categories, the Apps button and Power,
drawn in CuBit's **Precision Workstation** grammar (BeOS/Haiku/Bluecurve
silhouette clarity refined for Machined Alloy):

- Strict **2:1 CAD isometric projection** (`dx = ±2, dy = ±1`) for physical
  hardware, cubes, and workstations, and **machined front-elevation slabs**
  for documents, gauges, clocks, and panels — eliminating skewed or mixed
  perspectives.
- Consistent **top-left key light** with metallic/anodized directional
  gradients, crisp 1px top specular rims, and a calibrated deep-slate
  silhouette (`#18222C`) that reads cleanly on both Light and Dark Alloy.
- `make.py`: the authoritative vector source. Each icon emits both:
  1. Editable SVGs under `svg/` (pure static geometry: polygons, rounded
     rectangles, circles, polylines, and linear gradients — no scripts,
     filters, text, or embedded rasters), exported to
     `png/<name>-{16,24,32,48,64}.png`.
  2. Native **CVIF (CuBit Vector Icon Format)** Ada command tables in
     `userspace/lib/ui/cubit-ui-desktop_vector_icons.ads`, rasterized at any
     pixel size (including arbitrary HiDPI sizes such as 20px or 28px) by the
     pure-integer, zero-float, script-free SPARK-mode engine in
     `userspace/lib/ui/cubit-ui-vector_icons.ads/.adb`.
- The Apps button shows the CuBit logo (`cubit`): a faceted precision cube
  with violet/indigo and teal alloy faces.

Regenerate the SVGs, PNGs, native CVIF Ada tables, and the desktop atlas
(`userspace/services/desktop/desktop_icons.ads`) from the repository root:

    nix develop -c python3 assets/desktop-icons/make.py
    nix develop -c python3 tools/generate_desktop_icons.py

These are original CuBit artwork under the project's licence.
