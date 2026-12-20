# CuBit desktop icons

## Official CuBit logo

Use [cubit-logo.svg](cubit-logo.svg) for marketing and [cubit.cvif](cvif/cubit.cvif)
for the desktop. The SVG has a transparent background, scalable geometry and
no external dependencies. Both files come from `cubit_logo()` in [make.py](make.py).
Make any approved changes there so the two versions stay in sync.

The mark has three violet and teal faces, inset bevels and a solid black outline.
Reserve its cube profile for a few apps such as CuSSH and CCL Console. The helper
`cubit_cube_profile(p, r)` returns the six corners and the front junction for
a given projection and half edge length.

## CuBit Isometric

Use `iso_camera()` to project physical objects from three dimensions. Keep
upright edges vertical. Use a distinct silhouette, directional gradients and
high-contrast details that stay legible at the Deskbar's 24 px size. Older
icons may still use the earlier 2:1 projection.

## Regeneration

From the repository root, rebuild the standalone CVIF files, the logo SVG
and the native Ada command tables in
`userspace/lib/ui/cubit-ui-desktop_vector_icons.ads` with

    nix develop -c python3 assets/desktop-icons/make.py

When adding or renaming icons, update the registry in
`tools/generate_desktop_icons.py` and regenerate it with

    nix develop -c python3 tools/generate_desktop_icons.py

See the [CVIF art handoff](../../docs/cvif-icon-art-handoff.md) for packing
and preview instructions.

These are original CuBit artwork under the project's licence.
