# CuBit desktop icons

## Official CuBit logo

Use [cubit-logo.svg](cubit-logo.svg) for marketing and `icons/cvif/desktop/cubit.cvif`
from [github.com/cubit-os/cvif](https://github.com/cubit-os/cvif) for the desktop.
The CVIF icon sources, generators, and packs now live in `github.com/cubit-os/cvif`
(pinned in `flake.nix` / `flake.lock` and `build-catalog.ccl`).

## Regeneration

To add or rename icons in Desktop's launch list after updating the pinned `cvif`
revision, update the registry in `tools/generate_desktop_icons.py` and run:

    nix develop -c python3 tools/generate_desktop_icons.py

Desktop's `applications.cvif` pack is assembled from `$CVIF_SRC/icons/cvif/desktop/`
by `tools/build_icon_assets.py`.

These are original CuBit artwork under the project's licence.
