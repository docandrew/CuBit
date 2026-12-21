"""Regenerate the standalone CCL lambda mark in CVIF and transparent SVG."""

from pathlib import Path

from make import Icon, cvif, icon_to_cvif_commands


def ccl_logo():
    """A lambda with a diamond cap and facets in the CuBit brand colours."""
    ink = "#000000"
    i = Icon("ccl", ink=ink)
    a, b, c, d = (12.5, 2.5), (20, 6.875), (12.5, 11.25), (5, 6.875)
    e, f, g = (43, 40.625), (35.5, 45), (28, 40.625)
    h, j, k = (5, 40.625), (12.5, 45), (20, 40.625)
    # Left foot and the return facet inside the fork.
    i.poly([h, j, (28, 22.25), (20.5, 17.875)], "#BD90FF", "#6732EF", silhouette=False)
    i.poly([j, k, (30, 26), (28, 22.25)], "#7143D1", "#411099", silhouette=False)
    i.poly([h, (20.5, 17.875), (22, 19), (6.625, 41.625)],
           "#F2D9FF", "#AC83FF", silhouette=False)
    i.line([h, (20.5, 17.875)], ink, 2.5)
    i.line([j, (28, 22.25)], ink, 1.625)
    i.line([h, j, k, (30, 26)], ink, 2.5)
    i.poly([d, c, f, g], "#A874FF", "#5322CF", silhouette=False)
    i.poly([c, b, e, f], "#41FFE5", "#008CAC", silhouette=False)
    i.poly([d, a, b, c], "#DBBAFF", "#8850F8", silhouette=False)
    # Inset light along the same two upper edges as the CuBit cube.
    i.poly([d, a, b, (18, 8), (12.5, 4.875), (7, 8)], "#FFF1FF", "#E3C9FF", silhouette=False)
    i.poly([c, b, (21.25, 8.75), (15.25, 12.25), (37, 44.125), f],
           "#DBFFF7", "#45DCEF", silhouette=False)
    i.line([d, c, b], ink, 1.875)
    i.line([c, f], ink, 1.875)
    i.line([d, a, b, e, f, g, d], ink, 2.5)
    return i


if __name__ == "__main__":
    root = Path(__file__).resolve().parent
    output = root / "cvif" / "alternates"
    output.mkdir(parents=True, exist_ok=True)
    icon = ccl_logo()
    data = cvif.encode_single_icon(icon_to_cvif_commands(icon), ink=icon.ink, tintable=False)
    (output / "ccl.cvif").write_bytes(data)
    (root / "ccl-logo.svg").write_text(icon.svg(size=1024), encoding="utf-8")
