"""Generate the image tag separately until Clipboard supports image entries."""

from make import HERE, clipboard_tag, cvif, icon_to_cvif_commands, tag_eyelet


def clip_image():
    """Coral tag with a white-bordered landscape print."""
    i, p = clipboard_tag("clip-image", ("#FF9566", "#EE253D"), ("#B12336", "#670F2E"),
                         ("#F4463E", "#B61E34"), "#FFD2A8")
    i.poly([p(3, 3), p(22.75, 3), p(22.75, 19), p(3, 19)], "#FFFFFF", silhouette=False)
    i.poly([p(4.75, 4.75), p(21, 4.75), p(21, 17.25), p(4.75, 17.25)],
           "#0066BD", "#76E6FF", silhouette=False)
    i.circle(*p(8.75, 8.5), 2.375, "#FFF89B", "#FFC527", silhouette=False)
    i.poly([p(7, 17.25), p(16, 8), p(21, 13), p(21, 17.25)],
           "#115387", "#093261", silhouette=False)
    i.poly([p(4.75, 15.25), p(10, 11.75), p(18.25, 17.25), p(4.75, 17.25)],
           "#95F26B", "#08B97B", silhouette=False)
    tag_eyelet(i, p, ("#B52E36", "#79112B"))
    return i


if __name__ == "__main__":
    output = HERE / "cvif" / "alternates"
    output.mkdir(parents=True, exist_ok=True)
    icon = clip_image()
    data = cvif.encode_single_icon(icon_to_cvif_commands(icon), ink=icon.ink, tintable=False)
    (output / f"{icon.name}.cvif").write_bytes(data)
