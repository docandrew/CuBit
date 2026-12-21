"""Generate the Reset artwork separately from the registered Power icon."""

from make import HERE, INK, cvif, icon_to_cvif_commands, pushbutton


def reset():
    """Amber switch with a single clockwise restart arrow."""
    i, cap, cubic = pushbutton("reset", ("#FFEB55", "#FF990B"), ("#FF9A13", "#C04704"), "#FFFFCA")
    arc = [cubic(cap(3.875, 9), cap(2.125, 9.5), cap(0, 9.5)),
           cubic(cap(-5.25, 9.5), cap(-9.5, 5.25), cap(-9.5, 0)),
           cubic(cap(-9.5, -5.25), cap(-5.25, -9.5), cap(0, -9.5)),
           cubic(cap(3.75, -9.5), cap(7.125, -7.25), cap(8.75, -3.625))]
    i.bezier_stroke(*cap(5.75, 7.625), arc, INK, 3.625)
    i.poly([cap(2.25, -2.875), cap(12.875, -6.5), cap(10.625, 2.625)], INK, silhouette=False)
    return i


if __name__ == "__main__":
    output = HERE / "cvif" / "alternates"
    output.mkdir(parents=True, exist_ok=True)
    icon = reset()
    data = cvif.encode_single_icon(icon_to_cvif_commands(icon), ink=icon.ink, tintable=False)
    (output / f"{icon.name}.cvif").write_bytes(data)
