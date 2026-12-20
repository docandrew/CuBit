# Adaptive icon badges

`CuBit.UI.Icon_Badges` draws live values on the canvas after the base icon.
Changing a value leaves the CVIF v1 file, decoded program and cached pixels
untouched. Repaint the background and base when the badge changes, including
the old label area if the item moves or disappears.

```ada
--  Mail is a loaded CuBit.UI.Icons.Icon_Object.
package B renames CuBit.UI.Icon_Badges;
--  In the paint procedure
CuBit.UI.Icons.Draw_Icon
  (C, (X, Y, 24, 24), Mail,
   Badge => (Form => B.Count, Value => Unread, others => <>));
```

At fewer than 48 logical pixels, counts stop at `9+`. Larger icons show up
to `99+`. Set `Limit` to lower the cap. Zero hides the badge. `Position`
chooses a corner or the centre. `Fill` and `Ink` colour the capsule and text.
Use `Symbol` for a printable ASCII mark or `Dot` for activity. If there is
too little space for the text, the overlay falls back to a dot, hidden
below six pixels.

For a `Percentage`, pass a whole `Level` from 0 to 100 or `Known => False`
for an unknown reading. Large icons get an overlay. At compact sizes use
`Compact => Beside` for a right-aligned label in `Side_Ink`, or
`Compact => Omit` when the glyph already conveys the state. Reserve a
rectangle of width `Edge + B.Extra_Width (Item, Edge)` and height `Edge`
for drawing and hit testing. `Draw_Icon` skips a side label that cannot fit.
For a separate atlas or live glyph, draw the base first, then call
`B.Draw (C, (X, Y, Edge, Edge), Item)` with the same space reserved.
Keep the full reading available in the accessible name or tooltip.
