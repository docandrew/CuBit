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

## CCL Workbench

The native and Linux Workbench share one live icon beside Output. In Lisp
mode, press F5 to run [this example](../../tests/ccl-badges/mail.ccl).
You can also evaluate the calls one at a time in the REPL.

```lisp
(let ((ok (ui.icon "mail")))
  (let ((big (ui.icon-size 64)))
    (ui.badge-count 42)))
```

Use `(ui.badge-count 43)` to update just the value. Switching to
`(ui.icon-size 24)` changes the displayed count to `9+`. The full value
is retained, so returning to 64 pixels shows `43` again. Workbench caches
the base icon and repaints the slot when the badge changes.

| Call | Effect |
| --- | --- |
| `(ui.icon "mail")` | Select a [desktop icon](cvif/) or [status symbol](../symbols/README.md) by exact filename stem, without the extension. Selecting a different icon resets size, badge and style. |
| `(ui.icon-size 24)` | Choose 16–64 logical pixels. The default is 24. |
| `(ui.badge-count 42)` | Show a nonnegative count through 2,147,483,647. Zero hides it. |
| `(ui.badge-limit 5)` | Set the count cap from 1 to 99. The default is 99, capped at 9 below 48 pixels. |
| `(ui.badge-percent 73)` | Show a whole percentage from 0 to 100. |
| `(ui.badge-unknown)` | Show an unknown percentage as `--%`. |
| `(ui.badge-compact "beside")` | Below 48 pixels, show the percentage beside the icon (default) or use `"omit"` to hide it. |
| `(ui.badge-dot)` | Show activity without text. |
| `(ui.badge-symbol "!")` | Show one ASCII character from `!` through `~`. |
| `(ui.badge-position "top-right")` | Choose `top-right` (default), `top-left`, `bottom-right`, `bottom-left` or `center`. |
| `(ui.badge-fill 255)`, `(ui.badge-ink 16777215)`, `(ui.badge-side-ink 0)` | Set the background, overlay text and side text respectively. Use packed RGB integers from 0 to 16777215. Side text follows the theme until overridden. |
| `(ui.badge-clear)` | Remove the badge and retain the icon and its styling. |
| `(ui.icon-clear)` | Remove the slot and reset all settings. |

All calls use the `ui` 1.5 control grant and return a Boolean. Select an
icon before setting its size or badge. An unknown name, out-of-range value
or missing selection returns `false` and preserves the previous display.
Type errors and missing grants are rejected before calling the renderer.
The slot persists across runs and REPL submissions in this window. It
requires no filesystem access and controls only Workbench's own icon slot.
