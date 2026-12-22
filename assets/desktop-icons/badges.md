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

## Ribbons

A ribbon labels the base icon while the independent adaptive badge shows
live status. Supply one to four printable ASCII characters with at least one
non-space character. The caller picks the text, including case. The toolkit
does no path or extension parsing. `Icon_Ribbons.Valid` checks the label.
`Make` returns `No_Ribbon` for invalid input. Draw the base, then the ribbon,
then the badge. Choose opposite edges to avoid covering the label.

```ada
CuBit.UI.Icon_Catalogs.Draw
  (Ctx, C, Bounds, CuBit.UI.Stock_Icons.Sheet_Code,
   Ribbon => CuBit.UI.Icon_Ribbons.Make ("ADB", 16#3174D9#));
```

In Workbench, evaluate these calls in sequence.

```lisp
(ui.icon "sheet-code")
(ui.icon-size 48)
(ui.ribbon "ADB")
(ui.ribbon-fill 3241177)
(ui.ribbon-position "bottom")
```

Use `"top"`, `"middle"` or `"bottom"` for placement. The fill is a 24-bit
RGB integer. Invalid arguments leave the current display unchanged.
`(ui.ribbon-clear)` removes just the ribbon. `(ui.badge-clear)` removes just
the adaptive badge.

## Selection effects

`CuBit.UI.Icon_Effects` draws an outline, aura or shadow under the base
silhouette. The ribbon and notification badge are independent overlays.
A change to either overlay leaves the silhouette alone.

```ada
package FX renames CuBit.UI.Icon_Effects;
--  Keep Ctx alive across frames.
CuBit.UI.Icon_Catalogs.Draw
  (Ctx, C, Bounds, CuBit.UI.Stock_Icons.Sheet_Code,
   Effect => (Mode => FX.Aura, Ink => 16#FFCD28#, Opacity => 255),
   Ribbon => CuBit.UI.Icon_Ribbons.Make ("ADB"),
   Badge  => (Form => CuBit.UI.Icon_Badges.Count, Value => 3, others => <>));
```

Reserve `FX.Padding (Edge, Mode)` around the square in the damage region,
plus any compact percentage label on the right. Repaint the old and new
regions when the selection moves or disappears. Paint objects back to front.
`FX.Hit (Obj, X, Y)` uses local icon coordinates and an alpha threshold of
64/255. Effects and labels do not expand the clickable area.

A catalog has a bounded set of ordinary raster slots up to 96 px, a single
larger preview through 128 px and one active effect mask. Its atlas path
uses the supplied pixels directly. Replacing a cached entry can cause a
rebuild. For several simultaneous selections on different silhouettes,
keep a separate `FX.Mask` for each active silhouette and size. Each mask
uses about 44 KiB on the hosted build. Share it across identical instances.

For normal UI painting pass logical bounds to `FX.Draw_Icon`. It caches the
scaled raster through 2x (up to 128 px), including its ribbon and silhouette.
The lower-level `FX.Paint` draws an explicitly prepared snapshot and preserves
its size. For this path, `Max_Edge` must accommodate the prepared pixel edge.
Use matching tint settings for preparation and painting.

```ada
--  Once during setup, with Selection declared as FX.Mask
CuBit.UI.Icons.Prepare (Obj, 64);
FX.Prepare (Selection, Obj);

--  On every repaint
FX.Paint (C, X, Y, Obj, Selection,
          (Mode => FX.Outline, Ink => 16#18EAFF#, Opacity => 255), Mark);
```

`FX.Draw_Icon` also handles a cold object and centres it in a rectangle.
Both high-level calls check the source alpha and edge before using the
mask. Changing effect mode, opacity, colour, position or clipping reuses
the field. The low-level `FX.Draw` paints an explicit mask snapshot only.
The object remembers its most recent ribbon and badge. Badge text uses
the toolkit's cached glyph masks so scaling and subpixel placement still
follow the destination canvas. Repaints always composite over the current
background. A standalone badge can retain an `Icon_Badges.Cache` and pass
it as the fourth argument to `Icon_Badges.Draw`.

### Hosted checks

Run from the repository root in the Nix development shell with the host
font library built. The preview produces `effects.ppm` in the build directory.

```sh
ulimit -s 262144
gprbuild -p -P tests/ccl-badges/badge_tests.gpr badge_tests.adb cache_tests.adb selection_preview.adb
cd tests/ccl-badges/build
./badge_tests
./cache_tests
./selection_preview
```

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
| `(ui.icon-effect "aura")` | Choose `"outline"`, `"aura"`, `"shadow"` or `"none"`. The default is `"none"`. |
| `(ui.effect-ink 16764200)` | Set the effect colour as a 24-bit RGB integer. |
| `(ui.effect-opacity 190)` | Set opacity from 0 to 255. |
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

All calls use the `ui` 1.7 control grant and return a Boolean. Select an
icon before setting its size or badge. An unknown name, out-of-range value
or missing selection returns `false` and preserves the previous display.
Type errors and missing grants are rejected before calling the renderer.
The slot persists across runs and REPL submissions in this window. It
requires no filesystem access and controls only Workbench's own icon slot.
