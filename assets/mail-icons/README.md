# CuBit Mail button icons

Ten CVIF v1 icons cover nine Mail actions, including both alert states. The standalone files in `cvif/` and the entries in `mail-toolbar.cvif` use the names below. The pack is independent of the desktop launcher icons.

| Pack name | Mail view object | Visual cue |
| --- | --- | --- |
| compose | Ico_Compose | Pencil on paper |
| reply | Ico_Reply | Blue left arrow |
| reply-all | Ico_Reply_All | Violet double left arrow |
| forward | Ico_Forward | Green right arrow |
| archive | Ico_Archive | Amber box and down arrow |
| delete | Ico_Delete | Red lidded bin |
| alerts | Ico_Alerts | Gold bell when enabled |
| alerts-off | Ico_Alerts_Off | Slashed gray bell when muted |
| contacts | Ico_Contacts | Teal address book |
| sync | Ico_Sync | Blue and green circular arrows |

## Using the artwork in Mail

The private Linux-hosted Mail preview used the existing CuBit.UI.Icons widgets. No shared Mail sources were modified for this handoff.

1. Load each standalone with `CuBit.UI.Icons.Load_Bytes`, or call `CuBit.CVIF.Codec.Inspect_Pack` once on the zero-based pack bytes. On `OK`, call `CuBit.UI.Icons.Load_From_Pack_Name (Obj, Bytes, Pack, Name, Found, Status)` for each name above. Check `Found` and `Status = OK`. Load once during icon initialization. All ten programs have `Tintable = False`.
2. Set `Max_Edge` to 22 for these objects. Use `Icon_Size => 22, Use_Tint => False` and measure both labeled buttons with `Icon_Button_Width ("Compose", 22, Chord_C)` and `Icon_Button_Width (Sync_Lbl, 22, Chord_F5)`.
3. Add a separate `Ico_Alerts_Off` object and load both bells once. Draw `alerts` when `V.Model.Alerts_Enabled` is true and `alerts-off` otherwise. Retain the existing button ID, toggle action, active flag and tooltip. Leave the muted button enabled so it can turn alerts back on.
4. Keep toolbar and reader buttons 28 px high. The widget reserves 6 px, so a 26 px reader button clamps the same icon to 20 px. Alternating 20 and 22 px on a shared object invalidates its single-size cache every frame. If the reader must stay at 26 px, use 20 px in both rows or keep separate caches.

The 22 px preview passed all 73 hosted Mail tests and rendered both alert states. It used 32 × 28 toolbar buttons and 30 × 28 reader buttons. No live OS test was run.

## Rebuild

Run in the CuBit checkout from the repository root. The script imports the existing desktop icon builder and CVIF codec. It writes only the Mail assets here unless an Ada export directory is supplied.

```sh
nix develop --no-write-lock-file -c python3 -B assets/mail-icons/make_mail_icons.py
```

For an optional embeddable Ada package, add `--ada /tmp/mail-icons` to the command. The resulting `mail_toolbar_icons.ads` provides `Mail_Toolbar_Icons.Pack` as a zero-based `CuBit.CVIF.Codec.Byte_Array` with the same bytes as the pack.
