# CuBit Deskbar status artwork

The standalone status `.cvif` files, `status-core.cvif`, `status-states.cvif`,
and status icon generators live in
[github.com/cubit-os/cvif](https://github.com/cubit-os/cvif) (`icons/cvif/status/`,
`icons/packs/status-*.cvif`, `icons/src/make_status.py`).

## Names in the [default catalog](../symbols/README.md)

For taskbar IPC, send an exact symbolic name that fits its 12-byte field.
Keep the standalone filenames here for existing consumers. The default
catalog uses `wifi-4` for the strongest state, `wifi-off` for disconnected,
`bt-connected` and `bt-off` for Bluetooth variants. Plain `wifi` keeps the
desktop artwork. Battery variants use `bat-` followed by a three-digit level
or `unk`. Suffixes are `-lo` for low, `-ac` for mains and `-la` for both.
Examples include `bat-005-lo`, `bat-050-ac` and `bat-unk`. Full `battery`,
`volume` and `volume-muted` are shared with desktop icons. The generator
checks every exported stock name against the IPC width.


## Live inputs

Desktop_Status_Art selects stock icons for both the Deskbar status button and
the open panel. Its eight-entry cache covers all six Wi-Fi states and two
battery readings. The separate desktop application pack is unchanged.

- Wi-Fi uses `wifi-off` when disconnected. Connected readings and scan results use `wifi-0` through `wifi-4` with the existing signal thresholds. A missing adapter stays hidden. Zero bars while connected is distinct from disconnection.
- Bluetooth uses bluetooth-off, bluetooth and bluetooth-connected. A gray slashed badge indicates off, a blue badge indicates on, and two turquoise dots indicate a connected device. The current desktop has a Bluetooth slot but no live state in statusShown. Keep it hidden when unavailable. select_status.bluetooth returns None in that case.
- Volume uses masterAudio.Muted first, then masterAudio.Level. Muted always uses volume-muted. The proposed unmuted ranges are volume-zero at 0, volume-low at 1–33, volume at 34–66 and volume-high at 67–100.
- Battery uses powerSummary.Charge.Known and its per-mille Value. Use Desktop_Power_Text.Low_Mark and Mains_Mark without guessing from a percentage. The bolt means charging or running on mains. A full battery still shows the bolt on mains. The low flag sets red fill. Unplugged low also gets an exclamation badge. Unknown uses a question mark. On mains the bolt has priority over the exclamation. Keep exact charge, charging state and stale-reading text in the tooltip.

## Alternative continuous fill

See select_status.py for the tested integer mapping. In the existing cached pixel loop, read the left template for XX below the cut, the right template otherwise. Blend the chosen pixel once against the deskbar background. Do not composite two full transparent images onto one another. The two templates share identical case and badge geometry. Calculate the cut once per draw at the current raster edge. A known nonzero charge always lights at least one column.

## Stepped artwork used by Desktop

Use the suffix -low when Low_Mark is set and -ac when Mains_Mark is set, in that order. A known level uses battery-NNN with NNN in 000, 005, …, 100. Plain 100 uses battery. For intermediate levels clamp the nearest step to 005–095 so only actual zero and full use those endpoints. Unknown uses battery-unknown, battery-unknown-low or battery-unknown-ac. The included Python generator rebuilds both sets in a fresh destination with the current CuBit checkout.

    python3 make_status.py /path/to/cubit /tmp/deskbar-art/cvif

Standalone files go into the requested directory. The two supplemental packs are written in its parent. The preview shows examples at 64 px and a 24 px strip from CuBit’s hosted CVIF renderer. Desktop keeps the exact percentage in its adaptive badge and the detailed power state in the panel and tooltip. Run `tests/deskbar/run.sh --art` in the development shell to test selection and paint bounds.
