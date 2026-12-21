# CuBit Deskbar status artwork

These CVIF v1 files are supplemental artwork. Keep the existing applications.cvif pack. A status-only pack cannot replace it. Include the selected entries in the normal desktop icon build, or use them in a separate status atlas. The 25 core templates reuse battery, volume and volume-muted, replace wifi with the new two-arc artwork and add 21 entries. Use the network(4) artwork in the normal Wi-Fi generator when adopting this revision. The optional 101-entry set includes 5% steps for direct selection instead of composition.

## Live inputs

Keep statusShown and the existing tooltips. In userspace/services/desktop/main.adb, drawStatusButton currently calls drawSignalGlyph and drawBatteryGlyph. Use the new states there and select the volume artwork before drawCanvasIconIn. Leave wired networking and screen capture alone. Reuse Desktop_Canvas_Icons for clipping, scaling and compositing. The 1× design edge is 24 px. Test the cached 16, 24, 32, 48 and 64 px edges.

- Wi-Fi uses wifiReport.State = CuBit.Wifi_Control.Connected separately from wifiBars. Disconnected uses wifi-disconnected. When associated, 0 through 3 use wifi-0 through wifi-3. 4 uses wifi. These are the existing signal thresholds, including a connected network with no usable reading at 0. Weak turns on the dot, fair adds the inner arc, good lights the middle of the outer arc, and excellent lights both arcs fully. Keep the icon hidden without an adapter.
- Bluetooth uses bluetooth-off, bluetooth and bluetooth-connected. A gray slashed badge indicates off, a blue badge indicates on, and two turquoise dots indicate a connected device. The current desktop has a Bluetooth slot but no live state in statusShown. Keep it hidden when unavailable. select_status.bluetooth returns None in that case.
- Volume uses masterAudio.Muted first, then masterAudio.Level. Muted always uses volume-muted. The proposed unmuted ranges are volume-zero at 0, volume-low at 1–33, volume at 34–66 and volume-high at 67–100.
- Battery uses powerSummary.Charge.Known and its per-mille Value. Use Desktop_Power_Text.Low_Mark and Mains_Mark without guessing from a percentage. The bolt means charging or running on mains. A full battery still shows the bolt on mains. The low flag sets red fill. Unplugged low also gets an exclamation badge. Unknown uses a question mark. On mains the bolt has priority over the exclamation. Keep exact charge, charging state and stale-reading text in the tooltip.

## Continuous fill

See select_status.py for the tested integer mapping. In the existing cached pixel loop, read the left template for XX below the cut, the right template otherwise. Blend the chosen pixel once against the deskbar background. Do not composite two full transparent images onto one another. The two templates share identical case and badge geometry. Calculate the cut once per draw at the current raster edge. A known nonzero charge always lights at least one column.

## Optional stepped artwork

Use the suffix -low when Low_Mark is set and -ac when Mains_Mark is set, in that order. A known level uses battery-NNN with NNN in 000, 005, …, 100. Plain 100 uses battery. For intermediate levels clamp the nearest step to 005–095 so only actual zero and full use those endpoints. Unknown uses battery-unknown, battery-unknown-low or battery-unknown-ac. The included Python generator rebuilds both sets in a fresh destination with the current CuBit checkout.

    python3 make_status.py /path/to/cubit /tmp/deskbar-art/cvif

Standalone files go into the requested directory. The two supplemental packs are written in its parent. The preview shows examples at 64 px and a 24 px strip from CuBit’s hosted CVIF renderer. No runtime code is changed by this bundle.
