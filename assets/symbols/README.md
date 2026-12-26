# CuBit default icon catalog

The CVIF vector engine, stock icon sources, and `stock.cvif` pack live in the
standalone [github.com/cubit-os/cvif](https://github.com/cubit-os/cvif)
repository (pinned in `flake.nix` / `flake.lock` and `build-catalog.ccl`).
`CuBit.UI.Symbols.Bytes` embeds `CVIF.Stock_Pack.Bytes` from that pin, and
[`CuBit.UI.Stock_Icons`](../../userspace/lib/ui/cubit-ui-stock_icons.ads) maps
its `Icon_Ref` handles directly to `CVIF.Stock_Icons`. Desktop's application
launch list remains separate. A name in the catalog does not add an application.

## Using the catalog in Ada

Keep a bounded context with the view. Choose its capacity for the number of
distinct icon, size and tint combinations visible together. Each slot holds
one decoded program and caches artwork through 96 physical pixels. A
separate slot caches the last larger preview through 128 px.

Pass logical bounds to `Art.Draw`, `Icons.Draw_Icon` and
`Icon_Effects.Draw_Icon`. Use the largest logical edge for a standalone
`Icon_Object`. A 48-unit icon at 200% retains its 96 px raster without any
caller scaling. Objects keep a prepared bitmap and one scaled raster through
2x, up to CVIF's 128 px limit. Larger requests within this limit can still
render on demand. At the limit the toolkit preserves layout. The caches
are fixed-size and owned by the view. Dispose of the view to release them.
Badges use logical bounds so compact side labels retain their position.

For procedural artwork, keep a `Vector_Icons.Raster_Cache
(Vector_Icons.Cache_Size (Logical_Edge))` per distinct image. Instantiate
`Vector_Icons.Draw_Cached` with a procedure that fills a zero-based square
bitmap at the supplied pixel edge. Call `Vector_Icons.Invalidate` when the
content changes (for example, a compass heading). The library handles
density, clipping, and reuse. The optional `Hinted_Edge` is for procedural
symbols with explicit physical stroke alignment, as in Calculator.

The [selection effects guide](../desktop-icons/badges.md#selection-effects)
covers outline, aura, shadow, hit testing and warming the raster cache.

```ada
package Art renames CuBit.UI.Icon_Catalogs;
package Stock renames CuBit.UI.Stock_Icons;
Ctx : Art.Context (8);
--  In the drawing routine
Art.Draw (Ctx, C, Bounds, Stock.File_Md);
Art.Draw (Ctx, C, Bounds, Stock.Sheet_Photo,
          Ribbon => CuBit.UI.Icon_Ribbons.Make ("JPG", 16#DC4688#));
Art.Draw (Ctx, C, Bounds, Art.Lookup (Ctx, "pump"));
```

Use `Register` for immutable application-owned pack bytes with a lifetime
covering registration. IDs 1 through 16 are local to a context. Zero is
reserved for stock. Look up custom artwork with `Art.Lookup (Ctx, Name, ID)`.
Missing names yield `No_Icon`. Unloading or replacing the pack invalidates its
old references. Retain names in saved diagrams and IPC. Resolve them again
in the receiving context. A reference is a local handle whose index can
change on regeneration.

## Using the catalog in CCL

In CCL Workbench, use the exact names below with `ui.icon`. For example,
this shows the number of scheduled jobs next to Output.

```lisp
(let ((selected (ui.icon "scheduled")))
  (ui.badge-count 3))
```

The [adaptive badge API](../desktop-icons/badges.md#ccl-workbench) also
accepts [desktop icon names](../desktop-icons/cvif/). Selecting artwork
does not read a device or operate equipment. Use a separate authorized
source for real measurements and status.

| Category | Names |
| --- | --- |
| Playback | `media-prev`, `media-play`, `media-pause`, `media-stop`, `media-record`, `media-next` |
| File actions | `save`, `search`, `new-file`, `folder-new`, `eject`, `trash`, `sweep`, `prune` |
| Navigation and layout | `arrow-back`, `arrow-fwd`, `arrow-up`, `redo`, `split-pane`, `sidebar`, `filter` |
| Reading and favorites | `dictionary`, `thesaurus`, `bookmark`, `star`, `pin`, `clip-pin` |
| Audio and messaging | `microphone`, `headphones`, `podcast`, `send`, `attach`, `qr-code` |
| Image editing | `rotate-ccw`, `rotate-cw`, `crop`, `annot-arrow`, `redact` |
| Locations, timing and graphics | `globe`, `map-pin`, `stopwatch`, `gpu` |
| Models | `ai`, `neural-net`, `llm-dense`, `llm-moe`, `classifier`, `model-file`, `cloud-ai` |
| AI tasks | `spam-filter`, `mail-urgent`, `summarize`, `chat-ai`, `embed-vec`, `vision-ai`, `speech-ai` |
| Computer hardware | `cpu`, `memory-dimm`, `gpu-card`, `usb-plug`, `usb-port`, `motherboard`, `kvm` |
| Pointing devices and keyboard | `mouse`, `touchpad`, `trackball`, `trackpoint`, `osk` |
| PC cooling and lighting | `case-fan`, `cpu-cooler`, `rgb-fan`, `rgb-control` |
| Video plugs | `hdmi-plug`, `dp-plug`, `dvi-plug`, `vga-plug`, `usb-c-plug` |
| Video sockets | `hdmi-port`, `dp-port`, `dvi-port`, `vga-port`, `usb-c-port` |
| PC storage | `cdrom`, `disk-cloner`, `nvme`, `ssd`, `hdd` |
| Execution and privacy | `gpu-compute`, `cpu-engine`, `gpu-shield`, `zeroize`, `ai-tasks` |
| Blank sheets for ribbons | `sheet-lines`, `sheet-md`, `sheet-grid`, `sheet-code`, `sheet-term`, `sheet-photo`, `sheet-path`, `sheet-audio`, `sheet-play`, `sheet-zip` |
| Documents | `file-txt`, `file-md`, `file-pdf`, `file-doc`, `file-log`, `file-csv`, `file-generic` |
| Source and data | `file-ccl`, `file-ada`, `file-py`, `file-sh`, `file-json`, `file-xml`, `file-html`, `file-css`, `file-bin` |
| Images and media | `file-jpeg`, `file-png`, `file-gif`, `file-svg`, `file-cvif`, `file-audio`, `file-video` |
| Archives | `file-zip`, `file-tar` |
| Mail | `compose`, `reply`, `reply-all`, `forward`, `mail-archive`, `delete`, `alerts`, `alerts-off`, `contacts`, `sync`, `star-off`, `star-on`, `todo`, `add-calendar`, `quarantine` |
| Alerts & states | `warning`, `alarm`, `fault`, `stop`, `ready`, `info` |
| Contextual help | `more-info`, `help`, `question` |
| Sensors & readings | `sensor`, `temperature`, `remote-temp`, `temp-probe`, `humidity`, `pressure`, `level`, `flow` |
| Equipment & power | `valve`, `pump`, `motor`, `fan`, `cooling`, `plug`, `voltage` |
| Operations & safety | `factory`, `forklift`, `box`, `hardhat`, `fire`, `light`, `timer` |
| Monitoring & communications | `graph`, `trend`, `pulse`, `spectrum`, `signal-loss`, `radio` |
| Infrastructure & access | `server`, `database`, `network`, `terminal`, `secure`, `lock`, `key` |
| Connections | `online`, `offline`, `reconnect`, `ethernet`, `router`, `vpn` |
| Transfers | `download`, `upload`, `sync`, `queued`, `stalled`, `backup` |
| Industrial automation | `conveyor`, `robot-arm`, `plc`, `actuator`, `e-stop`, `stack-light` |
| Environment | `air-quality`, `wind`, `radiation`, `leak`, `smoke`, `co2` |
| Security | `cctv`, `intrusion`, `fingerprint`, `fp-reader`, `access-card`, `firewall`, `door-open` |
| Power & energy | `solar`, `generator`, `ups`, `transformer`, `ev-charger`, `turbine` |
| Enterprise services | `vm`, `container`, `cluster`, `maintenance`, `scheduled`, `failover` |
| People & shifts | `operator`, `away`, `shift-change`, `staff-alert`, `team`, `visitor` |
| Access control | `prox-reader`, `iris-scan`, `pin-pad`, `key-fob`, `maglock`, `turnstile` |
| Perimeter security | `motion`, `beam`, `bollards`, `fence`, `boom-gate`, `gate` |
| Detection and response | `door-contact`, `glass-break`, `intercom`, `duress`, `key-safe`, `guard` |
| Fire suppression | `sprinkler`, `water-mist`, `foam`, `dry-powder`, `co2-system`, `clean-agent` |
| Fire response | `extinguisher`, `hydrant`, `fire-hose`, `pull-station`, `fire-alarm`, `fire-door` |
| Hazardous materials | `hazmat`, `biohazard`, `toxic`, `corrosive`, `flammable`, `gas-cylinder` |
| Protection and cleanup | `hazmat-suit`, `respirator`, `first-aid`, `eyewash`, `decon-shower`, `spill-kit` |
| Git and code review | `git-repo`, `branch`, `commit`, `merge`, `pull-request`, `tag` |
| Storage | `file-store`, `object-store`, `block-store`, `nas`, `snapshot`, `cache` |
| Rack servers | `rack-web`, `rack-db`, `rack-app`, `rack-mail`, `rack-dns`, `rack-proxy`, `rack-lb` |
| Server roles | `web-server`, `db-server`, `app-server`, `mail-server`, `dns-server`, `proxy` |
| Traffic management | `tls-term`, `load-balance` |
| Access and identity | `ssh`, `authn`, `authz`, `mfa`, `token`, `policy` |
| Observability | `metrics`, `log-stream`, `spans`, `latency`, `throughput`, `uptime` |
| Build pipeline | `pipeline`, `runner`, `source`, `compile`, `object-file`, `build` |
| Linking and packaging | `dependencies`, `static-lib`, `shared-lib`, `link`, `executable`, `package` |
| Analysis and verification | `lint`, `unit-test`, `coverage`, `debug`, `gnatprove`, `proof-goal` |
| Public key infrastructure | `ca`, `certificate`, `cert-chain`, `public-key`, `private-key`, `revoke` |
| Signing and delivery | `checksum`, `sign`, `signature`, `integrity`, `publish`, `rollback` |
| Ethernet switches | `switch`, `switch-4`, `switch-8`, `switch-12`, `switch-16`, `switch-24` |
| Ports and switching | `poe-switch`, `sfp`, `fiber-link`, `vlan`, `trunk`, `lag` |
| Racks and cabling | `patch-panel`, `fiber-panel`, `rack-empty`, `server-rack`, `rack-pdu`, `rack-ups`, `office-ups` |
| Routing and peering | `core-router`, `edge-router`, `gateway`, `bridge`, `bgp`, `bgp-peer` |
| Wireless networks | `wifi-ap`, `mesh-ap`, `wifi-mesh`, `outdoor-ap`, `wifi-bridge`, `wlan-ctrl` |
| Network monitoring | `span-port`, `net-tap`, `snmp-monitor`, `snmp-trap`, `netflow`, `packet` |
| Electrical distribution | `utility-grid`, `power-meter`, `switchgear`, `ats`, `panelboard`, `breaker` |
| Central plant and liquid cooling | `chiller`, `cool-tower`, `heat-exch`, `boiler`, `cdu`, `cold-plate` |
| Room cooling and air handling | `crac`, `crah`, `in-row`, `air-handler`, `damper`, `air-filter` |
| Building automation | `thermostat`, `occupancy`, `daylight`, `dimmer`, `blinds`, `bms-ctrl` |
| Aircraft | `a320`, `fighter-4`, `fighter-5`, `tac-airlift`, `str-airlift` |
| Rotorcraft and drones | `helicopter`, `fixed-uav`, `quadcopter` |
| Space and ground equipment | `satellite`, `radar`, `ground-stn` |
| Airfield | `atc-tower`, `hangar`, `runway`, `helipad` |
| Ground transport | `cargo-truck`, `semi-trailer`, `fuel-tanker`, `utility-4x4` |
| Logistics | `warehouse`, `freight-box`, `pallet`, `cargo-crane` |
| Emergency response | `ambulance`, `fire-engine`, `rescue-4x4`, `mobile-cmd` |
| Commercial vessels | `box-ship`, `oil-tanker`, `tugboat`, `ferry` |
| Naval and patrol vessels | `carrier`, `destroyer`, `submarine`, `patrol-boat` |
| Ports and offshore infrastructure | `lighthouse`, `offshore-rig`, `nav-buoy`, `port` |
| Unmanned vessels | `usv` |
| Locomotives and trains | `diesel-loco`, `elec-loco`, `express` |
| Freight cars | `boxcar`, `tank-car`, `double-stack` |
| Stations and terminals | `rail-station`, `box-yard`, `rail-depot` |
| Track and structures | `rail-bridge`, `rail-tunnel`, `rail-switch` |
| Signals and maintenance | `rail-xing`, `rail-signal`, `track-repair` |
| Homes and offices | `house`, `apartments`, `office-tower` |
| Shops and recreation | `storefront`, `hotel`, `park` |
| Health and public safety | `hospital`, `fire-stn`, `police-stn` |
| Civic services | `city-hall`, `school`, `eoc` |
| Water and electricity | `water-tower`, `water-plant`, `substation` |
| Power, data and recycling | `power-plant`, `data-center`, `recycling` |
| Streets | `road-ns`, `road-ew`, `road-ne`, `road-se`, `road-sw`, `road-nw`, `road-x` |
| Divided highways | `hwy-ns`, `hwy-ew`, `hwy-ne`, `hwy-se`, `hwy-sw`, `hwy-nw`, `hwy-x` |
| ARINC interfaces | `arinc-429`, `arinc-664p7`, `arinc-664p7a`, `arinc-717`, `arinc-818`, `arinc-825` |

## Contextual help

For a field with an optional explanation, use
[`CuBit.UI.Context_Help.Button`](../../userspace/lib/ui/cubit-ui-context_help.ads).
Keep the label, required instructions and consequences of destructive
actions visible. Use `info` for informational status, `help` for a guide or
support, and `question` for a prompt that needs an answer.

### In CCL Workbench

```lisp
(ui.more-info "Polling interval\nHow often CuBit reads the sensor. A shorter interval uses more power.")
```

Workbench provides one bubble at the right of the live label. The first
line is the tooltip. Activating the bubble opens the message in a modal.
Use `(ui.more-info "")` to remove it. Changing the text updates the next
opening and leaves an open dialog stable. The operation uses the Workbench
`ui` control grant. It accepts one string of up to 1,024 bytes and
returns a Boolean. See the [runnable example](../../tests/ccl-badges/more-info.ccl).

### In a native CuBit window

Keep one `CuBit.UI.Context_Help.Cache` called `Art` per window. Reuse it
for every bubble. Give each button a distinct control ID. The default
glyph is 20 logical pixels in a recommended 30 × 30 target.

```ada
CuBit.UI.Context_Help.Button
  (C, St, Controls, Tips, Dialog, Art, Poll_Help_ID, (X, Y, 30, 30), Colors,
   Text  => "How often CuBit reads the sensor. A shorter interval uses more power.",
   Title => "Polling interval");
```

Only `Text` is required after the normal drawing arguments. `Title`
also sets the accessible button name. An optional `Summary` overrides
the first-line preview. Preview text fits the tooltip's 96-byte limit
without splitting UTF-8. Keep details short enough for the standard
message dialog, which displays up to 12 wrapped lines.

Use the window's shared tooltip table and message dialog. Each frame,
clear the control map and tooltip table, draw the buttons, then draw the
active dialog or tooltip last. Keep input bounds independent of partial
paint clips. Forward pointer motion and focus to `Tooltips.Pointer_At`
and `Focus_On`. Include `Next_Deadline` in the window wait, call `Tick`
when due, and repaint the damage returned by tooltip operations. Dismiss
tips on other input. Pass `Activate => True` for a focused button's Enter
or Space event. While the dialog is open route input to it before other
controls and repaint the background on close. See the
[widget test](../../tests/ccl-badges/help_tests.adb) and the
[Workbench event loop](../../userspace/ccl/tools/ccl-ui-preview/ccl_workbench.adb).

## Choosing a symbol

For OV-1 diagrams, use `fighter-4` and `fighter-5` for representative fourth-
and fifth-generation fighters. Use `tac-airlift` for tactical transport
(C-130H) and `str-airlift` for strategic transport (C-17). Aircraft fill
their icon boxes independently of their relative size in the real world.

Use `fixed-uav` for a fixed-wing drone and `quadcopter` for a four-rotor
drone. Use `ground-stn` for a satellite ground station and `radar` for
a rotating radar array.

Use `freight-box` for a shipping container and `container` for a software
container. Use `utility-4x4` for a pickup, `rescue-4x4` for an emergency
response vehicle and `mobile-cmd` for a mobile command post.

Use `usv` for an unmanned surface vessel and `carrier` for an aircraft
carrier. For a freight route, pair the container ship (`box-ship`) with
a container terminal (`port`) and individual containers (`freight-box`).

Use `rail-station` for passengers, `rail-depot` for a freight terminal and
`box-yard` for container storage. Use `rail-switch` for a turnout and
`rail-xing` for a grade crossing. The lights on `rail-signal` are fixed
artwork. Show live signal indications separately.

Use `eoc` for an emergency operations center. City buildings share a 45°
camera heading. The GLB export writes `lots.json` with the ground center
and corners in fractions of the icon square, relative to its top left.
To align a building with a grid point, subtract its anchor multiplied by
the rendered icon size from that point. Allow extra space for entrances
such as the city hall steps.

Road suffixes give the two open edges. Use `x` for a four-way
intersection of matching width. Keep the transparent padding on turns.
The center of each 48 × 48 square anchors the tile. The model export
writes `roads.json` with the ports and grid steps. At 128 px, move
(+52, −30) for north and (+52, +30) for east. Reverse for south and
west. Scale these steps by size / 128 and round each position relative
to the grid origin. Draw roads at grade first, then buildings from back
to front. An overpass requires separate geometry.

Use `a320` for the Airbus A320-200 in an operational view. The ARINC
icons identify interfaces. Their numberplates distinguish the standards,
including ARINC 664 Part 7 and Part 7A. Keep the full interface name
visible in detailed diagrams. The aircraft illustration does not imply
that an airframe implements a particular interface.

Use `switch` for unspecified capacity. The numbered switches have matching
jack counts and a permanent number on the right side of the chassis.
Keep the badge layer available for changing values such as active ports.
Include the capacity in compact labels where the side panel is hard to read.

Use `remote-temp` for a wireless temperature sensor, `temp-probe` for a
wired probe and `temperature` for a reading. Use `thermostat` for a room
controller and `bms-ctrl` for the building management system controller.
The thermostat display is part of the artwork. Show live readings separately.

Use `crac` for a computer room air conditioner and `crah` for a computer
room air handler. The snowflake and coil distinguish the two cabinets.
Use `cdu` for a coolant distribution unit and `cold-plate` for the cooled
component interface. The general `cooling` symbol remains available.

Use `ats` for an automatic transfer switch. The meter digits and switch
positions in these illustrations are fixed artwork. Show readings and
source selection separately from the icon.

Use `office-ups` for a freestanding battery backup, `rack-ups` for a
rack-mounted unit and `ups` when the enclosure is unspecified.

In `trunk`, the different colors represent VLANs sharing one logical link.
In `lag`, the parallel blue lines represent physical links bundled into
one link aggregation group. A LAG can itself be configured as a VLAN trunk.

Use `router` for the wireless router, `core-router` or `edge-router` for
routing roles, `mesh-ap` for one mesh node and `wifi-mesh` for the network.
Use `bgp` for the protocol and `bgp-peer` for a peering relationship.
A `span-port` represents a mirror port. A `net-tap` represents a physical tap.
Use `snmp-monitor` for monitoring and `snmp-trap` for a notification.

Use the `rack-` icons for a consistent hardware view, such as a server
inventory. The corresponding service icons have distinct silhouettes
for diagrams and buttons. For example, `rack-web` and `web-server`
depict the same role. Both families are available by name via `ui.icon`.

Use `tls-term` where the incoming TLS session ends and `load-balance`
where traffic is distributed across backends. Use `rack-lb` for the physical
load balancer in a rack layout. A single appliance may perform both roles.
Label the outgoing links separately to show their transport.
These symbols describe a diagram and do not configure services.

In development tools, `authn` means authentication (who signed in) and
`authz` means authorization (what they may do). Use `spans` for a distributed
trace waterfall, `log-stream` for live events and `metrics` for measurements.
Use `ca` for a certificate authority and `cert-chain` for a chain of trust.

For a build graph, connect `source` → `compile` → `object-file` → `link` →
`executable`. Use `gnatprove` for the formal verification step, `proof-goal`
for an obligation, `sign` for the signing step, `signature` for its output
and `integrity` for an integrity check. Icons identify steps and artifacts.
Use actual tool results for success, failure and pending states.

Use `prox-reader` for a contactless access reader and `key-fob` or
`access-card` for its credential. Use `co2-system` for fire suppression
and `co2` for environmental monitoring. Label suppression agents and
hazards in text, especially in compact views. These are app illustrations
and do not replace required safety signage or chemical labels.

Use `fingerprint` for biometric verification and `fp-reader` for the physical
reader. For example, a Verify button can use the fingerprint, while a grid
of devices or a graph input can use the isometric reader. Keep labels
alongside the artwork when the distinction matters. Reserve isometric
views for objects where the depth clarifies the shape or orientation.

The [hosted Ada example](../../tests/ccl-badges/symbol_preview.adb) loads
each named icon once with `CuBit.UI.Icons.Load_From_Pack_Name`. It reuses
the same object in `Icon_Button`, in a table cell and on a graph node's
local canvas. The sample draws fictional data and performs no device I/O.

With the hosted fonts built, run these commands in the Nix development shell.

```sh
gprbuild -p -P tests/ccl-badges/badge_tests.gpr symbol_preview.adb
tests/ccl-badges/build/symbol_preview /tmp/cubit-symbols.ppm
```

## Artwork and regeneration

The [standalone CVIF files](cvif/) and desktop icons share one catalog
in [CuBit.UI.Symbols](../../userspace/lib/ui/cubit-ui-symbols.ads).
Status symbols are separate from the desktop application launch list.

Edit the vector geometry in [road_symbols.py](../desktop-icons/road_symbols.py),
[city_symbols.py](../desktop-icons/city_symbols.py),
[rail_symbols.py](../desktop-icons/rail_symbols.py),
[maritime_symbols.py](../desktop-icons/maritime_symbols.py),
[ground_symbols.py](../desktop-icons/ground_symbols.py),
[aerospace_symbols.py](../desktop-icons/aerospace_symbols.py),
[aircraft_symbols.py](../desktop-icons/aircraft_symbols.py),
[aviation_symbols.py](../desktop-icons/aviation_symbols.py),
[facility_symbols.py](../desktop-icons/facility_symbols.py),
[network_symbols.py](../desktop-icons/network_symbols.py),
[dev_symbols.py](../desktop-icons/dev_symbols.py),
[site_symbols.py](../desktop-icons/site_symbols.py),
[field_symbols.py](../desktop-icons/field_symbols.py)
or [instruments.py](../desktop-icons/instruments.py). The sync arrows live in
[make.py](../desktop-icons/make.py). Keep names unique
across both catalogs and within the taskbar protocol's 12-byte name field.

Use `ai` for a provider-neutral AI feature. The same purple hexagon identifies
`cloud-ai`, `chat-ai` and `ai-tasks`. Use `neural-net` for a model or its
architecture.

## Regeneration and previews

Edit [file_symbols.py](../desktop-icons/file_symbols.py) for file sheets,
[model_symbols.py](../desktop-icons/model_symbols.py) for Models, or
[action_symbols.py](../desktop-icons/action_symbols.py) for Mail. The names
`archive` and `wifi` still select the desktop art. The Mail tray is
`mail-archive`. See [Deskbar states](../deskbar-icons/README.md) for the
compact network, battery and audio names.

[Toolbar actions](../desktop-icons/toolbar_symbols.py) use short stock names
that fit the 12-byte taskbar field. Use `arrow-fwd` for forward navigation,
`forward` to forward a message and `annot-arrow` to draw an arrow on an image.
Use `media-stop` for playback and reserve `stop` and `e-stop` for equipment.
Use `sweep` (broom) for general cleanup and `prune` (shears) for trimming
old items or branches. The glossy pushpin from Clipboard is `clip-pin`.
The simpler `pin` fits compact toolbar buttons. Use `map-pin` for locations.
The single-fan `gpu` works at toolbar sizes. The isometric `gpu-card` and
`gpu-compute` depict hardware and compute backends.

The single `star` marks favorites. Use the matching `star-on` and `star-off`
pair for a toggle. The `qr-code` pictogram contains no encoded data.

For custom file artwork, choose a sheet and supply a literal
[ribbon](../desktop-icons/badges.md#ribbons). The caller decides which
label to display. Static `file-*` icons remain available for name-only clients.

Run these commands from the repository root in the Nix development shell.

```sh
python3 -B assets/desktop-icons/make.py
make -C userspace/rust fonts-host
gprbuild -p -P tests/ccl-badges/badge_tests.gpr file_preview.adb
tests/ccl-badges/build/file_preview /tmp/cubit-file-icons.ppm
```

### Tree icons

Pass an `Icon_Ref` and its owning catalog to `CuBit.UI.Trees.Tree_Item`.
The application chooses the artwork. Keep the catalog with the view and
reuse it across rows and frames.

```ada
package Art renames CuBit.UI.Icon_Catalogs;
package Stock renames CuBit.UI.Stock_Icons;
Catalog : aliased Art.Context (12);

--  In the drawing routine
CuBit.UI.Trees.Tree_Item
  (C, UI, Controls, ID, Row, Damage, Colors, "Processors", Index, Selected,
   icon => Stock.Cpu, Art => Catalog'Access, result => Result);
```

For a registered custom pack, resolve `Art.Lookup (Catalog, "pump", 1)`
when loading the model and pass the resulting reference in `icon`. Resolve
again after replacing the pack. Omit both parameters for a text-only row.
Missing or expired references reserve no space.

The widget reserves 20 logical pixels plus a four-pixel gap for a valid
icon. `Art.Draw_Native` renders at physical density and clips partial rows.
The same cache covers 20 px at 100% through 40 px at 200%. Size the context
for the distinct icons visible together. The hosted `tree_preview` target
in `tests/ui-polish/polish.gpr` draws both Alloy themes.

### Isometric models

The aerospace, ground operations, maritime, rail, city and road symbols have 3D models.
To export GLB files with their icon cameras, run this from the repository
root inside the Nix development shell.

```sh
PYTHONPATH=assets/desktop-icons python3 -B -c 'from make import Icon
from aerospace_symbols import aerospace_symbols
from ground_symbols import ground_symbols
from maritime_symbols import maritime_symbols
from rail_symbols import rail_symbols
from city_symbols import city_symbols
from road_symbols import road_symbols
aerospace_symbols(Icon, model_directory="/tmp/cubit-ov1-models")
ground_symbols(Icon, model_directory="/tmp/cubit-ov1-models")
maritime_symbols(Icon, model_directory="/tmp/cubit-ov1-models")
rail_symbols(Icon, model_directory="/tmp/cubit-ov1-models")
city_symbols(Icon, model_directory="/tmp/cubit-ov1-models")
road_symbols(Icon, model_directory="/tmp/cubit-ov1-models")'
```
