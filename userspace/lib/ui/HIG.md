# CuBit Human Interface Guidelines (HIG)

CuBit's visual language is **Machined Alloy**: crisp 3D beveled controls, subtle brushed-metal gradients, sunken list wells, tactile focus rings, raised shortcut keycaps, and full-color CuBit Isometric iconography. It combines **tactile visual affordance** — every button, field, and selection is unmistakable at a glance — with **modern desktop UX discipline**: clean alignment spines, plain language, direct manipulation, quiet chrome, and responsive reflow.

Every native application and compositor dialog must follow these guidelines so the desktop feels cohesive, calm, and legible at public beta.

---

## 1. Layout Architecture — One Canonical Engine

- **Always use `CuBit.UI.Boxes` + `CuBit.UI.Boxes.Render`** for window structure, toolbars, sidebars, forms, cards, action bars, and modals.
- **Zero manual pixel math (`X := X + 118; Y := Y + 32;`) for ordinary controls.** Reserve `Add_Block` strictly for custom canvases (display arrangement stages, live previews, color pickers, graphs, code editors, or list/table views with their own scrolling).
- **Spacing and sizing come exclusively from `CuBit.UI_Metrics`** (`Space_XS`, `Space_S`, `Space_M`, `Space_L`, `Space_XL`, `Control_Height`, `Line_Height`).
- **Every page body that can grow vertically belongs inside `Begin_Scroll`** so tall forms, narrow windows, and HiDPI scales remain reachable without ever clipping or dropping controls.
- **No silent dropping or clipping:** when a row of options (radios, buttons, chips) does not fit on one line, place them in `Begin_Flow_Row` or `Begin_Action_Bar` so they wrap cleanly onto a second line.

---

## 2. Canonical Window Archetypes

Choose one of four proven window structures rather than inventing bespoke layouts:

1. **Sidebar + Scrollable Form** *(e.g., `settings.app`)*
   - Left navigation rail (`Shrink_Wrap` vertical tabs or icon+label buttons), right `Begin_Scroll` containing `Begin_Section` cards and `Begin_Form` rows.
2. **Toolbar + Master-Detail Split + Status Line** *(e.g., `devices.app`, `secrets.app`, `zones.app`, `config-inspector.app`)*
   - `Begin_App_Shell` -> `Begin_Toolbar` -> `Begin_Split` (list/tree left, `Begin_Scroll` detail form/inspector right) -> `Add_Status_Bar`.
3. **Toolbar + Document / Canvas + Status Line** *(e.g., editors, previews, monitors)*
   - `Begin_App_Shell` -> `Begin_Toolbar` -> expanding `Add_Block` canvas -> `Add_Status_Bar`.
4. **Auto-Sized Modal Dialog**
   - `Begin_Modal` laid out via `Boxes.Arrange_Modal` so the dialog dynamically sizes to fit its wrapping message, optional form fields, and trailing `Begin_Action_Bar`, with full keyboard navigation (`Tab`, `Arrow`, `Enter`, `Esc`).

---

## 3. Information Architecture & Copy Discipline

- **One cohesive job per page or app:** Respect domain boundaries. Do not bolt unrelated subsystems onto a page just because space is available (for example, cryptographic signing keys belong in the Vault / `secrets.app`, not inside `System & Snapshots`). Link to the owning app or omit them.
- **Plain, user-first language:** Lead with what the user cares about — never raw EDIDs, internal protocol contract URIs (`cubit.media.image-decode/v1`), ABI flags, or daemon pool counters (`Spawns`, `Promotions`, `Evictions`). Show concise human text (e.g., `2026-12-20 20:33 (Extend)`, `Image Decoding -- Image Codec`) and move technical reference details into `more-info` bubbles or dedicated diagnostic apps (`config-inspector.app`).
- **Say each status once (quiet chrome at rest):**
  - Pick one location for persistence state (e.g., the top-right header indicator `"Changes apply automatically"` or `"Synced with Config"`). Do **not** repeat `"Ready -- changes save to Config"` in the status bar.
  - Leave the bottom status bar quiet at rest (shortcut keycaps + app identity only), using its center strictly for transient feedback or errors.
  - Do **not** add `"Selected X: …"` text rows when the item is already highlighted visually.
- **Act directly on the object:** Put per-item actions where the user is already looking rather than forcing select-then-click-distant-toolbar indirection:
  - Place contextual buttons directly on visual objects (e.g., **`Make Primary`** inside each non-primary display tile).
  - Put per-row toggles (star, pin, favorite, mute) in a dedicated clickable icon column inside every row (colored active state, muted grayed-out inactive state with hover feedback and tooltip).

---

## 4. Machined Alloy Precision Forms

All configuration and inspector views follow the **Precision Form** pattern:

```ada
B.Begin_Section (T, "Screen Saver & Display Power");
   B.Begin_Form (T);
      B.Begin_Form_Row (T, "Screensaver");
         B.Begin_Flow_Row (T);
            B.Add_Radio (T, "Off", ...);
            B.Add_Radio (T, "Clock", ...);
            B.Add_Radio (T, "Starfield", ...);
         B.End_Box (T);
      B.End_Box (T);
      B.Begin_Form_Row (T, "Start after");
         B.Add_Spinner (T, "5 min", Ctl_Idle_Spin);
         B.Add_Context_Help (T, Ctl_Help_Idle, "Start after",
           "Time before the screensaver starts." & ASCII.LF &
           "Set to Never to disable automatic activation.");
      B.End_Box (T);
   B.End_Box (T);
B.End_Box (T);
```

Rules:
- **Shared label spine:** Put related rows inside a single `Begin_Form` so every row in a section shares one unified left-column width and controls align on a clean vertical spine (including RTL layouts).
- **Short labels, contextual help beside the control:** Keep row labels to 1–3 clear words (e.g., `"Theme"`, `"KVM Retraining"`, `"Automatic location"`). Move optional explanation into `Add_Context_Help` (`CuBit.UI.Context_Help.Button`) directly beside the control. Write a crisp first line for the hover/focus tooltip and detailed context on subsequent lines for the modal.
- **Parallel automation + disabled manual overrides:** Express sibling automated behaviors with parallel checkboxes (e.g., `Detect location automatically` and `Update time zone automatically`). When an automatic toggle governs manual fields below it (`ZIP / City` + `Set`), keep the manual controls visible in place so layout never jumps, and disable/gray them out (`Enabled => False`).
- **Mode-driven progressive disclosure:** Place a mode selector (`Style`: `Wallpaper` / `Solid Color` / `Gradient`) inside the section it governs and reveal only the controls relevant to the active mode on the same shared form spine.
- **Always-visible safety information:** Required instructions, errors, safety warnings, and the consequences of destructive actions must remain visible inline without requiring hover or click.

---

## 5. Control Selection Matrix

| Setting or Action | Required Control | Never Use |
|---|---|---|
| On / Off boolean | `Add_Checkbox` | Pair of `"Enable"` / `"Disable"` buttons |
| 2–6 mutually exclusive form choices | `Begin_Flow_Row` of `Add_Radio` (or `Add_Segmented` in compact toolbars) | Ad-hoc row of ordinary buttons or unwrapped clipped row |
| 7+ choices (timezones, layouts, monitors) | `Combo_Box` or searchable scrollable `List` | Wall of radio buttons or cycling `<` / `>` buttons |
| Stepped discrete numeric value (minutes, %, scale) | `Add_Spinner` | Hand-rolled `[-]  value  [+]` button triads |
| Continuous range (volume, brightness, sensitivity) | `Add_Slider` paired with live readout | Text field without bounds |
| Color or 2-color gradient choice | `CuBit.UI.Color_Wheel` + live preview + presets | Fixed 2–4 button color swatch list |
| Per-row toggle (Star, Pin, Favorite, Mute) | Dedicated inline clickable icon column (colored active / muted inactive) | Separate toolbar button requiring row selection first |
| Optional explanation ("What is this?") | `Add_Context_Help` right beside the control | Inline paragraphs cluttering form rows |
| Alerts, faults & restricted states (`Low Battery`, `Paused`, `Stale`, `Sensitive`, `Error`) | `Add_Badge` (`Badge_Danger` / warning) | Green or neutral badges on static types or normal healthy items (`Setting`, `Namespace`, `Device`, `Active`, `Ready`, `Online`) |
| Row of 2+ action buttons | `Begin_Action_Bar` (or `Begin_Flow_Row`) | Hard-coded pixel offsets |

---

## 6. Instant-Apply, Async States & Destructive Safety

- **Instant-apply by default:** Ordinary user preferences (theme, backdrop, screensaver, power timeouts, input feel, locale, time zone, default handlers) persist immediately on interaction. Do **not** add bottom `Revert | Apply` footers to ordinary settings pages.
- **Explicit `Revert | Apply` only when genuinely risky:** Reserve explicit apply footers for operations that can disrupt the session or hardware state — such as live multi-monitor display topology/scale changes, destructive vault resets, or rollback/snapshot activation.
- **Auto-refresh on view entry:** Refresh live state automatically when a view opens or gains focus and subscribe to service updates rather than stranding an orphaned `Refresh` button at the bottom of the screen.
- **Empty & async/busy states:** Never show an unexplained blank box or freeze the UI during IPC or network calls. Empty lists must show a calm isometric icon (`32`–`48` px) with a concise explanation (and primary next action where applicable). Long-running operations run on an async worker with clear disabled/busy feedback.
- **Destructive action safety:** Label destructive buttons with specific verbs (`Forget Scene`, `Prune Old`, `Delete Key` — never generic `OK`/`Yes`). Use `Button_Danger` for irreversible actions, and require an auto-sized confirmation modal — with the safe action focused by default — before destroying user data.

---

## 7. Keyboard Ergonomics, Focus & Iconography

- **Keyboard-first navigation:** Every interactive control must be reachable via `Tab` / arrow keys with a visible focus ring, `Enter` / `Space` activates the focused control, `Esc` dismisses modals or cancels active drags, and standard shortcut keycaps (`Ctrl+Q`, `Ctrl+S`, `Ctrl+R`) appear consistently in the status bar via `CuBit.UI.Status_Lines` and `CuBit.UI.Keycaps`.
- **Shared CuBit Isometric artwork:** Look up existing artwork in `assets/symbols/README.md` and external `github.com/cubit-os/cvif` (`icons/cvif/desktop/`) before drawing anything new.
- **Cache decoded icons once:** Decode CVIF icons once at initialization into persistent `CuBit.UI.Icons.Icon_Object` instances sized to their render edge (`16`–`20` px compact rows, `24` px toolbars/navigation, `32`–`48` px cards/empty states). Never decode or re-rasterize inside paint loops.
- **Full-color art + adaptive badges:** Pass `Use_Tint => False` for full-color isometric icons. Render live counts, percentages, and status dots with `CuBit.UI.Icon_Badges` so base icon caches stay warm.

---

## 8. Automated Quality Gate (`CuBit.UI.Test_Audit`)

Every UI application's hosted test suite must run `CuBit.UI.Test_Audit.Audit_Layout` / `Layout_Healthy` at both **default** and **minimum** window sizes in both **Light (`CuBit_Alloy`)** and **Dark (`CuBit_Alloy_Dark`)** themes, asserting:

1. `not Boxes.Overflowed (T)` and `Boxes.Fits (T)`
2. `Test_Audit.Controls_Healthy (Map)` (zero ID conflicts, zero map overflow)
3. `Overlap_Count = 0` (zero sibling control overlaps)
4. `Truncation_Total = 0` on form labels and buttons
5. `Unnamed_A11y_Count = 0` (every interactive control carries a non-empty accessible name)

---

## 9. Pre-Ship UX Review Checklist

Before marking any screen complete, verify:

- [ ] **Plain language:** Could a non-developer understand every heading, label, and list row without knowing CuBit internals?
- [ ] **No duplicated state & badges for exceptions only:** Is persistence/selection status stated at most once, with a quiet status bar at rest, and are colored badges reserved strictly for alerts/faults/restricted states rather than static nouns or normal healthy states?
- [ ] **Direct manipulation:** Are per-item actions (star/pin, make primary) placed directly on the item rather than behind a detached summary + toolbar?
- [ ] **Smart dependencies:** Are sibling automation toggles phrased in parallel, and do dependent manual controls stay visible and gray out cleanly when disabled?
- [ ] **Aligned visual hierarchy:** Do all form rows in a card share one vertical spine, with mode-specific controls progressively disclosed inline and optional explanations in `more-info` bubbles?
- [ ] **Verified across sizes & themes:** Does `Layout_Healthy` pass at both default and minimum window sizes in Light and Dark themes, with full keyboard navigation?

---

## 10. Public Beta Migration Queue

- **Wave 1 (Reference Implementation — complete):** `userspace/apps/settings/` (`settings.app`) — full `Boxes` + `Boxes.Render` Precision Forms, instant-apply across ordinary pages, inline Star column, in-tile `Make Primary`, timestamped Display Scenes, `Color_Wheel` Solid/2-Color Gradient backgrounds, Default Services redesign, and `Layout_Healthy` across all 7 pages at `920x640` and `720x500` in Light & Dark themes.
- **Wave 2 (System Utilities):** `devices.app`, `power.app`, `zones.app`, `secrets.app`, `config-inspector.app` — adopt `Begin_Form` / `Begin_Flow_Row` / `Begin_Action_Bar`, apply the Pre-Ship UX Checklist, add `Layout_Healthy` hosted audit gates, and remove remaining manual control placement.
