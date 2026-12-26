# CuBit working rules

- Use the Nix development environment for builds, tests, and SPARK proofs.
- Obsolete experimental interfaces and implementations may be removed when
  replacing them. Do not carry compatibility aliases, dead syscalls, or backup
  implementations just to preserve an undeployed ABI; Git holds the history.
  Keep removals scoped to the work at hand and explain material removals.
- Preserve unrelated working-tree changes. Do not commit or push unless asked.
- Clearly distinguish Linux-hosted demonstrations from live CuBit integration,
  and proved properties from assumptions and regression-tested behavior.
- When sharing this checkout with another agent, follow `coordination/README.md`,
  maintain your own ownership note, and check the other notes before shared
  edits. Native builds/ISO generation/headless tests use the shared build lock.
- **NEVER hand-roll service/driver/headless-app main loops, raw hex authority
  tags, or mismatched IPC loan rights.** Always build new and updated services
  (`*.svc`), drivers (`*.drv`), and headless/background apps (`*.app`) on the
  universal `CuBit.Foundation.*` generics under `userspace/lib/foundation/`
  (`CuBit.Foundation.Service`, `CuBit.Foundation.Driver` +
  `CuBit.Foundation.Poll_Until` bounded monotonic MMIO probes, and
  `CuBit.Foundation.App`, alongside `CuBit.UI.App` for GUI apps and
  specialized device-class generics like `CuBit.Block_Driver` or future GPU
  driver generics) so logstore routing, `Process_Events.Serve_Defaults`, mandatory
  `Stop`/`Quiesce`, automatic carried-handle cleanup, and bounded waits come by
  construction. Define named capability roles in
  `userspace/ccl/catalogs/native-runtime-services.ccl` backed by
  `CuBit.Foundation.Authority_Policy` (zero duplicated raw hex `authorityTag`
  literals or ad-hoc `pkgId`/`Target_Domain` if-ladders in `procmgr`), share
  per-operation `Loan_Access` (`None | Read_Only | Read_Write`) and `Wipe_Loan`
  contracts through `CuBit.Foundation.Operation_Contract` and canonical typed
  clients (`CuBit.Secrets.Client`, `CuBit.Bluetooth.Client`,
  `CuBit.Camera.Client`), preserve distinct protocol refusals all the way to UI
  status strings, and verify changes with `./tests/foundation/run.sh --prove`
  (`CuBit.Foundation.Audit`).
- **NEVER hand-roll UI widgets.** Always inspect `userspace/lib/ui/` first and
  build CuBit UI — across both client apps and compositor modals/chrome — with
  the standard `CuBit.UI.*` widget toolkit (`CuBit.UI`, `CuBit.UI.Boxes`,
  `CuBit.UI.Boxes.Render`, `CuBit.UI.Widgets`, `CuBit.UI.Tables`,
  `CuBit.UI.Lists`, `CuBit.UI.Trees`, `CuBit.UI.Tree_Tables`,
  `CuBit.UI.Editor` / `CuBit.UI.Editor_Clipboard`, `CuBit.UI.Tab_Strips`,
  `CuBit.UI.Menus`, `CuBit.UI.Tooltips`, `CuBit.UI.Context_Help`,
  `CuBit.UI.File_Dialogs`, `CuBit.UI.Message_Dialogs`,
  `CuBit.UI.Control_Renderer`, `CuBit.UI.Keycaps` / `CuBit.UI.Keycap_Renderer`,
  `CuBit.UI.Icons`, `CuBit.UI.Icon_Catalogs`, `CuBit.UI.Stock_Icons`,
  `CuBit.UI.Icon_Badges`). Never hand-roll tables, text inputs, buttons, tabs,
  lists, scrollbars, info chips, or flat colored boxes in apps — hand-rolled
  widgets silently drop standard behavior like draggable column dividers,
  truncated-text hover tooltips, cursor/selection/clipboard editing, focus
  rings, and keyboard navigation. If a toolkit widget lacks a feature you need,
  extend the toolkit widget in `userspace/lib/ui/` so every app benefits rather
  than building a one-off copy. CuBit UX is NOT a "flat" style: use themed 3D
  beveled widgets (raised/sunken bevels, gradients, focus rings, hover/pressed
  states) and raised shortcut keycaps rather than flat colored boxes or
  plain-text shortcut hints. Follow the
  [CuBit Human Interface Guidelines](userspace/lib/ui/HIG.md): lay out forms
  with `Begin_Scroll`, `Begin_Section`, `Begin_Form` / `Begin_Form_Row`,
  `Begin_Flow_Row`, and `Begin_Action_Bar`; instant-apply ordinary preferences
  (reserve `Revert`/`Apply` footers for risky display or destructive changes);
  and verify views with `CuBit.UI.Test_Audit.Layout_Healthy` across default and
  minimum window sizes in both Light and Dark themes. Modals must dynamically
  resize to fit their widgets and support keyboard navigation (arrow keys /
  Tab / Enter).
- Use unique, strong Ada types wherever possible (distinct derived scalar/modular
  types, tight range subtypes, enumerations, and discriminated records for
  physical units, identifiers, handles, and protocol values — e.g., `Kilohertz`,
  `Millihertz`, `Extent`, `Millimetres`, `Process_ID` rather than raw
  `Unsigned_32`, `Unsigned_64`, or `Integer`). Let the compiler and SPARK
  enforce unit and domain boundaries rather than relying on naming conventions.
- Keep labels short. Put optional explanations in the standard blue
  `more-info` speech bubble beside the relevant control. Use
  `CuBit.UI.Context_Help.Button` in Ada or `(ui.more-info "…")` in CCL
  Workbench. Write a short first line for the hover or keyboard-focus
  tooltip. Put additional detail on subsequent lines for the modal opened
  by click or Enter. Keep required instructions, errors, safety warnings
  and the consequences of destructive actions visible without interaction.
  See the [contextual help guide](assets/symbols/README.md#contextual-help).
- Use FIPS 140-3 approved cryptographic algorithms and **crypto agility** by
  default across CuBit (including `secrets.svc` at-rest encryption, key
  derivation, mTLS, SSH, and signing — e.g., AES-256-GCM, SHA-256/384/512,
  HMAC-SHA256/384, HKDF, PBKDF2-HMAC-SHA256/384, ECDH/ECDSA P-384/P-256,
  Ed25519 per FIPS 186-5, **ML-KEM-768/1024 per FIPS 203**, and **ML-DSA per
  FIPS 204**, DRBG). Continue building on SPARKTLS / SPARKTLSCrypto (intended
  for future FIPS validation), sticking strictly to its FIPS-approved
  algorithms by default (e.g., AES-GCM rather than ChaCha20-Poly1305),
  designing protocols with clean algorithm negotiation/pluggability so PQC
  (ML-KEM hybrid KEX, ML-DSA certs/signatures) and P-384+ can be preferred
  wherever peers support them, keeping future defense adoption clean.
