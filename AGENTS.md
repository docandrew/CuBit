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
- Always build CuBit UI — across both client apps and compositor modals/chrome —
  with the CuBit widget toolkit for a consistent look and feel (`CuBit.UI`,
  `CuBit.UI.Widgets`, `CuBit.UI.Message_Dialogs`, `CuBit.UI.Control_Renderer`,
  `CuBit.UI.Keycaps` / `CuBit.UI.Keycap_Renderer`), never hand-rolled flat
  boxes or ad-hoc buttons. CuBit UX is NOT a "flat" style: use themed 3D
  beveled widgets (raised/sunken bevels, gradients, focus rings, hover/pressed
  states) and raised shortcut keycaps rather than flat colored boxes or
  plain-text shortcut hints. Modals must dynamically resize to fit their
  widgets and support keyboard navigation (arrow keys / Tab / Enter).
