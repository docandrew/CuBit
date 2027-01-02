# CuBit Control Language (CCL) Integration

> **Canonical Design & Roadmap:** See [`docs/ccl-platform-architecture.md`](../../docs/ccl-platform-architecture.md), which supersedes earlier CCL notes and defines the unified Workspace app, Component Interface model, LAN Storehouse upgrade flow, and Config/Infrastructure-as-CAD roadmap.  
> **Complements:** [`docs/on-demand-components.md`](../../docs/on-demand-components.md), [`docs/typed-models-and-agents.md`](../../docs/typed-models-and-agents.md), and [`docs/trust-domains-principals.md`](../../docs/trust-domains-principals.md).

## Core vs. CuBit Integration Split

The language, type/unit/ownership checker, `WHERE` constraint prover, reactive
circuit engine, and freestanding SPARK bytecode VM live in the external
zero-dependency repository **`cubit-os/ccl`** (pinned as the `ccl` flake input
in [`flake.nix`](../../flake.nix)).

This directory (`userspace/ccl/`) contains **CuBit OS bindings and tooling**
built on top of that core:

| Path | Role |
|---|---|
| `src/` | CuBit-specific interfaces (`ccl-interfaces-*.ad[sb]`), `CCL.IPC` wire/patchbay/client/server packages, manifest/setting codecs, `CCL.Cubit_Failures`, and service bindings. |
| `catalogs/` | Canonical service catalogs (`bootstrap-services.ccl`, `driver-services.ccl`, `native-runtime-services.ccl`) backed by `CuBit.Foundation.Authority_Policy`. |
| `interfaces/` & `modules/` | Declarative `.ccl` interface contracts (including `executable-manifest.ccl`) and CuBit CCL modules. |
| `apps/` | CuBit userspace executables (`ccl-console`, `ccl-workbench`, `ccl-vm`, `ccl-control`, `ccl-remote`, `agent`) — with `ccl-console` and `ccl-workbench` scheduled to merge into the unified Workspace app (Milestone M1). |
| `tools/` | Hosted developer & verification tools (`ccl-ui-preview` SDL preview, `ccl-observatory`, `cubit-bridge-ui`, manifest/config/image/sign tooling). |
| `persistence/` & `remote/` | Persistent object storage helpers and remote execution protocol adapters. |
| `services/` & `tests/` | Regression test host services and native/in-guest CCL test suites. |

## Building & Testing (Nix Development Environment)

All commands below run from the CuBit repository root inside `nix develop`:

```sh
# Linux-hosted unit, IPC, VM, and console regressions
nix develop -c make -C kernel ccl-test-native
nix develop -c tests/ccl-console/run.sh
nix develop -c python3 tests/ccl-source-lists/check.py

# Linux-hosted UI preview (SDL2) for the Console and Workbench views
nix develop -c make -C kernel ccl-ui-preview

# Native freestanding CuBit x86_64 builds
nix develop -c make -C kernel ccl-console ccl-workbench ccl-vm ccl-run ccl-config

# Live CuBit QEMU headless VM integration test
nix develop -c tests/headless/run.sh --test ccl-vm --timeout 25
```

For standalone CCL CLI usage, the static `libccl.a` SDK, and core SPARK proof
targets (`make prove-core`, `prove-verifier`, `prove-stacks`, etc.), see the
`cubit-os/ccl` repository README.
