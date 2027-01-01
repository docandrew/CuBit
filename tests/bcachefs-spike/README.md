# Bcachefs-in-Rust Spike (`x86_64-unknown-cubit`)

Experimental cross-compile and integration spike evaluating upstream Rust
Bcachefs (`koverstreet/bcachefs-tools` `v1.40.2`, rev `44e3d2b`) as an
isolated userspace filesystem service on CuBit.

## Licensing Boundary

Upstream Bcachefs is **GPL-2.0-only** (`SPDX-License-Identifier: GPL-2.0`),
while CuBit's Ada services (`filesystem.svc`) are **GPL-3.0-or-later**.
Bcachefs runs in an isolated userspace process behind CuBit IPC with zero
`libgnat-user.a` or `libc.a` linkage. All CuBit Rust glue linked into
`bcachefs-spike.app` (`userspace/rust/cubit`, `moto-rt-cubit`, `cubit_start.S`,
`link.ld`) is `MIT OR Apache-2.0`.

## Stage 1 & Stage 2 Design

- **Patch surface:** 25 files ([cubit.patch](cubit.patch)) against upstream
  Rust (`fs/`, `sched/`, `os/linux_user/`).
- **Zero C dependencies:** Skips `bindgen`, `libzstd`, `liblz4`, `zlib`,
  `libc`, `rustix`, `io-uring`, `backtrace`, and `linux-keyutils` on
  `target_os = "cubit"`.
- **Scheduler:** Uses `corosensei` (`default-features = false`) with a custom
  CuBit `HeapStack`, native CuBit futexes (`SYS_WAIT_ONE` / `SYS_WAKE` on
  `PRIVATE_WORD`), and the mapped CuBit millisecond clock.
- **Stage 2 QEMU Verification (`tests/headless/run.sh --test bcachefs-spike`):**
  - Formats an uncompressed 128 MiB bcachefs image via [make-image.sh](make-image.sh)
    and attaches it at `@nvme:1/bcachefs.img`.
  - Streams `println!` logs through the pure-Rust `cubit::logstore` ring
    publisher (`logstore.svc` -> QEMU `test-console`).
  - Exercises `CubitBlockBackend` over `filesystem.svc` IPC using a single
    reusable 64 KiB `CAP_MEMORY` loan.
  - Verifies concurrent `corosensei` kthread scheduling (`schedule()` + timer
    sleep), `OpenFs::open`, reading `/hello.txt`, creating/writing/flushing
    `/cubit-rw.txt` (12 KiB), reopening and verifying persistence, and
    sampling live RSS via `process-observer`.

## Reproducing

```bash
# Inside `nix develop` from repository root:
bash tests/bcachefs-spike/build.sh
bash tests/headless/run.sh --test bcachefs-spike
```
