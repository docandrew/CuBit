#!/usr/bin/env bash
# Build the debugger's Rust demo target (DBG-001) with CuBit's std
# (userspace/rust/std/README.md), as build-hello.sh builds rust-std-hello.
# Run in the Nix shell from anywhere; writes
# userspace/rust/build/debug-demo-rs.app (unstripped: image staging splits
# the debug file by build-id).
set -euo pipefail
cd "$(dirname "$0")"
R=$(realpath ../../rust)
arch=${CUBIT_ARCH:-${ARCH:-x86_64}}
case "$arch" in
    x86_64)
        B=$R/build
        as_bin=${CUBIT_BINUTILS:+$CUBIT_BINUTILS/bin/}as
        as_flags=(--64)
        target_name=x86_64-unknown-cubit
        link_flags=()
        ;;
    aarch64)
        B=$R/build-aarch64
        as_bin=${CUBIT_AARCH64_BINUTILS:+$CUBIT_AARCH64_BINUTILS/bin/}as
        as_flags=()
        target_name=aarch64-unknown-cubit
        link_flags=(-C link-arg=-z -C link-arg=max-page-size=4096)
        ;;
    *)
        echo "Unsupported ARCH/CUBIT_ARCH: $arch (expected x86_64 or aarch64)" >&2
        exit 1
        ;;
esac
mkdir -p "$B/debug-demo-rs-manifest"
../../ccl/build/manifest/ccl-manifest ../../ccl/catalogs/native-runtime-services.ccl \
    manifest.ccl > "$B/debug-demo-rs-manifest/manifest.S"
"$as_bin" "${as_flags[@]}" "$B/debug-demo-rs-manifest/manifest.S" -o "$B/debug-demo-rs-manifest/manifest.o"
CARGO_TARGET_DIR="$B/debug-demo-rs" \
CUBIT_ARCH="$arch" \
RUSTFLAGS="-C link-arg=-T$(realpath ../../c/link.ld) -C link-arg=-zstack-size=1048576 -C link-arg=--build-id=sha1 -C link-arg=$B/debug-demo-rs-manifest/manifest.o -C force-unwind-tables=yes ${link_flags[*]}" \
bash "$R/std/cargo-cubit.sh" sh -c 'cargo build --offline -Zbuild-std=std,panic_abort \
    -Zjson-target-spec --target "$CUBIT_RUST_TARGET" --release'
cp "$B/debug-demo-rs/$target_name/release/debug-demo-rs" "$B/debug-demo-rs.app"
echo "built $B/debug-demo-rs.app"
