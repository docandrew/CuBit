#!/usr/bin/env bash
# Build & link the experimental Bcachefs-in-Rust probe for x86_64-unknown-cubit.
# Run inside `nix develop` from the repository root.
set -euo pipefail
cd "$(dirname "$0")"
spike_dir=$PWD
repo_dir=$(realpath ../..)
build_dir="$spike_dir/target/native"
mkdir -p "$build_dir"

if [ ! -d "$spike_dir/target/bcachefs-src" ]; then
    bash "$spike_dir/prepare-bcachefs.sh"
fi

ccl_manifest="$repo_dir/userspace/ccl/build/manifest/ccl-manifest"
if [ ! -x "$ccl_manifest" ]; then
    echo "Building ccl-manifest..."
    make -C "$repo_dir/kernel" ccl-manifest
fi

"$ccl_manifest" \
    "$repo_dir/userspace/ccl/catalogs/native-runtime-services.ccl" \
    "$spike_dir/manifest.ccl" \
    --rust-output "$build_dir/bindings.rs" > "$build_dir/manifest.S"
as_bin=${CUBIT_BINUTILS:+$CUBIT_BINUTILS/bin/}as
objcopy_bin=${CUBIT_BINUTILS:+$CUBIT_BINUTILS/bin/}objcopy
"$as_bin" --64 "$build_dir/manifest.S" -o "$build_dir/manifest.o"

export CUBIT_BINDINGS_DIR="$build_dir"
export CARGO_TARGET_DIR="$spike_dir/target/cargo"
export RUSTFLAGS="--cfg getrandom_backend=\"rdrand\" -C force-frame-pointers=yes -C code-model=small -C relocation-model=static -C link-arg=-u__cubit_startup_check -C link-arg=-T$repo_dir/userspace/c/link.ld -C link-arg=-zstack-size=1048576 -C link-arg=--build-id=sha1 -C link-arg=$build_dir/manifest.o"

bash "$repo_dir/userspace/rust/std/cargo-cubit.sh" sh -c \
    'cargo build --offline --release -Zbuild-std=std,panic_abort -Zbuild-std-features=compiler-builtins-mem -Zjson-target-spec --target "$CUBIT_RUST_TARGET"'

cp "$CARGO_TARGET_DIR/x86_64-unknown-cubit/release/cubit-bcachefs-spike" "$build_dir/bcachefs-spike.debug.app"
"$objcopy_bin" --strip-debug "$build_dir/bcachefs-spike.debug.app" "$build_dir/bcachefs-spike.app"

ls -lh "$build_dir/bcachefs-spike.debug.app" "$build_dir/bcachefs-spike.app"
size "$build_dir/bcachefs-spike.app"
