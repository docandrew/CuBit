#!/usr/bin/env bash
# Build & link bcachefs.svc for x86_64-unknown-cubit (SYSV ABI, zero libc/libgnat).
# Run inside `nix develop` from the repository root or userspace/services/bcachefs.
set -euo pipefail
cd "$(dirname "$0")"
svc_dir=$PWD
repo_dir=$(realpath ../../..)
build_dir="$svc_dir/build"
mkdir -p "$build_dir"

if [ ! -d "$repo_dir/tests/bcachefs-spike/target/bcachefs-src" ]; then
    bash "$repo_dir/tests/bcachefs-spike/prepare-bcachefs.sh"
fi

ccl_manifest="$repo_dir/userspace/ccl/build/manifest/ccl-manifest"
if [ ! -x "$ccl_manifest" ]; then
    echo "Building ccl-manifest..."
    make -C "$repo_dir/kernel" ccl-manifest
fi

"$ccl_manifest" \
    "$repo_dir/userspace/ccl/catalogs/native-runtime-services.ccl" \
    "$svc_dir/manifest.ccl" \
    --rust-output "$build_dir/bindings.rs" > "$build_dir/manifest.S"
as_bin=${CUBIT_BINUTILS:+$CUBIT_BINUTILS/bin/}as
objcopy_bin=${CUBIT_BINUTILS:+$CUBIT_BINUTILS/bin/}objcopy
"$as_bin" --64 "$build_dir/manifest.S" -o "$build_dir/manifest.o"

export CUBIT_BINDINGS_DIR="$build_dir"
export CARGO_TARGET_DIR="$svc_dir/target"
export RUSTFLAGS="--cfg getrandom_backend=\"rdrand\" -C force-frame-pointers=yes -C code-model=small -C relocation-model=static -C link-arg=-u__cubit_startup_check -C link-arg=-T$repo_dir/userspace/c/link.ld -C link-arg=-zstack-size=1048576 -C link-arg=--build-id=sha1 -C link-arg=$build_dir/manifest.o"

bash "$repo_dir/userspace/rust/std/cargo-cubit.sh" sh -c \
    'cargo build --offline --release -Zbuild-std=std,panic_abort -Zbuild-std-features=compiler-builtins-mem -Zjson-target-spec --target "$CUBIT_RUST_TARGET"'

cp "$CARGO_TARGET_DIR/x86_64-unknown-cubit/release/cubit-bcachefs-service" "$build_dir/bcachefs.debug.svc"
"$objcopy_bin" --strip-debug "$build_dir/bcachefs.debug.svc" "$build_dir/bcachefs.svc"

ls -lh "$build_dir/bcachefs.debug.svc" "$build_dir/bcachefs.svc"
size "$build_dir/bcachefs.svc"
