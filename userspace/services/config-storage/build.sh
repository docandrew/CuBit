#!/usr/bin/env bash
set -euo pipefail
arch=${CUBIT_ARCH:-${ARCH:-x86_64}}
# Resolved before any cd, while a relative $0 still names this script.
repo_root=$(git -C "$(dirname "$0")" rev-parse --show-toplevel)
if [ "$arch" = "x86_64" ]; then
    gprbuild_config=${CUBIT_NATIVE_GPRBUILD_CONFIG:-$(make -s --no-print-directory -C "$repo_root/kernel" print-native-gprbuild-config)}
fi
cd "$(dirname "$0")"
service_dir=$PWD
repo_dir=$(realpath ../../..)
probe_dir="$repo_dir/tests/config-turso/native"
if [ "${CUBIT_NO_ALIRE:-0}" = "1" ] || [ "$(uname -s)" = "Darwin" ] || ! command -v alr >/dev/null 2>&1; then
    alr=()
else
    alr=(alr exec --)
fi
case "$arch" in
    x86_64)
        build_dir="$service_dir/build"
        as_bin=${CUBIT_BINUTILS:+$CUBIT_BINUTILS/bin/}as
        ld_bin=${CUBIT_BINUTILS:+$CUBIT_BINUTILS/bin/}ld
        objcopy_bin=${CUBIT_BINUTILS:+$CUBIT_BINUTILS/bin/}objcopy
        as_flags=(--64)
        ld_flags=()
        rust_target_name="x86_64-unknown-cubit"
        rust_target_json="$repo_dir/userspace/rust/std/x86_64-unknown-cubit.json"
        runtime_lib="$repo_dir/userspace/runtime/adalib/libgnat-user.a"
        export RUSTFLAGS='--cfg getrandom_backend="rdrand" --cfg polyval_force_soft --cfg aes_force_soft -C code-model=small -C relocation-model=static'
        ;;
    aarch64)
        build_dir="$service_dir/build-aarch64"
        as_bin=${CUBIT_AARCH64_BINUTILS:+$CUBIT_AARCH64_BINUTILS/bin/}as
        ld_bin=${CUBIT_AARCH64_BINUTILS:+$CUBIT_AARCH64_BINUTILS/bin/}ld
        objcopy_bin=${CUBIT_AARCH64_BINUTILS:+$CUBIT_AARCH64_BINUTILS/bin/}objcopy
        as_flags=()
        ld_flags=(-z max-page-size=4096)
        rust_target_name="aarch64-unknown-cubit"
        rust_target_json="$repo_dir/userspace/rust/std/aarch64-unknown-cubit.json"
        runtime_lib="$repo_dir/userspace/runtime-aarch64/adalib/libgnat-user.a"
        gprbuild_libexec="$(dirname "$(command -v gprbuild)")/../libexec/gprbuild"
        gprbuild_config="--config=$repo_dir/userspace/toolchain/gnat-15-aarch64.cgpr -XCUBIT_AARCH64_GNAT=$CUBIT_AARCH64_GNAT -XCUBIT_AARCH64_BINUTILS=$CUBIT_AARCH64_BINUTILS -XCUBIT_GPRBIND=$gprbuild_libexec/gprbind -XCUBIT_GPRLIB=$gprbuild_libexec/gprlib -XCUBIT_RUNTIME=$repo_dir/userspace/runtime-aarch64 -XCUBIT_SOURCE_ROOT=$repo_dir"
        export RUSTFLAGS='--cfg getrandom_backend="custom" --cfg polyval_force_soft --cfg aes_force_soft -C code-model=small -C relocation-model=static'
        ;;
    *)
        echo "Unsupported ARCH/CUBIT_ARCH: $arch (expected x86_64 or aarch64)" >&2
        exit 1
        ;;
esac
mkdir -p "$build_dir"
cd "$repo_dir/kernel"
# The runtime, CuAlloc in it, is make's (kernel/Makefile user_runtime, which
# runs first): rebuilding its library here would remake libgnat-user.a
# without the allocator objects make adds to it. One allocator per
# process, from the runtime (BUG-009).
# The manifest first: the Ada host's generated Startup package (its typed
# "config" entry and the startup check, CAP-003) comes with it.
mkdir -p "$build_dir/generated"
"$repo_dir/userspace/ccl/build/manifest/ccl-manifest" \
    "$repo_dir/userspace/ccl/catalogs/native-runtime-services.ccl" \
    "$service_dir/manifest.ccl" --rust-output "$build_dir/bindings.rs" \
    --startup-output "$build_dir/generated/startup.ads" > "$build_dir/manifest.S"
"$as_bin" "${as_flags[@]}" "$build_dir/manifest.S" -o "$build_dir/manifest.o"
"${alr[@]}" gprbuild $gprbuild_config -XCUBIT_ARCH="$arch" -p -P ../userspace/services/config-storage/worker_host.gpr
cd "$service_dir"
bash "$probe_dir/prepare-turso.sh"
export CUBIT_BINDINGS_DIR="$build_dir"
export CARGO_TARGET_DIR="$build_dir/cargo"
CUBIT_ARCH="$arch" bash "$repo_dir/userspace/rust/std/cargo-cubit.sh" cargo build --manifest-path "$service_dir/Cargo.toml" \
    --locked --offline --release --target "$rust_target_json" -Zjson-target-spec \
    -Zbuild-std=std,panic_abort -Zbuild-std-features=compiler-builtins-mem -j4
"$ld_bin" -nostdlib -static -u __cubit_startup_check --build-id=sha1 -z noexecstack -z stack-size=16777216 \
    "${ld_flags[@]}" -T "$repo_dir/userspace/c/link.ld" \
    --start-group "$build_dir/cargo/$rust_target_name/release/libcubit_config_storage.a" \
    "$build_dir/ada-lib/libconfig_storage_host.a" \
    "$runtime_lib" \
    --end-group "$build_dir/manifest.o" -o "$build_dir/config-storage.debug.svc"
"$objcopy_bin" --strip-debug "$build_dir/config-storage.debug.svc" "$build_dir/config-storage.svc"
