#!/usr/bin/env bash
# Target binutils wrapper for Mesa's CuBit cross-file (ar/strip).
# Uses CUBIT_BINUTILS when set, else cross-gcc's unwrapped binutils, else PATH.
set -euo pipefail
arch=${CUBIT_ARCH:-x86_64}
if [[ ${1:-} == --arch ]]; then
    arch=${2:?arch required}; shift 2
fi
tool=${1:?ar or strip required}; shift
case $tool in ar|strip) ;; *) exit 2 ;; esac
case $arch in
    x86_64)
        target=x86_64-unknown-linux-musl
        binutils_env=${CUBIT_BINUTILS:-}
        cross_file_rel=userspace/libc/build/cross-gcc
        ;;
    aarch64)
        target=aarch64-unknown-linux-musl
        binutils_env=${CUBIT_AARCH64_BINUTILS:-}
        cross_file_rel=userspace/libc/build-aarch64/cross-gcc
        ;;
    *)
        echo "Unsupported arch: $arch" >&2; exit 2 ;;
esac
if [[ -n $binutils_env ]]; then
    if [[ -x $binutils_env/bin/$tool ]]; then
        exec "$binutils_env/bin/$tool" "$@"
    fi
    exec "$binutils_env/bin/$target-$tool" "$@"
fi
root=$(cd "$(dirname "$0")/../.." && pwd)
cross_file=$root/$cross_file_rel
if [[ -f $cross_file ]]; then
    cross=$(cat "$cross_file")
    ld_wrapper=$(readlink -f "$cross/bin/$target-ld")
    binutils=$(cat "$(dirname "$(dirname "$ld_wrapper")")/nix-support/orig-bintools")
    exec "$binutils/$target/bin/$tool" "$@"
fi
exec "$tool" "$@"
