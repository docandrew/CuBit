#!/usr/bin/env bash
# Build The One True CuBitOS Live + Install UEFI ISO (kernel/cubit.iso).
set -euo pipefail
root=$(cd "$(dirname "$0")/../.." && pwd)
cd "$root/kernel"

rom_args=()
output=cubit.iso
profile=../images/cubit-live.ccl
extra_inputs=(
    --install-efi isodir/boot/install-bootx64.efi
    --install-initrd isodir/boot/installed-initrd.img
    --install-startup ../tests/hardware/init-installed.ccl
    --install-live-root
)

if [[ -n ${SAMEBOY_ROMS_DIR:-} ]]; then
    rom_args=(--private-rom-dir "$SAMEBOY_ROMS_DIR")
fi

# Auto-detect local CuBit Secure Boot PKI (~/.config/cubit/secureboot) unless
# explicitly disabled (CUBIT_SECUREBOOT_PKI=none) so BOOTX64.EFI is signed and
# EFI/CUBIT/KEYS/{DB,KEK,PK}.AUT + CA.FPR are staged for UEFI Setup Mode.
sb_pki=${CUBIT_SECUREBOOT_PKI:-}
if [[ -z $sb_pki && -f "${HOME}/.config/cubit/secureboot/DB.AUT" && -f "${HOME}/.config/cubit/secureboot/KEK.AUT" && -f "${HOME}/.config/cubit/secureboot/PK.AUT" ]]; then
    sb_pki="${HOME}/.config/cubit/secureboot"
fi
if [[ -n $sb_pki && $sb_pki != none ]]; then
    extra_inputs+=(--secureboot-pki "$sb_pki")
fi

# Optional output filename override inside kernel/ (never an arbitrary path).
if [[ -n ${CUBIT_LIVE_OUTPUT:-} ]]; then
    case "$CUBIT_LIVE_OUTPUT" in
        *[!a-zA-Z0-9._-]*|.*|-*) echo 'Invalid CUBIT_LIVE_OUTPUT basename' >&2; exit 2 ;;
        *.iso|*.img) output=$CUBIT_LIVE_OUTPUT ;;
        *) echo 'CUBIT_LIVE_OUTPUT must end in .iso or .img' >&2; exit 2 ;;
    esac
fi

# Ladybird browser (LADYBIRD_STAGE): nine signed executables on @cd:0 plus
# /ladybird/ and /ladybird-profile/ seeded into the live RAM root.
ladybird_stage=${LADYBIRD_STAGE:?LADYBIRD_STAGE directory required (cubit-ladybird/scripts/stage-frontend.sh)}
test -d "$ladybird_stage/ladybird" || {
    echo "build-live: LADYBIRD_STAGE=$ladybird_stage lacks ladybird/" >&2
    exit 1
}
for lb in browser hub webcontent requestserver compositor imagedecoder mediaserver videodecoderserver audioserver; do
    lb_app="$ladybird_stage/ladybird-$lb.app"
    test -s "$lb_app" || {
        echo "build-live: LADYBIRD_STAGE=$ladybird_stage lacks ladybird-$lb.app" >&2
        exit 1
    }
    extra_inputs+=(--input "ladybird-$lb=$lb_app")
done

# Refresh live RAM root, installer payload, and signatures.
make LADYBIRD_STAGE="${LADYBIRD_STAGE:-}" CUBIT_DEV_MTLS_DIR="${CUBIT_DEV_MTLS_DIR:-}" LIVE_MODEL_GGUF="${LIVE_MODEL_GGUF:-}" \
    install-efi installed-initrd installer install-app logstore boot-logs logs ccl-console laptop_live_rw.img
make sign-programs

intel_blob=$(nix eval --raw --file ../tests/intel-gpu/firmware-source.nix blob)
intel_license=$(nix eval --raw --file ../tests/intel-gpu/firmware-source.nix license)
mesa_notices=$(cat ../userspace/mesa/build/notice-path)
test -s "$mesa_notices/MESA-SOURCE.tar.gz"

python3 ../userspace/ccl/tools/ccl-image/realize.py "$profile" \
    --input "intel-guc=$intel_blob" \
    --input "intel-firmware-license=$intel_license" \
    --input "doom-wad=${1:?DOOM WAD path required}" \
    --input "sameboy-license=${SAMEBOY_SRC:?run in nix develop}/LICENSE" \
    --input "openlibm-notices=${SAMEBOY_LIBM_NOTICES:?run in nix develop}" \
    --input "mesa-notices=$mesa_notices" \
    "${extra_inputs[@]}" \
    --import "cubit-signing-ca=${CUBIT_SIGNING:?the signing directory (make -C kernel signing-key)}/builder-ca.der" \
    "${rom_args[@]}" --audit-usb --output "$output"
