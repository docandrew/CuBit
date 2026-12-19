#!/usr/bin/env bash
# Hosted tests for Studio Recorder & Mixer (audio-mixer.app, APP-010.9).
set -euo pipefail
here="$(cd "$(dirname "$0")" && pwd)"
root="$(cd "$here/../.." && pwd)"
shots="${MIXER_SCREENSHOTS:-$here/build/screenshots}"
mkdir -p "$here/build/source" "$shots"

for unit in cubit.ads cubit-locale.ads cubit-locale.adb; do
  cmp -s "$root/userspace/runtime/gnat/$unit" "$here/build/source/$unit" ||
    cp "$root/userspace/runtime/gnat/$unit" "$here/build/source/"
done

make -C "$root/userspace/rust" fonts-host >/dev/null
(cd "$root/kernel" && alr exec -- gprbuild -p -q -j8 -P "$here/audio_mixer_tests.gpr")

rm -f "$here"/build/*.ppm
cd "$here"
build/audio_mixer_tests "$@"

# Independently verify the exported 48 kHz 16-bit PCM WAV with Python's wave module!
python3 - "$here/build/exported_chapter.wav" <<'PY'
import sys, wave
with wave.open(sys.argv[1], "rb") as w:
    assert w.getnchannels() == 2, w.getnchannels()
    assert w.getsampwidth() == 2, w.getsampwidth()
    assert w.getframerate() == 48000, w.getframerate()
    assert w.getnframes() == 48000 * 3, w.getnframes()
print("  [PASS] Python wave module independently verified 48 kHz 16-bit stereo WAV")
PY

for f in "$here"/build/*.ppm; do
  python3 -c "import sys; from PIL import Image; Image.open(sys.argv[1]).save(sys.argv[2])" \
    "$f" "$shots/$(basename "${f%.ppm}").png"
  echo "screenshot: $shots/$(basename "${f%.ppm}").png"
done
