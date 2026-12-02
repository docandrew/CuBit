#!/usr/bin/env bash
#  Hosted tests for CuBit.Libc_Confinement_Views (<cubit/confinement.h>):
#  the conversions, and the C header's layout against the Ada one.
#  --prove also runs gnatprove (level 2) on the view.
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
cd "$here/../../kernel"
alr exec -- gprbuild -p -q -P "$here/confinement.gpr"
"$here/build/main" > "$here/build/ada-layout.txt"
gcc -std=c11 -Wall -Werror -I "$here/../../userspace/libc/overlay/include" \
    -o "$here/build/layout" "$here/layout.c"
"$here/build/layout" > "$here/build/c-layout.txt"
g++ -std=c++20 -Wall -Werror -fsyntax-only -x c++ -I "$here/../../userspace/libc/overlay/include" \
    "$here/layout.c"
grep -v '^layout ' "$here/build/ada-layout.txt"
if ! diff <(grep '^layout ' "$here/build/ada-layout.txt") "$here/build/c-layout.txt"; then
    echo "FAIL: the C header's layout differs from CuBit.Libc_Confinement_Views'"
    exit 1
fi
grep -q '^PASS' "$here/build/ada-layout.txt"
echo "confinement: layout agrees (C and C++)"
if [[ ${1:-} == --prove ]]; then
    alr exec -- gnatprove -P "$here/confinement.gpr" -u cubit-libc_confinement_views.adb \
        --level=2 -j2 --checks-as-errors=on
fi
