#!/usr/bin/env bash
#  Hosted tests of DNS_Message; --prove also runs gnatprove (level 1). Run in
#  the Nix shell from anywhere.
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
cd "$here/../../kernel"
alr exec -- gprbuild -p -q -P "$here/dns_codec_tests.gpr"
"$here/build/dns_tests"
if [[ ${1:-} == --prove ]]; then
    alr exec -- gnatprove -P "$here/dns_codec_tests.gpr" -u dns_message.adb -u name_bindings.adb -u cubit-name_provenance.adb \
        --level=1 -j2 --checks-as-errors=on
fi
