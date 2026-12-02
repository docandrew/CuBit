#!/usr/bin/env bash
# Test-only PKI for the ladybird-https headless test, generated under
# tests/ladybird/build/pki (git-ignored; no keys are committed), fresh for
# every run. ECDSA P-256, leaves for the IP address the guest reaches the
# host at (QEMU's user networking: 10.0.2.2).
#   ca          the test's root: the guest's certificate parameter names a
#               bundle holding only it (ca.pem)
#   good        10.0.2.2, issued by ca
#   other-ca    a root the guest's bundle lacks
#   untrusted   10.0.2.2, issued by other-ca
set -euo pipefail
dir="$(cd "$(dirname "$0")/.." && pwd)/build/pki"
rm -rf "$dir"
mkdir -p "$dir"
cd "$dir"
guest_host_address=10.0.2.2

cat > ca.cnf <<'CNF'
[v3_ca]
basicConstraints = critical, CA:TRUE
keyUsage = critical, keyCertSign, cRLSign
subjectKeyIdentifier = hash
CNF

make_ca() { # name common-name
    openssl ecparam -name prime256v1 -genkey -noout -out "$1.key"
    openssl req -new -x509 -key "$1.key" -sha256 -days 30 \
        -subj "/O=CuBit Test/CN=$2" -extensions v3_ca -config ca.cnf \
        -out "$1.pem" 2>/dev/null
}

make_leaf() { # name issuer
    openssl ecparam -name prime256v1 -genkey -noout -out "$1.key"
    openssl req -new -key "$1.key" -subj "/CN=$guest_host_address" -out "$1.csr" 2>/dev/null
    cat > "$1.cnf" <<CNF
[v3_leaf]
basicConstraints = critical, CA:FALSE
keyUsage = critical, digitalSignature
extendedKeyUsage = serverAuth
subjectAltName = IP:$guest_host_address
subjectKeyIdentifier = hash
authorityKeyIdentifier = keyid:always
CNF
    openssl x509 -req -in "$1.csr" -CA "$2.pem" -CAkey "$2.key" \
        -set_serial "0x$(openssl rand -hex 16)" -sha256 -days 30 \
        -extfile "$1.cnf" -extensions v3_leaf -out "$1.pem" 2>/dev/null
    rm -f "$1.csr"
}

make_ca ca "CuBit Ladybird Test Root"
make_ca other-ca "CuBit Ladybird Untrusted Root"
make_leaf good ca
make_leaf untrusted other-ca
echo "tests/ladybird: generated test PKI in $dir"
