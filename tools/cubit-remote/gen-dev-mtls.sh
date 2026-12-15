#!/usr/bin/env bash
# Generate development ECDSA P-256 X.509 mTLS credentials for CuBit ccl-remote
# and cubit-remote (standard TLS 1.3 + X.509, zero custom crypto).
#
# Device files (provision into @system/tls/ on the CuBit disk):
#   remote-ca.der      Trusted Agent CA certificate (DER, for SPARKTLS.Cert_Verify.Load_Roots)
#   remote-server.der  CuBit device server certificate (DER, signed by CA)
#   remote-server.key  CuBit device ECDSA P-256 private scalar (raw 32-byte big-endian)
#
# Host / Agent files (pass to cubit-remote --tls-ca/--tls-cert/--tls-key):
#   remote-ca.pem      Trusted Agent CA certificate (PEM)
#   agent-client.pem   Trusted Agent client certificate (PEM, CN=<AGENT_CN>)
#   agent-client.key.pem Trusted Agent client private key (PEM)
#
# Negative-test files (signed by an untrusted Rogue CA):
#   rogue-client.pem / rogue-client.key.pem
set -euo pipefail
umask 077

OUT_DIR="${1:-./cubit-mtls-dev}"
AGENT_CN="${2:-claude-dev.agent.cubit.local}"
SERVER_CN="${3:-cubit.local}"
EXTRA_SANS="${4:-}"

mkdir -p "$OUT_DIR"
chmod 700 "$OUT_DIR"
WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT

# 1. Agent Root CA (ECDSA P-256)
cat >"$WORK/ca.cnf" <<'EOF'
[req]
distinguished_name = dn
x509_extensions = v3_ca
prompt = no
[dn]
CN = CuBit Dev Agent Root CA
O = CuBit
[v3_ca]
basicConstraints = critical, CA:TRUE
keyUsage = critical, keyCertSign, cRLSign
subjectKeyIdentifier = hash
EOF

openssl ecparam -name prime256v1 -genkey -noout -out "$WORK/ca.key.pem"
openssl req -new -x509 -sha256 -days 3650 \
  -key "$WORK/ca.key.pem" -config "$WORK/ca.cnf" \
  -out "$OUT_DIR/remote-ca.pem"
openssl x509 -in "$OUT_DIR/remote-ca.pem" -outform DER -out "$OUT_DIR/remote-ca.der"

SERVER_SANS="DNS:${SERVER_CN},DNS:localhost,IP:127.0.0.1,IP:10.0.2.15"
if [ -n "$EXTRA_SANS" ]; then
  SERVER_SANS="${SERVER_SANS},${EXTRA_SANS}"
fi

# 2. CuBit Device Server Certificate (ECDSA P-256)
cat >"$WORK/server.cnf" <<EOF
[req]
distinguished_name = dn
req_extensions = v3_srv
prompt = no
[dn]
CN = ${SERVER_CN}
O = CuBit
[v3_srv]
basicConstraints = critical, CA:FALSE
keyUsage = critical, digitalSignature
extendedKeyUsage = serverAuth
subjectAltName = ${SERVER_SANS}
EOF

openssl ecparam -name prime256v1 -genkey -noout -out "$OUT_DIR/remote-server.key.pem"
chmod 600 "$OUT_DIR/remote-server.key.pem"
openssl req -new -sha256 -key "$OUT_DIR/remote-server.key.pem" -config "$WORK/server.cnf" -out "$WORK/server.csr"
openssl x509 -req -sha256 -days 365 -in "$WORK/server.csr" \
  -CA "$OUT_DIR/remote-ca.pem" -CAkey "$WORK/ca.key.pem" -CAcreateserial -CAserial "$WORK/ca.srl" \
  -extfile "$WORK/server.cnf" -extensions v3_srv \
  -out "$OUT_DIR/remote-server.pem"
openssl x509 -in "$OUT_DIR/remote-server.pem" -outform DER -out "$OUT_DIR/remote-server.der"

# Extract exact 32-byte big-endian P-256 private scalar for SPARKTLS.Cert_Verify.Set_Identity
python3 - "$OUT_DIR/remote-server.key.pem" "$OUT_DIR/remote-server.key" <<'PY'
import re, subprocess, sys
key_pem, out_path = sys.argv[1], sys.argv[2]
text = subprocess.check_output(["openssl", "ec", "-in", key_pem, "-text", "-noout"], text=True)
m = re.search(r"priv:\s*((?:[0-9a-fA-F]{2}:?\s*)+)", text)
if not m:
    raise SystemExit("failed to parse ECDSA private scalar")
hex_str = re.sub(r"[^0-9a-fA-F]", "", m.group(1))
raw = bytes.fromhex(hex_str)
if len(raw) == 33 and raw[0] == 0:
    raw = raw[1:]
if len(raw) < 32:
    raw = (b"\x00" * (32 - len(raw))) + raw
if len(raw) != 32:
    raise SystemExit(f"expected 32-byte P-256 scalar, got {len(raw)} bytes")
with open(out_path, "wb") as f:
    f.write(raw)
PY
chmod 600 "$OUT_DIR/remote-server.key"

# 3. Trusted Agent Client Certificate (ECDSA P-256)
cat >"$WORK/client.cnf" <<EOF
[req]
distinguished_name = dn
req_extensions = v3_cli
prompt = no
[dn]
CN = ${AGENT_CN}
O = CuBit Agent
[v3_cli]
basicConstraints = critical, CA:FALSE
keyUsage = critical, digitalSignature
extendedKeyUsage = clientAuth
subjectAltName = DNS:${AGENT_CN}
EOF

openssl ecparam -name prime256v1 -genkey -noout -out "$OUT_DIR/agent-client.key.pem"
chmod 600 "$OUT_DIR/agent-client.key.pem"
openssl req -new -sha256 -key "$OUT_DIR/agent-client.key.pem" -config "$WORK/client.cnf" -out "$WORK/client.csr"
openssl x509 -req -sha256 -days 365 -in "$WORK/client.csr" \
  -CA "$OUT_DIR/remote-ca.pem" -CAkey "$WORK/ca.key.pem" -CAserial "$WORK/ca.srl" \
  -extfile "$WORK/client.cnf" -extensions v3_cli \
  -out "$OUT_DIR/agent-client.pem"

# 3b. Trusted Read-Only Auditor Client Certificate (CN=auditor.local)
cat >"$WORK/auditor.cnf" <<'EOF'
[req]
distinguished_name = dn
req_extensions = v3_cli
prompt = no
[dn]
CN = auditor.local
O = CuBit Auditor
[v3_cli]
basicConstraints = critical, CA:FALSE
keyUsage = critical, digitalSignature
extendedKeyUsage = clientAuth
subjectAltName = DNS:auditor.local
EOF

openssl ecparam -name prime256v1 -genkey -noout -out "$OUT_DIR/auditor-client.key.pem"
chmod 600 "$OUT_DIR/auditor-client.key.pem"
openssl req -new -sha256 -key "$OUT_DIR/auditor-client.key.pem" -config "$WORK/auditor.cnf" -out "$WORK/auditor.csr"
openssl x509 -req -sha256 -days 365 -in "$WORK/auditor.csr" \
  -CA "$OUT_DIR/remote-ca.pem" -CAkey "$WORK/ca.key.pem" -CAserial "$WORK/ca.srl" \
  -extfile "$WORK/auditor.cnf" -extensions v3_cli \
  -out "$OUT_DIR/auditor-client.pem"

# 4. Untrusted Rogue Client Certificate (for negative mTLS tests)
cat >"$WORK/rogue-ca.cnf" <<'EOF'
[req]
distinguished_name = dn
x509_extensions = v3_ca
prompt = no
[dn]
CN = Untrusted Rogue CA
[v3_ca]
basicConstraints = critical, CA:TRUE
keyUsage = critical, keyCertSign
EOF
openssl ecparam -name prime256v1 -genkey -noout -out "$WORK/rogue-ca.key.pem"
openssl req -new -x509 -sha256 -days 30 -key "$WORK/rogue-ca.key.pem" -config "$WORK/rogue-ca.cnf" -out "$WORK/rogue-ca.pem"
openssl ecparam -name prime256v1 -genkey -noout -out "$OUT_DIR/rogue-client.key.pem"
chmod 600 "$OUT_DIR/rogue-client.key.pem"
openssl req -new -sha256 -key "$OUT_DIR/rogue-client.key.pem" -config "$WORK/client.cnf" -out "$WORK/rogue.csr"
openssl x509 -req -sha256 -days 30 -in "$WORK/rogue.csr" \
  -CA "$WORK/rogue-ca.pem" -CAkey "$WORK/rogue-ca.key.pem" -CAcreateserial -CAserial "$WORK/rogue-ca.srl" \
  -extfile "$WORK/client.cnf" -extensions v3_cli \
  -out "$OUT_DIR/rogue-client.pem"

echo "Generated CuBit mTLS dev credentials in $OUT_DIR (agent CN: $AGENT_CN)"
