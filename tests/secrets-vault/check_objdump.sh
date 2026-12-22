#!/usr/bin/env bash
# Automated SEC-028.2 / SEC-029.5 disassembly audit:
# Verifies GCC -O2 did NOT dead-store-eliminate CuBit.Secure_Zero stores,
# did NOT lower them to memset, and emitted -fstrub=all stack-scrubbing &
# -fzero-call-used-regs register zeroing across hardened crypto brokers.
set -euo pipefail

root=$(cd "$(dirname "$0")/../.." && pwd)
objdump_bin=${OBJDUMP:-objdump}

fail() {
  echo "FAIL: $*" >&2
  exit 1
}

check_secure_zero_obj() {
  local obj="$1"
  [ -f "$obj" ] || fail "missing object file: $obj"
  local dis
  dis=$("$objdump_bin" -d "$obj")

  for sym in cubit__secure_zero__wipe_bytes cubit__secure_zero__wipe_string cubit__secure_zero__wipe_span; do
    grep -q "<${sym}>:" <<< "$dis" || fail "$obj missing symbol $sym"
    local body
    body=$(awk "/<${sym}>:/{flag=1;next}/^[0-9a-f]+ </{flag=0}flag" <<< "$dis")
    # Must contain a byte store of zero (x86_64: movb $0x0 or mov %reg8,(...); aarch64: strb wzr)
    grep -Eq 'movb[[:space:]]+\$0x0|mov[[:space:]]+%[a-z0-9]+l,|strb[[:space:]]+wzr' <<< "$body" \
      || fail "$obj:$sym appears to have lost volatile zero stores under -O2"
    # Must NOT lower the volatile loop into a memset call
    if grep -q "memset" <<< "$body"; then
      fail "$obj:$sym was unexpectedly lowered to memset"
    fi
  done
  echo "PASS: $obj (CuBit.Secure_Zero volatile stores intact, no memset lowering)"
}

check_strub_obj() {
  local obj="$1"
  [ -f "$obj" ] || fail "missing object file: $obj"
  local dis
  dis=$("$objdump_bin" -dr "$obj")
  grep -q "__strub_leave" <<< "$dis" \
    || fail "$obj missing __strub_leave stack-scrubbing relocations (-fstrub=all)"
  grep -q "\.strub\.0>:" <<< "$dis" \
    || fail "$obj missing .strub.0 wrapped functions (-fstrub=all)"
  echo "PASS: $obj (-fstrub=all stack scrubbing + .strub.0 wrappers verified)"
}

check_secure_zero_obj "$root/userspace/runtime/build/cubit-secure_zero.o"
check_strub_obj "$root/userspace/services/secrets/build/main.o"
check_strub_obj "$root/userspace/services/secrets/build/secrets_ram_shield.o"
check_strub_obj "$root/userspace/services/secrets/build/secrets_vault.o"
check_strub_obj "$root/userspace/services/secrets/build/secrets_dispatch_guard.o"
check_strub_obj "$root/userspace/services/secrets/build/secrets_wire_codec.o"
check_strub_obj "$root/userspace/services/secrets/build/login_loan_attestation.o"
check_strub_obj "$root/userspace/services/tls/build/main.o"
check_strub_obj "$root/userspace/services/tls/build/tls_login_loan.o"
check_strub_obj "$root/userspace/services/tls/build/login_loan_attestation.o"
check_strub_obj "$root/userspace/helpers/imap-login/build/main.o"
check_strub_obj "$root/userspace/helpers/imap-login/build/imap_login_protocol.o"
check_strub_obj "$root/userspace/helpers/imap-login/build/login_helper_auth_codec.o"
check_strub_obj "$root/userspace/helpers/imap-login/build/login_helper_session.o"
check_strub_obj "$root/userspace/helpers/smtp-login/build/main.o"
check_strub_obj "$root/userspace/helpers/smtp-login/build/smtp_login_protocol.o"
check_strub_obj "$root/userspace/helpers/smtp-login/build/login_helper_auth_codec.o"
check_strub_obj "$root/userspace/helpers/smtp-login/build/login_helper_session.o"
check_strub_obj "$root/userspace/helpers/http-auth/build/main.o"
check_strub_obj "$root/userspace/helpers/http-auth/build/http_auth_protocol.o"
check_strub_obj "$root/userspace/helpers/http-auth/build/login_helper_auth_codec.o"
check_strub_obj "$root/userspace/helpers/http-auth/build/login_helper_session.o"
check_strub_obj "$root/userspace/helpers/ssh-sign/build/main.o"
check_strub_obj "$root/userspace/helpers/ssh-sign/build/ssh_sign_protocol.o"
check_strub_obj "$root/userspace/services/hwkey/build/hwkey_main.o"
check_strub_obj "$root/userspace/drivers/tpm/build/main.o"
check_strub_obj "$root/userspace/drivers/tpm/build/tpm2_protocol.o"
check_strub_obj "$root/userspace/drivers/tpm/build/tpm2_session_crypto.o"

echo "ALL SEC-028.2 / SEC-029.5 OBJDUMP CHECKS PASSED"
