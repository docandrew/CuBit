#!/usr/bin/env python3
"""Minimal QEMU tpm-emulator (swtpm control+data protocol) TPM 2.0 simulator.

Speaks the exact QEMU -tpmdev emulator Unix socket protocol (PTM_* ioctls +
SCM_RIGHTS datafd) so QEMU's real -device tpm-crb and -device tpm-tis hardware
models + OVMF EFI_TCG2_PROTOCOL + CuBit's native kernel TPM2 driver can be
tested live without requiring external swtpm binaries.
"""
import argparse
import hashlib
import hmac
import os
import select
import signal
import socket
import struct
import sys

# QEMU backends/tpm/tpm_ioctl.h command codes
CMD_GET_CAPABILITY       = 0x01
CMD_INIT                 = 0x02
CMD_SHUTDOWN             = 0x03
CMD_GET_TPMESTABLISHED   = 0x04
CMD_SET_LOCALITY         = 0x05
CMD_HASH_START           = 0x06
CMD_HASH_DATA            = 0x07
CMD_HASH_END             = 0x08
CMD_CANCEL_TPM_CMD       = 0x09
CMD_STORE_VOLATILE       = 0x0A
CMD_RESET_TPMESTABLISHED = 0x0B
CMD_STOP                 = 0x0E
CMD_SET_DATAFD           = 0x10
CMD_SET_BUFFERSIZE       = 0x11

TPM_ST_NO_SESSIONS = 0x8001
TPM_ST_SESSIONS    = 0x8002
TPM_ALG_SHA256     = 0x000B
TPM_ALG_SHA384     = 0x000C

TPM_CC_NV_Increment     = 0x00000107
TPM_CC_NV_DefineSpace   = 0x0000012A
TPM_CC_CreatePrimary    = 0x00000131
TPM_CC_SelfTest         = 0x00000143
TPM_CC_Startup          = 0x00000144
TPM_CC_Shutdown         = 0x00000145
TPM_CC_NV_Read          = 0x0000014E
TPM_CC_Create           = 0x00000153
TPM_CC_Load             = 0x00000157
TPM_CC_Unseal           = 0x0000015E
TPM_CC_FlushContext     = 0x00000165
TPM_CC_LoadExternal     = 0x00000167
TPM_CC_PolicyAuthorize  = 0x0000016A
TPM_CC_PolicyAuthValue  = 0x0000016B
TPM_CC_StartAuthSession = 0x00000176
TPM_CC_VerifySignature  = 0x00000177
TPM_CC_GetCapability    = 0x0000017A
TPM_CC_GetRandom        = 0x0000017B
TPM_CC_PCR_Read         = 0x0000017E
TPM_CC_PolicyPCR        = 0x0000017F
TPM_CC_PCR_Extend       = 0x00000182
TPM_CC_PolicyGetDigest  = 0x00000189
TPM_ST_VERIFIED         = 0x8021
TPM_RC_SIGNATURE        = 0x0000009B
TPM_RC_VALUE            = 0x00000084
TPM_RC_HANDLE           = 0x0000008B
TPM_RC_NV_DEFINED       = 0x0000014C
TPM_RC_AUTH_FAIL        = 0x0000008E
TPM_RC_POLICY_FAIL      = 0x0000009D
TPM_RS_PW               = 0x40000009
TPM_RH_OWNER            = 0x40000001
TPM_SE_HMAC             = 0x00
TPM_SE_POLICY           = 0x01
TPM_SE_TRIAL            = 0x03
TPMA_SESSION_DECRYPT    = 0x20
TPMA_SESSION_ENCRYPT    = 0x40
TPMA_NV_POLICYWRITE     = 0x00000008

# Pure-Python AES-128 block cipher + CFB-128 + TCG Part 1 KDFa (zero external deps)
_AES_SBOX = (
    0x63,0x7C,0x77,0x7B,0xF2,0x6B,0x6F,0xC5,0x30,0x01,0x67,0x2B,0xFE,0xD7,0xAB,0x76,
    0xCA,0x82,0xC9,0x7D,0xFA,0x59,0x47,0xF0,0xAD,0xD4,0xA2,0xAF,0x9C,0xA4,0x72,0xC0,
    0xB7,0xFD,0x93,0x26,0x36,0x3F,0xF7,0xCC,0x34,0xA5,0xE5,0xF1,0x71,0xD8,0x31,0x15,
    0x04,0xC7,0x23,0xC3,0x18,0x96,0x05,0x9A,0x07,0x12,0x80,0xE2,0xEB,0x27,0xB2,0x75,
    0x09,0x83,0x2C,0x1A,0x1B,0x6E,0x5A,0xA0,0x52,0x3B,0xD6,0xB3,0x29,0xE3,0x2F,0x84,
    0x53,0xD1,0x00,0xED,0x20,0xFC,0xB1,0x5B,0x6A,0xCB,0xBE,0x39,0x4A,0x4C,0x58,0xCF,
    0xD0,0xEF,0xAA,0xFB,0x43,0x4D,0x33,0x85,0x45,0xF9,0x02,0x7F,0x50,0x3C,0x9F,0xA8,
    0x51,0xA3,0x40,0x8F,0x92,0x9D,0x38,0xF5,0xBC,0xB6,0xDA,0x21,0x10,0xFF,0xF3,0xD2,
    0xCD,0x0C,0x13,0xEC,0x5F,0x97,0x44,0x17,0xC4,0xA7,0x7E,0x3D,0x64,0x5D,0x19,0x73,
    0x60,0x81,0x4F,0xDC,0x22,0x2A,0x90,0x88,0x46,0xEE,0xB8,0x14,0xDE,0x5E,0x0B,0xDB,
    0xE0,0x32,0x3A,0x0A,0x49,0x06,0x24,0x5C,0xC2,0xD3,0xAC,0x62,0x91,0x95,0xE4,0x79,
    0xE7,0xC8,0x37,0x6D,0x8D,0xD5,0x4E,0xA9,0x6C,0x56,0xF4,0xEA,0x65,0x7A,0xAE,0x08,
    0xBA,0x78,0x25,0x2E,0x1C,0xA6,0xB4,0xC6,0xE8,0xDD,0x74,0x1F,0x4B,0xBD,0x8B,0x8A,
    0x70,0x3E,0xB5,0x66,0x48,0x03,0xF6,0x0E,0x61,0x35,0x57,0xB9,0x86,0xC1,0x1D,0x9E,
    0xE1,0xF8,0x98,0x11,0x69,0xD9,0x8E,0x94,0x9B,0x1E,0x87,0xE9,0xCE,0x55,0x28,0xDF,
    0x8C,0xA1,0x89,0x0D,0xBF,0xE6,0x42,0x68,0x41,0x99,0x2D,0x0F,0xB0,0x54,0xBB,0x16,
)
_AES_RCON = (0x01, 0x02, 0x04, 0x08, 0x10, 0x20, 0x40, 0x80, 0x1B, 0x36)


def _xtime(a: int) -> int:
    return (((a << 1) ^ 0x1B) & 0xFF) if (a & 0x80) else (a << 1)


def _aes128_expand(key: bytes):
    w = list(key)
    for i in range(4, 44):
        t = w[(i - 1) * 4:i * 4]
        if i % 4 == 0:
            t = [_AES_SBOX[t[1]] ^ _AES_RCON[i // 4 - 1], _AES_SBOX[t[2]], _AES_SBOX[t[3]], _AES_SBOX[t[0]]]
        p = w[(i - 4) * 4:(i - 3) * 4]
        w.extend(a ^ b for a, b in zip(p, t))
    return [w[r * 16:(r + 1) * 16] for r in range(11)]


def _aes128_block(rk, blk: bytes) -> bytes:
    s = [a ^ b for a, b in zip(blk, rk[0])]
    for r in range(1, 11):
        s = [_AES_SBOX[b] for b in s]
        s = [
            s[0], s[5], s[10], s[15],
            s[4], s[9], s[14], s[3],
            s[8], s[13], s[2], s[7],
            s[12], s[1], s[6], s[11],
        ]
        if r < 10:
            for c in range(4):
                o = c * 4
                a0, a1, a2, a3 = s[o], s[o + 1], s[o + 2], s[o + 3]
                t = a0 ^ a1 ^ a2 ^ a3
                s[o]     ^= t ^ _xtime(a0 ^ a1)
                s[o + 1] ^= t ^ _xtime(a1 ^ a2)
                s[o + 2] ^= t ^ _xtime(a2 ^ a3)
                s[o + 3] ^= t ^ _xtime(a3 ^ a0)
        s = [a ^ b for a, b in zip(s, rk[r])]
    return bytes(s)


def _aes128_cfb_encrypt(key: bytes, iv: bytes, plain: bytes) -> bytes:
    rk = _aes128_expand(key)
    feed = bytearray(iv)
    out = bytearray()
    for off in range(0, len(plain), 16):
        ks = _aes128_block(rk, bytes(feed))
        chunk = plain[off:off + 16]
        c = bytes(a ^ b for a, b in zip(chunk, ks[:len(chunk)]))
        out.extend(c)
        feed[:len(c)] = c
    return bytes(out)


def _aes128_cfb_decrypt(key: bytes, iv: bytes, cipher: bytes) -> bytes:
    rk = _aes128_expand(key)
    feed = bytearray(iv)
    out = bytearray()
    for off in range(0, len(cipher), 16):
        ks = _aes128_block(rk, bytes(feed))
        chunk = cipher[off:off + 16]
        p = bytes(a ^ b for a, b in zip(chunk, ks[:len(chunk)]))
        out.extend(p)
        feed[:len(chunk)] = chunk
    return bytes(out)


def _kdfa_sha256(key: bytes, label: bytes, u: bytes, v: bytes) -> bytes:
    msg = struct.pack(">I", 1) + label + b"\x00" + u + v + struct.pack(">I", 256)
    return hmac.new(key, msg, hashlib.sha256).digest()

# NIST P-256 curve constants for genuine TPM2_VerifySignature ECDSA verification
_P256_P  = 0xFFFFFFFF00000001000000000000000000000000FFFFFFFFFFFFFFFFFFFFFFFF
_P256_A  = _P256_P - 3
_P256_B  = 0x5AC635D8AA3A93E7B3EBBD55769886BC651D06B0CC53B0F63BCE3C3E27D2604B
_P256_N  = 0xFFFFFFFF00000000FFFFFFFFFFFFFFFFBCE6FAADA7179E84F3B9CAC2FC632551
_P256_GX = 0x6B17D1F2E12C4247F8BCE6E563A440F277037D812DEB33A0F4A13945D898C296
_P256_GY = 0x4FE342E2FE1A7F9B8EE7EB4A7C0F9E162BCE33576B315ECECBB6406837BF51F5


def _p256_add(p1, p2):
    if p1 is None:
        return p2
    if p2 is None:
        return p1
    x1, y1 = p1
    x2, y2 = p2
    if x1 == x2:
        if (y1 + y2) % _P256_P == 0:
            return None
        lam = (3 * x1 * x1 + _P256_A) * pow(2 * y1, _P256_P - 2, _P256_P) % _P256_P
    else:
        lam = (y2 - y1) * pow((x2 - x1) % _P256_P, _P256_P - 2, _P256_P) % _P256_P
    x3 = (lam * lam - x1 - x2) % _P256_P
    y3 = (lam * (x1 - x3) - y1) % _P256_P
    return (x3, y3)


def _p256_mul(k, pt):
    res = None
    addend = pt
    while k > 0:
        if k & 1:
            res = _p256_add(res, addend)
        addend = _p256_add(addend, addend)
        k >>= 1
    return res


def _p256_verify_ecdsa(qx: int, qy: int, digest32: bytes, r: int, s: int) -> bool:
    if not (1 <= r < _P256_N and 1 <= s < _P256_N):
        return False
    if (qy * qy - (qx * qx * qx + _P256_A * qx + _P256_B)) % _P256_P != 0:
        return False
    z = int.from_bytes(digest32, "big")
    w = pow(s, _P256_N - 2, _P256_N)
    u1 = (z * w) % _P256_N
    u2 = (r * w) % _P256_N
    pt = _p256_add(_p256_mul(u1, (_P256_GX, _P256_GY)), _p256_mul(u2, (qx, qy)))
    return pt is not None and (pt[0] % _P256_N) == r


class TPM2State:
    def __init__(self, log_file=None):
        self.pcr_sha256 = [b"\x00" * 32 for _ in range(24)]
        self.pcr_sha384 = [b"\x00" * 48 for _ in range(24)]
        self.pcr_updates = 0
        self.sessions = {}      # handle -> {"digest": bytes(32), "type": TPM_SE_POLICY|TRIAL}
        self.next_session = 0x03000001
        self.srk_secret = hashlib.sha256(b"cubit-mock-swtpm-srk-seed-v1").digest()
        self.srk_d = (int.from_bytes(self.srk_secret, "big") % (_P256_N - 1)) + 1
        self.srk_pub = _p256_mul(self.srk_d, (_P256_GX, _P256_GY))
        self.objects = {}       # transient handle -> dict(secret, policy)
        self.next_obj = 0x80000001
        self.nv_counters = {}   # nv_index -> {"val": u64, "policy": bytes, "policy_write": bool}
        self.log_file = log_file

    def _log(self, msg):
        if self.log_file:
            with open(self.log_file, "a", encoding="utf-8") as f:
                f.write(msg + "\n")

    def handle_command(self, req: bytes) -> bytes:
        if len(req) < 10:
            return struct.pack(">HII", TPM_ST_NO_SESSIONS, 10, 0x00000100)
        tag, size, cc = struct.unpack(">HII", req[:10])

        if cc in (TPM_CC_Startup, TPM_CC_SelfTest, TPM_CC_Shutdown):
            return struct.pack(">HII", TPM_ST_NO_SESSIONS, 10, 0)

        if cc == TPM_CC_StartAuthSession and len(req) >= 59:
            tpm_key = struct.unpack(">I", req[10:14])[0]
            nc_sz = struct.unpack(">H", req[18:20])[0]
            nonce_caller = req[20:20 + nc_sz]
            salt_off = 20 + nc_sz
            salt_sz = struct.unpack(">H", req[salt_off:salt_off + 2])[0]
            enc_salt = req[salt_off + 2:salt_off + 2 + salt_sz]
            stype_off = salt_off + 2 + salt_sz
            stype = req[stype_off] if stype_off < len(req) else TPM_SE_POLICY
            handle = self.next_session
            self.next_session += 1
            nonce_tpm = os.urandom(32)
            sess_key = b""
            if tpm_key in self.objects and self.objects[tpm_key].get("kind") == "srk" and salt_sz == 68:
                # Salted ECDH session: enc_salt = x.len(2)+x(32)+y.len(2)+y(32)
                qe_x = int.from_bytes(enc_salt[2:34], "big")
                qe_y = int.from_bytes(enc_salt[36:68], "big")
                z_pt = _p256_mul(self.srk_d, (qe_x, qe_y))
                if z_pt is None:
                    return struct.pack(">HII", TPM_ST_NO_SESSIONS, 10, TPM_RC_VALUE)
                z_x = z_pt[0].to_bytes(32, "big")
                srk_x = self.srk_pub[0].to_bytes(32, "big")
                salt = _kdfa_sha256(z_x, b"SECRET", enc_salt[2:34], srk_x)
                sess_key = _kdfa_sha256(salt, b"ATH", nonce_tpm, nonce_caller)
                self._log(f"START_SALTED_AES_SESSION handle=0x{handle:08x}")
            self.sessions[handle] = {
                "digest": b"\x00" * 32,
                "type": stype,
                "key": sess_key,
                "nonce_tpm": nonce_tpm,
                "nonce_caller": nonce_caller,
            }
            body = struct.pack(">IH", handle, len(nonce_tpm)) + nonce_tpm
            return struct.pack(">HII", TPM_ST_NO_SESSIONS, 10 + len(body), 0) + body

        if cc == TPM_CC_FlushContext and len(req) >= 14:
            handle = struct.unpack(">I", req[10:14])[0]
            self.sessions.pop(handle, None)
            self.objects.pop(handle, None)
            return struct.pack(">HII", TPM_ST_NO_SESSIONS, 10, 0)

        if cc == TPM_CC_CreatePrimary and tag == TPM_ST_SESSIONS and len(req) >= 35:
            h = self.next_obj
            self.next_obj += 1
            self.objects[h] = {"kind": "srk"}
            # Full TCG ECC P-256 TPM2B_PUBLIC containing real (SRK_X, SRK_Y) for salted ECDH sessions!
            srk_x = self.srk_pub[0].to_bytes(32, "big")
            srk_y = self.srk_pub[1].to_bytes(32, "big")
            # type(2)=ECC(0x23), nameAlg(2)=SHA256, attrs(4), authPolicy(2)=0,
            # sym(6: AES=6, 128, CFB=0x43), scheme(2)=NULL, curve(2)=P256(3), kdf(2)=NULL,
            # x(2+32), y(2+32) => 90 bytes
            pub_body = struct.pack(">HHIHHHHHHH", 0x0023, TPM_ALG_SHA256, 0x00030472, 0, 0x0006, 128, 0x0043, 0x0010, 0x0003, 0x0010)
            pub_body += struct.pack(">H", 32) + srk_x + struct.pack(">H", 32) + srk_y
            params = struct.pack(">H", len(pub_body)) + pub_body
            body = struct.pack(">II", h, len(params)) + params + struct.pack(">HBH", 0, 0, 0)
            self._log(f"CREATE_PRIMARY srk=0x{h:08x}")
            return struct.pack(">HII", TPM_ST_SESSIONS, 10 + len(body), 0) + body

        if cc == TPM_CC_Create and tag == TPM_ST_SESSIONS and len(req) >= 87:
            parent_h = struct.unpack(">I", req[10:14])[0]
            if parent_h not in self.objects or self.objects[parent_h].get("kind") != "srk":
                return struct.pack(">HII", TPM_ST_NO_SESSIONS, 10, TPM_RC_HANDLE)
            auth_sz = struct.unpack(">I", req[14:18])[0]
            auth_end = 18 + auth_sz
            # Parse auth area for optional Session 2 with TPMA_SESSION_DECRYPT
            dec_sess = None
            dec_nc = b""
            ap = 18
            while ap + 9 <= auth_end:
                sh = struct.unpack(">I", req[ap:ap + 4])[0]
                nl = struct.unpack(">H", req[ap + 4:ap + 6])[0]
                nc = req[ap + 6:ap + 6 + nl]
                s_attr = req[ap + 6 + nl]
                hl = struct.unpack(">H", req[ap + 7 + nl:ap + 9 + nl])[0]
                ap = ap + 9 + nl + hl
                if (s_attr & TPMA_SESSION_DECRYPT) != 0 and sh in self.sessions and self.sessions[sh].get("key"):
                    dec_sess = self.sessions[sh]
                    dec_nc = nc
            pos = auth_end
            sens_sz = struct.unpack(">H", req[pos:pos + 2])[0]
            pos += 2
            sens_raw = req[pos:pos + sens_sz]
            pos += sens_sz
            if dec_sess is not None:
                sym = _kdfa_sha256(dec_sess["key"], b"CFB", dec_nc, dec_sess["nonce_tpm"])
                sens_raw = _aes128_cfb_decrypt(sym[:16], sym[16:32], sens_raw)
            ua_sz = struct.unpack(">H", sens_raw[0:2])[0]
            data_sz = struct.unpack(">H", sens_raw[2 + ua_sz:4 + ua_sz])[0]
            secret = sens_raw[4 + ua_sz:4 + ua_sz + data_sz]
            pub_sz = struct.unpack(">H", req[pos:pos + 2])[0]
            pos += 2
            pub_blob = req[pos:pos + pub_sz]
            pol_sz = struct.unpack(">H", pub_blob[8:10])[0] if len(pub_blob) >= 10 else 0
            pol_dig = pub_blob[10:10 + pol_sz] if pol_sz == 32 and len(pub_blob) >= 42 else b""
            # Authenticated sealed blob: nonce(16) || enc_secret(len) || hmac(32)
            nonce = os.urandom(16)
            ks = hashlib.sha256(self.srk_secret + nonce + pub_blob).digest()
            enc = bytes(a ^ b for a, b in zip(secret, ks[:len(secret)]))
            mac = hashlib.sha256(self.srk_secret + nonce + enc + pub_blob + pol_dig).digest()
            priv_blob = nonce + enc + mac
            params = struct.pack(">H", len(priv_blob)) + priv_blob + struct.pack(">H", len(pub_blob)) + pub_blob
            body = struct.pack(">I", len(params)) + params + struct.pack(">HBH", 0, 0, 0)
            self._log(f"CREATE_SEALED priv={len(priv_blob)} pub={len(pub_blob)} pol={len(pol_dig)} enc_in={dec_sess is not None}")
            return struct.pack(">HII", TPM_ST_SESSIONS, 10 + len(body), 0) + body

        if cc == TPM_CC_Load and tag == TPM_ST_SESSIONS and len(req) >= 31:
            parent_h = struct.unpack(">I", req[10:14])[0]
            if parent_h not in self.objects or self.objects[parent_h].get("kind") != "srk":
                return struct.pack(">HII", TPM_ST_NO_SESSIONS, 10, TPM_RC_HANDLE)
            auth_sz = struct.unpack(">I", req[14:18])[0]
            pos = 18 + auth_sz
            priv_sz = struct.unpack(">H", req[pos:pos + 2])[0]
            pos += 2
            priv_blob = req[pos:pos + priv_sz]
            pos += priv_sz
            pub_sz = struct.unpack(">H", req[pos:pos + 2])[0]
            pos += 2
            pub_blob = req[pos:pos + pub_sz]
            if len(priv_blob) < 16 + 32 + 32:
                return struct.pack(">HII", TPM_ST_NO_SESSIONS, 10, TPM_RC_VALUE)
            nonce = priv_blob[:16]
            enc = priv_blob[16:-32]
            mac = priv_blob[-32:]
            pol_sz = struct.unpack(">H", pub_blob[8:10])[0] if len(pub_blob) >= 10 else 0
            pol_dig = pub_blob[10:10 + pol_sz] if pol_sz == 32 and len(pub_blob) >= 42 else b""
            exp_mac = hashlib.sha256(self.srk_secret + nonce + enc + pub_blob + pol_dig).digest()
            if mac != exp_mac:
                self._log("LOAD REFUSED integrity mismatch")
                return struct.pack(">HII", TPM_ST_NO_SESSIONS, 10, TPM_RC_VALUE)
            ks = hashlib.sha256(self.srk_secret + nonce + pub_blob).digest()
            secret = bytes(a ^ b for a, b in zip(enc, ks[:len(enc)]))
            h = self.next_obj
            self.next_obj += 1
            self.objects[h] = {"kind": "sealed", "secret": secret, "policy": pol_dig}
            body = struct.pack(">II", h, 0)
            self._log(f"LOAD handle=0x{h:08x}")
            return struct.pack(">HII", TPM_ST_SESSIONS, 10 + len(body), 0) + body

        if cc == TPM_CC_Unseal and tag == TPM_ST_SESSIONS and len(req) >= 27:
            item_h = struct.unpack(">I", req[10:14])[0]
            auth_sz = struct.unpack(">I", req[14:18])[0]
            auth_end = 18 + auth_sz
            sess_h = struct.unpack(">I", req[18:22])[0]
            enc_sess = None
            enc_nc = b""
            ap = 18
            while ap + 9 <= auth_end:
                sh = struct.unpack(">I", req[ap:ap + 4])[0]
                nl = struct.unpack(">H", req[ap + 4:ap + 6])[0]
                nc = req[ap + 6:ap + 6 + nl]
                s_attr = req[ap + 6 + nl]
                hl = struct.unpack(">H", req[ap + 7 + nl:ap + 9 + nl])[0]
                ap = ap + 9 + nl + hl
                if (s_attr & TPMA_SESSION_ENCRYPT) != 0 and sh in self.sessions and self.sessions[sh].get("key"):
                    enc_sess = self.sessions[sh]
                    enc_nc = nc
            obj = self.objects.get(item_h)
            if not obj or obj.get("kind") != "sealed":
                return struct.pack(">HII", TPM_ST_NO_SESSIONS, 10, TPM_RC_HANDLE)
            if obj["policy"]:
                sess = self.sessions.get(sess_h)
                if not sess or sess["type"] != TPM_SE_POLICY or sess["digest"] != obj["policy"]:
                    self._log(f"UNSEAL REFUSED policy mismatch handle=0x{item_h:08x}")
                    return struct.pack(">HII", TPM_ST_NO_SESSIONS, 10, TPM_RC_POLICY_FAIL)
            elif sess_h != TPM_RS_PW and sess_h not in self.sessions:
                return struct.pack(">HII", TPM_ST_NO_SESSIONS, 10, TPM_RC_AUTH_FAIL)
            sec = obj["secret"]
            if enc_sess is not None:
                ntpm_resp = os.urandom(32)
                sym = _kdfa_sha256(enc_sess["key"], b"CFB", ntpm_resp, enc_nc)
                sec_wire = _aes128_cfb_encrypt(sym[:16], sym[16:32], sec)
                params = struct.pack(">H", len(sec_wire)) + sec_wire
                resp_auth = struct.pack(">HBH", 0, 0, 0) + struct.pack(">H", 32) + ntpm_resp + struct.pack(">BH", 0, 0)
                body = struct.pack(">I", len(params)) + params + resp_auth
            else:
                params = struct.pack(">H", len(sec)) + sec
                body = struct.pack(">I", len(params)) + params + struct.pack(">HBH", 0, 0, 0)
            self._log(f"UNSEAL handle=0x{item_h:08x} len={len(sec)} enc_out={enc_sess is not None}")
            return struct.pack(">HII", TPM_ST_SESSIONS, 10 + len(body), 0) + body

        if cc == TPM_CC_PolicyGetDigest and len(req) >= 14:
            handle = struct.unpack(">I", req[10:14])[0]
            sess = self.sessions.get(handle)
            if sess is None:
                return struct.pack(">HII", TPM_ST_NO_SESSIONS, 10, TPM_RC_HANDLE)
            dig = sess["digest"]
            body = struct.pack(">H", len(dig)) + dig
            return struct.pack(">HII", TPM_ST_NO_SESSIONS, 10 + len(body), 0) + body

        if cc == TPM_CC_PolicyAuthValue and len(req) >= 14:
            handle = struct.unpack(">I", req[10:14])[0]
            if handle not in self.sessions:
                return struct.pack(">HII", TPM_ST_NO_SESSIONS, 10, TPM_RC_HANDLE)
            self.sessions[handle]["digest"] = hashlib.sha256(
                self.sessions[handle]["digest"] + struct.pack(">I", TPM_CC_PolicyAuthValue)
            ).digest()
            return struct.pack(">HII", TPM_ST_NO_SESSIONS, 10, 0)

        if cc == TPM_CC_NV_DefineSpace and tag == TPM_ST_SESSIONS and len(req) >= 45:
            auth_sz = struct.unpack(">I", req[14:18])[0]
            pos = 18 + auth_sz
            auth_val_sz = struct.unpack(">H", req[pos:pos + 2])[0]
            pos += 2 + auth_val_sz
            pub_sz = struct.unpack(">H", req[pos:pos + 2])[0]
            pos += 2
            nv_idx = struct.unpack(">I", req[pos:pos + 4])[0]
            nv_attrs = struct.unpack(">I", req[pos + 6:pos + 10])[0]
            pol_sz = struct.unpack(">H", req[pos + 10:pos + 12])[0]
            pol_dig = req[pos + 12:pos + 12 + pol_sz] if pol_sz == 32 and pos + 12 + 32 <= len(req) else b""
            if nv_idx in self.nv_counters:
                return struct.pack(">HII", TPM_ST_NO_SESSIONS, 10, TPM_RC_NV_DEFINED)
            pol_write = (nv_attrs & TPMA_NV_POLICYWRITE) != 0
            self.nv_counters[nv_idx] = {"val": 0, "policy": pol_dig, "policy_write": pol_write}
            self._log(f"NV_DEFINE index=0x{nv_idx:08x} policy_write={pol_write} pol={len(pol_dig)}")
            body = struct.pack(">IHBH", 0, 0, 0, 0)
            return struct.pack(">HII", TPM_ST_SESSIONS, 10 + len(body), 0) + body

        if cc == TPM_CC_NV_Increment and tag == TPM_ST_SESSIONS and len(req) >= 31:
            nv_idx = struct.unpack(">I", req[14:18])[0]
            sess_h = struct.unpack(">I", req[22:26])[0]
            nv = self.nv_counters.get(nv_idx)
            if nv is None:
                return struct.pack(">HII", TPM_ST_NO_SESSIONS, 10, TPM_RC_HANDLE)
            if nv["policy_write"]:
                sess = self.sessions.get(sess_h)
                if not sess or sess["type"] != TPM_SE_POLICY or sess["digest"] != nv["policy"]:
                    self._log(f"NV_INCREMENT REFUSED policy mismatch index=0x{nv_idx:08x}")
                    return struct.pack(">HII", TPM_ST_NO_SESSIONS, 10, TPM_RC_POLICY_FAIL)
            nv["val"] += 1
            self._log(f"NV_INCREMENT index=0x{nv_idx:08x} val={nv['val']}")
            body = struct.pack(">IHBH", 0, 0, 0, 0)
            return struct.pack(">HII", TPM_ST_SESSIONS, 10 + len(body), 0) + body

        if cc == TPM_CC_NV_Read and tag == TPM_ST_SESSIONS and len(req) >= 35:
            nv_idx = struct.unpack(">I", req[14:18])[0]
            nv = self.nv_counters.get(nv_idx)
            if nv is None:
                return struct.pack(">HII", TPM_ST_NO_SESSIONS, 10, TPM_RC_HANDLE)
            val = nv["val"]
            params = struct.pack(">HQ", 8, val)
            body = struct.pack(">I", len(params)) + params + struct.pack(">HBH", 0, 0, 0)
            return struct.pack(">HII", TPM_ST_SESSIONS, 10 + len(body), 0) + body

        if cc == TPM_CC_PolicyPCR and len(req) >= 26:
            handle = struct.unpack(">I", req[10:14])[0]
            dig_sz = struct.unpack(">H", req[14:16])[0]
            expected = req[16:16 + dig_sz]
            sel_off = 16 + dig_sz
            if handle not in self.sessions or sel_off + 10 > len(req):
                return struct.pack(">HII", TPM_ST_NO_SESSIONS, 10, TPM_RC_VALUE)
            sel_bytes = req[sel_off:sel_off + 10]
            halg, sz = struct.unpack(">HB", req[sel_off + 4:sel_off + 7])
            mask = req[sel_off + 7:sel_off + 7 + sz]
            concat = b""
            for pcr in range(min(24, sz * 8)):
                if mask[pcr // 8] & (1 << (pcr % 8)):
                    if halg == TPM_ALG_SHA256:
                        concat += self.pcr_sha256[pcr]
                    elif halg == TPM_ALG_SHA384:
                        concat += self.pcr_sha384[pcr]
            pcr_digest = hashlib.sha256(concat).digest()
            # Enforce exact live PCR value match (fail-closed TPM_RC_VALUE on tamper!)
            if dig_sz == 32 and expected != concat and expected != pcr_digest:
                self._log(f"POLICY_PCR REFUSED handle=0x{handle:08x}")
                return struct.pack(">HII", TPM_ST_NO_SESSIONS, 10, TPM_RC_VALUE)
            # TCG TPM 2.0 Part 3 PolicyPCR digest update:
            # policyDigest_new = SHA256(policyDigest_old || TPM_CC_PolicyPCR || TPML_PCR_SELECTION || pcrDigest)
            old_dig = self.sessions[handle]["digest"]
            self.sessions[handle]["digest"] = hashlib.sha256(
                old_dig + struct.pack(">I", TPM_CC_PolicyPCR) + sel_bytes + pcr_digest
            ).digest()
            self._log(f"POLICY_PCR OK handle=0x{handle:08x}")
            return struct.pack(">HII", TPM_ST_NO_SESSIONS, 10, 0)

        if cc == TPM_CC_LoadExternal and len(req) >= 106:
            in_priv_sz = struct.unpack(">H", req[10:12])[0]
            pos = 12 + in_priv_sz
            pub_sz = struct.unpack(">H", req[pos:pos + 2])[0]
            pos += 2
            pub_blob = req[pos:pos + pub_sz]
            pos += pub_sz
            hierarchy = struct.unpack(">I", req[pos:pos + 4])[0] if pos + 4 <= len(req) else TPM_RH_OWNER
            # Extract ECC P-256 Qx, Qy from Build_Load_External_ECC_P256 layout:
            # type(2)+nameAlg(2)+attrs(4)+authPolicy(2)+sym(2)+scheme(4)+curve(2)+kdf(2)+qxLen(2)+qx(32)+qyLen(2)+qy(32)
            if len(pub_blob) < 88:
                return struct.pack(">HII", TPM_ST_NO_SESSIONS, 10, TPM_RC_VALUE)
            qx = int.from_bytes(pub_blob[22:54], "big")
            qy = int.from_bytes(pub_blob[56:88], "big")
            name = struct.pack(">H", TPM_ALG_SHA256) + hashlib.sha256(pub_blob).digest()
            h = self.next_obj
            self.next_obj += 1
            self.objects[h] = {"kind": "ext_ecdsa", "qx": qx, "qy": qy, "name": name, "hierarchy": hierarchy}
            body = struct.pack(">IH", h, len(name)) + name
            self._log(f"LOAD_EXTERNAL handle=0x{h:08x} name={name.hex()[:16]}")
            return struct.pack(">HII", TPM_ST_NO_SESSIONS, 10 + len(body), 0) + body

        if cc == TPM_CC_VerifySignature and len(req) >= 120:
            key_h = struct.unpack(">I", req[10:14])[0]
            obj = self.objects.get(key_h)
            if not obj or obj.get("kind") != "ext_ecdsa":
                return struct.pack(">HII", TPM_ST_NO_SESSIONS, 10, TPM_RC_HANDLE)
            dig_sz = struct.unpack(">H", req[14:16])[0]
            dig = req[16:16 + dig_sz]
            pos = 16 + dig_sz
            # sigAlg(2) + hashAlg(2) + rLen(2) + r(32) + sLen(2) + s(32)
            if dig_sz != 32 or pos + 72 > len(req):
                return struct.pack(">HII", TPM_ST_NO_SESSIONS, 10, TPM_RC_VALUE)
            r_len = struct.unpack(">H", req[pos + 4:pos + 6])[0]
            r_int = int.from_bytes(req[pos + 6:pos + 6 + r_len], "big")
            s_off = pos + 6 + r_len
            s_len = struct.unpack(">H", req[s_off:s_off + 2])[0]
            s_int = int.from_bytes(req[s_off + 2:s_off + 2 + s_len], "big")
            if not _p256_verify_ecdsa(obj["qx"], obj["qy"], dig, r_int, s_int):
                self._log(f"VERIFY_SIGNATURE REFUSED handle=0x{key_h:08x}")
                return struct.pack(">HII", TPM_ST_NO_SESSIONS, 10, TPM_RC_SIGNATURE)
            hier = obj["hierarchy"]
            tk_dig = hashlib.sha256(
                self.srk_secret + struct.pack(">HI", TPM_ST_VERIFIED, hier) + obj["name"] + dig
            ).digest()
            body = struct.pack(">HIH", TPM_ST_VERIFIED, hier, len(tk_dig)) + tk_dig
            self._log(f"VERIFY_SIGNATURE OK handle=0x{key_h:08x}")
            return struct.pack(">HII", TPM_ST_NO_SESSIONS, 10 + len(body), 0) + body

        if cc == TPM_CC_PolicyAuthorize and len(req) >= 92:
            handle = struct.unpack(">I", req[10:14])[0]
            sess = self.sessions.get(handle)
            if sess is None:
                return struct.pack(">HII", TPM_ST_NO_SESSIONS, 10, TPM_RC_HANDLE)
            app_sz = struct.unpack(">H", req[14:16])[0]
            approved = req[16:16 + app_sz]
            pos = 16 + app_sz
            ref_sz = struct.unpack(">H", req[pos:pos + 2])[0]
            policy_ref = req[pos + 2:pos + 2 + ref_sz]
            pos += 2 + ref_sz
            ks_sz = struct.unpack(">H", req[pos:pos + 2])[0]
            key_sign = req[pos + 2:pos + 2 + ks_sz]
            pos += 2 + ks_sz
            if pos + 8 > len(req):
                return struct.pack(">HII", TPM_ST_NO_SESSIONS, 10, TPM_RC_VALUE)
            tk_tag, tk_hier, tk_sz = struct.unpack(">HIH", req[pos:pos + 8])
            tk_dig = req[pos + 8:pos + 8 + tk_sz]
            if sess["type"] == TPM_SE_POLICY:
                # Real Policy session: live session policyDigest MUST equal approvedPolicy
                # AND checkTicket MUST authenticate SHA256(approvedPolicy || policyRef)!
                if sess["digest"] != approved:
                    self._log(f"POLICY_AUTHORIZE REFUSED pcr digest mismatch handle=0x{handle:08x}")
                    return struct.pack(">HII", TPM_ST_NO_SESSIONS, 10, TPM_RC_POLICY_FAIL)
                a_hash = hashlib.sha256(approved + policy_ref).digest()
                exp_tk = hashlib.sha256(
                    self.srk_secret + struct.pack(">HI", TPM_ST_VERIFIED, tk_hier) + key_sign + a_hash
                ).digest()
                if tk_tag != TPM_ST_VERIFIED or tk_dig != exp_tk:
                    self._log(f"POLICY_AUTHORIZE REFUSED invalid ticket handle=0x{handle:08x}")
                    return struct.pack(">HII", TPM_ST_NO_SESSIONS, 10, TPM_RC_POLICY_FAIL)
            # TCG TPM 2.0 Part 3 PolicyAuthorize digest update (for BOTH Trial & Real Policy):
            # policyDigest = SHA256(SHA256(0^32 || TPM_CC_PolicyAuthorize || keySign) || policyRef)
            d1 = hashlib.sha256(b"\x00" * 32 + struct.pack(">I", TPM_CC_PolicyAuthorize) + key_sign).digest()
            sess["digest"] = hashlib.sha256(d1 + policy_ref).digest()
            self._log(f"POLICY_AUTHORIZE OK handle=0x{handle:08x} type={sess['type']}")
            return struct.pack(">HII", TPM_ST_NO_SESSIONS, 10, 0)

        if cc == TPM_CC_GetRandom and len(req) >= 12:
            n = min(struct.unpack(">H", req[10:12])[0], 48)
            rnd = os.urandom(n)
            body = struct.pack(">H", n) + rnd
            return struct.pack(">HII", TPM_ST_NO_SESSIONS, 10 + len(body), 0) + body

        if cc == TPM_CC_GetCapability and len(req) >= 22:
            cap, prop, count = struct.unpack(">III", req[10:22])
            if cap == 5:  # TPM_CAP_PCRS
                # Advertise SHA-256 and SHA-384 active PCR banks (24 PCRs each)
                sels = struct.pack(">I", 2)
                sels += struct.pack(">HB3s", TPM_ALG_SHA256, 3, b"\xff\xff\xff")
                sels += struct.pack(">HB3s", TPM_ALG_SHA384, 3, b"\xff\xff\xff")
                body = struct.pack(">BI", 0, cap) + sels
                return struct.pack(">HII", TPM_ST_NO_SESSIONS, 10 + len(body), 0) + body
            if cap == 6:  # TPM_CAP_TPM_PROPERTIES
                props = {
                    0x100: 0x322E3000,  # PT_FAMILY_INDICATOR "2.0\0"
                    0x101: 0,           # PT_LEVEL
                    0x102: 159,         # PT_REVISION
                    0x103: 1,           # PT_DAY_OF_YEAR
                    0x104: 2026,        # PT_YEAR
                    0x105: 0x43554254,  # PT_MANUFACTURER "CUBT"
                    0x106: 0x43554254,  # PT_VENDOR_STRING_1
                    0x10B: 0x00010000,  # PT_FIRMWARE_VERSION_1
                    0x10C: 0x00000001,  # PT_FIRMWARE_VERSION_2
                    0x10D: 4096,        # PT_INPUT_BUFFER
                    0x111: 64,          # PT_HR_TRANSIENT_MIN
                    0x112: 64,          # PT_HR_PERSISTENT_MIN
                    0x113: 64,          # PT_HR_LOADED_MIN
                    0x114: 64,          # PT_ACTIVE_SESSIONS_MAX
                    0x115: 24,          # PT_PCR_COUNT
                    0x116: 3,           # PT_PCR_SELECT_MIN
                    0x11B: 4096,        # PT_MAX_COMMAND_SIZE
                    0x11C: 4096,        # PT_MAX_RESPONSE_SIZE
                    0x11D: 48,          # PT_MAX_DIGEST
                    0x200: 0,           # PT_PERMANENT
                    0x201: 0,           # PT_STARTUP_CLEAR
                }
                items = []
                for k in sorted(props.keys()):
                    if k >= prop and len(items) < max(1, count):
                        items.append((k, props[k]))
                if not items:
                    items = [(prop, 0)]
                payload = struct.pack(">BI", 0, cap) + struct.pack(">I", len(items))
                for k, v in items:
                    payload += struct.pack(">II", k, v)
                return struct.pack(">HII", TPM_ST_NO_SESSIONS, 10 + len(payload), 0) + payload
            # Empty capability list for other caps (e.g. TPM_CAP_ALGS / COMMANDS)
            body = struct.pack(">BII", 0, cap, 0)
            return struct.pack(">HII", TPM_ST_NO_SESSIONS, 10 + len(body), 0) + body

        if cc == TPM_CC_PCR_Read and len(req) >= 14:
            sel_cnt = struct.unpack(">I", req[10:14])[0]
            pos = 14
            out_sels = []
            out_vals = []
            for _ in range(sel_cnt):
                if pos + 3 > len(req):
                    break
                halg, sz = struct.unpack(">HB", req[pos:pos + 3])
                pos += 3
                mask = bytearray(req[pos:pos + sz])
                pos += sz
                ret_mask = bytearray(sz)
                for pcr in range(min(24, sz * 8)):
                    if mask[pcr // 8] & (1 << (pcr % 8)):
                        if halg == TPM_ALG_SHA256:
                            out_vals.append(self.pcr_sha256[pcr])
                            ret_mask[pcr // 8] |= (1 << (pcr % 8))
                        elif halg == TPM_ALG_SHA384:
                            out_vals.append(self.pcr_sha384[pcr])
                            ret_mask[pcr // 8] |= (1 << (pcr % 8))
                out_sels.append((halg, bytes(ret_mask)))
            body = struct.pack(">II", self.pcr_updates, len(out_sels))
            for halg, rmask in out_sels:
                body += struct.pack(">HB", halg, len(rmask)) + rmask
            body += struct.pack(">I", len(out_vals))
            for d in out_vals:
                body += struct.pack(">H", len(d)) + d
            return struct.pack(">HII", TPM_ST_NO_SESSIONS, 10 + len(body), 0) + body

        if cc == TPM_CC_PCR_Extend and tag == TPM_ST_SESSIONS and len(req) >= 22:
            pcr_handle = struct.unpack(">I", req[10:14])[0]
            auth_sz = struct.unpack(">I", req[14:18])[0]
            pos = 18 + auth_sz
            if pcr_handle < 24 and pos + 4 <= len(req):
                dig_cnt = struct.unpack(">I", req[pos:pos + 4])[0]
                pos += 4
                for _ in range(dig_cnt):
                    if pos + 2 > len(req):
                        break
                    halg = struct.unpack(">H", req[pos:pos + 2])[0]
                    pos += 2
                    if halg == TPM_ALG_SHA256 and pos + 32 <= len(req):
                        d = req[pos:pos + 32]
                        pos += 32
                        self.pcr_sha256[pcr_handle] = hashlib.sha256(
                            self.pcr_sha256[pcr_handle] + d
                        ).digest()
                    elif halg == TPM_ALG_SHA384 and pos + 48 <= len(req):
                        d = req[pos:pos + 48]
                        pos += 48
                        self.pcr_sha384[pcr_handle] = hashlib.sha384(
                            self.pcr_sha384[pcr_handle] + d
                        ).digest()
                    elif halg == 0x0004 and pos + 20 <= len(req):  # SHA1 (ignored)
                        pos += 20
                self.pcr_updates += 1
                self._log(
                    f"PCR_EXTEND pcr={pcr_handle} updates={self.pcr_updates} "
                    f"sha256={self.pcr_sha256[pcr_handle].hex()}"
                )
            # Minimal TPM_ST_SESSIONS response: header(10) + paramSize(4) + auth(5)
            body = struct.pack(">IHBH", 0, 0, 0, 0)
            return struct.pack(">HII", TPM_ST_SESSIONS, 10 + len(body), 0) + body

        # Default: succeed cleanly for OVMF TCG2 setup commands
        return struct.pack(">HII", TPM_ST_NO_SESSIONS, 10, 0)


def recv_exact(sock, n):
    buf = bytearray()
    while len(buf) < n:
        chunk = sock.recv(n - len(buf))
        if not chunk:
            return None
        buf.extend(chunk)
    return bytes(buf)


def serve(sock_path: str, log_file: str | None):
    if os.path.exists(sock_path):
        os.unlink(sock_path)
    srv = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
    srv.bind(sock_path)
    srv.listen(4)
    state = TPM2State(log_file=log_file)

    running = True
    def _stop(_sig, _frm):
        nonlocal running
        running = False
    signal.signal(signal.SIGTERM, _stop)
    signal.signal(signal.SIGINT, _stop)

    while running:
        r, _, _ = select.select([srv], [], [], 0.2)
        if not r:
            continue
        ctrl, _ = srv.accept()
        data_sock = None
        try:
            while running:
                watch = [ctrl] + ([data_sock] if data_sock is not None else [])
                rd, _, _ = select.select(watch, [], [], 0.2)
                if not rd:
                    continue
                if ctrl in rd:
                    raw, ancdata, _, _ = ctrl.recvmsg(4096, socket.CMSG_SPACE(4))
                    if not raw:
                        break
                    if len(raw) < 4:
                        continue
                    cmd = struct.unpack(">I", raw[:4])[0]
                    if cmd == CMD_GET_CAPABILITY:
                        # Support INIT..SET_BUFFERSIZE
                        ctrl.sendall(struct.pack(">Q", 0x000000000001FFFF))
                    elif cmd == CMD_INIT:
                        ctrl.sendall(struct.pack(">I", 0))
                    elif cmd == CMD_SET_DATAFD:
                        fds = []
                        for cmsg_level, cmsg_type, cmsg_data in ancdata:
                            if cmsg_level == socket.SOL_SOCKET and cmsg_type == socket.SCM_RIGHTS:
                                fds.append(struct.unpack("i", cmsg_data[:4])[0])
                        if fds:
                            if data_sock is not None:
                                data_sock.close()
                            data_sock = socket.fromfd(fds[0], socket.AF_UNIX, socket.SOCK_STREAM)
                            os.close(fds[0])
                        ctrl.sendall(struct.pack(">I", 0))
                    elif cmd == CMD_SET_BUFFERSIZE:
                        ctrl.sendall(struct.pack(">IIII", 0, 4096, 1024, 4096))
                    elif cmd == CMD_GET_TPMESTABLISHED:
                        ctrl.sendall(struct.pack(">IB3x", 0, 0))
                    else:
                        ctrl.sendall(struct.pack(">I", 0))
                if data_sock is not None and data_sock in rd:
                    hdr = recv_exact(data_sock, 10)
                    if hdr is None:
                        data_sock.close()
                        data_sock = None
                        continue
                    _, cmd_sz, _ = struct.unpack(">HII", hdr)
                    rest = recv_exact(data_sock, max(0, cmd_sz - 10))
                    if rest is None:
                        data_sock.close()
                        data_sock = None
                        continue
                    resp = state.handle_command(hdr + rest)
                    data_sock.sendall(resp)
        finally:
            if data_sock is not None:
                data_sock.close()
            ctrl.close()
    srv.close()
    if os.path.exists(sock_path):
        os.unlink(sock_path)


if __name__ == "__main__":
    ap = argparse.ArgumentParser()
    ap.add_argument("--socket", required=True)
    ap.add_argument("--log", default=None)
    args = ap.parse_args()
    serve(args.socket, args.log)
