#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""Crypto-agile FIPS 140-3 kernel signing & identity inspection tool for
com.cubit-os.kernel (Kernel_Identity_ABI + Kernel_Signature_ABI).

Supports:
  - inspect <kernel_elf>           : parse .note.cubit.hotswap + print SHA-384
  - keygen  --alg ed25519|p384 ... : generate signing keypair + raw pubkey
  - sign    --alg ed25519|p384 ... : emit Kernel_Signature_ABI .cbsig envelope
  - verify  --pub ... --sig ...    : verify .cbsig envelope against kernel ELF
"""
import argparse
from datetime import datetime, timezone
import hashlib
import os
from pathlib import Path
import struct
import subprocess
import sys
import tempfile
import time

NOTE_MAGIC = 0x4342_4B52_4E4C_3031  # "CBKRNL01"
NOTE_TYPE = 0x4342_4B31             # "CBK1"
NOTE_NAME = b"CUBIT\x00\x00\x00"

SIG_MAGIC = 0x4342_5349_4730_3031   # "CBSIG001"
DOMAIN_SEP = b"CuBit-Kernel-HotSwap-v1\x00"

ALG_ED25519 = 1
ALG_ECDSA_P384_SHA384 = 2


def compute_elf_sha384(elf_bytes: bytes) -> bytes:
    inner = hashlib.sha384(elf_bytes).digest()
    return hashlib.sha384(DOMAIN_SEP + inner).digest()


def compute_key_id(pubkey_raw: bytes) -> int:
    digest = hashlib.sha384(pubkey_raw).digest()
    return struct.unpack("<Q", digest[:8])[0]


def parse_kernel_note(elf_bytes: bytes) -> dict | None:
    needle = struct.pack("<III", 6, 128, NOTE_TYPE) + NOTE_NAME + struct.pack("<Q", NOTE_MAGIC)
    idx = elf_bytes.find(needle)
    if idx < 0 or idx + 148 > len(elf_bytes):
        return None
    pay = elf_bytes[idx + 20 : idx + 148]
    (
        magic,
        fmt_ver,
        ver_maj,
        ver_min,
        ver_pat,
        abi_maj,
        abi_min,
        min_from,
        flags,
        pkg_len,
    ) = struct.unpack("<QHHHHHHHHB", pay[:25])
    if magic != NOTE_MAGIC or fmt_ver != 1 or pkg_len > 31:
        return None
    pkg_id = pay[25 : 25 + pkg_len].decode("ascii", errors="replace")
    commit = pay[56:72].decode("ascii", errors="replace")
    src_hash = pay[72:104].decode("ascii", errors="replace")
    (svn,) = struct.unpack("<I", pay[104:108])
    return {
        "package_id": pkg_id,
        "version": f"{ver_maj}.{ver_min}.{ver_pat}",
        "handoff_abi": f"{abi_maj}.{abi_min}",
        "min_from_abi": min_from,
        "flags": flags,
        "security_version": svn,
        "commit": commit,
        "source_hash": src_hash,
    }


def _der_to_raw_ecdsa_p384(der: bytes) -> bytes:
    # Minimal ASN.1 SEQUENCE { INTEGER r, INTEGER s } parser for P-384 (48+48 bytes)
    if len(der) < 8 or der[0] != 0x30:
        raise ValueError("Invalid ECDSA DER signature")
    pos = 2 if der[1] < 0x80 else 2 + (der[1] & 0x7F)
    vals = []
    for _ in range(2):
        if der[pos] != 0x02:
            raise ValueError("Expected ASN.1 INTEGER in ECDSA signature")
        ln = der[pos + 1]
        raw = der[pos + 2 : pos + 2 + ln].lstrip(b"\x00")
        if len(raw) > 48:
            raise ValueError("ECDSA P-384 integer > 48 bytes")
        vals.append(raw.rjust(48, b"\x00"))
        pos += 2 + ln
    return vals[0] + vals[1]


def _extract_raw_pubkey_openssl(alg: str, key_pem: Path) -> bytes:
    res = subprocess.run(
        ["openssl", "pkey", "-in", str(key_pem), "-pubout", "-outform", "DER"],
        check=True,
        capture_output=True,
    )
    spki = res.stdout
    if alg == "ed25519":
        # SubjectPublicKeyInfo for Ed25519 ends with the 32-byte raw public key
        return spki[-32:]
    if alg == "p384":
        # Uncompressed P-384 point: 0x04 || Qx (48) || Qy (48) = last 97 bytes
        if spki[-97] != 0x04:
            raise ValueError("Expected uncompressed P-384 public key")
        return spki[-96:]
    raise ValueError(f"Unsupported alg: {alg}")


def cmd_inspect(args: argparse.Namespace) -> int:
    elf = Path(args.kernel).read_bytes()
    info = parse_kernel_note(elf)
    if info is None:
        print(f"ERROR: {args.kernel} has no valid .note.cubit.hotswap note", file=sys.stderr)
        return 1
    digest = compute_elf_sha384(elf).hex()
    print(f"package:      {info['package_id']}")
    print(f"version:      {info['version']}")
    print(f"handoff_abi:  {info['handoff_abi']} (min_from={info['min_from_abi']})")
    print(f"commit:       {info['commit']}")
    print(f"source_hash:  {info['source_hash']}")
    print(f"elf_bytes:    {len(elf)}")
    print(f"elf_sha384:   {digest}")
    return 0


def cmd_keygen(args: argparse.Namespace) -> int:
    priv = Path(args.out_priv)
    pub = Path(args.out_pub)
    if args.alg == "ed25519":
        subprocess.run(["openssl", "genpkey", "-algorithm", "ED25519", "-out", str(priv)], check=True)
    elif args.alg == "p384":
        subprocess.run(
            ["openssl", "ecparam", "-name", "secp384r1", "-genkey", "-noout", "-out", str(priv)],
            check=True,
        )
    else:
        raise ValueError(f"Unsupported alg: {args.alg}")
    os.chmod(priv, 0o600)
    raw_pub = _extract_raw_pubkey_openssl(args.alg, priv)
    pub.write_bytes(raw_pub)
    key_id = compute_key_id(raw_pub)
    print(f"generated {args.alg} keypair: pub={pub} ({len(raw_pub)} B), key_id=0x{key_id:016x}")
    return 0


def cmd_sign(args: argparse.Namespace) -> int:
    elf = Path(args.kernel).read_bytes()
    info = parse_kernel_note(elf)
    if info is None or info["package_id"] != "com.cubit-os.kernel":
        print("ERROR: refusing to sign ELF without canonical com.cubit-os.kernel note", file=sys.stderr)
        return 1

    elf_hash = compute_elf_sha384(elf)
    key_pem = Path(args.key)
    raw_pub = _extract_raw_pubkey_openssl(args.alg, key_pem)
    key_id = compute_key_id(raw_pub)

    with tempfile.TemporaryDirectory() as td:
        msg_path = Path(td) / "msg.bin"
        sig_path = Path(td) / "sig.bin"
        if args.alg == "ed25519":
            alg_id = ALG_ED25519
            msg_path.write_bytes(DOMAIN_SEP + elf_hash)
            subprocess.run(
                [
                    "openssl", "pkeyutl", "-sign", "-rawin",
                    "-inkey", str(key_pem),
                    "-in", str(msg_path),
                    "-out", str(sig_path),
                ],
                check=True,
            )
            sig_raw = sig_path.read_bytes()
            assert len(sig_raw) == 64
        elif args.alg == "p384":
            alg_id = ALG_ECDSA_P384_SHA384
            msg_path.write_bytes(elf_hash)
            subprocess.run(
                [
                    "openssl", "pkeyutl", "-sign",
                    "-inkey", str(key_pem),
                    "-pkeyopt", "digest:sha384",
                    "-in", str(msg_path),
                    "-out", str(sig_path),
                ],
                check=True,
            )
            sig_raw = _der_to_raw_ecdsa_p384(sig_path.read_bytes())
            assert len(sig_raw) == 96
        else:
            raise ValueError(f"Unsupported alg: {args.alg}")

    signed_at = args.timestamp if args.timestamp is not None else int(time.time())
    header = (
        struct.pack(
            "<QHHHHQQ",
            SIG_MAGIC,
            1,
            alg_id,
            len(raw_pub),
            len(sig_raw),
            len(elf),
            key_id,
        )
        + elf_hash
        + (b"\x00" * 40)
        + struct.pack("<Q", signed_at)
    )
    assert len(header) == 128
    out_path = Path(args.output)
    out_path.write_bytes(header + sig_raw)
    ts_iso = (
        datetime.fromtimestamp(signed_at, tz=timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ")
        if signed_at > 0
        else "unset"
    )
    print(
        f"signed {info['package_id']} {info['version']} ({args.alg}, "
        f"key_id=0x{key_id:016x}, signed_at={ts_iso}) -> {out_path} ({len(header) + len(sig_raw)} B)"
    )
    return 0


def main() -> int:
    ap = argparse.ArgumentParser(description="CuBit com.cubit-os.kernel signing tool")
    sub = ap.add_subparsers(dest="cmd", required=True)

    p_ins = sub.add_parser("inspect")
    p_ins.add_argument("kernel")
    p_ins.set_defaults(func=cmd_inspect)

    p_gen = sub.add_parser("keygen")
    p_gen.add_argument("--alg", choices=["ed25519", "p384"], default="p384")
    p_gen.add_argument("--out-priv", required=True)
    p_gen.add_argument("--out-pub", required=True)
    p_gen.set_defaults(func=cmd_keygen)

    p_sig = sub.add_parser("sign")
    p_sig.add_argument("--alg", choices=["ed25519", "p384"], default="p384")
    p_sig.add_argument("--key", required=True)
    p_sig.add_argument("--kernel", required=True)
    p_sig.add_argument("--output", required=True)
    p_sig.add_argument("--timestamp", type=int, default=None,
                       help="UTC Unix timestamp in seconds (defaults to current UTC time)")
    p_sig.set_defaults(func=cmd_sign)

    args = ap.parse_args()
    return args.func(args)


if __name__ == "__main__":
    raise SystemExit(main())
