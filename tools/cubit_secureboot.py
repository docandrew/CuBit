#!/usr/bin/env python3
"""CuBit UEFI 2.10 Secure Boot PKI, .auth bundle generator, and PE32+ signer.

Pure Python + OpenSSL + sbsign (zero external efitools dependency):
  * init-pki <out-dir> [--extra-db-cert <pem-or-der> ...]
      Generates PK, KEK, and CuBit Boot CA (DB) X.509 RSA-2048/SHA-256 certs,
      packs UEFI 2.10 EFI_SIGNATURE_LISTs (.esl) and signed
      EFI_VARIABLE_AUTHENTICATION_2 bundles (DB.AUT, KEK.AUT, PK.AUT — strict
      FAT32 8.3 names) plus CA.FPR (64-hex SHA-256 fingerprint of CuBit Boot CA).
      Pass --extra-db-cert (e.g. Microsoft UEFI CA 2011/2023) to preserve third-
      party firmware/dual-boot CAs alongside the CuBit Boot CA inside DB.AUT.
  * sign-efi <pki-dir> <in-efi> <out-efi>
      Authenticode-signs BOOTX64.EFI with the CuBit Boot CA (DB) key via sbsign
      and verifies the signature with sbverify.
"""

from __future__ import annotations

import argparse
import datetime
import hashlib
import shutil
import struct
import subprocess
import sys
import tempfile
import uuid
from pathlib import Path


def guid_bytes(u: str) -> bytes:
    return uuid.UUID(u).bytes_le


EFI_GLOBAL_VARIABLE = guid_bytes("8be4df61-93ca-11d2-aa0d-00e098032b8c")
EFI_IMAGE_SECURITY_DATABASE = guid_bytes("d719b2cb-3d3a-4596-a3bc-dad00e67656f")
EFI_CERT_X509_GUID = guid_bytes("a5c059a1-94e4-4aa7-87b5-ab155c2bf072")
EFI_CERT_TYPE_PKCS7_GUID = guid_bytes("4aafd29d-68df-49ee-8aa9-347d375665a7")
CUBIT_OWNER_GUID = guid_bytes("c0b17001-5ec0-4b00-9a1e-c0b1705ec001")

# NV (0x1) | BS (0x2) | RT (0x4) | TIME_BASED_AUTHENTICATED_WRITE_ACCESS (0x20)
EFI_ATTR_AUTH_WRITE = 0x00000027


def run(cmd: list[str], **kwargs) -> None:
    subprocess.run(cmd, check=True, **kwargs)


def make_self_signed_cert(key_pem: Path, cert_pem: Path, cert_der: Path, cn: str) -> None:
    run(
        [
            "openssl",
            "req",
            "-newkey",
            "rsa:2048",
            "-nodes",
            "-keyout",
            str(key_pem),
            "-new",
            "-x509",
            "-sha256",
            "-days",
            "7300",
            "-subj",
            f"/CN={cn}/O=CuBitOS/",
            "-out",
            str(cert_pem),
        ],
        stdout=subprocess.DEVNULL,
        stderr=subprocess.DEVNULL,
    )
    run(
        ["openssl", "x509", "-in", str(cert_pem), "-outform", "DER", "-out", str(cert_der)],
        stdout=subprocess.DEVNULL,
        stderr=subprocess.DEVNULL,
    )


def load_cert_der(path: Path) -> bytes:
    raw = path.read_bytes()
    if b"-----BEGIN CERTIFICATE-----" in raw:
        with tempfile.NamedTemporaryFile(suffix=".der", delete=False) as tmp:
            out = Path(tmp.name)
        try:
            run(
                ["openssl", "x509", "-in", str(path), "-outform", "DER", "-out", str(out)],
                stdout=subprocess.DEVNULL,
                stderr=subprocess.DEVNULL,
            )
            return out.read_bytes()
        finally:
            out.unlink(missing_ok=True)
    return raw


def make_x509_esl(certs_der: list[bytes], owner: bytes = CUBIT_OWNER_GUID) -> bytes:
    chunks: list[bytes] = []
    for der in certs_der:
        sig_size = 16 + len(der)
        list_size = 28 + sig_size
        hdr = struct.pack("<16sIII", EFI_CERT_X509_GUID, list_size, 0, sig_size)
        chunks.append(hdr + owner + der)
    return b"".join(chunks)


def pack_efi_time(dt: datetime.datetime) -> bytes:
    return struct.pack(
        "<HBBBBBBIhBB",
        dt.year,
        dt.month,
        dt.day,
        dt.hour,
        dt.minute,
        dt.second,
        0,  # Pad1
        0,  # Nanosecond
        0,  # TimeZone (UTC)
        0,  # Daylight
        0,  # Pad2
    )


def make_auth_var(
    var_name: str,
    vendor_guid: bytes,
    esl_data: bytes,
    signer_cert_pem: Path,
    signer_key_pem: Path,
    timestamp: datetime.datetime,
) -> bytes:
    efi_time = pack_efi_time(timestamp)
    assert len(efi_time) == 16

    # UEFI 2.10 §8.2.2: UTF-16LE name (no NUL) || VendorGuid || Attributes || TimeStamp || Data
    tbs = (
        var_name.encode("utf-16-le")
        + vendor_guid
        + struct.pack("<I", EFI_ATTR_AUTH_WRITE)
        + efi_time
        + esl_data
    )

    with tempfile.TemporaryDirectory(prefix="cubit-sb-auth.") as td:
        tbs_file = Path(td) / "tbs.bin"
        sig_file = Path(td) / "sig.p7"
        tbs_file.write_bytes(tbs)
        # Detached PKCS#7 SignedData (no authenticated attributes -> UEFI 2.10 compliant)
        run(
            [
                "openssl",
                "smime",
                "-sign",
                "-binary",
                "-in",
                str(tbs_file),
                "-signer",
                str(signer_cert_pem),
                "-inkey",
                str(signer_key_pem),
                "-md",
                "sha256",
                "-noattr",
                "-outform",
                "DER",
                "-out",
                str(sig_file),
            ],
            stdout=subprocess.DEVNULL,
            stderr=subprocess.DEVNULL,
        )
        p7_der = sig_file.read_bytes()

    dw_length = 24 + len(p7_der)
    win_cert = struct.pack("<IHH16s", dw_length, 0x0200, 0x0EF1, EFI_CERT_TYPE_PKCS7_GUID) + p7_der
    return efi_time + win_cert + esl_data


def cmd_init_pki(args: argparse.Namespace) -> None:
    out = Path(args.out_dir)
    out.mkdir(parents=True, exist_ok=True)
    if args.timestamp:
        ts = datetime.datetime.fromisoformat(args.timestamp.replace("Z", "+00:00")).astimezone(
            datetime.timezone.utc
        )
    else:
        ts = datetime.datetime.now(datetime.timezone.utc)

    make_self_signed_cert(out / "PK.key", out / "PK.crt", out / "PK.der", f"{args.prefix} Platform Key (PK)")
    make_self_signed_cert(out / "KEK.key", out / "KEK.crt", out / "KEK.der", f"{args.prefix} Key Exchange Key (KEK)")
    make_self_signed_cert(out / "DB.key", out / "DB.crt", out / "DB.der", f"{args.prefix} Boot Signing CA (db)")

    db_certs = [(out / "DB.der").read_bytes()]
    for extra in args.extra_db_cert:
        db_certs.append(load_cert_der(Path(extra)))

    pk_esl = make_x509_esl([(out / "PK.der").read_bytes()])
    kek_esl = make_x509_esl([(out / "KEK.der").read_bytes()])
    db_esl = make_x509_esl(db_certs)

    (out / "PK.esl").write_bytes(pk_esl)
    (out / "KEK.esl").write_bytes(kek_esl)
    (out / "DB.esl").write_bytes(db_esl)

    (out / "PK.AUT").write_bytes(
        make_auth_var("PK", EFI_GLOBAL_VARIABLE, pk_esl, out / "PK.crt", out / "PK.key", ts)
    )
    (out / "KEK.AUT").write_bytes(
        make_auth_var("KEK", EFI_GLOBAL_VARIABLE, kek_esl, out / "PK.crt", out / "PK.key", ts)
    )
    (out / "DB.AUT").write_bytes(
        make_auth_var("db", EFI_IMAGE_SECURITY_DATABASE, db_esl, out / "KEK.crt", out / "KEK.key", ts)
    )
    for kname in ("PK.key", "KEK.key", "DB.key"):
        (out / kname).chmod(0o600)

    fpr = hashlib.sha256((out / "DB.der").read_bytes()).hexdigest()
    (out / "CA.FPR").write_text(fpr + "\n", encoding="ascii")
    print(f"cubit_secureboot: initialized PKI in {out}")
    print(f"  CuBit Boot CA SHA-256: {fpr}")
    print(f"  DB certs included:     {len(db_certs)}")


def cmd_sign_efi(args: argparse.Namespace) -> None:
    pki = Path(args.pki_dir)
    sbsign = shutil.which("sbsign")
    sbverify = shutil.which("sbverify")
    if not sbsign:
        sys.exit("ERROR: sbsign not found in PATH")
    run(
        [
            sbsign,
            "--key",
            str(pki / "DB.key"),
            "--cert",
            str(pki / "DB.crt"),
            "--output",
            str(args.out_efi),
            str(args.in_efi),
        ]
    )
    if sbverify:
        run([sbverify, "--cert", str(pki / "DB.crt"), str(args.out_efi)])


def main() -> None:
    parser = argparse.ArgumentParser(description="CuBit UEFI 2.10 Secure Boot PKI & Authenticode helper.")
    sub = parser.add_subparsers(dest="cmd", required=True)

    p_init = sub.add_parser("init-pki", help="Generate PK/KEK/DB keys and UEFI .AUT enrollment bundles.")
    p_init.add_argument("out_dir")
    p_init.add_argument("--prefix", default="CuBitOS")
    p_init.add_argument("--extra-db-cert", action="append", default=[])
    p_init.add_argument(
        "--timestamp",
        default=None,
        help="Optional UTC ISO-8601 timestamp (e.g. 2026-12-08T12:00:00Z) for reproducible AuthVars.",
    )
    p_init.set_defaults(func=cmd_init_pki)

    p_sign = sub.add_parser("sign-efi", help="Authenticode-sign BOOTX64.EFI with DB key.")
    p_sign.add_argument("pki_dir")
    p_sign.add_argument("in_efi")
    p_sign.add_argument("out_efi")
    p_sign.set_defaults(func=cmd_sign_efi)

    args = parser.parse_args()
    args.func(args)


if __name__ == "__main__":
    main()
