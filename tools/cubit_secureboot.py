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
  * stamp-anchor <in-efi> <out-efi> --ed25519-pub <pub-file>
      Stamps a 32-byte Ed25519 public key (raw 32 B or 64-hex BOOT.PUB) and
      its SHA-384 Key_ID into BOOTX64.EFI's Authenticode-covered .rodata
      CBANCH01..ENDANCH1 trust anchor slot BEFORE sbsign.
  * sign-efi <pki-dir> <in-efi> <out-efi> [--ed25519-pub <pub-file>]
      Optionally stamps the embedded Ed25519 trust anchor, then Authenticode-
      signs BOOTX64.EFI with the CuBit Boot CA (DB) key via sbsign and
      verifies the signature with sbverify.
  * sign-manifest <ed25519-key> <boot-ccl> <out-sig-hex>
      Signs /EFI/CUBIT/BOOT.CCL with an Ed25519 private key (PEM or 32-byte
      raw seed) and writes the 128-hex /EFI/CUBIT/BOOT.SIG file.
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
EFI_CERT_SHA256_GUID = guid_bytes("c1c41626-504c-4092-aca9-41f936934328")
EFI_CERT_TYPE_PKCS7_GUID = guid_bytes("4aafd29d-68df-49ee-8aa9-347d375665a7")
CUBIT_OWNER_GUID = guid_bytes("c0b17001-5ec0-4b00-9a1e-c0b1705ec001")

# NV (0x1) | BS (0x2) | RT (0x4) | TIME_BASED_AUTHENTICATED_WRITE_ACCESS (0x20)
EFI_ATTR_AUTH_WRITE = 0x00000027
# EFI_ATTR_AUTH_WRITE | EFI_VARIABLE_APPEND_WRITE (0x40) — for User-Mode dbx updates
EFI_ATTR_AUTH_APPEND = 0x00000067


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


def make_sha256_esl(digests: list[bytes], owner: bytes = CUBIT_OWNER_GUID) -> bytes:
    if not digests:
        sys.exit("ERROR: make_sha256_esl requires at least one 32-byte SHA-256 digest")
    for d in digests:
        if len(d) != 32:
            sys.exit(f"ERROR: SHA-256 digest must be 32 bytes (got {len(d)})")
    sig_size = 16 + 32
    list_size = 28 + sig_size * len(digests)
    hdr = struct.pack("<16sIII", EFI_CERT_SHA256_GUID, list_size, 0, sig_size)
    return hdr + b"".join(owner + d for d in digests)


def pe_authenticode_sha256(pe: bytes) -> bytes:
    """Compute PE32+ Authenticode SHA-256 image digest per Microsoft PE/UEFI spec."""
    if len(pe) < 0x40 or pe[:2] != b"MZ":
        sys.exit("ERROR: not a PE/MZ image")
    (e_lfanew,) = struct.unpack_from("<I", pe, 0x3C)
    if e_lfanew + 24 > len(pe) or pe[e_lfanew : e_lfanew + 4] != b"PE\x00\x00":
        sys.exit("ERROR: invalid PE header")
    coff_off = e_lfanew + 4
    num_sections = struct.unpack_from("<H", pe, coff_off + 2)[0]
    size_of_opt = struct.unpack_from("<H", pe, coff_off + 16)[0]
    opt_off = coff_off + 20
    magic = struct.unpack_from("<H", pe, opt_off)[0]
    if magic != 0x020B:
        sys.exit(f"ERROR: expected PE32+ (0x020B), got 0x{magic:04x}")
    (size_of_headers,) = struct.unpack_from("<I", pe, opt_off + 60)
    checksum_off = opt_off + 64
    cert_dir_off = opt_off + 144  # Security Directory (index 4) in PE32+ DataDirectory
    cert_table_off, cert_table_size = struct.unpack_from("<II", pe, cert_dir_off)

    h = hashlib.sha256()
    h.update(pe[0:checksum_off])
    h.update(pe[checksum_off + 4 : cert_dir_off])
    h.update(pe[cert_dir_off + 8 : size_of_headers])

    sec_table_off = opt_off + size_of_opt
    sections: list[tuple[int, int]] = []
    for i in range(num_sections):
        off = sec_table_off + i * 40
        raw_size, raw_ptr = struct.unpack_from("<II", pe, off + 16)
        if raw_size > 0:
            sections.append((raw_ptr, raw_size))
    sections.sort(key=lambda item: item[0])

    hashed_end = size_of_headers
    for raw_ptr, raw_size in sections:
        h.update(pe[raw_ptr : raw_ptr + raw_size])
        hashed_end += raw_size

    # Extra data past sections, excluding appended Authenticode certificate table
    file_limit = len(pe) - cert_table_size if cert_table_off > 0 and cert_table_size > 0 else len(pe)
    if file_limit > hashed_end:
        h.update(pe[hashed_end:file_limit])
    return h.digest()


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
    attributes: int = EFI_ATTR_AUTH_WRITE,
) -> bytes:
    efi_time = pack_efi_time(timestamp)
    assert len(efi_time) == 16

    # UEFI 2.10 §8.2.2: UTF-16LE name (no NUL) || VendorGuid || Attributes || TimeStamp || Data
    tbs = (
        var_name.encode("utf-16-le")
        + vendor_guid
        + struct.pack("<I", attributes)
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


ANCHOR_LEAD_MAGIC = b"CBANCH01"
ANCHOR_TRAIL_MAGIC = b"ENDANCH1"
NEXT_ANCHOR_LEAD_MAGIC = b"CBANCH02"
NEXT_ANCHOR_TRAIL_MAGIC = b"ENDANCH2"
ANCHOR_SLOT_BYTES = 64
ANCHOR_VERSION = 1
ANCHOR_ALG_ED25519 = 1
ANCHOR_FLAG_ENROLLED = 1


def load_ed25519_pubkey_raw(path: Path) -> bytes:
    raw = path.read_bytes()
    if len(raw) == 32:
        return raw
    txt = raw.decode("ascii").strip()
    if len(txt) == 64:
        return bytes.fromhex(txt)
    # Try PEM SubjectPublicKeyInfo via openssl if someone passes a .pem
    if b"BEGIN PUBLIC KEY" in raw:
        res = subprocess.run(
            ["openssl", "pkey", "-pubin", "-in", str(path), "-outform", "DER"],
            check=True,
            capture_output=True,
        )
        der = res.stdout
        if len(der) == 44:
            return der[-32:]
    sys.exit(f"ERROR: unsupported Ed25519 public key format in {path} ({len(raw)} bytes)")


def compute_key_id(pk_raw: bytes) -> int:
    return struct.unpack("<Q", hashlib.sha384(pk_raw).digest()[:8])[0]


def stamp_embedded_anchor_bytes(
    efi_bytes: bytes,
    pk_raw: bytes,
    lead_magic: bytes = ANCHOR_LEAD_MAGIC,
    trail_magic: bytes = ANCHOR_TRAIL_MAGIC,
) -> tuple[bytes, int]:
    if len(pk_raw) != 32:
        sys.exit(f"ERROR: Ed25519 public key must be 32 bytes (got {len(pk_raw)})")
    key_id = compute_key_id(pk_raw)
    if key_id == 0:
        sys.exit("ERROR: degenerate Key_ID == 0")

    matches: list[int] = []
    start = 0
    while True:
        idx = efi_bytes.find(lead_magic, start)
        if idx < 0:
            break
        if (
            idx + ANCHOR_SLOT_BYTES <= len(efi_bytes)
            and efi_bytes[idx + 56 : idx + 64] == trail_magic
        ):
            ver = struct.unpack_from("<H", efi_bytes, idx + 8)[0]
            if ver == ANCHOR_VERSION:
                matches.append(idx)
        start = idx + 1

    if len(matches) != 1:
        sys.exit(
            f"ERROR: expected exactly 1 {lead_magic.decode()}..{trail_magic.decode()} slot in BOOTX64.EFI, found {len(matches)}"
        )

    slot_off = matches[0]
    packed = struct.pack(
        "<8sHHHHQ32s8s",
        lead_magic,
        ANCHOR_VERSION,
        ANCHOR_ALG_ED25519,
        32,
        ANCHOR_FLAG_ENROLLED,
        key_id,
        pk_raw,
        trail_magic,
    )
    assert len(packed) == ANCHOR_SLOT_BYTES
    patched = bytearray(efi_bytes)
    patched[slot_off : slot_off + ANCHOR_SLOT_BYTES] = packed
    return bytes(patched), key_id


def cmd_stamp_anchor(args: argparse.Namespace) -> None:
    pk_raw = load_ed25519_pubkey_raw(Path(args.ed25519_pub))
    efi_in = Path(args.in_efi).read_bytes()
    patched, key_id = stamp_embedded_anchor_bytes(efi_in, pk_raw)
    if args.next_ed25519_pub:
        next_pk = load_ed25519_pubkey_raw(Path(args.next_ed25519_pub))
        patched, next_id = stamp_embedded_anchor_bytes(
            patched, next_pk, NEXT_ANCHOR_LEAD_MAGIC, NEXT_ANCHOR_TRAIL_MAGIC
        )
        print(f"cubit_secureboot: stamped CBANCH02 rotation anchor (key_id=0x{next_id:016x})")
    out_path = Path(args.out_efi)
    out_path.parent.mkdir(parents=True, exist_ok=True)
    out_path.write_bytes(patched)
    print(f"cubit_secureboot: stamped embedded Ed25519 trust anchor into {out_path} (key_id=0x{key_id:016x})")


def cmd_sign_manifest(args: argparse.Namespace) -> None:
    key_path = Path(args.ed25519_key)
    key_bytes = key_path.read_bytes()
    with tempfile.TemporaryDirectory(prefix="cubit-sb-man.") as td:
        tmp = Path(td)
        if b"BEGIN PRIVATE KEY" in key_bytes:
            pem_path = key_path
        else:
            if len(key_bytes) == 32:
                raw_seed = key_bytes
            else:
                txt = key_bytes.decode("ascii", errors="ignore").strip()
                if len(txt) not in (64, 128):
                    sys.exit(f"ERROR: unsupported Ed25519 private key format in {args.ed25519_key}")
                raw_seed = bytes.fromhex(txt)[:32]
            # RFC 8410 Ed25519 PKCS#8 PrivateKeyInfo DER
            der = bytes.fromhex("302e020100300506032b657004220420") + raw_seed
            der_path = tmp / "ed25519.der"
            pem_path = tmp / "ed25519.pem"
            der_path.write_bytes(der)
            run(["openssl", "pkey", "-inform", "DER", "-in", str(der_path), "-out", str(pem_path)])

        sig_bin = tmp / "manifest.sig"
        run(
            [
                "openssl",
                "pkeyutl",
                "-sign",
                "-inkey",
                str(pem_path),
                "-rawin",
                "-in",
                str(args.boot_ccl),
                "-out",
                str(sig_bin),
            ]
        )
        sig = sig_bin.read_bytes()
        assert len(sig) == 64
        Path(args.out_sig).write_text(sig.hex() + "\n", encoding="ascii")
    print(f"cubit_secureboot: signed {args.boot_ccl} -> {args.out_sig}")


def cmd_sign_efi(args: argparse.Namespace) -> None:
    pki = Path(args.pki_dir)
    sbsign = shutil.which("sbsign")
    sbverify = shutil.which("sbverify")
    if not sbsign:
        sys.exit("ERROR: sbsign not found in PATH")

    in_efi = Path(args.in_efi)
    with tempfile.TemporaryDirectory(prefix="cubit-sb-sign.") as td:
        src_efi = in_efi
        if args.ed25519_pub:
            pk_raw = load_ed25519_pubkey_raw(Path(args.ed25519_pub))
            patched, key_id = stamp_embedded_anchor_bytes(in_efi.read_bytes(), pk_raw)
            if args.next_ed25519_pub:
                next_pk = load_ed25519_pubkey_raw(Path(args.next_ed25519_pub))
                patched, next_id = stamp_embedded_anchor_bytes(
                    patched, next_pk, NEXT_ANCHOR_LEAD_MAGIC, NEXT_ANCHOR_TRAIL_MAGIC
                )
                print(
                    f"cubit_secureboot: stamped CBANCH02 rotation anchor (key_id=0x{next_id:016x}) before sbsign"
                )
            src_efi = Path(td) / "BOOTX64.STAMPED.EFI"
            src_efi.write_bytes(patched)
            print(f"cubit_secureboot: stamped embedded Ed25519 trust anchor (key_id=0x{key_id:016x}) before sbsign")

        run(
            [
                sbsign,
                "--key",
                str(pki / "DB.key"),
                "--cert",
                str(pki / "DB.crt"),
                "--output",
                str(args.out_efi),
                str(src_efi),
            ]
        )
        if sbverify:
            run([sbverify, "--cert", str(pki / "DB.crt"), str(args.out_efi)])


def cmd_pe_hash(args: argparse.Namespace) -> None:
    digest = pe_authenticode_sha256(Path(args.efi).read_bytes())
    print(digest.hex())


def cmd_build_dbx(args: argparse.Namespace) -> None:
    pki = Path(args.pki_dir)
    digests: list[bytes] = []
    for efi_path in args.revoke_efi:
        digests.append(pe_authenticode_sha256(Path(efi_path).read_bytes()))
    for hx in args.revoke_sha256:
        raw = bytes.fromhex(hx.strip())
        if len(raw) != 32:
            sys.exit(f"ERROR: --revoke-sha256 must be 64 hex chars (got {len(hx)})")
        digests.append(raw)
    if not digests:
        sys.exit("ERROR: build-dbx requires at least one --revoke-efi or --revoke-sha256")
    if args.timestamp:
        ts = datetime.datetime.fromisoformat(args.timestamp.replace("Z", "+00:00")).astimezone(
            datetime.timezone.utc
        )
    else:
        ts = datetime.datetime.now(datetime.timezone.utc)
    attrs = EFI_ATTR_AUTH_WRITE if args.replace else EFI_ATTR_AUTH_APPEND
    esl = make_sha256_esl(digests)
    auth = make_auth_var("dbx", EFI_IMAGE_SECURITY_DATABASE, esl, pki / "KEK.crt", pki / "KEK.key", ts, attrs)
    out = Path(args.out_dbx)
    out.parent.mkdir(parents=True, exist_ok=True)
    out.write_bytes(auth)
    print(f"cubit_secureboot: built KEK-signed dbx update ({len(digests)} hash(es), append={not args.replace}) -> {out}")
    for d in digests:
        print(f"  revoked Authenticode SHA-256: {d.hex()}")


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

    p_stamp = sub.add_parser("stamp-anchor", help="Stamp embedded Ed25519 trust anchor into BOOTX64.EFI (.rodata).")
    p_stamp.add_argument("in_efi")
    p_stamp.add_argument("out_efi")
    p_stamp.add_argument("--ed25519-pub", required=True, help="32-byte raw, 64-hex BOOT.PUB, or PEM Ed25519 public key.")
    p_stamp.add_argument("--next-ed25519-pub", default=None, help="Optional secondary rotation Ed25519 pubkey (CBANCH02).")
    p_stamp.set_defaults(func=cmd_stamp_anchor)

    p_sign = sub.add_parser("sign-efi", help="Authenticode-sign BOOTX64.EFI with DB key.")
    p_sign.add_argument("pki_dir")
    p_sign.add_argument("in_efi")
    p_sign.add_argument("out_efi")
    p_sign.add_argument("--ed25519-pub", default=None, help="Optional Ed25519 pubkey to stamp before sbsign.")
    p_sign.add_argument("--next-ed25519-pub", default=None, help="Optional CBANCH02 rotation Ed25519 pubkey to stamp before sbsign.")
    p_sign.set_defaults(func=cmd_sign_efi)

    p_man = sub.add_parser("sign-manifest", help="Sign /EFI/CUBIT/BOOT.CCL with an Ed25519 private key.")
    p_man.add_argument("ed25519_key")
    p_man.add_argument("boot_ccl")
    p_man.add_argument("out_sig")
    p_man.set_defaults(func=cmd_sign_manifest)

    p_pe = sub.add_parser("pe-hash", help="Compute PE32+ Authenticode SHA-256 digest of an EFI image.")
    p_pe.add_argument("efi")
    p_pe.set_defaults(func=cmd_pe_hash)

    p_dbx = sub.add_parser("build-dbx", help="Build KEK-signed UEFI dbx revocation update (DBX.AUT).")
    p_dbx.add_argument("pki_dir")
    p_dbx.add_argument("out_dbx")
    p_dbx.add_argument("--revoke-efi", action="append", default=[], help="PE32+ EFI binary whose Authenticode SHA-256 to revoke.")
    p_dbx.add_argument("--revoke-sha256", action="append", default=[], help="Explicit 64-hex Authenticode SHA-256 digest to revoke.")
    p_dbx.add_argument("--replace", action="store_true", help="Use AUTH_WRITE (replace) instead of AUTH_APPEND (default).")
    p_dbx.add_argument("--timestamp", default=None)
    p_dbx.set_defaults(func=cmd_build_dbx)

    args = parser.parse_args()
    args.func(args)


if __name__ == "__main__":
    main()
