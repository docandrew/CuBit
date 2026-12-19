#!/usr/bin/env python3
"""Self-contained local IMAPS (993/1993) + SMTPS (465/1465) test server for CuBit Mail.

Uses implicit TLS 1.3 (ECDSA P-256 test PKI generated via openssl) so CuBit Mail
can be tested end-to-end against real encrypted IMAP4rev1 + SMTP AUTH PLAIN
before pointing it at live Fastmail / Gmail / iCloud accounts.

Usage:
  python3 tools/mail-test-server.py [--host 127.0.0.1] [--imap-port 1993] [--smtp-port 1465]
                                    [--pki-dir /tmp/cubit-mail-test-pki]
                                    [--user doc@cubit-test.local] [--password test-app-password]

From QEMU (SLIRP networking):
  Host 127.0.0.1 is reachable from the guest at 10.0.2.2 (bind --host 0.0.0.0
  or 127.0.0.1 depending on QEMU hostfwd; SLIRP maps guest 10.0.2.2 -> host
  127.0.0.1 automatically).
"""

from __future__ import annotations

import argparse
import base64
import os
import re
import socket
import ssl
import subprocess
import sys
import threading
import time
from dataclasses import dataclass, field
from pathlib import Path
from typing import Dict, List, Optional, Set, Tuple


@dataclass
class MailMessage:
    uid: int
    raw: bytes
    flags: Set[str] = field(default_factory=set)


class MailStore:
    def __init__(self, user: str, password: str) -> None:
        self.user = user
        self.password = password
        self.lock = threading.Lock()
        self.next_uid = 101
        self.boxes: Dict[str, List[MailMessage]] = {
            "INBOX": [],
            "Sent": [],
            "Drafts": [],
            "Archive": [],
            "Quarantine": [],
        }
        self._seed_initial_messages()

    def _add_unlocked(self, box: str, raw_text: str, flags: Optional[Set[str]] = None) -> int:
        uid = self.next_uid
        self.next_uid += 1
        # Normalize to CRLF for RFC 5322 wire compliance
        raw_crlf = raw_text.replace("\r\n", "\n").replace("\n", "\r\n").encode("utf-8")
        self.boxes.setdefault(box, []).append(
            MailMessage(uid=uid, raw=raw_crlf, flags=set(flags or ()))
        )
        return uid

    def _seed_initial_messages(self) -> None:
        to_addr = self.user
        self._add_unlocked(
            "INBOX",
            f"From: Maya Chen <maya@cubit-test.local>\n"
            f"To: {to_addr}\n"
            f"Subject: Q4 Architecture Review & Invite\n"
            f"Date: Sat, 19 Dec 2026 10:15:00 -0700\n"
            f"Authentication-Results: mx.cubit-test.local; spf=pass; dkim=pass; dmarc=pass\n"
            f"MIME-Version: 1.0\n"
            f"Content-Type: multipart/mixed; boundary=\"mix1\"\n"
            f"\n"
            f"--mix1\n"
            f"Content-Type: text/html; charset=utf-8\n"
            f"\n"
            f"<p>Hi Doc,</p>\n"
            f"<p>Welcome to the local CuBit IMAPS/SMTPS test server! This message exercises "
            f"HTML sanitization, tracker blocking, attachment preview, and .ics calendar invites.</p>\n"
            f"<p>Review doc: <a href=\"https://docs.cubit-test.local/q4-review\">Q4 Architecture Spec</a>.</p>\n"
            f"<img src=\"https://tracker.invalid/open.gif\" width=\"1\" height=\"1\">\n"
            f"<img src=\"https://analytics.invalid/pixel.png\">\n"
            f"--mix1\n"
            f"Content-Type: text/markdown; name=\"q4-review.md\"\n"
            f"\n"
            f"# Q4 Architecture Notes\n"
            f"\n"
            f"- SPARKTLS pre-beta hardening + ML-DSA verification enabled.\n"
            f"- mail.app runs with zero may_launch and scoped IMAPS/SMTPS ports only.\n"
            f"--mix1\n"
            f"Content-Type: text/calendar; method=REQUEST; name=\"review.ics\"\n"
            f"\n"
            f"BEGIN:VCALENDAR\n"
            f"BEGIN:VEVENT\n"
            f"SUMMARY:Q4 Architecture Review\n"
            f"DTSTART:20261221T170000Z\n"
            f"LOCATION:CuBit Bridge Room\n"
            f"ORGANIZER:maya@cubit-test.local\n"
            f"END:VEVENT\n"
            f"END:VCALENDAR\n"
            f"--mix1--\n",
        )

        self._add_unlocked(
            "INBOX",
            f"From: Billing Alert <security@paypa1-verify.net>\n"
            f"To: {to_addr}\n"
            f"Reply-To: harvest@evil-drop.biz\n"
            f"Subject: Urgent: Verify your billing profile now\n"
            f"Date: Sat, 19 Dec 2026 09:42:00 -0700\n"
            f"Authentication-Results: mx.cubit-test.local; spf=fail; dkim=fail; dmarc=fail\n"
            f"MIME-Version: 1.0\n"
            f"Content-Type: text/html; charset=utf-8\n"
            f"\n"
            f"<script>window.location='https://evil.invalid/steal'</script>\n"
            f"<p>Dear Customer,</p>\n"
            f"<p>Sign in immediately at "
            f"<a href=\"https://paypa1-verify.net/login\">https://paypal.com/account</a> "
            f"or <a href=\"https://xn--pypal-4ve.com/verify\">Secure Portal</a>.</p>\n"
            f"<img src=\"https://paypa1-verify.net/pixel.gif\">\n",
        )

        long_lines = "\n".join(
            f"Line {i:02d}: SPARKTLS TLS 1.3 handshake + AES-256-GCM record framing verified over IMAPS 993."
            for i in range(1, 36)
        )
        self._add_unlocked(
            "INBOX",
            f"From: Alex Rivera <alex@cubit-test.local>\n"
            f"To: {to_addr}\n"
            f"Subject: SPARKTLS Pre-Beta Hardening & Scroll Test\n"
            f"Date: Sat, 19 Dec 2026 08:30:00 -0700\n"
            f"Authentication-Results: mx.cubit-test.local; spf=pass; dkim=pass; dmarc=pass\n"
            f"MIME-Version: 1.0\n"
            f"Content-Type: text/plain; charset=utf-8\n"
            f"\n"
            f"Hey Doc,\n\n"
            f"Here is a longer multi-line message so you can verify mouse-wheel and PageUp/PageDown "
            f"scrolling inside the CuBit Mail reader:\n\n"
            f"{long_lines}\n\n"
            f"Full benchmark notes: https://bench.cubit-test.local/sparktls\n"
            f"-- Alex\n",
        )

        self._add_unlocked(
            "INBOX",
            f"From: CuBit CI <ci@cubit-test.local>\n"
            f"To: {to_addr}\n"
            f"Subject: Build #420 passed (SPARK proofs + ML-DSA)\n"
            f"Date: Fri, 18 Dec 2026 19:00:00 -0700\n"
            f"Authentication-Results: mx.cubit-test.local; spf=pass; dkim=pass\n"
            f"MIME-Version: 1.0\n"
            f"Content-Type: text/plain; charset=utf-8\n"
            f"Content-Transfer-Encoding: quoted-printable\n"
            f"\n"
            f"All SPARK proofs passed with zero warnings.=0A"
            f"Try sending a reply to {to_addr} over SMTPS and clicking Sync to see it arrive!\n",
            flags={"\\Seen"},
        )

    def auth_ok(self, user: str, password: str) -> bool:
        return user.strip() == self.user and password == self.password

    def canonical_box(self, name: str) -> str:
        clean = name.strip().strip('"')
        for k in self.boxes:
            if k.lower() == clean.lower():
                return k
        return "INBOX"

    def list_boxes(self) -> List[str]:
        with self.lock:
            return list(self.boxes.keys())

    def get_box(self, name: str) -> List[MailMessage]:
        with self.lock:
            return list(self.boxes.get(self.canonical_box(name), []))

    def add_raw(self, box: str, raw: bytes, flags: Optional[Set[str]] = None) -> int:
        with self.lock:
            uid = self.next_uid
            self.next_uid += 1
            self.boxes.setdefault(self.canonical_box(box), []).append(
                MailMessage(uid=uid, raw=raw, flags=set(flags or ()))
            )
            return uid

    def update_flags(self, box: str, uids: Set[int], op: str, flags: Set[str]) -> None:
        with self.lock:
            for msg in self.boxes.get(self.canonical_box(box), []):
                if msg.uid in uids:
                    if op == "+":
                        msg.flags |= flags
                    elif op == "-":
                        msg.flags -= flags
                    else:
                        msg.flags = set(flags)

    def move_uids(self, src_box: str, dst_box: str, uids: Set[int]) -> None:
        with self.lock:
            sk = self.canonical_box(src_box)
            dk = self.canonical_box(dst_box)
            if sk == dk:
                return
            keep = []
            for msg in self.boxes.get(sk, []):
                if msg.uid in uids:
                    new_uid = self.next_uid
                    self.next_uid += 1
                    self.boxes.setdefault(dk, []).append(
                        MailMessage(uid=new_uid, raw=msg.raw, flags=set(msg.flags))
                    )
                else:
                    keep.append(msg)
            self.boxes[sk] = keep

    def expunge(self, box: str) -> List[int]:
        with self.lock:
            bk = self.canonical_box(box)
            kept = []
            removed = []
            for idx, msg in enumerate(self.boxes.get(bk, []), start=1):
                if "\\Deleted" in msg.flags:
                    removed.append(idx)
                else:
                    kept.append(msg)
            self.boxes[bk] = kept
            return removed


def ensure_test_pki(pki_dir: Path) -> Tuple[Path, Path, Path, Path]:
    """Generate ECDSA P-256 CA + leaf certificate for mail-test.cubit.internal / localhost."""
    pki_dir.mkdir(parents=True, exist_ok=True)
    ca_pem = pki_dir / "ca.pem"
    ca_der = pki_dir / "ca.der"
    ca_key = pki_dir / "ca.key"
    srv_pem = pki_dir / "server.pem"
    srv_key = pki_dir / "server.key"

    if all(p.exists() for p in (ca_pem, ca_der, srv_pem, srv_key)):
        return ca_pem, ca_der, srv_pem, srv_key

    ca_cnf = pki_dir / "ca.cnf"
    ca_cnf.write_text(
        "[v3_ca]\n"
        "basicConstraints = critical, CA:TRUE\n"
        "keyUsage = critical, keyCertSign, cRLSign\n"
        "subjectKeyIdentifier = hash\n"
    )
    leaf_cnf = pki_dir / "leaf.cnf"
    leaf_cnf.write_text(
        "[v3_leaf]\n"
        "basicConstraints = critical, CA:FALSE\n"
        "keyUsage = critical, digitalSignature\n"
        "extendedKeyUsage = serverAuth\n"
        "subjectAltName = DNS:mail-test.cubit.internal, DNS:localhost, IP:127.0.0.1\n"
        "subjectKeyIdentifier = hash\n"
        "authorityKeyIdentifier = keyid:always\n"
    )

    def run(cmd: List[str]) -> None:
        subprocess.run(cmd, check=True, stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)

    run(["openssl", "ecparam", "-name", "prime256v1", "-genkey", "-noout", "-out", str(ca_key)])
    run([
        "openssl", "req", "-new", "-x509", "-key", str(ca_key), "-sha256", "-days", "3650",
        "-subj", "/O=CuBit Mail Test/CN=CuBit Mail Test Root",
        "-extensions", "v3_ca", "-config", str(ca_cnf), "-out", str(ca_pem),
    ])
    run(["openssl", "x509", "-in", str(ca_pem), "-outform", "DER", "-out", str(ca_der)])

    csr = pki_dir / "server.csr"
    run(["openssl", "ecparam", "-name", "prime256v1", "-genkey", "-noout", "-out", str(srv_key)])
    run([
        "openssl", "req", "-new", "-key", str(srv_key),
        "-subj", "/CN=mail-test.cubit.internal", "-out", str(csr),
    ])
    run([
        "openssl", "x509", "-req", "-in", str(csr),
        "-CA", str(ca_pem), "-CAkey", str(ca_key), "-CAcreateserial",
        "-sha256", "-days", "365", "-extfile", str(leaf_cnf), "-extensions", "v3_leaf",
        "-out", str(srv_pem),
    ])
    csr.unlink(missing_ok=True)
    return ca_pem, ca_der, srv_pem, srv_key


def parse_seq_set(spec: str, all_ids: List[int]) -> Set[int]:
    out: Set[int] = set()
    if not all_ids:
        return out
    max_id = max(all_ids)
    for part in spec.split(","):
        part = part.strip()
        if not part:
            continue
        if ":" in part:
            lo_s, hi_s = part.split(":", 1)
            lo = max_id if lo_s == "*" else int(lo_s)
            hi = max_id if hi_s == "*" else int(hi_s)
            if lo > hi:
                lo, hi = hi, lo
            for x in all_ids:
                if lo <= x <= hi:
                    out.add(x)
        else:
            val = max_id if part == "*" else int(part)
            if val in all_ids:
                out.add(val)
    return out


def unquote_imap_args(s: str) -> List[str]:
    tokens: List[str] = []
    i = 0
    n = len(s)
    while i < n:
        while i < n and s[i] == " ":
            i += 1
        if i >= n:
            break
        if s[i] == '"':
            i += 1
            buf = []
            while i < n and s[i] != '"':
                if s[i] == "\\" and i + 1 < n:
                    i += 1
                buf.append(s[i])
                i += 1
            if i < n and s[i] == '"':
                i += 1
            tokens.append("".join(buf))
        else:
            j = i
            while j < n and s[j] != " ":
                j += 1
            tokens.append(s[i:j])
            i = j
    return tokens


def handle_imap_client(conn: ssl.SSLSocket, store: MailStore, quiet: bool) -> None:
    authed = False
    selected = "INBOX"
    rfile = conn.makefile("rb")

    def send(line: str) -> None:
        conn.sendall((line + "\r\n").encode("utf-8"))

    try:
        send("* OK [CAPABILITY IMAP4rev1 AUTH=PLAIN MOVE UIDPLUS] CuBit Mail Test IMAPS Ready")
        while True:
            raw_line = rfile.readline(65536)
            if not raw_line:
                break
            line = raw_line.decode("utf-8", errors="replace").rstrip("\r\n")
            if not line:
                continue
            parts = line.split(" ", 2)
            if len(parts) < 2:
                send("* BAD Malformed command")
                continue
            tag = parts[0]
            cmd = parts[1].upper()
            rest = parts[2] if len(parts) > 2 else ""

            if cmd == "CAPABILITY":
                send("* CAPABILITY IMAP4rev1 AUTH=PLAIN MOVE UIDPLUS")
                send(f"{tag} OK CAPABILITY completed")
            elif cmd == "NOOP":
                send(f"{tag} OK NOOP completed")
            elif cmd == "LOGOUT":
                send("* BYE CuBit Mail Test Server logging out")
                send(f"{tag} OK LOGOUT completed")
                break
            elif cmd == "LOGIN":
                args = unquote_imap_args(rest)
                if len(args) >= 2 and store.auth_ok(args[0], args[1]):
                    authed = True
                    send(f"{tag} OK LOGIN completed")
                else:
                    send(f"{tag} NO [AUTHENTICATIONFAILED] Invalid credentials")
            elif not authed:
                send(f"{tag} NO Authenticate first")
            elif cmd == "LIST":
                for box in store.list_boxes():
                    send(f'* LIST (\\HasNoChildren) "/" "{box}"')
                send(f"{tag} OK LIST completed")
            elif cmd in ("SELECT", "EXAMINE"):
                args = unquote_imap_args(rest)
                selected = store.canonical_box(args[0] if args else "INBOX")
                msgs = store.get_box(selected)
                send(f"* {len(msgs)} EXISTS")
                send("* 0 RECENT")
                send("* OK [UIDVALIDITY 1] UIDs valid")
                send(f"* OK [UIDNEXT {store.next_uid}] Predicted next UID")
                send("* FLAGS (\\Seen \\Answered \\Flagged \\Deleted \\Draft)")
                mode = "READ-ONLY" if cmd == "EXAMINE" else "READ-WRITE"
                send(f"{tag} OK [{mode}] {cmd} completed")
            elif cmd == "SEARCH":
                msgs = store.get_box(selected)
                nums = " ".join(str(i) for i in range(1, len(msgs) + 1))
                send(f"* SEARCH{' ' + nums if nums else ''}")
                send(f"{tag} OK SEARCH completed")
            elif cmd == "FETCH":
                sp = rest.split(" ", 1)
                seq_spec = sp[0]
                fetch_spec = sp[1] if len(sp) > 1 else ""
                pm = re.search(r"<(\d+)\.(\d+)>", fetch_spec)
                msgs = store.get_box(selected)
                wanted = parse_seq_set(seq_spec, list(range(1, len(msgs) + 1)))
                for idx, msg in enumerate(msgs, start=1):
                    if idx in wanted:
                        fl = " ".join(sorted(msg.flags))
                        chunk = msg.raw[int(pm.group(1)):int(pm.group(1)) + int(pm.group(2))] if pm else msg.raw
                        suffix = f"<{pm.group(1)}>" if pm else ""
                        header = f"* {idx} FETCH (UID {msg.uid} FLAGS ({fl}) BODY[]{suffix} {{{len(chunk)}}}\r\n"
                        conn.sendall(header.encode("utf-8") + chunk + b")\r\n")
                send(f"{tag} OK FETCH completed")
            elif cmd == "UID":
                sub = rest.split(" ", 1)
                subcmd = sub[0].upper() if sub else ""
                subrest = sub[1] if len(sub) > 1 else ""
                msgs = store.get_box(selected)
                all_uids = [m.uid for m in msgs]
                if subcmd == "SEARCH":
                    nums = " ".join(str(u) for u in all_uids)
                    send(f"* SEARCH{' ' + nums if nums else ''}")
                    send(f"{tag} OK UID SEARCH completed")
                elif subcmd == "FETCH":
                    sp = subrest.split(" ", 1)
                    wanted = parse_seq_set(sp[0], all_uids)
                    for idx, msg in enumerate(msgs, start=1):
                        if msg.uid in wanted:
                            fl = " ".join(sorted(msg.flags))
                            header = (
                                f"* {idx} FETCH (UID {msg.uid} FLAGS ({fl}) "
                                f"BODY[] {{{len(msg.raw)}}}\r\n"
                            )
                            conn.sendall(header.encode("utf-8") + msg.raw + b")\r\n")
                    send(f"{tag} OK UID FETCH completed")
                elif subcmd == "STORE":
                    m = re.match(r"(\S+)\s+([+-]?)FLAGS(?:\.SILENT)?\s+\(([^)]*)\)", subrest, re.I)
                    if m:
                        wanted = parse_seq_set(m.group(1), all_uids)
                        op = m.group(2)
                        fl = {f for f in m.group(3).split() if f}
                        store.update_flags(selected, wanted, op, fl)
                        send(f"{tag} OK UID STORE completed")
                    else:
                        send(f"{tag} BAD Malformed UID STORE")
                elif subcmd in ("MOVE", "COPY"):
                    args = unquote_imap_args(subrest)
                    if len(args) >= 2:
                        wanted = parse_seq_set(args[0], all_uids)
                        if subcmd == "MOVE":
                            store.move_uids(selected, args[1], wanted)
                        else:
                            for msg in msgs:
                                if msg.uid in wanted:
                                    store.add_raw(args[1], msg.raw, msg.flags)
                        send(f"{tag} OK UID {subcmd} completed")
                    else:
                        send(f"{tag} BAD Malformed UID {subcmd}")
                else:
                    send(f"{tag} BAD Unsupported UID subcommand {subcmd}")
            elif cmd == "EXPUNGE":
                for seq in reversed(store.expunge(selected)):
                    send(f"* {seq} EXPUNGE")
                send(f"{tag} OK EXPUNGE completed")
            elif cmd == "APPEND":
                m = re.match(r'"?([^"\s]+)"?(?:\s+\(([^)]*)\))?\s+\{(\d+)\}$', rest)
                if m:
                    box = m.group(1)
                    fl = {f for f in (m.group(2) or "").split() if f}
                    lit_len = int(m.group(3))
                    send("+ Ready for literal data")
                    data = rfile.read(lit_len)
                    rfile.readline(16)  # trailing CRLF
                    store.add_raw(box, data, fl)
                    send(f"{tag} OK APPEND completed")
                else:
                    send(f"{tag} BAD Malformed APPEND")
            else:
                send(f"{tag} BAD Unsupported command {cmd}")
    except (OSError, ssl.SSLError) as exc:
        if not quiet:
            print(f"[IMAPS] connection closed: {exc}", file=sys.stderr)
    finally:
        try:
            rfile.close()
        except OSError:
            pass
        try:
            conn.close()
        except OSError:
            pass


def handle_smtp_client(conn: ssl.SSLSocket, store: MailStore, quiet: bool) -> None:
    authed = False
    mail_from = ""
    rcpt_to: List[str] = []
    rfile = conn.makefile("rb")

    def send(line: str) -> None:
        conn.sendall((line + "\r\n").encode("utf-8"))

    try:
        send("220 mail-test.cubit.internal ESMTP CuBit Test Mail Ready")
        while True:
            raw_line = rfile.readline(65536)
            if not raw_line:
                break
            line = raw_line.decode("utf-8", errors="replace").rstrip("\r\n")
            upper = line.upper()

            if upper.startswith("EHLO") or upper.startswith("HELO"):
                send("250-mail-test.cubit.internal")
                send("250-AUTH PLAIN LOGIN")
                send("250 SIZE 1048576")
            elif upper.startswith("AUTH PLAIN"):
                b64 = line[10:].strip()
                if not b64:
                    send("334 ")
                    b64 = rfile.readline(4096).decode("utf-8", errors="replace").strip()
                try:
                    decoded = base64.b64decode(b64).decode("utf-8")
                    parts = decoded.split("\x00")
                    if len(parts) >= 3 and store.auth_ok(parts[1], parts[2]):
                        authed = True
                        send("235 2.7.0 Authentication successful")
                    else:
                        send("535 5.7.8 Authentication credentials invalid")
                except Exception:
                    send("535 5.7.8 Authentication failed")
            elif upper.startswith("MAIL FROM:"):
                if not authed:
                    send("530 5.7.0 Authentication required")
                    continue
                mail_from = line[10:].strip().strip("<>")
                rcpt_to = []
                send("250 2.1.0 OK")
            elif upper.startswith("RCPT TO:"):
                if not authed:
                    send("530 5.7.0 Authentication required")
                    continue
                rcpt_to.append(line[8:].strip().strip("<>"))
                send("250 2.1.5 OK")
            elif upper == "DATA":
                if not authed or not rcpt_to:
                    send("503 Bad sequence of commands")
                    continue
                send("354 End data with <CR><LF>.<CR><LF>")
                chunks: List[bytes] = []
                while True:
                    dline = rfile.readline(65536)
                    if not dline or dline in (b".\r\n", b".\n"):
                        break
                    if dline.startswith(b".."):
                        dline = dline[1:]
                    chunks.append(dline)
                raw_msg = b"".join(chunks)
                store.add_raw("Sent", raw_msg, {"\\Seen"})
                # Loop back to INBOX if addressed to self or @cubit-test.local!
                if any(
                    r.lower() == store.user.lower() or r.lower().endswith("@cubit-test.local")
                    for r in rcpt_to
                ):
                    auth_hdr = b"Authentication-Results: mx.cubit-test.local; spf=pass; dkim=pass; dmarc=pass\r\n"
                    store.add_raw("INBOX", auth_hdr + raw_msg, set())
                if not quiet:
                    print(f"[SMTPS] Accepted message from {mail_from} -> {rcpt_to} ({len(raw_msg)} bytes)")
                send("250 2.0.0 OK queued")
            elif upper == "RSET":
                mail_from = ""
                rcpt_to = []
                send("250 OK")
            elif upper == "NOOP":
                send("250 OK")
            elif upper == "QUIT":
                send("221 2.0.0 Bye")
                break
            else:
                send("502 Command not implemented")
    except (OSError, ssl.SSLError) as exc:
        if not quiet:
            print(f"[SMTPS] connection closed: {exc}", file=sys.stderr)
    finally:
        try:
            rfile.close()
        except OSError:
            pass
        try:
            conn.close()
        except OSError:
            pass


def serve_tls(
    host: str,
    port: int,
    ctx: ssl.SSLContext,
    handler,
    store: MailStore,
    stop_evt: threading.Event,
    quiet: bool,
    label: str,
) -> socket.socket:
    srv = socket.socket(socket.AF_INET, socket.SOCK_STREAM)
    srv.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
    srv.bind((host, port))
    srv.listen(16)
    srv.settimeout(0.5)

    def loop() -> None:
        while not stop_evt.is_set():
            try:
                raw_conn, _addr = srv.accept()
            except socket.timeout:
                continue
            except OSError:
                break
            try:
                tls_conn = ctx.wrap_socket(raw_conn, server_side=True)
            except (OSError, ssl.SSLError) as exc:
                if not quiet:
                    print(f"[{label}] TLS handshake failed: {exc}", file=sys.stderr)
                raw_conn.close()
                continue
            t = threading.Thread(target=handler, args=(tls_conn, store, quiet), daemon=True)
            t.start()
        srv.close()

    threading.Thread(target=loop, daemon=True).start()
    return srv


def main() -> int:
    ap = argparse.ArgumentParser(description="CuBit Mail local IMAPS + SMTPS TLS test server")
    ap.add_argument("--host", default="127.0.0.1")
    ap.add_argument("--imap-port", type=int, default=1993)
    ap.add_argument("--smtp-port", type=int, default=1465)
    ap.add_argument("--pki-dir", default="/tmp/cubit-mail-test-pki")
    ap.add_argument("--user", default="doc@cubit-test.local")
    ap.add_argument("--password", default="test-app-password")
    ap.add_argument("--cert", default="")
    ap.add_argument("--key", default="")
    ap.add_argument("--quiet", action="store_true")
    args = ap.parse_args()

    if args.cert and args.key:
        ca_der = None
        srv_pem = Path(args.cert)
        srv_key = Path(args.key)
    else:
        _ca_pem, ca_der, srv_pem, srv_key = ensure_test_pki(Path(args.pki_dir))

    ctx = ssl.SSLContext(ssl.PROTOCOL_TLS_SERVER)
    ctx.minimum_version = ssl.TLSVersion.TLSv1_2
    ctx.load_cert_chain(certfile=str(srv_pem), keyfile=str(srv_key))

    store = MailStore(user=args.user, password=args.password)
    stop_evt = threading.Event()
    serve_tls(args.host, args.imap_port, ctx, handle_imap_client, store, stop_evt, args.quiet, "IMAPS")
    serve_tls(args.host, args.smtp_port, ctx, handle_smtp_client, store, stop_evt, args.quiet, "SMTPS")

    if not args.quiet:
        print(f"CuBit Mail Test Server listening:")
        print(f"  IMAPS:    {args.host}:{args.imap_port}  (SNI: mail-test.cubit.internal)")
        print(f"  SMTPS:    {args.host}:{args.smtp_port}  (SNI: mail-test.cubit.internal)")
        print(f"  User:     {args.user}")
        print(f"  Password: {args.password}")
        if ca_der:
            print(f"  Test CA:  {ca_der}")
        print("Press Ctrl+C to stop.", flush=True)

    try:
        while True:
            time.sleep(1.0)
    except KeyboardInterrupt:
        stop_evt.set()
        return 0


if __name__ == "__main__":
    raise SystemExit(main())
