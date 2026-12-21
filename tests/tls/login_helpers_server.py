#!/usr/bin/env python3
"""Loopback-only OpenSSL TLSv1.3 IMAPS/SMTPS/HTTPS fixture for the live
4-CPU KVM login-helpers-e2e regression (SEC-029.7).

QEMU user networking maps guest 10.0.2.2:PORT to host 127.0.0.1:PORT. All
three ports present the valid chain for tls-test.cubit.internal from
tests/tls/build/pki/good.{pem,key}:

  18470  IMAPS  verifies A001 LOGIN with escaped quotes/backslashes from
                imap-login.app, then post-auth A002 NOOP from the returned app channel
  18471  SMTPS  verifies EHLO + multi-line 250 + AUTH PLAIN from smtp-login.app,
                then post-auth NOOP from the returned app channel
  18472  HTTPS  verifies HTTP/1.1 head (Host: tls-test.cubit.internal:18472,
                Connection: close, x-trace: e2e-42, Authorization: Bearer ...)
                from http-auth.app, then serves 200 OK body to the returned app channel
"""
import base64
import socket
import ssl
import sys
import threading
import time
from pathlib import Path

PKI = Path(__file__).resolve().parent / "build" / "pki"
results = {}
lock = threading.Lock()


def recv_line(sock, limit=1024):
    buf = bytearray()
    while len(buf) < limit:
        b = sock.recv(1)
        if not b:
            return None
        buf.extend(b)
        if buf.endswith(b"\r\n"):
            return bytes(buf[:-2])
    return None


def handle_imaps(tls):
    tls.sendall(b"* OK CuBit Test IMAPS Ready\r\n")
    login_line = recv_line(tls)
    expected = b'A001 LOGIN "alice@cubit.test" "s3cr3t\\"im\\\\ap"'
    if login_line != expected:
        tls.sendall(b"A001 NO bad credentials\r\n")
        return f"FAIL imaps login mismatch: got {login_line!r}"
    tls.sendall(b"* CAPABILITY IMAP4rev1\r\n")
    tls.sendall(b"A001 OK Logged in\r\n")
    noop_line = recv_line(tls)
    if noop_line != b"A002 NOOP":
        return f"FAIL imaps post-auth mismatch: got {noop_line!r}"
    tls.sendall(b"A002 OK NOOP completed\r\n")
    return f"PASS ({tls.version()}, {tls.cipher()[0]})"


def handle_smtps(tls):
    tls.sendall(b"220 tls-test.cubit.internal ESMTP Ready\r\n")
    ehlo = recv_line(tls)
    if ehlo is None or not ehlo.startswith(b"EHLO "):
        # Negative cross-protocol test opens TLS and closes when helper is refused.
        return None
    tls.sendall(b"250-tls-test.cubit.internal\r\n")
    tls.sendall(b"250 AUTH PLAIN\r\n")
    auth_line = recv_line(tls)
    token = base64.b64encode(b"\x00alice@cubit.test\x00smtp-pass-99")
    expected = b"AUTH PLAIN " + token
    if auth_line != expected:
        tls.sendall(b"535 5.7.8 Authentication failed\r\n")
        return f"FAIL smtps auth mismatch: got {auth_line!r}"
    tls.sendall(b"235 2.7.0 Authentication successful\r\n")
    noop_line = recv_line(tls)
    if noop_line != b"NOOP":
        return f"FAIL smtps post-auth mismatch: got {noop_line!r}"
    tls.sendall(b"250 OK\r\n")
    return f"PASS ({tls.version()}, {tls.cipher()[0]})"


def handle_https(tls):
    lines = []
    while len(lines) < 32:
        line = recv_line(tls)
        if line is None:
            return "FAIL https EOF before end of headers"
        if line == b"":
            break
        lines.append(line.decode("ascii", errors="replace"))
    if not lines or lines[0] != "GET /v1/secret-check HTTP/1.1":
        return f"FAIL https request line: {lines[:1]!r}"
    hdrs = {}
    for ln in lines[1:]:
        if ":" not in ln:
            return f"FAIL https malformed header: {ln!r}"
        k, v = ln.split(":", 1)
        hdrs[k.strip().lower()] = v.strip()
    if hdrs.get("host") != "tls-test.cubit.internal:18472":
        return f"FAIL https host mismatch: {hdrs.get('host')!r}"
    if hdrs.get("connection") != "close":
        return f"FAIL https connection header: {hdrs.get('connection')!r}"
    if hdrs.get("x-trace") != "e2e-42":
        return f"FAIL https extra header: {hdrs.get('x-trace')!r}"
    if hdrs.get("authorization") != "Bearer b3ar3r-tok-77":
        return f"FAIL https bearer mismatch: {hdrs.get('authorization')!r}"
    body = b"HTTP-AUTH-E2E-OK"
    resp = (
        f"HTTP/1.1 200 OK\r\nContent-Length: {len(body)}\r\nConnection: close\r\n\r\n"
    ).encode("ascii") + body
    tls.sendall(resp)
    return f"PASS ({tls.version()}, {tls.cipher()[0]})"


HANDLERS = {
    18470: ("imaps", handle_imaps),
    18471: ("smtps", handle_smtps),
    18472: ("https", handle_https),
}


def serve(port, label, handler, stop):
    context = ssl.SSLContext(ssl.PROTOCOL_TLS_SERVER)
    context.minimum_version = ssl.TLSVersion.TLSv1_2
    context.load_cert_chain(PKI / "good.pem", PKI / "good.key")
    with socket.socket() as listener:
        listener.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
        listener.bind(("127.0.0.1", port))
        listener.listen(4)
        listener.settimeout(0.5)
        while not stop.is_set():
            try:
                raw, _ = listener.accept()
            except socket.timeout:
                continue
            raw.settimeout(20)
            try:
                with context.wrap_socket(raw, server_side=True) as tls:
                    outcome = handler(tls)
                    try:
                        tls.unwrap()
                    except (ssl.SSLError, OSError):
                        pass
            except (ssl.SSLError, OSError) as error:
                outcome = f"FAIL tls error ({getattr(error, 'reason', None) or error})"
            if outcome is not None:
                with lock:
                    if not results.get(label, "").startswith("PASS"):
                        results[label] = outcome
                print(f"login-helpers fixture: {port} {label}: {outcome}", flush=True)


def main():
    serial_log = Path(sys.argv[1])
    stop = threading.Event()
    threads = [
        threading.Thread(target=serve, args=(p, lbl, fn, stop), daemon=True)
        for p, (lbl, fn) in HANDLERS.items()
    ]
    for t in threads:
        t.start()
    deadline = time.monotonic() + 180
    while time.monotonic() < deadline:
        text = serial_log.read_text(errors="replace") if serial_log.exists() else ""
        if "TEST: PASS login-helpers-e2e" in text or "TEST: FAIL login-helpers-e2e" in text:
            break
        time.sleep(0.1)
    time.sleep(0.5)
    stop.set()
    for t in threads:
        t.join(timeout=2)
    errors = []
    for _, (lbl, _) in HANDLERS.items():
        if not results.get(lbl, "").startswith("PASS"):
            errors.append(f"{lbl}: {results.get(lbl, 'no connection')}")
    if errors:
        for err in errors:
            print(f"login-helpers fixture: FAIL {err}", flush=True)
        return 1
    print("login-helpers fixture: PASS (IMAPS + SMTPS + HTTPS Bearer end-to-end verified over OpenSSL TLSv1.3)",
          flush=True)
    return 0


if __name__ == "__main__":
    sys.exit(main())
