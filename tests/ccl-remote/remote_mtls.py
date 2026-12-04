#!/usr/bin/env python3
"""Live KVM mTLS 1.3 + Compositor Consent Card + Agent Trust Domain test driver.

Usage: remote_mtls.py SERIAL_LOG MONITOR_SOCKET TIMEOUT_SECONDS PORT CERT_DIR

Drives a live CuBit Desktop + ccl-remote instance with provisioned ECDSA P-256
X.509 mTLS credentials in @system/tls/:
  1. Verifies ccl-remote starts in strict TLS 1.3 mTLS mode.
  2. Verifies an untrusted rogue client cert is rejected at the TLS 1.3 handshake.
  3. Verifies a plaintext TCP connection is rejected.
  4. Connects with the trusted Agent client cert (CN=claude-dev.agent.cubit.local)
     -> triggers Desktop's unspoofable Compositor Consent Card -> presses Esc
     via QEMU HMP monitor -> verifies zero-grant-before-consent (Unauthorized).
  5. Connects again with the trusted Agent client cert -> presses Enter via QEMU
     HMP monitor -> verifies procmgr mints an isolated Autonomous_Agent Trust
     Domain, hello succeeds over TLS 1.3 mTLS, and a follow-up CCL evaluation
     reuses the active Agent Zone without re-prompting.
  6. Presses Super+Shift+P (Pause / Dom.Freeze) -> verifies requests are denied
     while frozen -> presses Super+Shift+P (Resume / Dom.Unfreeze) -> verifies
     requests succeed again -> presses Super+Shift+W (Wipe / Dom.Revoke) ->
     verifies the Agent Zone is revoked.
"""
import os
import socket
import sys
import threading
import time
from pathlib import Path

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE.parents[1] / "tools" / "cubit-remote"))
import cubit_remote as cr  # noqa: E402

serial, monitor, timeout, port, cert_dir = (
    sys.argv[1], sys.argv[2], float(sys.argv[3]), int(sys.argv[4]), Path(sys.argv[5])
)
deadline = time.monotonic() + timeout
failures = 0


def check(condition, what):
    global failures
    print(("PASS: " if condition else "FAIL: ") + what, flush=True)
    if not condition:
        failures += 1


def hmp(command):
    with socket.socket(socket.AF_UNIX) as s:
        s.settimeout(3)
        s.connect(monitor)
        s.sendall((command + "\n").encode())
        time.sleep(0.05)


def keys(*names, pause=0.35):
    for name in names:
        hmp("sendkey " + name)
        time.sleep(pause)


def serial_bytes():
    try:
        return Path(serial).read_bytes()
    except OSError:
        return b""


def wait_for_serial(marker, seconds=15, count=1):
    end = min(deadline, time.monotonic() + seconds)
    while serial_bytes().count(marker) < count and time.monotonic() < end:
        time.sleep(0.2)
    return serial_bytes().count(marker) >= count


def main():
    # Wait for Desktop + ccl-remote TLS 1.3 mTLS listener
    while time.monotonic() < deadline:
        data = serial_bytes()
        if (b"TLS 1.3 mTLS active on port" in data
                and b"ccl-remote: listening on " in data
                and b"ccl-remote: ready" in data):
            break
        if b"CUBIT KERNEL PANIC" in data:
            break
        time.sleep(0.5)
    data = serial_bytes()
    ready = (b"TLS 1.3 mTLS active on port" in data
             and b"ccl-remote: listening on " in data
             and b"ccl-remote: ready" in data)
    check(ready, "ccl-remote booted in strict TLS 1.3 mTLS mode on CuBit Desktop")
    if not ready:
        return
    time.sleep(2.0)  # let Desktop finish initial paint

    ca = str(cert_dir / "remote-ca.pem")
    agent_tls = {
        "ca": ca,
        "cert": str(cert_dir / "agent-client.pem"),
        "key": str(cert_dir / "agent-client.key.pem"),
        "server_name": "cubit.local",
    }
    rogue_tls = {
        "ca": ca,
        "cert": str(cert_dir / "rogue-client.pem"),
        "key": str(cert_dir / "rogue-client.key.pem"),
        "server_name": "cubit.local",
    }
    zero_tok = bytes(cr.TOKEN_BYTES)

    # 1. Untrusted rogue client cert MUST be rejected at TLS 1.3 handshake
    rogue_rejected = False
    try:
        cr.exchange("127.0.0.1", port, zero_tok, "hello", timeout=10, tls=rogue_tls)
    except (OSError, cr.RemoteError):
        rogue_rejected = True
    check(rogue_rejected, "untrusted rogue X.509 client cert rejected at TLS 1.3 handshake")

    # 2. Plaintext TCP MUST be rejected when mTLS is active
    plain_rejected = False
    try:
        cr.exchange("127.0.0.1", port, zero_tok, "hello", timeout=5, tls=None)
    except (OSError, cr.RemoteError):
        plain_rejected = True
    check(plain_rejected, "plaintext TCP request rejected when mTLS is enabled")

    # 3. Trusted Agent cert -> Consent Card opens -> Esc DENY -> Unauthorized
    deny_result = {}

    def call_hello(out_dict):
        try:
            host = cr.Host("mtls-agent", "127.0.0.1", port, zero_tok, tls=agent_tls)
            out_dict["res"] = cr.hello_full(host)
        except Exception as exc:
            out_dict["err"] = exc

    t1 = threading.Thread(target=call_hello, args=(deny_result,))
    t1.start()
    opened1 = wait_for_serial(b"desktop: agent consent card opened for claude-dev.agent.cubit.local", seconds=15, count=1)
    check(opened1, "trusted mTLS agent cert opened unspoofable Desktop Consent Card")
    if opened1:
        time.sleep(0.5)
        keys("esc")
    t1.join(timeout=20)
    denied_log = wait_for_serial(b"desktop: agent consent DENIED", seconds=8, count=1)
    check(denied_log and isinstance(deny_result.get("err"), cr.RemoteError)
          and deny_result["err"].status == 2,
          "Esc denied Consent Card and enforced zero-grant-before-consent (Unauthorized)")

    # 4. Trusted Agent cert -> Consent Card opens -> Enter APPROVE -> Agent Zone minted
    approve_result = {}
    t2 = threading.Thread(target=call_hello, args=(approve_result,))
    t2.start()
    opened2 = wait_for_serial(b"desktop: agent consent card opened for claude-dev.agent.cubit.local", seconds=15, count=2)
    check(opened2, "second connection re-opened Desktop Consent Card")
    if opened2:
        time.sleep(0.5)
        keys("ret")
    t2.join(timeout=20)
    approved_log = wait_for_serial(b"desktop: agent consent APPROVED -> Agent Zone minted", seconds=8, count=1)
    check(approved_log and "res" in approve_result,
          "Enter approved Consent Card, minted Autonomous_Agent Trust Domain, and mTLS hello succeeded (%r)"
          % (approve_result.get("res") or approve_result.get("err"),))
    if "res" not in approve_result:
        return

    # 5. Follow-up CCL eval over TLS 1.3 mTLS reuses active Agent Zone without re-prompting
    host = cr.Host("mtls-agent", "127.0.0.1", port, zero_tok, tls=agent_tls)
    try:
        ok, text = cr.evaluate(host, "(proc.list)")
        eval_ok = ok and "desktop.svc" in text
    except Exception as exc:
        eval_ok, text = False, repr(exc)
    check(eval_ok, "follow-up mTLS CCL eval succeeded reusing active Agent Zone (no re-prompt)")

    # 6. Pause (Super+Shift+P -> Dom.Freeze) -> denies requests; Resume -> restores; Wipe -> revokes
    keys("meta_l-shift-p")
    paused_log = wait_for_serial(b"desktop: agent zone PAUSED (Frozen)", seconds=8, count=1)
    check(paused_log, "Super+Shift+P paused/froze Agent Trust Domain (Dom.Freeze)")
    paused_denied = False
    try:
        cr.hello(host)
    except cr.RemoteError as e:
        paused_denied = (e.status == 2)
    check(paused_denied, "mTLS request denied while Agent Trust Domain is Paused/Frozen")

    keys("meta_l-shift-p")
    resumed_log = wait_for_serial(b"desktop: agent zone RESUMED (Unfrozen)", seconds=8, count=1)
    check(resumed_log, "Super+Shift+P resumed/unfroze Agent Trust Domain (Dom.Unfreeze)")
    resumed_ok = False
    try:
        cr.hello(host)
        resumed_ok = True
    except (OSError, cr.RemoteError):
        resumed_ok = False
    check(resumed_ok, "mTLS request succeeded after Agent Trust Domain resumed")

    keys("meta_l-shift-w")
    wiped_log = wait_for_serial(b"desktop: agent zone WIPED (Revoked)", seconds=8, count=1)
    check(wiped_log, "Super+Shift+W wiped/revoked Agent Trust Domain (Dom.Revoke)")

    # Verify post-Wipe connection requires fresh human consent (cannot reuse revoked Agent Zone)
    post_wipe = {}
    t3 = threading.Thread(target=call_hello, args=(post_wipe,))
    t3.start()
    opened3 = wait_for_serial(b"desktop: agent consent card opened for claude-dev.agent.cubit.local", seconds=12, count=3)
    check(opened3, "post-Wipe connection required fresh Consent Card (revoked Agent Zone cannot be reused)")
    if opened3:
        time.sleep(0.4)
        keys("esc")
    t3.join(timeout=15)


try:
    main()
finally:
    try:
        hmp("quit")
    except OSError:
        pass

sys.exit(1 if failures else 0)
