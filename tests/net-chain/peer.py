"""Host peer for NET-001's regression test (tests/headless --test net-chain).

A loopback-only TCP listener on 18490 (the guest reaches it as
10.0.2.2:18490 through QEMU user networking) that accepts every connection
and holds it open until the guest's verdict appears on the serial log, so
each connection the guest opens stays charged to its scope.
"""
import socket
import sys
import time
from pathlib import Path

PORT = 18490
VERDICTS = ("TEST: PASS net-chain", "net-chain-check: ", " FAIL")
DEADLINE_SECONDS = 180

serial = Path(sys.argv[1])
held = []
with socket.socket() as listener:
    listener.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
    listener.bind(("127.0.0.1", PORT))
    listener.listen(64)
    listener.settimeout(0.2)
    end = time.monotonic() + DEADLINE_SECONDS
    while time.monotonic() < end:
        try:
            connection, _ = listener.accept()
            held.append(connection)
        except socket.timeout:
            pass
        text = serial.read_text(errors="replace") if serial.exists() else ""
        if "TEST: PASS net-chain" in text or ("net-chain-check: " in text and " FAIL" in text):
            break
    print(f"net-chain peer: held {len(held)} connections", flush=True)
    for connection in held:
        connection.close()
