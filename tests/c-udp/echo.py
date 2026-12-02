"""Host peer of the c-udp guest test (tests/headless --test c-udp).

A loopback-only UDP echo on 127.0.0.1:18491 (the guest's 10.0.2.2:18491).
Every datagram comes back unchanged, except two commands:
  b"FLOOD <n> <bytes>"  sends n datagrams of that many bytes, numbered, paced
                        so QEMU's user networking keeps them all, then
                        b"FLOOD-DONE <n>";
  b"BYE"                ends the peer.
It stops by itself after its deadline, and prints what it did.
"""
import socket
import struct
import sys
import time

PORT = 18491
DEADLINE_SECONDS = 240
FLOOD_PACING_SECONDS = 0.0005

echoed = 0
with socket.socket(socket.AF_INET, socket.SOCK_DGRAM) as peer:
    peer.bind(("127.0.0.1", PORT))
    peer.settimeout(1.0)
    end = time.monotonic() + DEADLINE_SECONDS
    while time.monotonic() < end:
        try:
            data, guest = peer.recvfrom(65535)
        except socket.timeout:
            continue
        if data == b"BYE":
            break
        if data.startswith(b"FLOOD "):
            _, count, size = data.split()
            count, size = int(count), int(size)
            for i in range(count):
                body = struct.pack("<I", i) + bytes(size - 4)
                peer.sendto(body, guest)
                time.sleep(FLOOD_PACING_SECONDS)
            peer.sendto(b"FLOOD-DONE %d" % count, guest)
            continue
        peer.sendto(data, guest)
        echoed += 1
print(f"c-udp echo: {echoed} datagrams echoed", flush=True)
