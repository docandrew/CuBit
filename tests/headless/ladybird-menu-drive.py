#!/usr/bin/env python3
"""UI-062 stopgap: open the Ladybird window from Desktop's Apps menu through
QEMU's HMP monitor, and photograph it.

  ladybird-menu-drive.py SERIAL_LOG MONITOR_SOCKET OUT_DIR

Waits for Desktop's outputs, opens the Apps menu (the Meta key), walks to
the Web category (the third row: System, Development, Web, ...; system.ccl)
and its second entry, Ladybird (after Penny, desktop.launch.45-servo and
46-ladybird), photographs the open menu (menu.png), chooses the entry, then
waits for the window and its title ("Ladybird": about:blank, the default
start_url) and photographs it (window.png).
"""
import socket
import sys
import time
from pathlib import Path

from PIL import Image

serial, monitor, out = Path(sys.argv[1]), sys.argv[2], Path(sys.argv[3])
out.mkdir(parents=True, exist_ok=True)
DESKTOP_READY = "desktop: active outputs="
WINDOW_READY = "ladybird-browser: window open"
TITLED = "ladybird-browser: title Ladybird"
# The Web category's row, then its second entry.
TO_LADYBIRD = ["down", "down", "right", "down"]


def log_text():
    return serial.read_text(errors="replace") if serial.exists() else ""


def wait_for(text, seconds=180):
    deadline = time.monotonic() + seconds
    while text not in log_text():
        if time.monotonic() > deadline:
            raise SystemExit(f"ladybird-menu-drive: FAIL waiting for {text!r}")
        time.sleep(0.2)


def hmp(command):
    with socket.socket(socket.AF_UNIX) as s:
        s.settimeout(3)
        s.connect(monitor)
        s.sendall((command + "\n").encode())
        time.sleep(0.05)


def key(name, pause=0.5):
    hmp(f"sendkey {name}")
    time.sleep(pause)


def shot(name):
    time.sleep(1.0)
    ppm = out / f"{name}.ppm"
    hmp(f'screendump "{ppm}"')
    for _ in range(50):
        if ppm.exists() and ppm.stat().st_size > 0:
            break
        time.sleep(0.1)
    time.sleep(0.3)
    Image.open(ppm).save(out / f"{name}.png")
    ppm.unlink()


def main():
    wait_for(DESKTOP_READY)
    time.sleep(2)
    key("meta_l")
    for name in TO_LADYBIRD:
        key(name)
    shot("menu")
    key("ret")
    wait_for(WINDOW_READY)
    wait_for(TITLED)
    shot("window")
    print("ladybird-menu-drive: the Apps menu opened the window")


main()
