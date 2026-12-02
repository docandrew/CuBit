#!/usr/bin/env python3
"""WEB-006 phase c2: drive the Ladybird window on CuBit through QEMU's HMP
monitor, and photograph it.

  ladybird-browser-drive.py SERIAL_LOG MONITOR_SOCKET OUT_DIR

Waits for the window's first frame, then for its start page's (the
window's Browser_Parameters start_url, file:///ladybird-profile/start.html: no
typing) first frame presented in the window ("ladybird-browser: page frame
presented file:///ladybird-profile/start.html"). Screenshots: the window as it opens
(window.png) and with the page (page.png). The page holds a focused text field, so key presses after
this script (display-latency-keys.py) reach the page: Desktop's latency
lines then measure input to photon through the page.
"""
import os
import socket
import sys
import threading
import time
from pathlib import Path

from PIL import Image

serial, monitor, out = Path(sys.argv[1]), sys.argv[2], Path(sys.argv[3])
out.mkdir(parents=True, exist_ok=True)
WINDOW_READY = "ladybird-browser: window open"
# The start page (a heading and a focused text field), not about:blank.
PAGE_READY = "ladybird-browser: page frame presented file:///ladybird-profile/start.html"

# QEMU sendkey names for the characters the address uses.
KEYS = {
    ":": "shift-semicolon", "/": "slash", ",": "comma", "%": "shift-5",
    ".": "dot", "-": "minus", "_": "shift-minus", "?": "shift-slash",
    "=": "equal", "&": "shift-7", "#": "shift-3",
}


def log_text():
    return serial.read_text(errors="replace") if serial.exists() else ""


def wait_for(text, count=1, seconds=120):
    deadline = time.monotonic() + seconds
    while log_text().count(text) < count:
        if time.monotonic() > deadline:
            raise SystemExit(f"ladybird-browser-drive: FAIL waiting for {text!r} x{count}")
        time.sleep(0.2)


hmp_lock = threading.Lock()


def hmp(command):
    with hmp_lock:
        with socket.socket(socket.AF_UNIX) as s:
            s.settimeout(3)
            s.connect(monitor)
            s.sendall((command + "\n").encode())
            time.sleep(0.04)


def key(name, pause=0.08):
    hmp(f"sendkey {name}")
    time.sleep(pause)


def type_text(text):
    for ch in text:
        if ch.isalpha() and ch.isupper():
            key(f"shift-{ch.lower()}")
        elif ch.isalnum():
            key(ch)
        else:
            key(KEYS[ch])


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


def move_to(x, y):
    step = 40
    for _ in range(32):
        hmp(f"mouse_move -{step} -{step}")
        time.sleep(0.01)
    px, py = 0, 0
    while (px, py) != (x, y):
        dx = max(-step, min(step, x - px))
        dy = max(-step, min(step, y - py))
        hmp(f"mouse_move {dx} {dy}")
        px += dx
        py += dy
        time.sleep(0.02)


def click_at(x, y):
    move_to(x, y)
    hmp("mouse_button 1")
    time.sleep(0.1)
    hmp("mouse_button 0")
    time.sleep(0.3)


def record_frames(record_dir, seconds):
    rdir = Path(record_dir)
    rdir.mkdir(parents=True, exist_ok=True)
    ts_file = rdir / "timestamps.txt"
    t0 = time.monotonic()
    idx = 0
    with ts_file.open("w") as tf:
        while True:
            now = time.monotonic() - t0
            if now >= seconds:
                break
            ppm = rdir / f"frame_{idx:05d}.ppm"
            with socket.socket(socket.AF_UNIX) as s:
                s.settimeout(3)
                s.connect(monitor)
                s.sendall(f'screendump "{ppm}"\n'.encode())
            for _ in range(100):
                if ppm.exists() and ppm.stat().st_size > 100000:
                    break
                time.sleep(0.005)
            tf.write(f"{idx:05d} {now:.4f}\n")
            idx += 1
            # ~15 fps target without starving QEMU's main loop
            elapsed = (time.monotonic() - t0) - now
            if elapsed < 0.066:
                time.sleep(0.066 - elapsed)
    print(f"ladybird-browser-drive: recorded {idx} frames in {seconds:.1f}s to {rdir}")


class ContinuousRecorder:
    def __init__(self, record_dir):
        self.rdir = Path(record_dir)
        self.rdir.mkdir(parents=True, exist_ok=True)
        self.stop_event = threading.Event()
        self.count = 0
        self.t0 = 0.0
        self.thread = None

    def start(self):
        self.t0 = time.monotonic()
        self.thread = threading.Thread(target=self._run, daemon=True)
        self.thread.start()

    def _run(self):
        ts_file = self.rdir / "timestamps.txt"
        meta_file = self.rdir / "sync.txt"
        idx = 0
        audio_started = False
        with ts_file.open("w") as tf:
            while not self.stop_event.is_set():
                now = time.monotonic() - self.t0
                if not audio_started and "mixer: HDA period IRQ active" in log_text():
                    audio_started = True
                    meta_file.write_text(f"audio_irq_s={now:.4f}\n")
                ppm = self.rdir / f"frame_{idx:05d}.ppm"
                try:
                    with hmp_lock:
                        with socket.socket(socket.AF_UNIX) as s:
                            s.settimeout(3)
                            s.connect(monitor)
                            s.sendall(f'screendump "{ppm}"\n'.encode())
                    for _ in range(100):
                        if ppm.exists() and ppm.stat().st_size > 100000:
                            break
                        time.sleep(0.005)
                    if ppm.exists() and ppm.stat().st_size > 100000:
                        tf.write(f"{idx:05d} {now:.4f}\n")
                        tf.flush()
                        idx += 1
                except OSError:
                    break
                elapsed = (time.monotonic() - self.t0) - now
                if elapsed < 0.066:
                    time.sleep(0.066 - elapsed)
        self.count = idx

    def stop(self):
        self.stop_event.set()
        if self.thread:
            self.thread.join(timeout=5)
        dur = time.monotonic() - self.t0
        print(f"ladybird-browser-drive: recorded {self.count} continuous frames in {dur:.1f}s to {self.rdir}")


def main():
    record_dir = os.environ.get("LADYBIRD_BROWSER_RECORD_DIR", "").strip()
    record_s = float(os.environ.get("LADYBIRD_BROWSER_RECORD_S", "22.0"))
    record_continuous = os.environ.get("LADYBIRD_BROWSER_RECORD_CONTINUOUS", "") == "1"
    recorder = ContinuousRecorder(record_dir) if (record_dir and record_continuous) else None

    wait_for(WINDOW_READY)
    if recorder:
        recorder.start()
    shot("window")
    wait_for(PAGE_READY)
    time.sleep(2.5)
    shot("page")
    print("ladybird-browser-drive: page shown")
    extra = os.environ.get("LADYBIRD_BROWSER_NAV_URLS", "").strip().split()
    clicks = os.environ.get("LADYBIRD_BROWSER_NAV_CLICKS", "").strip().split()
    for idx, url in enumerate(extra, start=1):
        key("ctrl-l", pause=0.3)
        type_text(url)
        key("ret", pause=0.5)
        marker = f"ladybird-browser: page frame presented {url}"
        try:
            wait_for(marker, seconds=60)
        except SystemExit:
            print(f"ladybird-browser-drive: timed out waiting for {marker}, taking screenshot anyway")
        settle_s = float(os.environ.get("LADYBIRD_BROWSER_NAV_SETTLE_S", "8.0"))
        time.sleep(6.0)
        shot(f"nav-{idx}-early")
        if idx - 1 < len(clicks) and "," in clicks[idx - 1]:
            cx, cy = (int(v) for v in clicks[idx - 1].split(",", 1))
            click_at(cx, cy)
            print(f"ladybird-browser-drive: clicked ({cx}, {cy}) on {url}")
            if record_dir and idx == len(extra):
                move_to(980, 120)
                if recorder:
                    time.sleep(record_s)
                    recorder.stop()
                else:
                    record_frames(record_dir, record_s)
                shot(f"nav-{idx}-settled")
                print(f"ladybird-browser-drive: captured {url}")
                continue
        time.sleep(settle_s)
        shot(f"nav-{idx}-settled")
        print(f"ladybird-browser-drive: captured {url}")
    if recorder and not recorder.stop_event.is_set():
        recorder.stop()


main()
