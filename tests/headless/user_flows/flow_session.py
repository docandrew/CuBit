#!/usr/bin/env python3
# CuBit
# Copyright (C) 2026 Jon Andrew
# SPDX-License-Identifier: GPL-3.0-or-later
"""Reusable QMP User-Flow test session and structural oracles for CuBit.

Drives real user stories on live headless QEMU via QMP tablet/keyboard/wheel
events and verifies outcomes against:
  1. Real framebuffer pixels (QMP `screendump` P6 PPM): non-blank regions,
     visible pixel changes after interaction, and preserved regions.
  2. Always-on structural oracles on serial logs: zero panics/exceptions,
     zero `ui-frames: quarantined`, zero `COMPOSITOR-REPAINT-CHECK` pixel
     mismatches, zero multi-second `delivery_to_publish` stalls, and zero
     persistent `inputs=... shown=0 unshown=...` freezes.
  3. Optional PNG step gallery (pure Python stdlib zlib/struct) for visual
     inspection of every user-story step.
"""
from dataclasses import dataclass
import json
import os
import re
import socket
import struct
import tempfile
import time
import zlib

ABS_MAX = 0x7FFF
KEY_HOLD_S = 0.05
KEY_GAP_S = 0.08
LAUNCH_WAIT_S = 60.0
MAX_DELIVERY_TO_PUBLISH_US = 2_000_000

FATAL_MARKERS = (
    'CUBIT KERNEL PANIC',
    'User-space exception',
    'Last_Chance_Handler',
    'ui-frames: quarantined',
)

PLACE = r' at\s+(?P<x>\d+),\s*(?P<y>\d+) size\s+(?P<w>\d+) x\s+(?P<h>\d+)'
ROW_RE = re.compile(r'desktop: apps menu row\s+(?P<index>\d+) (?P<name>\S+)' + PLACE)
SURFACE_RE = re.compile(r'desktop: surface\s+(\d+) at\s+(\d+),\s*(\d+) size\s+(\d+) x\s+(\d+)')
DELIVERY_STALL_RE = re.compile(r'desktop: latency stage=delivery_to_publish\b[^\n]*\bmax=(\d+)')
LATENCY_INPUTS_RE = re.compile(r'desktop: latency inputs=(\d+) shown=(\d+) unshown=(\d+)\b')
REPAINT_MISMATCH_RE = re.compile(r'COMPOSITOR-REPAINT-CHECK:[^\n]*mismatched_px=(\d+)')
RESPONSIVE_ACTIVITY_RE = re.compile(r'desktop: (?:apps menu row|surface\s+\d+|absolute buttons)')

# label: (category, starting_marker, window_marker, program_name)
APP_CATALOG = {
    'Settings': ('System', 'settings-app: starting System Settings', 'ui-app: protected frame published', 'settings.app'),
    'Secrets': ('System', 'procmgr: bound com.cubit.secrets-app', 'secrets.app: ui-app: protected frame published', 'secrets.app'),
    'Task Manager': ('System', 'tasks-app: starting Task Manager', 'tasks-app: window ready', 'tasks.app'),
    'CuBit Amp': ('Multimedia', 'music-app: starting CuBit Amp', 'ui-app: protected frame published', 'music.app'),
    'Weather': ('Tools', ('weather-app: starting Weather', 'weather-app: received OP_ATTACH_UI; promoting to GUI'), 'ui-app: protected frame published', 'weather.app'),
    'Calendar': ('Tools', 'calendar-app: starting Calendar', 'ui-app: protected frame published', 'calendar.app'),
    'Clock': ('Tools', 'clock-app: starting Clock', 'ui-app: protected frame published', 'clock.app'),
    'Notes': ('Tools', ('notes-app: starting Notes', 'notes-app: received OP_ATTACH_UI; promoting to GUI'), 'ui-app: protected frame published', 'notes.app'),
    'Screenshot & Markup': ('Tools', 'screenshot-app: starting Screenshot & Markup', 'ui-app: protected frame published', 'screenshot.app'),
    'On-Screen Keyboard': ('Tools', 'osk.app: ui-app: protected frame published', 'desktop: layer admitted (role=INPUT_METHOD_LAYER', 'osk.app'),
    'Files': ('Tools', 'files: starting', 'files: native window ready', 'files.app'),
    'Calculator': ('Tools', 'calculator: starting', 'calculator: window ready', 'calculator.app'),
    'Text': ('Tools', 'text: starting', 'text: native window ready', 'text.app'),
    'Mail': ('Web', 'mail-app: starting CuBit Mail', 'ui-app: protected frame published', 'mail.app'),
}

# Printable ASCII -> (qcode, shift)
CHAR_TO_QCODE = {
    ' ': ('spc', False),
    '-': ('minus', False), '_': ('minus', True),
    '=': ('equal', False), '+': ('equal', True),
    '[': ('bracket_left', False), '{': ('bracket_left', True),
    ']': ('bracket_right', False), '}': ('bracket_right', True),
    ';': ('semicolon', False), ':': ('semicolon', True),
    "'": ('apostrophe', False), '"': ('apostrophe', True),
    ',': ('comma', False), '<': ('comma', True),
    '.': ('dot', False), '>': ('dot', True),
    '/': ('slash', False), '?': ('slash', True),
    '0': ('0', False), ')': ('0', True),
    '1': ('1', False), '!': ('1', True),
    '2': ('2', False), '@': ('2', True),
    '3': ('3', False), '#': ('3', True),
    '4': ('4', False), '$': ('4', True),
    '5': ('5', False), '%': ('5', True),
    '6': ('6', False), '^': ('6', True),
    '7': ('7', False), '&': ('7', True),
    '8': ('8', False), '*': ('8', True),
    '9': ('9', False), '(': ('9', True),
}
for _c in 'abcdefghijklmnopqrstuvwxyz':
    CHAR_TO_QCODE[_c] = (_c, False)
    CHAR_TO_QCODE[_c.upper()] = (_c, True)


class FlowFailure(Exception):
    pass


class FlowTimeout(FlowFailure):
    pass


@dataclass
class WindowHandle:
    label: str
    surface: int
    x: int
    y: int
    w: int
    h: int
    mark: int
    program: str


@dataclass
class ScreenFrame:
    width: int
    height: int
    rgb: bytes  # tightly packed RGB24 (width * height * 3)


def _parse_ppm(path):
    with open(path, 'rb') as f:
        data = f.read()
    if not data.startswith(b'P6'):
        raise FlowFailure(f'unexpected screendump format in {path}')
    idx = 2
    tokens = []
    n = len(data)
    while len(tokens) < 3 and idx < n:
        while idx < n and data[idx] in b' \t\r\n':
            idx += 1
        if idx < n and data[idx] == ord('#'):
            while idx < n and data[idx] != ord('\n'):
                idx += 1
            continue
        start = idx
        while idx < n and data[idx] not in b' \t\r\n':
            idx += 1
        tokens.append(data[start:idx])
    w, h, maxval = int(tokens[0]), int(tokens[1]), int(tokens[2])
    if maxval != 255:
        raise FlowFailure(f'unsupported PPM maxval {maxval}')
    idx += 1  # single whitespace byte after maxval
    rgb = data[idx:idx + w * h * 3]
    if len(rgb) != w * h * 3:
        raise FlowFailure(f'truncated PPM payload: got {len(rgb)} expected {w * h * 3}')
    return ScreenFrame(w, h, rgb)


def save_png(frame, path):
    """Write a ScreenFrame as a valid 24-bit RGB PNG using only Python stdlib."""
    def chunk(tag, payload):
        crc = zlib.crc32(tag + payload) & 0xFFFFFFFF
        return struct.pack('>I', len(payload)) + tag + payload + struct.pack('>I', crc)

    stride = frame.width * 3
    raw = bytearray()
    mv = memoryview(frame.rgb)
    for y in range(frame.height):
        raw.append(0)  # filter type 0 (None)
        raw.extend(mv[y * stride:(y + 1) * stride])
    ihdr = struct.pack('>IIBBBBB', frame.width, frame.height, 8, 2, 0, 0, 0)
    png = (
        b'\x89PNG\r\n\x1a\n'
        + chunk(b'IHDR', ihdr)
        + chunk(b'IDAT', zlib.compress(bytes(raw), level=6))
        + chunk(b'IEND', b'')
    )
    os.makedirs(os.path.dirname(path), exist_ok=True)
    with open(path, 'wb') as f:
        f.write(png)


def clamp_rect(frame, rect):
    x, y, w, h = rect
    x0 = max(0, min(frame.width, int(x)))
    y0 = max(0, min(frame.height, int(y)))
    x1 = max(x0, min(frame.width, int(x + w)))
    y1 = max(y0, min(frame.height, int(y + h)))
    return x0, y0, x1, y1


def distinct_colors(frame, rect, cap=32):
    x0, y0, x1, y1 = clamp_rect(frame, rect)
    if x0 >= x1 or y0 >= y1:
        return 0
    seen = set()
    rgb = frame.rgb
    stride = frame.width * 3
    for y in range(y0, y1):
        row_off = y * stride
        for x in range(x0, x1):
            off = row_off + x * 3
            seen.add((rgb[off], rgb[off + 1], rgb[off + 2]))
            if len(seen) >= cap:
                return len(seen)
    return len(seen)


def changed_pixels(before, after, rect):
    if before.width != after.width or before.height != after.height:
        return before.width * before.height
    x0, y0, x1, y1 = clamp_rect(before, rect)
    if x0 >= x1 or y0 >= y1:
        return 0
    changed = 0
    b_rgb = before.rgb
    a_rgb = after.rgb
    stride = before.width * 3
    for y in range(y0, y1):
        row_off = y * stride
        for x in range(x0, x1):
            off = row_off + x * 3
            if (b_rgb[off] != a_rgb[off]
                    or b_rgb[off + 1] != a_rgb[off + 1]
                    or b_rgb[off + 2] != a_rgb[off + 2]):
                changed += 1
    return changed


class FlowSession:
    def __init__(self, serial_path, socket_path, timeout_s, result_path,
                 width=1024, height=768, gallery_dir=None):
        self.serial_path = serial_path
        self.socket_path = socket_path
        self.timeout_s = float(timeout_s)
        self.deadline = time.monotonic() + self.timeout_s - 5.0
        self.result_path = result_path
        self.width = width
        self.height = height
        self.gallery_dir = gallery_dir
        self._step_num = 0
        self._sock = None
        self._sock_file = None
        self._tmp_ppm = os.path.join(
            tempfile.gettempdir(), f'cubit-flow-dump-{os.getpid()}.ppm'
        )
        self._connect_qmp()

    def _connect_qmp(self):
        while time.monotonic() < self.deadline:
            if os.path.exists(self.socket_path):
                try:
                    s = socket.socket(socket.AF_UNIX)
                    s.connect(self.socket_path)
                    f = s.makefile('rwb')
                    f.readline()  # greeting
                    self._sock = s
                    self._sock_file = f
                    self.qmp('qmp_capabilities')
                    return
                except OSError:
                    pass
            time.sleep(0.1)
        raise FlowFailure('timed out connecting to QEMU QMP socket')

    def close_qmp(self):
        try:
            if self._sock is not None:
                self.qmp('quit')
                self._sock.close()
        except OSError:
            pass
        finally:
            self._sock = None
            if os.path.exists(self._tmp_ppm):
                try:
                    os.unlink(self._tmp_ppm)
                except OSError:
                    pass

    def qmp(self, execute, arguments=None):
        cmd = {'execute': execute}
        if arguments is not None:
            cmd['arguments'] = arguments
        self._sock_file.write(json.dumps(cmd).encode() + b'\n')
        self._sock_file.flush()
        while True:
            line = self._sock_file.readline()
            if not line:
                raise FlowFailure(f'QMP closed during {execute}')
            msg = json.loads(line.decode())
            if 'return' in msg:
                return msg['return']
            if 'error' in msg:
                raise FlowFailure(f'QMP error in {execute}: {msg["error"]}')

    def note(self, line):
        with open(self.result_path, 'a') as f:
            f.write(line + '\n')
        print(f'user-flows: {line}', flush=True)

    def serial_text(self):
        try:
            with open(self.serial_path, errors='replace') as f:
                return f.read()
        except FileNotFoundError:
            return ''

    def check_health(self, final=False):
        data = self.serial_text()
        for marker in FATAL_MARKERS:
            start = 0
            while True:
                idx = data.find(marker, start)
                if idx < 0:
                    break
                line_start = data.rfind('\n', 0, idx) + 1
                line_end = data.find('\n', idx)
                snippet = data[line_start:len(data) if line_end < 0 else line_end].strip()
                # Normal teardown: if Desktop already ended the surface (user clicked Close),
                # an in-flight Await_Retirement on the surface ring legitimately gets BAD_OBJECT.
                if (marker == 'ui-frames: quarantined'
                        and 'Await_Retirement status=BAD_OBJECT' in snippet):
                    prefix = data[max(0, line_start - 400):line_start]
                    if 'Desktop ended the surface' in prefix:
                        start = idx + len(marker)
                        continue
                raise FlowFailure(f'fatal serial marker detected: {snippet}')

        for m in REPAINT_MISMATCH_RE.finditer(data):
            px = int(m.group(1))
            if px > 0:
                raise FlowFailure(f'compositor repaint oracle mismatch: {m.group(0)}')

        for m in DELIVERY_STALL_RE.finditer(data):
            max_us = int(m.group(1))
            if max_us >= MAX_DELIVERY_TO_PUBLISH_US:
                raise FlowFailure(f'multi-second delivery_to_publish stall (max={max_us} us)')

        unshown_streak = 0
        last_unshown_end = None
        last_unshown_desc = None
        for m in LATENCY_INPUTS_RE.finditer(data):
            inputs, shown, unshown = (int(v) for v in m.groups())
            if inputs > 0 and shown == 0 and unshown > 0:
                unshown_streak += 1
                last_unshown_end = m.end()
                last_unshown_desc = m.group(0)
                if unshown_streak >= 2:
                    raise FlowFailure(f'persistent Desktop freeze ({last_unshown_desc})')
            else:
                unshown_streak = 0
        if final and last_unshown_end is not None and unshown_streak > 0:
            if not RESPONSIVE_ACTIVITY_RE.search(data, last_unshown_end):
                raise FlowFailure(f'Desktop froze after {last_unshown_desc}')

    def wait_serial(self, pattern, description, since=0, limit=LAUNCH_WAIT_S):
        rx = re.compile(pattern)
        end = min(self.deadline, time.monotonic() + limit)
        while time.monotonic() < end:
            data = self.serial_text()
            self.check_health()
            m = rx.search(data, since)
            if m:
                return m
            time.sleep(0.1)
        raise FlowTimeout(f'timed out waiting for {description}')

    def wait_desktop_ready(self):
        self.wait_serial(r'desktop: asynchronous frame released', 'first desktop frame', 0, self.timeout_s)
        time.sleep(2.5)
        self.check_health()

    def _abs_x(self, x):
        return max(0, min(ABS_MAX, int(round(x * ABS_MAX / max(1, self.width - 1)))))

    def _abs_y(self, y):
        return max(0, min(ABS_MAX, int(round(y * ABS_MAX / max(1, self.height - 1)))))

    def move(self, x, y):
        self.qmp('input-send-event', {'events': [
            {'type': 'abs', 'data': {'axis': 'x', 'value': self._abs_x(x)}},
            {'type': 'abs', 'data': {'axis': 'y', 'value': self._abs_y(y)}},
        ]})

    def press(self, x, y, button='left'):
        self.move(x, y)
        time.sleep(0.03)
        self.qmp('input-send-event', {'events': [
            {'type': 'btn', 'data': {'down': True, 'button': button}},
        ]})

    def release(self, x, y, button='left'):
        self.move(x, y)
        time.sleep(0.03)
        self.qmp('input-send-event', {'events': [
            {'type': 'btn', 'data': {'down': False, 'button': button}},
        ]})

    def click(self, x, y, button='left', pause=0.15):
        self.press(x, y, button=button)
        time.sleep(0.05)
        self.release(x, y, button=button)
        time.sleep(pause)

    def drag(self, x0, y0, x1, y1, steps=8):
        self.press(x0, y0)
        time.sleep(0.06)
        for i in range(1, steps + 1):
            nx = x0 + (x1 - x0) * i / steps
            ny = y0 + (y1 - y0) * i / steps
            self.move(nx, ny)
            time.sleep(0.03)
        self.release(x1, y1)
        time.sleep(0.25)

    def wheel(self, x, y, clicks=3):
        """Scroll wheel at (x, y); positive clicks = scroll down, negative = up."""
        self.move(x, y)
        time.sleep(0.04)
        btn = 'wheel-down' if clicks > 0 else 'wheel-up'
        for _ in range(abs(clicks)):
            self.qmp('input-send-event', {'events': [
                {'type': 'btn', 'data': {'down': True, 'button': btn}},
                {'type': 'btn', 'data': {'down': False, 'button': btn}},
            ]})
            time.sleep(0.06)
        time.sleep(0.2)

    def key(self, qcode, pause=KEY_GAP_S):
        self.qmp('input-send-event', {'events': [
            {'type': 'key', 'data': {'down': True, 'key': {'type': 'qcode', 'data': qcode}}},
        ]})
        time.sleep(KEY_HOLD_S)
        self.qmp('input-send-event', {'events': [
            {'type': 'key', 'data': {'down': False, 'key': {'type': 'qcode', 'data': qcode}}},
        ]})
        time.sleep(pause)

    def chord(self, *qcodes, pause=0.2):
        for q in qcodes:
            self.qmp('input-send-event', {'events': [
                {'type': 'key', 'data': {'down': True, 'key': {'type': 'qcode', 'data': q}}},
            ]})
            time.sleep(0.03)
        time.sleep(KEY_HOLD_S)
        for q in reversed(qcodes):
            self.qmp('input-send-event', {'events': [
                {'type': 'key', 'data': {'down': False, 'key': {'type': 'qcode', 'data': q}}},
            ]})
            time.sleep(0.03)
        time.sleep(pause)

    def type_text(self, text, pause=0.04):
        for ch in text:
            if ch == '\n':
                self.key('ret', pause=pause)
            elif ch in CHAR_TO_QCODE:
                qcode, shift = CHAR_TO_QCODE[ch]
                if shift:
                    self.chord('shift', qcode, pause=pause)
                else:
                    self.key(qcode, pause=pause)

    def capture_screen(self, tag=None):
        self.qmp('screendump', {'filename': self._tmp_ppm})
        frame = _parse_ppm(self._tmp_ppm)
        if self.gallery_dir and tag:
            self._step_num += 1
            safe = re.sub(r'[^a-zA-Z0-9_-]+', '-', tag).strip('-').lower()
            out_png = os.path.join(self.gallery_dir, f'{self._step_num:02d}-{safe}.png')
            save_png(frame, out_png)
        return frame

    def assert_region_not_blank(self, frame, rect, label, min_colors=8):
        colors = distinct_colors(frame, rect, cap=max(32, min_colors + 4))
        if colors < min_colors:
            raise FlowFailure(
                f'{label}: region {rect} appears blank (distinct_colors={colors} < {min_colors})'
            )
        return colors

    def assert_region_changed(self, before, after, rect, label, min_pixels=50):
        diff = changed_pixels(before, after, rect)
        if diff < min_pixels:
            raise FlowFailure(
                f'{label}: region {rect} did not visibly update (changed_px={diff} < {min_pixels})'
            )
        return diff

    def assert_region_unchanged(self, before, after, rect, label, max_pixels=20):
        diff = changed_pixels(before, after, rect)
        if diff > max_pixels:
            raise FlowFailure(
                f'{label}: region {rect} unexpectedly changed (changed_px={diff} > {max_pixels})'
            )
        return diff

    def _menu_geometry(self, since):
        rows = {}
        for m in ROW_RE.finditer(self.serial_text(), since):
            rows[m.group('name')] = tuple(int(m.group(k)) for k in ('x', 'y', 'w', 'h'))
        return rows

    def launch_app(self, label):
        category, start_marker, win_marker, program = APP_CATALOG[label]
        mark = len(self.serial_text())
        self.key('meta_l', pause=0.35)
        self.wait_serial(r'desktop: apps menu row\s+1\b', 'Apps menu rows', mark, 15)
        time.sleep(0.25)
        rows = self._menu_geometry(mark)
        if category not in rows:
            raise FlowFailure(f'category {category} not in Apps menu rows {list(rows)}')
        rx, ry, rw, rh = rows[category]
        cat_mark = len(self.serial_text())
        # Category opens its submenu on pointer hover.
        self.move(rx + rw // 2, ry + rh // 2)
        time.sleep(0.2)

        entry_pat = rf'desktop: apps menu entry\s+\d+ {re.escape(label)}' + PLACE
        em = self.wait_serial(entry_pat, f'Apps menu entry {label}', cat_mark, 15)
        time.sleep(0.2)
        ex, ey, ew, eh = (int(em.group(k)) for k in ('x', 'y', 'w', 'h'))
        launch_mark = len(self.serial_text())
        self.click(ex + ew // 2, ey + eh // 2, pause=0.3)

        if isinstance(start_marker, tuple):
            start_pat = '|'.join(re.escape(m) for m in start_marker)
        else:
            start_pat = re.escape(start_marker)
        self.wait_serial(start_pat, f'{label} start marker', launch_mark, LAUNCH_WAIT_S)
        self.wait_serial(re.escape(win_marker), f'{label} window ready marker', launch_mark, LAUNCH_WAIT_S)

        if label == 'On-Screen Keyboard':
            m = self.wait_serial(
                r'desktop: layer admitted \(role=INPUT_METHOD_LAYER id=com\.cubit\.osk at (\d+),(\d+) (\d+)x(\d+)\)',
                'OSK layer bounds', launch_mark, 20,
            )
            ox, oy, ow, oh = (int(v) for v in m.groups())
            time.sleep(0.45)
            self.check_health()
            return WindowHandle(label, 0, ox, oy, ow, oh, launch_mark, program)

        # Find newest surface created after launch_mark.
        sm = self.wait_serial(
            r'desktop: surface\s+(\d+) at\s+(\d+),\s*(\d+) size\s+(\d+) x\s+(\d+)',
            f'{label} surface geometry', launch_mark, 20,
        )
        surf, sx, sy, sw, sh = (int(v) for v in sm.groups())
        time.sleep(0.55)
        self.check_health()
        return WindowHandle(label, surf, sx, sy, sw, sh, launch_mark, program)

    def check_app_alive(self, win):
        data = self.serial_text()
        self.check_health()
        if win.surface > 0 and re.search(rf'desktop: surface\s*{win.surface}\b[^\n]* ended:', data):
            raise FlowFailure(f'{win.label} (surface {win.surface}) exited unexpectedly')
        loaded = re.search(
            rf'Process\.Loader: Loaded module {re.escape(win.program)} w/ process ID (\d+)',
            data[win.mark:],
        )
        if loaded and re.search(rf'reclaimProcess: stopped PID {loaded.group(1)}\b', data[win.mark:]):
            raise FlowFailure(f'{win.label} ({win.program} pid {loaded.group(1)}) stopped unexpectedly')

    def verify_desktop_responsive(self, stage):
        self.check_health()
        mark = len(self.serial_text())
        self.key('meta_l', pause=0.3)
        self.wait_serial(r'desktop: apps menu row\s+1\b', f'Apps menu responsive ({stage})', mark, 10)
        self.key('meta_l', pause=0.25)
        self.check_health()

    def refresh_geometry(self, win):
        latest = None
        for m in SURFACE_RE.finditer(self.serial_text()):
            if int(m.group(1)) == win.surface:
                latest = m
        if latest:
            win.x, win.y, win.w, win.h = (int(latest.group(i)) for i in (2, 3, 4, 5))
        return win

    def focus_window(self, win):
        self.refresh_geometry(win)
        self.click(win.x + min(120, win.w // 3), win.y + 14, pause=0.25)

    def close_window(self, win):
        self.refresh_geometry(win)
        close_m = None
        for m in re.finditer(
            rf'desktop: surface\s+{win.surface} close button' + PLACE, self.serial_text()
        ):
            close_m = m
        mark = len(self.serial_text())
        if close_m:
            cx, cy, cw, ch = (int(close_m.group(k)) for k in ('x', 'y', 'w', 'h'))
            self.click(cx + cw // 2, cy + ch // 2, pause=0.25)
        else:
            self.click(win.x + win.w - 18, win.y + 14, pause=0.25)
        end_pat = rf'desktop: surface\s*{win.surface}\b[^\n]* ended:'
        try:
            self.wait_serial(end_pat, f'{win.label} closing', mark, 5)
        except FlowTimeout:
            # If drag-resize or Request_Size moved the close button after Set_Limits logged it,
            # focus the live window (titlebar left side never moves on resize) and send Ctrl+Q.
            if not re.search(end_pat, self.serial_text()[mark:]):
                self.focus_window(win)
                self.chord('ctrl', 'q', pause=0.3)
            self.wait_serial(end_pat, f'{win.label} closing (Ctrl+Q)', mark, 12)
        self.wait_process_reclaimed(win.program, win.mark)
        time.sleep(0.4)

    def wait_process_reclaimed(self, program, since):
        loaded = re.search(
            rf'Process\.Loader: Loaded module {re.escape(program)} w/ process ID (\d+)',
            self.serial_text()[since:],
        )
        if loaded:
            self.wait_serial(
                rf'reclaimProcess: stopped PID {loaded.group(1)}\b',
                f'{program} reclamation', since, 20,
            )
        else:
            time.sleep(0.5)
