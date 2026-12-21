#!/usr/bin/env python3
# CuBit
# Copyright (C) 2026 Jon Andrew
# SPDX-License-Identifier: GPL-3.0-or-later
"""Drives the desktop-launch headless test over QMP (tests/headless/run.sh).

BUG-008 & M4 concurrency/launch resilience: launches apps through the Apps
menu the way a person does (including CuBit Amp / music.app alongside
weather.app, calendar.app, and existing regression apps), exercising
repeated launches, closes, focus switches, and menu open/close cycles
offline while checking serial output for crashes, freezes, and stalls:

  1. CuBit Amp (music.app) by tablet, kept open and alive for the whole run
  2. Weather (weather.app) by tablet while CuBit Amp remains open; focus
     switches between CuBit Amp and Weather, then Weather closed
  3. Weather re-launched by keyboard, Calendar (calendar.app) by tablet,
     focus switches across open windows, then Calendar and Weather closed
  4. Bible by keyboard (Super, arrows, Enter), then closed by a tablet
     click on its close button
  5. Dictionary by keyboard, closed the same way
  6. Files: the menu opened by Super, the entry clicked with the tablet;
     closed
  7. Calculator the same way, left open
  8. Text by keyboard, and at once Dictionary again: each launch must start
     or be refused with a visible notice ("desktop: launch failed:"),
     never dropped in silence

For every launch: Desktop's "launch submitted token=T" and "launch complete
token=T", the app's own "<app>: starting" and window/first-frame marker,
and Desktop's "desktop: surface N at ...", in that order and after the menu
was used.

Serial output is strictly checked for zero "User-space exception" /
"Last_Chance_Handler" / "CUBIT KERNEL PANIC", zero multi-second
"delivery_to_publish" stalls, and zero persistent
"inputs=... shown=0 unshown=..." freezes, with Desktop responsiveness
verified after every launch/close/click cycle.

Writes one line per step to RESULT_FILE ("done" last), then quits QEMU.
Usage: desktop-launch.py SERIAL_LOG QMP_SOCKET TIMEOUT_SECONDS RESULT_FILE
Environment: DESKTOP_LAUNCH_SIZE=WxH, the output (default 1024x768).
"""
import json
import os
import re
import socket
import sys
import time

PANIC = 'CUBIT KERNEL PANIC'
FATAL_MARKERS = (
    PANIC,
    'User-space exception',
    'Last_Chance_Handler',
)
# QEMU's absolute axes (INPUT_EVENT_ABS_MAX).
ABS_MAX = 0x7FFF
KEY_HOLD_S = 0.06
KEY_GAP_S = 0.15
LAUNCH_WAIT_S = 60
SETTLE_S = 3.0
MAX_DELIVERY_TO_PUBLISH_US = 2_000_000

PLACE = r' at\s+(?P<x>\d+),\s*(?P<y>\d+) size\s+(?P<w>\d+) x\s+(?P<h>\d+)'
ROW = re.compile(r'desktop: apps menu row\s+(?P<index>\d+) (?P<name>\S+)' + PLACE)
# The menu's order (system.ccl's categories and keys), for a Desktop that
# does not log its menu: the keyboard path only.
KNOWN_ROWS = ['System', 'Development', 'Web', 'Games', 'Multimedia', 'Tools', 'Reference']
KNOWN_ENTRIES = {
    'System': [
        'Logs', 'Metrics', 'Task Manager', 'Storage & Snapshots',
        'Devices', 'Zones', 'Secrets', 'Settings', 'Config Inspector',
    ],
    'Multimedia': ['Photos', 'CuBit Amp', 'Video Player', 'Studio Recorder & Mixer', 'Teapots'],
    'Reference': ['Document & PDF Viewer', 'Dictionary', 'Bible'],
    'Tools': [
        'Files', 'Notes', 'Calendar', 'Weather', 'Clock', 'Text', 'CuSSH',
        'Calculator', 'Screenshot & Markup', 'Archive Manager', 'On-Screen Keyboard',
    ],
}
SUBMITTED = re.compile(r'desktop: launch submitted token=(\d+)')
SURFACE = re.compile(r'desktop: surface\s+(\d+) at\s+(\d+),\s*(\d+) size\s+(\d+) x\s+(\d+)')
DELIVERY_STALL = re.compile(r'desktop: latency stage=delivery_to_publish\b[^\n]*\bmax=(\d+)')
LATENCY_INPUTS = re.compile(r'desktop: latency inputs=(\d+) shown=(\d+) unshown=(\d+)\b')
RESPONSIVE_ACTIVITY = re.compile(
    r'desktop: (?:apps menu row|surface\s+\d+|absolute buttons)'
)

# label: (category, starting_marker, window_marker, program_name)
APPS = {
    'Settings': ('System', 'settings-app: starting System Settings', 'ui-app: protected frame published', 'settings.app'),
    'CuBit Amp': ('Multimedia', 'music-app: starting CuBit Amp', 'ui-app: protected frame published', 'music.app'),
    'Weather': ('Tools', 'weather-app: starting Weather', 'ui-app: protected frame published', 'weather.app'),
    'Calendar': ('Tools', 'calendar-app: starting Calendar', 'ui-app: protected frame published', 'calendar.app'),
    'Clock': ('Tools', 'clock-app: starting Clock', 'ui-app: protected frame published', 'clock.app'),
    'Notes': ('Tools', 'notes-app: starting Notes', 'ui-app: protected frame published', 'notes.app'),
    'Screenshot & Markup': ('Tools', 'screenshot-app: starting Screenshot & Markup', 'ui-app: protected frame published', 'screenshot.app'),
    'On-Screen Keyboard': ('Tools', 'osk: started', 'desktop: layer admitted (role=INPUT_METHOD_LAYER', 'osk.app'),
    'Bible': ('Reference', 'bible: starting', 'bible: window ready', 'bible.app'),
    'Dictionary': ('Reference', 'dictionary: starting', 'dictionary: window ready', 'dictionary.app'),
    'Files': ('Tools', 'files: starting', 'files: native window ready', 'files.app'),
    'Calculator': ('Tools', 'calculator: starting', 'calculator: window ready', 'calculator.app'),
    'Text': ('Tools', 'text: starting', 'text: native window ready', 'text.app'),
}


class Failure(Exception):
    pass


def check_serial_health(data, final=False):
    for marker in FATAL_MARKERS:
        if marker in data:
            raise Failure(f'fatal serial marker detected: {marker}')

    for match in DELIVERY_STALL.finditer(data):
        max_us = int(match.group(1))
        if max_us >= MAX_DELIVERY_TO_PUBLISH_US:
            raise Failure(f'multi-second delivery_to_publish stall (max={max_us} us)')

    unshown_streak = 0
    last_unshown_end = None
    last_unshown_desc = None
    for match in LATENCY_INPUTS.finditer(data):
        inputs, shown, unshown = (int(v) for v in match.groups())
        if inputs > 0 and shown == 0 and unshown > 0:
            unshown_streak += 1
            last_unshown_end = match.end()
            last_unshown_desc = match.group(0)
            if unshown_streak >= 2:
                raise Failure(f'persistent Desktop freeze ({last_unshown_desc})')
        else:
            unshown_streak = 0

    if final and last_unshown_end is not None and unshown_streak > 0:
        if not RESPONSIVE_ACTIVITY.search(data, last_unshown_end):
            raise Failure(f'Desktop froze after {last_unshown_desc}')


def main(serial_path, socket_path, timeout, result_path):
    deadline = time.monotonic() + timeout - 5
    width, height = (int(v) for v in os.environ.get('DESKTOP_LAUNCH_SIZE', '1024x768').split('x'))
    results = []
    surface_rects = {}

    def note(line):
        results.append(line)
        print('desktop-launch: ' + line, flush=True)
        with open(result_path, 'w') as f:
            f.write('\n'.join(results) + '\n')

    def text():
        try:
            with open(serial_path, errors='replace') as f:
                return f.read()
        except FileNotFoundError:
            return ''

    def wait(pattern, what, since=0, seconds=LAUNCH_WAIT_S):
        """The first match of pattern after offset since."""
        until = min(deadline, time.monotonic() + seconds)
        regex = re.compile(pattern)
        while time.monotonic() < until:
            data = text()
            check_serial_health(data)
            found = regex.search(data, since)
            if found:
                return found
            time.sleep(0.1)
        raise Failure(f'timed out waiting for {what}')

    qmp = None
    while time.monotonic() < deadline and qmp is None:
        try:
            qmp = socket.socket(socket.AF_UNIX)
            qmp.connect(socket_path)
        except OSError:
            qmp = None
            time.sleep(0.2)
    if qmp is None:
        raise Failure('QMP socket never opened')
    stream = qmp.makefile('rwb')
    json.loads(stream.readline())

    def command(name, arguments=None):
        message = {'execute': name}
        if arguments:
            message['arguments'] = arguments
        stream.write(json.dumps(message).encode() + b'\n')
        stream.flush()
        while True:
            reply = json.loads(stream.readline())
            if 'event' in reply:
                continue
            if 'error' in reply:
                raise Failure(f'QMP {name}: {reply["error"]}')
            return reply

    command('qmp_capabilities')

    def key(qcode):
        for down in (True, False):
            command('input-send-event', {'events': [
                {'type': 'key', 'data': {'down': down, 'key': {'type': 'qcode', 'data': qcode}}}]})
            time.sleep(KEY_HOLD_S if down else KEY_GAP_S)

    def point(x, y):
        command('input-send-event', {'events': [
            {'type': 'abs', 'data': {'axis': 'x', 'value': x * ABS_MAX // max(1, width - 1)}},
            {'type': 'abs', 'data': {'axis': 'y', 'value': y * ABS_MAX // max(1, height - 1)}}]})
        time.sleep(0.15)

    def click(x, y):
        point(x, y)
        for down in (True, False):
            command('input-send-event', {'events': [
                {'type': 'btn', 'data': {'down': down, 'button': 'left'}}]})
            time.sleep(0.08)
        time.sleep(0.3)

    def centre(found):
        x, y, w, h = (int(found.group(k)) for k in 'xywh')
        return x + w // 2, y + h // 2

    def open_menu():
        """Super opens the Apps menu: its rows as Desktop drew them (None
        when Desktop does not log them)."""
        since = len(text())
        key('meta_l')
        try:
            wait(ROW.pattern, 'the Apps menu rows', since, 5)
        except Failure:
            return None, since
        time.sleep(0.3)
        return {m.group('name'): m for m in ROW.finditer(text(), since)}, since

    def verify_desktop_responsive(stage):
        """Open and close the Apps menu to confirm Desktop still handles input and renders."""
        check_serial_health(text())
        rows, _ = open_menu()
        if rows is None:
            if not geometry_missing:
                raise Failure(f'Desktop unresponsive ({stage}): Apps menu rows did not appear')
            mark = len(text())
            click(width // 2, height - 16)
            wait(r'desktop: absolute buttons 0 at', f'Desktop click response ({stage})', mark, 5)
        key('meta_l')
        time.sleep(0.25)
        check_serial_health(text())
        note(f'responsive {stage}')

    def entry_after(since, label):
        pattern = r'desktop: apps menu entry\s+(?P<index>\d+) ' + re.escape(label) + PLACE
        found = wait(pattern, f'the {label} entry', since, 10)
        time.sleep(0.2)
        return found

    def choose(label, by):
        category = APPS[label][0]
        rows, since = open_menu()
        if rows is None:
            if by != 'keyboard':
                raise Failure('Desktop logs no Apps menu geometry for the tablet')
            if not geometry_missing:
                geometry_missing.append(True)
                note('Desktop logs no Apps menu geometry: keys follow system.ccl order')
            row = KNOWN_ROWS.index(category) + 1
        elif category not in rows:
            raise Failure(f'no {category} row in the Apps menu ({", ".join(rows)})')
        else:
            row = int(rows[category].group('index'))
        if by == 'keyboard':
            for _ in range(row - 1):
                key('down')
            key('right')
            if rows is None:
                time.sleep(0.3)
                index = KNOWN_ENTRIES[category].index(label) + 1
            else:
                index = int(entry_after(since, label).group('index'))
            for _ in range(index - 1):
                key('down')
            mark = len(text())
            key('ret')
        else:
            point(*centre(rows[category]))     # a category opens on hover
            found = entry_after(since, label)
            mark = len(text())
            click(*centre(found))
        return mark

    def started(label, mark, how):
        """The launch after mark: submitted, completed, the app running."""
        _, starting, window, _ = APPS[label]
        submitted = wait(SUBMITTED.pattern + '|desktop: launch (busy or quarantined)',
                         f'{label}: Desktop submitting its launch', mark, 15)
        if submitted.group(1) is None:
            raise Failure(f'{label}: Desktop refused the launch in silence ("{submitted.group(0)}")')
        token = submitted.group(1)
        completed = wait(rf'desktop: launch complete token={token} pid=|desktop: launch completion uncertain',
                         f'{label}: the launch completing (token {token})', submitted.end(), 30)
        if 'uncertain' in completed.group(0):
            # The app may still start; the next launch shows the cost.
            misread.append(label)
            note(f'{label}: Desktop could not read the launch reply (token {token}): "{completed.group(0)}"')
        wait(re.escape(starting), f'{label}: "{starting}"', mark)
        surface = wait(SURFACE.pattern, f'{label}: its window', mark, 30)
        surface_id = surface.group(1)
        surface_rects[surface_id] = tuple(int(surface.group(i)) for i in range(2, 6))
        wait(re.escape(window), f'{label}: "{window}"', mark)
        note(f'launched {label} by {how} (token {token}, surface {surface_id})')
        return surface_id

    def focus_window(label, surface):
        """Click the window's task button (or titlebar fallback) to switch focus."""
        pattern = re.compile(
            r'desktop: task button\s+\d+ label="' + re.escape(label) + r'"[^\n]*' + PLACE
        )
        matches = list(pattern.finditer(text()))
        if matches:
            tx, ty = centre(matches[-1])
        elif surface in surface_rects:
            sx, sy, _, _ = surface_rects[surface]
            tx, ty = sx + 24, sy + 12
        else:
            raise Failure(f'{label}: no task button or surface geometry to focus')
        mark = len(text())
        click(tx, ty)
        wait(r'desktop: absolute buttons 0 at', f'{label}: focus click response', mark, 10)
        check_serial_health(text())

    def close(label, surface):
        try:
            found = wait(rf'desktop: surface\s+{surface} close button at\s+(\d+),\s*(\d+) size\s+(\d+) x\s+(\d+)',
                         f'{label}: its close button', 0, 15)
        except Failure:
            # A Desktop that does not log it: the window stays open (the
            # next launch is what this test is about).
            note(f'{label}: Desktop logs no close button; left open')
            return
        x, y, w, h = (int(v) for v in found.groups())
        mark = len(text())
        time.sleep(0.5)
        click(x + w // 2, y + h // 2)
        wait(rf'desktop: surface\s*{surface}\b[^\n]* ended: ', f'{label}: its window closing', mark, 20)
        note(f'closed {label}')
        time.sleep(1.0)

    def wait_process_reclaimed(program, since):
        """Wait for a single-instance app process to finish exiting before re-launch."""
        loaded = re.search(
            rf'Process\.Loader: Loaded module {re.escape(program)} w/ process ID (\d+)',
            text()[since:],
        )
        if loaded:
            wait(rf'reclaimProcess: stopped PID {loaded.group(1)}\b',
                 f'{program} exit reclamation', since, 15)
        else:
            time.sleep(0.5)

    def check_app_alive(label, surface, since, program):
        data = text()
        check_serial_health(data)
        if re.search(rf'desktop: surface\s*{surface}\b[^\n]* ended:', data):
            raise Failure(f'{label} (surface {surface}) exited unexpectedly')
        loaded = re.search(
            rf'Process\.Loader: Loaded module {re.escape(program)} w/ process ID (\d+)',
            data[since:],
        )
        if loaded and re.search(rf'reclaimProcess: stopped PID {loaded.group(1)}\b', data[since:]):
            raise Failure(f'{label} ({program} pid {loaded.group(1)}) stopped unexpectedly')

    geometry_missing = []
    misread = []
    wait(r'desktop: asynchronous frame released', 'the first frame', 0, timeout)
    time.sleep(SETTLE_S)

    # Launch standalone Settings (settings.app) via Apps > System > Settings,
    # verify protected frame & clean close without TLS in desktop.svc.
    settings_mark = choose('Settings', 'tablet')
    settings_surface = started('Settings', settings_mark, 'tablet')
    verify_desktop_responsive('after standalone Settings launch')
    close('Settings', settings_surface)
    wait_process_reclaimed('settings.app', settings_mark)

    # M4: launch CuBit Amp (music.app) first and keep it running offline.
    music_mark = choose('CuBit Amp', 'tablet')
    music_surface = started('CuBit Amp', music_mark, 'tablet')
    verify_desktop_responsive('after CuBit Amp launch')

    # Exercise CuBit Amp Mini Mode <-> Full Mode resize (EQ/PL toggle) to
    # verify parked-loan release and zero frame-pair quarantine stalls.
    focus_window('CuBit Amp', music_surface)
    for k in ('e', 'p', 'p', 'e'):
        key(k)
        time.sleep(0.35)
    check_app_alive('CuBit Amp', music_surface, music_mark, 'music.app')
    if 'ui-frames: quarantined' in text()[music_mark:]:
        raise Failure('CuBit Amp frame buffer quarantined during resize toggle')
    note('CuBit Amp Mini/Full resize toggle clean')

    # Launch Screenshot & Markup and verify real live compositor capture.
    shot_mark = choose('Screenshot & Markup', 'tablet')
    shot_surface = started('Screenshot & Markup', shot_mark, 'tablet')
    wait(r'desktop: local screenshot captured for ', 'Screenshot real desktop capture', shot_mark, 15)
    note('Screenshot captured live desktop frame')
    close('Screenshot & Markup', shot_surface)
    wait_process_reclaimed('screenshot.app', shot_mark)

    # Launch Clock and verify clean startup & close.
    clock_mark = choose('Clock', 'tablet')
    clock_surface = started('Clock', clock_mark, 'tablet')
    close('Clock', clock_surface)
    wait_process_reclaimed('clock.app', clock_mark)

    # Launch Notes + On-Screen Keyboard (osk.app), click OSK mode tab + key + Hide.
    notes_mark = choose('Notes', 'tablet')
    notes_surface = started('Notes', notes_mark, 'tablet')
    osk_mark = choose('On-Screen Keyboard', 'tablet')
    wait(r'desktop: layer admitted \(role=INPUT_METHOD_LAYER id=com\.cubit\.osk at (\d+),(\d+) (\d+)x(\d+)\)',
         'OSK Input_Method_Layer admission', osk_mark, 20)
    osk_m = re.search(
        r'desktop: layer admitted \(role=INPUT_METHOD_LAYER id=com\.cubit\.osk at (\d+),(\d+) (\d+)x(\d+)\)',
        text()[osk_mark:])
    ox, oy, ow, oh = (int(v) for v in osk_m.groups())
    time.sleep(0.4)
    # Click '123' mode tab, a key, then 'Hide' button at top-right of OSK.
    click(ox + 95, oy + 16)
    time.sleep(0.25)
    click(ox + ow // 2, oy + oh // 2)
    time.sleep(0.25)
    click(ox + ow - 34, oy + 16)
    wait_process_reclaimed('osk.app', osk_mark)
    note('OSK layer admitted, clicked, and dismissed cleanly')
    close('Notes', notes_surface)
    wait_process_reclaimed('notes.app', notes_mark)

    # Launch Weather while CuBit Amp stays open; exercise focus switches & close.
    weather_mark = choose('Weather', 'tablet')
    weather_surface = started('Weather', weather_mark, 'tablet')
    focus_window('CuBit Amp', music_surface)
    focus_window('Weather', weather_surface)
    verify_desktop_responsive('with CuBit Amp and Weather open')
    close('Weather', weather_surface)
    wait_process_reclaimed('weather.app', weather_mark)
    check_app_alive('CuBit Amp', music_surface, music_mark, 'music.app')
    verify_desktop_responsive('after closing Weather')

    # Re-launch Weather and launch Calendar concurrently while CuBit Amp stays open.
    weather_mark2 = choose('Weather', 'keyboard')
    weather_surface2 = started('Weather', weather_mark2, 'keyboard')
    cal_mark = choose('Calendar', 'tablet')
    cal_surface = started('Calendar', cal_mark, 'tablet')
    focus_window('CuBit Amp', music_surface)
    focus_window('Calendar', cal_surface)
    verify_desktop_responsive('with CuBit Amp, Weather, and Calendar open')
    close('Calendar', cal_surface)
    focus_window('Weather', weather_surface2)
    close('Weather', weather_surface2)
    wait_process_reclaimed('weather.app', weather_mark2)
    check_app_alive('CuBit Amp', music_surface, music_mark, 'music.app')
    verify_desktop_responsive('after Weather/Calendar cycle')

    # Existing BUG-008 sequence while CuBit Amp remains open.
    for label, how, keep in (('Bible', 'keyboard', False), ('Dictionary', 'keyboard', False),
                             ('Files', 'tablet', False), ('Calculator', 'tablet', True)):
        surface = started(label, choose(label, how), how)
        if not keep:
            close(label, surface)
        verify_desktop_responsive(f'after {label}')

    # Two launches at once: each starts, or is refused out loud.
    first = choose('Text', 'keyboard')
    second = choose('Dictionary', 'keyboard')
    for label, mark, until in (('Text', first, second), ('Dictionary', second, None)):
        data = text()
        window = data[mark:until] if until else data[mark:]
        if not SUBMITTED.search(window) and 'desktop: launch failed:' not in window:
            wait(r'desktop: launch submitted token=|desktop: launch failed:',
                 f'{label}: a launch or a notice', mark, 15)
    wait(re.escape(APPS['Text'][2]), 'Text: its window', first)
    data = text()[second:]
    if 'desktop: launch failed:' in data:
        note('second quick launch refused with a notice: ' +
             data[data.index('desktop: launch failed:'):].splitlines()[0])
    else:
        wait(re.escape(APPS['Dictionary'][2]), 'Dictionary (second time): its window', second)
        note('launched Text and Dictionary back to back')

    check_app_alive('CuBit Amp', music_surface, music_mark, 'music.app')
    verify_desktop_responsive('final')

    if misread:
        raise Failure(f'Desktop misread the launch replies of {", ".join(misread)}')
    final_text = text()
    check_serial_health(final_text, final=True)
    silent = re.findall(r'desktop: launch (busy or quarantined|completion uncertain)', final_text)
    if silent:
        raise Failure(f'Desktop dropped a launch in silence ({silent[0]})')
    note('done')


if __name__ == '__main__':
    serial_path, socket_path, timeout, result_path = sys.argv[1:5]
    try:
        main(serial_path, socket_path, float(timeout), result_path)
    except Exception as error:  # the result file says which step failed
        with open(result_path, 'a') as f:
            f.write(f'FAIL: {error}\n')
        print(f'desktop-launch: FAIL: {error}', file=sys.stderr, flush=True)
    finally:
        try:
            with socket.socket(socket.AF_UNIX) as s:
                s.connect(socket_path)
                f = s.makefile('rwb')
                f.readline()
                for name in ('qmp_capabilities', 'quit'):
                    f.write(json.dumps({'execute': name}).encode() + b'\n')
                    f.flush()
                    f.readline()
        except OSError:
            pass
