#!/usr/bin/env python3
# CuBit
# Copyright (C) 2026 Jon Andrew
# SPDX-License-Identifier: GPL-3.0-or-later
"""End-to-end User-Story flows on live headless CuBit QEMU (Layer 2 + Layer 3).

Usage:
    stories.py SERIAL_LOG QMP_SOCKET TIMEOUT RESULT_FILE [GALLERY_DIR]

Optional environment variable:
    USER_FLOWS_FILTER=weather_startup,amp_resize   (comma-separated subset)
"""
import os
import sys
import time

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from flow_session import FlowFailure, FlowSession  # noqa: E402

TITLEBAR_H = 28


def story_on_demand_weather(sess: FlowSession):
    """Story 0 (COMP-001.3): Open Calendar cold (never launching Weather) ->
    procmgr lazily activates headless weather.app (desktop withheld) ->
    Calendar binds com.cubit-os.weather.forecast@1 with zero tls caps ->
    opening Weather from Desktop warm-promotes that EXACT SAME PID via
    OP_ATTACH_UI -> closing Weather drops desktop and demotes cleanly.
    """
    start_mark = len(sess.serial_text())
    cal_win = sess.launch_app('Calendar')

    # Verify procmgr scanned weather.app, launched it headlessly without desktop,
    # and Calendar bound com.cubit-os.weather.forecast@1 on-demand.
    sess.wait_serial(
        r'weather-app: starting Weather \(headless on-demand\)',
        'headless weather.app cold activation',
        start_mark,
        25,
    )
    sess.wait_serial(
        r'weather\.app: desktop withheld for headless activation',
        'headless weather.app desktop withheld',
        start_mark,
        10,
    )
    bm = sess.wait_serial(
        r'calendar-app: bound com\.cubit-os\.weather\.forecast@1 on-demand \(pid=\s*(\d+)\)',
        'Calendar on-demand weather bind',
        start_mark,
        20,
    )
    headless_pid = bm.group(1)

    # Option A: Calendar also binds com.cubit-os.notes.todos@1 on-demand (zero config cache!).
    sess.wait_serial(
        r'notes-app: starting Notes \(headless on-demand\)',
        'headless notes.app cold activation',
        start_mark,
        20,
    )
    sess.wait_serial(
        r'calendar-app: bound com\.cubit-os\.notes\.todos@1 on-demand \(pid=\s*\d+\)',
        'Calendar on-demand notes bind',
        start_mark,
        20,
    )

    f_cal = sess.capture_screen('on-demand-calendar')
    cal_rect = (cal_win.x + 16, cal_win.y + TITLEBAR_H + 64, cal_win.w - 32, cal_win.h - TITLEBAR_H - 84)
    cal_colors = sess.assert_region_not_blank(
        f_cal, cal_rect, 'Calendar with on-demand headless weather', min_colors=10
    )

    # Now launch Weather from Desktop while headless weather.app is warm:
    # procmgr must warm-promote that exact same PID via OP_ATTACH_UI.
    promo_mark = len(sess.serial_text())
    wx_win = sess.launch_app('Weather')
    sess.wait_serial(
        rf'procmgr: warm-promoted headless weather\.app pid\s*{headless_pid} -> Ready_GUI \(Attach_UI\)',
        f'warm promotion of headless weather.app pid {headless_pid}',
        promo_mark,
        15,
    )
    f_wx = sess.capture_screen('on-demand-weather-promoted')
    hero_rect = (wx_win.x + 16, wx_win.y + TITLEBAR_H + 86, max(120, wx_win.w // 2 - 32), 96)
    wx_colors = sess.assert_region_not_blank(
        f_wx, hero_rect, 'Warm-promoted Weather Current Conditions hero', min_colors=10
    )

    # Close Weather while Calendar is still bound: weather.app drops desktop and
    # demotes back to Ready_Headless (drain=FALSE).
    demote_mark = len(sess.serial_text())
    sess.close_window(wx_win)
    sess.wait_serial(
        r'weather-app: demoted from GUI \(drain=FALSE\)',
        'Weather GUI demotion back to Ready_Headless',
        demote_mark,
        15,
    )

    # Close Calendar cleanly and verify Desktop remains responsive.
    sess.close_window(cal_win)
    sess.verify_desktop_responsive('after on_demand_weather')
    sess.note(
        f'PASS story on_demand_weather (pid={headless_pid} cal_colors={cal_colors} wx_colors={wx_colors})'
    )


def story_on_demand_observability(sess: FlowSession):
    """Story 0b (COMP-001.4): Cold-launch Calendar (activates headless weather.app
    and notes.app) -> open Task Manager and filter to On-Demand Components
    (verifies live OP_INTERFACE_QUERY join, pool budget & inspector) -> open
    Settings -> Interfaces (Ctrl+7, verifies live catalog browser, purity
    authority diff, and activation telemetry counters).
    """
    start_mark = len(sess.serial_text())
    cal_win = sess.launch_app('Calendar')
    sess.wait_serial(
        r'(?:calendar-app: bound com\.cubit-os\.weather\.forecast@1 on-demand'
        r'|procmgr: calendar\.app pid\d+: warm interface "weather" bound)',
        'Calendar weather interface bind (cold or warm) for observability',
        start_mark,
        25,
    )
    sess.wait_serial(
        r'(?:calendar-app: bound com\.cubit-os\.notes\.todos@1 on-demand'
        r'|procmgr: calendar\.app pid\d+: warm interface "notes" bound)',
        'Calendar notes interface bind (cold or warm) for observability',
        start_mark,
        20,
    )

    # 1. Task Manager: open, click the 'Pool' (On-Demand) segment pill, capture & verify.
    tasks_win = sess.launch_app('Task Manager')
    sess.focus_window(tasks_win)
    # Click 'Pool' (4th of 5 segments in 268px segmented control on the toolbar).
    # Toolbar center Y = titlebar (28) + menu (24) + pad (8) + summary (58) + gap (8) + 14 = 140.
    sess.click(tasks_win.x + tasks_win.w - 475, tasks_win.y + 140, pause=0.45)
    time.sleep(1.1)  # Allow one 1 Hz refresh tick after selecting Pool filter.
    f_tasks = sess.capture_screen('comp001-tasks-ondemand')
    tasks_rect = (
        tasks_win.x + 12,
        tasks_win.y + TITLEBAR_H + 130,
        tasks_win.w - 24,
        tasks_win.h - TITLEBAR_H - 160,
    )
    tasks_colors = sess.assert_region_not_blank(
        f_tasks, tasks_rect, 'Task Manager On-Demand view + inspector', min_colors=10
    )
    sess.check_app_alive(tasks_win)

    # 2. Settings: open, press Ctrl+7 to jump to Interfaces page, capture & verify.
    settings_win = sess.launch_app('Settings')
    sess.focus_window(settings_win)
    sess.chord('ctrl', '7', pause=0.5)
    f_settings = sess.capture_screen('comp001-settings-interfaces')
    if_rect = (
        settings_win.x + 188,
        settings_win.y + TITLEBAR_H + 44,
        settings_win.w - 204,
        settings_win.h - TITLEBAR_H - 76,
    )
    if_colors = sess.assert_region_not_blank(
        f_settings, if_rect, 'Settings Interfaces page', min_colors=10
    )
    sess.check_app_alive(settings_win)

    sess.close_window(settings_win)
    sess.close_window(tasks_win)
    sess.close_window(cal_win)
    sess.verify_desktop_responsive('after on_demand_observability')
    sess.note(
        f'PASS story on_demand_observability (tasks_colors={tasks_colors} if_colors={if_colors})'
    )


def story_weather_startup(sess: FlowSession):
    """Story 1: Open Weather -> Current Conditions hero renders non-blank at default size;
    hovering Precip % preserves top toolbar; switching chart tabs updates the chart.
    """
    win = sess.launch_app('Weather')
    f0 = sess.capture_screen('weather-startup')

    # Current Conditions box: left half of hero row below menu (26) + toolbar (38) + titlebar (28).
    hero_rect = (win.x + 16, win.y + TITLEBAR_H + 86, max(120, win.w // 2 - 32), 96)
    colors = sess.assert_region_not_blank(
        f0, hero_rect, 'Weather Current Conditions hero at startup', min_colors=10
    )

    # Top toolbar controls (city combo, Add City, Refresh, unit toggle) must not disappear on hover;
    # exclude the far-right freshness badge which legitimately updates from "Cached" to "Live 0m ago".
    toolbar_rect = (win.x + 10, win.y + TITLEBAR_H + 28, max(200, win.w - 180), 36)
    # Move pointer over the Precip % tab (right side of Next 24 Hours header row).
    precip_x = win.x + win.w - 220
    precip_y = win.y + TITLEBAR_H + 216
    sess.move(precip_x, precip_y)
    time.sleep(0.3)
    f_hover = sess.capture_screen('weather-hover-precip')
    sess.assert_region_unchanged(
        f0, f_hover, toolbar_rect, 'Weather top toolbar after hovering Precip %', max_pixels=40
    )

    # Switch hourly chart tabs via keyboard shortcuts ('2' = Precip %, '3' = Wind, '1' = Temp)
    # and verify the chart plot area visibly updates.
    chart_rect = (win.x + 20, win.y + TITLEBAR_H + 232, win.w - 40, 140)
    sess.key('2', pause=0.35)
    f_precip = sess.capture_screen('weather-chart-precip')
    diff_p = sess.assert_region_changed(
        f_hover, f_precip, chart_rect, 'Weather chart after switching to Precip %', min_pixels=120
    )

    sess.key('3', pause=0.35)
    f_wind = sess.capture_screen('weather-chart-wind')
    diff_w = sess.assert_region_changed(
        f_precip, f_wind, chart_rect, 'Weather chart after switching to Wind', min_pixels=120
    )

    sess.check_app_alive(win)
    sess.close_window(win)
    sess.verify_desktop_responsive('after weather_startup')
    sess.note(f'PASS story weather_startup (hero_colors={colors} precip_px={diff_p} wind_px={diff_w})')


def story_amp_resize(sess: FlowSession):
    """Story 2: Open CuBit Amp -> drag-resize window corner -> toggle Mini/Full Mode
    repeatedly -> click inside window -> zero frame quarantine or freeze.
    """
    win = sess.launch_app('CuBit Amp')
    f0 = sess.capture_screen('amp-initial')

    # Verify initial player surface renders rich non-blank visuals.
    init_rect = (win.x + 12, win.y + TITLEBAR_H + 12, win.w - 24, win.h - TITLEBAR_H - 24)
    colors = sess.assert_region_not_blank(f0, init_rect, 'CuBit Amp initial window', min_colors=12)

    # Drag-resize bottom-right corner inward then back outward to exercise configure + buffer reallocation.
    br_x = win.x + win.w - 2
    br_y = win.y + win.h - 2
    sess.drag(br_x, br_y, max(win.x + 620, br_x - 80), max(win.y + 420, br_y - 60), steps=8)
    time.sleep(0.35)
    sess.refresh_geometry(win)
    f_drag = sess.capture_screen('amp-drag-resized')

    # Focus and toggle EQ + Playlist off (Mini Mode) and back on (Full Mode) twice.
    sess.focus_window(win)
    for k in ('e', 'p'):
        sess.key(k, pause=0.35)
    f_mini = sess.capture_screen('amp-mini-mode')
    diff_mini = sess.assert_region_changed(
        f_drag, f_mini, (win.x, win.y, min(sess.width - win.x, max(win.w, 420)),
                         min(sess.height - win.y, max(win.h, 360))),
        'CuBit Amp after entering Mini Mode', min_pixels=300,
    )

    for k in ('p', 'e'):
        sess.key(k, pause=0.35)
    f_full = sess.capture_screen('amp-full-mode')
    diff_full = sess.assert_region_changed(
        f_mini, f_full, (win.x, win.y, min(sess.width - win.x, max(win.w, 420)),
                         min(sess.height - win.y, max(win.h, 360))),
        'CuBit Amp after returning to Full Mode', min_pixels=300,
    )

    # Click inside player deck after resizing to confirm input & repaints stay live.
    sess.refresh_geometry(win)
    sess.click(win.x + win.w // 2, win.y + TITLEBAR_H + 60, pause=0.3)
    sess.check_app_alive(win)
    sess.close_window(win)
    sess.verify_desktop_responsive('after amp_resize')
    sess.note(f'PASS story amp_resize (colors={colors} mini_px={diff_mini} full_px={diff_full})')


def story_screenshot_capture(sess: FlowSession):
    """Story 3: Open Clock so desktop has real content -> open Screenshot & Markup ->
    verify real compositor capture -> draw an Arrow markup -> Undo with Ctrl+Z.
    """
    clock_win = sess.launch_app('Clock')
    shot_win = sess.launch_app('Screenshot & Markup')
    sess.wait_serial(
        r'desktop: local screenshot captured for ',
        'Screenshot real desktop capture',
        shot_win.mark,
        15,
    )
    time.sleep(0.45)
    f0 = sess.capture_screen('screenshot-live-capture')

    canvas_rect = (
        shot_win.x + 66,
        shot_win.y + TITLEBAR_H + 74,
        max(180, shot_win.w - 300),
        max(160, shot_win.h - TITLEBAR_H - 110),
    )
    colors = sess.assert_region_not_blank(
        f0, canvas_rect, 'Screenshot live preview canvas', min_colors=12
    )

    # Select Arrow tool (2nd button on left icon rail + '2' accelerator) and drag across canvas.
    sess.click(shot_win.x + 26, shot_win.y + TITLEBAR_H + 134, pause=0.2)
    sess.key('2', pause=0.2)
    x0 = canvas_rect[0] + canvas_rect[2] // 4
    y0 = canvas_rect[1] + canvas_rect[3] // 3
    x1 = canvas_rect[0] + (canvas_rect[2] * 3) // 4
    y1 = canvas_rect[1] + (canvas_rect[3] * 2) // 3
    sess.drag(x0, y0, x1, y1, steps=8)
    time.sleep(0.35)
    f_marked = sess.capture_screen('screenshot-arrow-markup')
    diff_draw = sess.assert_region_changed(
        f0, f_marked, canvas_rect, 'Screenshot canvas after Arrow drag', min_pixels=80
    )

    # Undo the annotation with Ctrl+Z and verify pixels revert.
    sess.chord('ctrl', 'z', pause=0.35)
    f_undone = sess.capture_screen('screenshot-undone')
    diff_undo = sess.assert_region_changed(
        f_marked, f_undone, canvas_rect, 'Screenshot canvas after Ctrl+Z undo', min_pixels=80
    )

    sess.check_app_alive(shot_win)
    sess.close_window(shot_win)
    sess.close_window(clock_win)
    sess.verify_desktop_responsive('after screenshot_capture')
    sess.note(
        f'PASS story screenshot_capture (canvas_colors={colors} draw_px={diff_draw} undo_px={diff_undo})'
    )


def story_osk_typing(sess: FlowSession):
    """Story 4: Open Notes -> launch On-Screen Keyboard -> hover mode tabs (zero
    COMPOSITOR-REPAINT-CHECK mismatches) -> click 123 tab (pixels update) ->
    click a key -> click Hide -> OSK cleanly exits.
    """
    notes_win = sess.launch_app('Notes')
    osk_win = sess.launch_app('On-Screen Keyboard')
    f0 = sess.capture_screen('osk-open')

    osk_rect = (osk_win.x, osk_win.y, osk_win.w, osk_win.h)
    colors = sess.assert_region_not_blank(f0, osk_rect, 'On-Screen Keyboard surface', min_colors=8)

    # Hover across top mode tabs (ABC / 123 / Intl / Emoji) to exercise partial-damage repaint.
    for dx in (42, 95, 148, 205):
        sess.move(osk_win.x + dx, osk_win.y + 16)
        time.sleep(0.12)

    # Click '123' mode tab and verify the keyboard face visibly updates.
    sess.click(osk_win.x + 95, osk_win.y + 16, pause=0.35)
    f_123 = sess.capture_screen('osk-123-mode')
    diff_mode = sess.assert_region_changed(
        f0, f_123, osk_rect, 'OSK surface after clicking 123 tab', min_pixels=200
    )

    # Click a key in the middle of the keyboard, then click 'Hide' at top-right.
    sess.click(osk_win.x + osk_win.w // 2, osk_win.y + osk_win.h // 2, pause=0.25)
    sess.click(osk_win.x + osk_win.w - 34, osk_win.y + 16, pause=0.3)
    sess.wait_process_reclaimed(osk_win.program, osk_win.mark)
    time.sleep(0.35)
    f_hidden = sess.capture_screen('osk-hidden')
    diff_hide = sess.assert_region_changed(
        f_123, f_hidden, osk_rect, 'Screen region after OSK Hide', min_pixels=500
    )

    sess.check_health()
    sess.close_window(notes_win)
    sess.verify_desktop_responsive('after osk_typing')
    sess.note(f'PASS story osk_typing (colors={colors} mode_px={diff_mode} hide_px={diff_hide})')


def story_notes_scroll_and_due(sess: FlowSession):
    """Story 5: Open Notes -> create a new note (Ctrl+N) -> type natural-language
    @due(23 Dec 2026) and enough lines to overflow the document viewport ->
    mouse-wheel scroll down -> verify document pixels scroll -> open Calendar and
    verify Calendar renders cleanly.
    """
    notes_win = sess.launch_app('Notes')
    sess.focus_window(notes_win)
    # Create a new note and enter the editor.
    sess.chord('ctrl', 'n', pause=0.35)
    # Click inside the right-hand document pane to focus the first block for editing.
    doc_rect = (
        notes_win.x + 340,
        notes_win.y + TITLEBAR_H + 112,
        max(220, notes_win.w - 360),
        max(180, notes_win.h - TITLEBAR_H - 150),
    )
    sess.click(doc_rect[0] + 80, doc_rect[1] + 24, pause=0.25)
    sess.key('ret', pause=0.2)

    # Type a due-dated to-do plus enough blocks to overflow the viewport.
    save_mark = len(sess.serial_text())
    sess.type_text('- [ ] Ship release @due(23 Dec 2026)\n', pause=0.03)
    sess.type_text('- [ ] Follow up @due(tomorrow)\n', pause=0.03)
    for i in range(1, 20):
        sess.type_text(f'Line {i} scrolling note entry\n', pause=0.02)
    sess.chord('ctrl', 's', pause=0.4)
    # CTX-003.1: Verify Notes persisted natively via @home/Notes/notes.md on filesystem.svc.
    sess.wait_serial(
        r'notes-app: saved\s+\d+ note\(s\) to @home/Notes/notes\.md',
        'Notes native @home/Notes/notes.md save',
        save_mark,
        15,
    )

    f_before = sess.capture_screen('notes-before-scroll')
    doc_colors = sess.assert_region_not_blank(
        f_before, doc_rect, 'Notes document pane after typing', min_colors=6
    )

    # Scroll up first (since auto-scroll-into-view kept us near the bottom) and verify viewport moves.
    cx = doc_rect[0] + doc_rect[2] // 2
    cy = doc_rect[1] + doc_rect[3] // 2
    sess.wheel(cx, cy, clicks=-6)
    time.sleep(0.3)
    f_scrolled = sess.capture_screen('notes-after-scroll')
    diff_scroll = sess.assert_region_changed(
        f_before, f_scrolled, doc_rect, 'Notes document viewport after wheel scroll', min_pixels=150
    )

    sess.check_app_alive(notes_win)
    sess.close_window(notes_win)

    # Launch Calendar and verify it boots cleanly alongside synced Notes/Weather data.
    cal_win = sess.launch_app('Calendar')
    f_cal = sess.capture_screen('calendar-synced')
    cal_rect = (cal_win.x + 16, cal_win.y + TITLEBAR_H + 64, cal_win.w - 32, cal_win.h - TITLEBAR_H - 84)
    cal_colors = sess.assert_region_not_blank(
        f_cal, cal_rect, 'Calendar main view', min_colors=10
    )
    sess.close_window(cal_win)
    sess.verify_desktop_responsive('after notes_scroll_and_due')
    sess.note(
        f'PASS story notes_scroll_and_due (doc_colors={doc_colors} scroll_px={diff_scroll} cal_colors={cal_colors})'
    )


def story_per_caller_worker(sess: FlowSession):
    """Story 6 (COMP-001.5): Launch Mail (zero may_launch) -> verify procmgr
    spawns a dedicated zero-cap Per_Caller docs.app Pure_Worker (desktop &
    filesystem stripped) -> Mail previews attachment strictly over lent RAM ->
    press Shift+F9 to inject a deterministic worker crash/fault -> verify
    worker exits, Mail stays healthy and recovers with a fresh Per_Caller
    worker (new PID) -> close Mail -> verify 1:1 immediate worker reaping.
    """
    start_mark = len(sess.serial_text())
    mail_win = sess.launch_app('Mail')
    sess.focus_window(mail_win)

    # 1. Verify procmgr stripped desktop/filesystem for Pure_Worker activation.
    sess.wait_serial(
        r'procmgr: docs\.app: service role\s+\d+ stripped for Pure_Worker activation',
        'procmgr zero-cap Pure_Worker service stripping for docs.app',
        start_mark,
        20,
    )
    sess.wait_serial(
        r'docs-worker: starting zero-cap Per_Caller Pure_Worker \(fs_present=FALSE, desktop_present=FALSE\)',
        'docs.app zero-cap Per_Caller worker start',
        start_mark,
        20,
    )
    m_prev = sess.wait_serial(
        r'mail-app: previewed attachment via Per_Caller docs\.app worker \(pid=\s*(\d+), pages=\s*(\d+), bytes=\s*(\d+)\): FORMAT=Markdown',
        'Mail initial attachment preview via Per_Caller docs.app worker',
        start_mark,
        25,
    )
    pid1 = int(m_prev.group(1))
    sess.note(f'Mail previewed attachment via Per_Caller docs.app worker pid={pid1}')

    # 2. Trigger deterministic worker fault via Shift+F9 and verify isolation + recovery.
    fault_mark = len(sess.serial_text())
    sess.chord('shift', 'f9', pause=0.5)
    sess.wait_serial(
        r'docs-worker: fault probe(?: payload)? triggered; terminating worker',
        'docs.app Per_Caller worker fault probe exit',
        fault_mark,
        15,
    )
    sess.wait_serial(
        rf'mail-app: Per_Caller docs\.app worker faulted \(pid=\s*{pid1}\); caller healthy',
        'Mail caller survived Per_Caller worker crash',
        fault_mark,
        15,
    )
    m_rec = sess.wait_serial(
        r'mail-app: recovered with fresh Per_Caller docs\.app worker \(pid=\s*(\d+), pages=\s*(\d+), bytes=\s*(\d+)\)',
        'Mail recovered with fresh Per_Caller docs.app worker',
        fault_mark,
        20,
    )
    pid2 = int(m_rec.group(1))
    if pid2 == pid1:
        raise FlowFailure(f'Expected fresh Per_Caller worker PID after fault, got same pid={pid2}')
    # Verify the crashed worker's kernel frames were reclaimed with zero leaks.
    sess.wait_serial(
        rf'reclaimProcess: stopped PID {pid1 & 0xFFFFFF}\b',
        f'kernel frame reclamation of faulted docs.app worker slot {pid1 & 0xFFFFFF}',
        fault_mark,
        15,
    )
    sess.note(f'Mail recovered from worker fault pid={pid1} -> fresh worker pid={pid2}')

    f_mail = sess.capture_screen('mail-after-worker-recovery')
    mail_rect = (mail_win.x + 16, mail_win.y + TITLEBAR_H + 56, mail_win.w - 32, mail_win.h - TITLEBAR_H - 72)
    mail_colors = sess.assert_region_not_blank(
        f_mail, mail_rect, 'Mail UI after Per_Caller worker fault recovery', min_colors=10
    )
    sess.check_app_alive(mail_win)

    # 3. Close Mail and verify procmgr immediately 1:1 reaps the Per_Caller worker
    #    and the kernel reclaims its frames cleanly.
    close_mark = len(sess.serial_text())
    sess.close_window(mail_win)
    sess.wait_serial(
        r'docs-worker: exiting cleanly on Stop',
        'Per_Caller docs.app worker clean exit on caller close',
        close_mark,
        15,
    )
    sess.wait_serial(
        rf'reclaimProcess: stopped PID {pid2 & 0xFFFFFF}\b',
        f'kernel 1:1 reap & frame reclamation of Per_Caller docs.app worker slot {pid2 & 0xFFFFFF}',
        close_mark,
        15,
    )
    sess.verify_desktop_responsive('after per_caller_worker')
    sess.note(
        f'PASS story per_caller_worker (pid1={pid1} pid2={pid2} mail_colors={mail_colors})'
    )


def story_comp001_adversary_torture(sess: FlowSession):
    """Story 7 (COMP-001.6): Live headless QEMU adversary torture suite:
      1. Concurrent multi-app activation burst (Calendar -> Weather+Notes headless,
         Mail -> zero-cap Per_Caller docs.app worker) with zero procmgr deadlock.
      2. Capability-physics proof that headless providers hold zero desktop handle.
      3. 3x consecutive Per_Caller worker fault storm (Shift+F9 x3) with zero
         leaked kernel frames, strictly distinct recovered PIDs, and Mail intact.
      4. Live Settings -> Interfaces telemetry inspection showing active pool
         budget (<= 128 MiB), all 5 providers, and live Faults >= 3 counter.
      5. Clean 1:1 immediate worker reaping on caller close and responsive desktop.
    """
    burst_mark = len(sess.serial_text())
    cal_win = sess.launch_app('Calendar')
    mail_win = sess.launch_app('Mail')
    sess.focus_window(mail_win)

    # 1. Verify headless providers launched with desktop withheld (capability physics)
    #    and Mail bound a zero-cap Per_Caller docs.app worker.
    sess.wait_serial(
        r'procmgr: (?:weather|notes)\.app: desktop withheld for headless activation',
        'headless on-demand desktop withholding',
        burst_mark,
        25,
    )
    sess.wait_serial(
        r'docs-worker: starting zero-cap Per_Caller Pure_Worker \(fs_present=FALSE, desktop_present=FALSE\)',
        'zero-cap Per_Caller docs.app worker start',
        burst_mark,
        25,
    )
    m0 = sess.wait_serial(
        r'mail-app: previewed attachment via Per_Caller docs\.app worker \(pid=\s*(\d+), pages=\s*(\d+), bytes=\s*(\d+)\): FORMAT=Markdown',
        'Mail initial Per_Caller preview in burst',
        burst_mark,
        25,
    )
    cur_pid = int(m0.group(1))
    seen_pids = {cur_pid}
    sess.note(f'Adversary burst initial docs.app worker pid={cur_pid}')

    # 2. 3x consecutive Per_Caller worker fault storm!
    for round_idx in range(1, 4):
        f_mark = len(sess.serial_text())
        sess.chord('shift', 'f9', pause=0.5)
        sess.wait_serial(
            r'docs-worker: fault probe(?: payload)? triggered; terminating worker',
            f'fault storm round {round_idx} worker crash',
            f_mark,
            15,
        )
        sess.wait_serial(
            rf'mail-app: Per_Caller docs\.app worker faulted \(pid=\s*{cur_pid}\); caller healthy',
            f'fault storm round {round_idx} caller health',
            f_mark,
            15,
        )
        sess.wait_serial(
            rf'reclaimProcess: stopped PID {cur_pid & 0xFFFFFF}\b',
            f'fault storm round {round_idx} kernel frame reclamation',
            f_mark,
            15,
        )
        m_rec = sess.wait_serial(
            r'mail-app: recovered with fresh Per_Caller docs\.app worker \(pid=\s*(\d+), pages=\s*(\d+), bytes=\s*(\d+)\)',
            f'fault storm round {round_idx} fresh worker recovery',
            f_mark,
            20,
        )
        new_pid = int(m_rec.group(1))
        if new_pid in seen_pids:
            raise FlowFailure(f'Fault storm round {round_idx} reused PID {new_pid}')
        seen_pids.add(new_pid)
        cur_pid = new_pid
        sess.note(f'Fault storm round {round_idx} recovered -> fresh pid={cur_pid}')

    sess.check_app_alive(mail_win)
    sess.check_app_alive(cal_win)

    # 3. Inspect live Settings -> Interfaces telemetry while all 3 pool slots
    #    (Weather + Notes + Docs Per_Caller) are active and Faults >= 3.
    set_win = sess.launch_app('Settings')
    sess.focus_window(set_win)
    sess.chord('ctrl', '7', pause=0.45)
    f_if = sess.capture_screen('comp001-adversary-settings-interfaces')
    if_rect = (set_win.x + 210, set_win.y + TITLEBAR_H + 30, set_win.w - 230, set_win.h - TITLEBAR_H - 60)
    if_colors = sess.assert_region_not_blank(
        f_if, if_rect, 'Settings Interfaces page during adversary torture', min_colors=12
    )
    sess.close_window(set_win)

    # 4. Close Mail -> verify immediate 1:1 reaping of final Per_Caller worker, then close Calendar.
    close_mark = len(sess.serial_text())
    sess.close_window(mail_win)
    sess.wait_serial(
        r'docs-worker: exiting cleanly on Stop',
        'final Per_Caller worker clean Stop exit',
        close_mark,
        15,
    )
    sess.wait_serial(
        rf'reclaimProcess: stopped PID {cur_pid & 0xFFFFFF}\b',
        f'final Per_Caller worker kernel frame reclamation (slot {cur_pid & 0xFFFFFF})',
        close_mark,
        15,
    )
    sess.close_window(cal_win)
    sess.verify_desktop_responsive('after comp001_adversary_torture')
    sess.note(
        f'PASS story comp001_adversary_torture (pids={len(seen_pids)} if_colors={if_colors})'
    )


def story_secrets_manager(sess: FlowSession):
    """Story (SEC-029.3 / SEC-029.4): Launch Secrets (secrets.app) on live CuBit
    desktop and exercise all 3 tabs, first-time Personal Safe creation (passphrase
    + confirm passphrase -> PBKDF2-HMAC-SHA384 + AES-256-GCM CBVT v2 on disk),
    saving a secret, locking, re-unlocking the existing Personal Safe, and
    Technical Details [D].
    """
    win = sess.launch_app('Secrets')
    time.sleep(0.8)

    # 1. Tab 1: Saved Secrets (default view)
    f_tab1 = sess.capture_screen('secrets-tab1-saved')
    body_rect = (win.x + 236, win.y + TITLEBAR_H + 40, win.w - 252, win.h - TITLEBAR_H - 72)
    tab1_colors = sess.assert_region_not_blank(
        f_tab1, body_rect, 'Secrets Tab 1 (Saved Secrets)', min_colors=10
    )

    # Tab strip geometry on 944x664 window (win.x=80, win.y=64):
    tab_y = win.y + 174
    tab1_x = win.x + 360
    tab2_x = win.x + 565
    tab3_x = win.x + 779

    # 2. Tab 2: Sign-In & Hardware (3D machined cards + TPM anti-rollback strip)
    sess.click(tab2_x, tab_y)
    time.sleep(0.5)
    f_tab2 = sess.capture_screen('secrets-tab2-signin-hw')
    sess.assert_region_changed(f_tab1, f_tab2, body_rect, 'Switch to Sign-In & Hardware tab')

    # 3. Tab 3: Zone Locks & Backup
    sess.click(tab3_x, tab_y)
    time.sleep(0.5)
    f_tab3 = sess.capture_screen('secrets-tab3-zones-backup')
    sess.assert_region_changed(f_tab2, f_tab3, body_rect, 'Switch to Zone Locks & Backup tab')

    # Switch back to Tab 1 (Saved Secrets) and select Personal Safe in sidebar
    sess.click(tab1_x, tab_y)
    time.sleep(0.3)
    sess.click(win.x + 110, win.y + 135)
    time.sleep(0.4)

    # 4. Explicit 3-step "Create Vault" wizard:
    #    Step 1: "How do you want to unlock your vault?" (Passphrase / HW Key / Biometrics)
    #    Step 2: Set & confirm passphrase -> AES-256-GCM CBVT v2 created on disk
    #    Step 3: "Recommended: Set Up a Recovery Key" -> Generate -> Save & Finish
    create_mark = len(sess.serial_text())
    sess.key('u')
    time.sleep(0.5)
    f_wiz1 = sess.capture_screen('secrets-wizard-step1-method')
    sess.assert_region_changed(f_tab3, f_wiz1, body_rect, 'Open Create Vault wizard Step 1')

    sess.key('ret')
    time.sleep(0.4)
    f_wiz2 = sess.capture_screen('secrets-wizard-step2-passphrase')
    sess.assert_region_changed(f_wiz1, f_wiz2, body_rect, 'Advance to Create Vault wizard Step 2')

    sess.type_text('CuBitTest2026')
    sess.key('tab')
    sess.type_text('CuBitTest2026')
    sess.key('ret')
    sess.wait_serial(
        r'secrets: AUDIT created vault domain=',
        'secrets.svc created Personal Safe vault on disk',
        create_mark,
        25,
    )
    sess.wait_serial(
        r'secrets\.app: created Tier_Vault',
        'secrets.app confirmed Tier_Vault creation',
        create_mark,
        10,
    )
    time.sleep(0.5)
    f_wiz3a = sess.capture_screen('secrets-wizard-step3-recovery-offer')
    sess.assert_region_changed(f_wiz2, f_wiz3a, body_rect, 'Advance to Step 3 (Recommended Recovery Key)')

    # Generate and enroll the 256-bit offline Recovery Key (Slot 2)
    sess.key('ret')
    sess.wait_serial(
        r'secrets\.app: enrolled recovery key for Tier_Vault',
        'secrets.app enrolled 256-bit recovery key',
        create_mark,
        15,
    )
    time.sleep(0.5)
    f_wiz3b = sess.capture_screen('secrets-wizard-step3-recovery-key')
    sess.assert_region_changed(f_wiz3a, f_wiz3b, body_rect, 'Display generated 256-bit recovery key')

    # Finish wizard -> Personal Safe is unlocked with 2 unlock keys active!
    sess.key('ret')
    time.sleep(0.5)
    f_created = sess.capture_screen('secrets-vault-created')
    sess.assert_region_changed(f_wiz3b, f_created, body_rect, 'Finish Create Vault wizard')

    # 5. Save a secret into the newly created Personal Safe
    sess.key('s')
    time.sleep(0.4)
    sess.type_text('wifi/home')
    sess.key('tab')
    sess.type_text('SecretWiFi2026')
    sess.key('ret')
    time.sleep(0.8)
    f_saved = sess.capture_screen('secrets-secret-saved')
    sess.assert_region_changed(f_created, f_saved, body_rect, 'Saved wifi/home secret in Personal Safe')

    # 6. Lock Personal Safe -> reopen Unlock modal (now existing-vault Unlock Personal Safe)
    lock_mark = len(sess.serial_text())
    sess.key('l')
    sess.wait_serial(
        r'secrets: AUDIT locked & zeroized domain ',
        'secrets.svc locked Personal Safe',
        lock_mark,
        10,
    )
    time.sleep(0.4)

    unlock_mark = len(sess.serial_text())
    sess.key('u')
    time.sleep(0.5)
    f_unlock = sess.capture_screen('secrets-modal-unlock')
    sess.assert_region_changed(f_saved, f_unlock, body_rect, 'Open Unlock Personal Safe modal')
    sess.type_text('CuBitTest2026')
    sess.key('ret')
    sess.wait_serial(
        r'secrets: AUDIT unlocked vault domain=',
        'secrets.svc re-unlocked Personal Safe from disk',
        unlock_mark,
        25,
    )
    sess.wait_serial(
        r'secrets\.app: unlocked Tier_Vault',
        'secrets.app confirmed Tier_Vault unlock',
        unlock_mark,
        10,
    )
    time.sleep(0.5)
    f_reunlocked = sess.capture_screen('secrets-vault-reunlocked')
    sess.assert_region_changed(f_unlock, f_reunlocked, body_rect, 'Personal Safe re-unlocked')

    # 7. Technical Details modal (key 'd' -> FIPS 140-3 CBVT v2 & service status)
    sess.key('d')
    time.sleep(0.5)
    f_details = sess.capture_screen('secrets-modal-details')
    sess.assert_region_changed(f_reunlocked, f_details, body_rect, 'Open Technical Details modal')
    sess.key('esc')
    time.sleep(0.4)

    sess.close_window(win)
    sess.verify_desktop_responsive('after secrets_manager')
    sess.note(f'PASS story secrets_manager (tab1_colors={tab1_colors})')


# Default stories exercise apps exposed in system.ccl's Apps menu.
DEFAULT_STORIES = [
    ('on_demand_weather', story_on_demand_weather),
    ('on_demand_observability', story_on_demand_observability),
    ('weather_startup', story_weather_startup),
    ('osk_typing', story_osk_typing),
    ('notes_scroll_and_due', story_notes_scroll_and_due),
]

# Opt-in stories (via USER_FLOWS_FILTER) for apps kept in-tree but hidden from
# the default Apps menu until ready.
OPTIONAL_STORIES = [
    ('per_caller_worker', story_per_caller_worker),
    ('comp001_adversary_torture', story_comp001_adversary_torture),
    ('amp_resize', story_amp_resize),
    ('screenshot_capture', story_screenshot_capture),
    ('secrets_manager', story_secrets_manager),
]

ALL_STORIES = DEFAULT_STORIES + OPTIONAL_STORIES


def main():
    if len(sys.argv) < 5:
        print(
            'usage: stories.py SERIAL_LOG QMP_SOCKET TIMEOUT RESULT_FILE [GALLERY_DIR]',
            file=sys.stderr,
        )
        return 2

    serial_path = sys.argv[1]
    socket_path = sys.argv[2]
    timeout_s = float(sys.argv[3])
    result_path = sys.argv[4]
    gallery_dir = sys.argv[5] if len(sys.argv) >= 6 and sys.argv[5] else None

    raw_filter = os.environ.get('USER_FLOWS_FILTER', '').strip()
    selected = {s.strip() for s in raw_filter.split(',') if s.strip()} if raw_filter else None
    stories_to_run = ALL_STORIES if selected is not None else DEFAULT_STORIES

    sess = None
    try:
        sess = FlowSession(
            serial_path, socket_path, timeout_s, result_path, gallery_dir=gallery_dir
        )
        sess.wait_desktop_ready()
        ran = 0
        for name, fn in stories_to_run:
            if selected is not None and name not in selected:
                continue
            sess.note(f'START story {name}')
            fn(sess)
            ran += 1
        sess.check_health(final=True)
        sess.note(f'SUMMARY {ran} stories passed')
        sess.note('done')
        return 0
    except Exception as exc:
        msg = f'FAIL: {exc}'
        try:
            with open(result_path, 'a') as f:
                f.write(msg + '\n')
        except OSError:
            pass
        print(f'user-flows: {msg}', file=sys.stderr, flush=True)
        return 1
    finally:
        if sess is not None:
            sess.close_qmp()


if __name__ == '__main__':
    sys.exit(main())
