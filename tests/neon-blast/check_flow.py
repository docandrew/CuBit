#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""Flow check for a long Neon Blast render (tests/neon-blast/run.sh): the
soundtrack is one continuous piece. Reads the WAV neon_audio_host wrote and
its sections file (song sample, stage, section, BPM, track, bar, style),
and fails if:
- any window of WINDOW_MS after the first seconds is near silent (a gap or
  a fade-out to nothing);
- the level right after a section boundary falls more than DIP_DB below the
  level just before it (a fade between sections);
- a stage's form (its sections, a track's pivot outro aside) is not one of
  the presets, in order, up to its peak, or the next stage does not follow;
- a track does not hold its style from its start to its outro, does not
  last its target (TRACK_SECONDS at its base tempo) within a phrase either
  way, or the next track's style is not new.

Usage: check_flow.py FILE.wav FILE.wav.sections.txt
"""
import array
import math
import sys
import wave

WINDOW_MS = 250          # judged windows
WARM_UP_S = 1.0          # the very start may be quiet
FLOOR_DB = -45.0         # quieter than this is a gap
DIP_DB = 12.0            # the most a section's first second may fall below the last one's
FORMS = [['INTRO', 'GROOVE', 'BUILD', 'DROP', 'BREAKDOWN', 'BUILD', 'PEAK'],
         ['INTRO', 'GROOVE', 'BREAKDOWN', 'GROOVE', 'BREAKDOWN', 'BUILD', 'PEAK']]
TRACK_SECONDS = 120      # Neon_Composer.Track_Seconds
PHRASE_BARS = 4

wav, sections_file = sys.argv[1], sys.argv[2]
with wave.open(wav) as w:
    rate = w.getframerate()
    data = array.array('h')
    data.frombytes(w.readframes(w.getnframes()))
frames = len(data) // 2


def rms_db(first, last):
    first, last = max(0, first), min(frames, last)
    if last <= first:
        return -120.0
    total = 0
    count = 0
    for i in range(2 * first, 2 * last, 6):   # a sample in three, both channels alike
        total += data[i] * data[i]
        count += 1
    return 10 * math.log10(max(total / max(count, 1), 1e-9) / (32768.0 * 32768.0))


window = rate * WINDOW_MS // 1000
quietest = 0.0
gaps = 0
for start in range(int(WARM_UP_S * rate), frames - window, window):
    level = rms_db(start, start + window)
    quietest = min(quietest, level)
    if level < FLOOR_DB:
        gaps += 1

rows = []
styles = []
for line in open(sections_file):
    parts = line.split(None, 6)
    if len(parts) >= 7:
        rows.append((int(parts[0]), int(parts[1]), parts[2], int(parts[3]), int(parts[4]), int(parts[5])))
        styles.append(parts[6].split(' / ')[0].strip())
dips = []
for sample, stage, section, bpm, _, _ in rows[1:]:
    if sample + rate > frames:
        continue
    before = rms_db(sample - rate, sample)
    after = rms_db(sample, sample + rate)
    if after < before - DIP_DB:
        dips.append('%s at %.1fs (%.1f -> %.1f dB)' % (section, sample / rate, before, after))

stages = sorted({r[1] for r in rows if r[1] > 0})
tempos = sorted({r[3] for r in rows})
problems = []

# Each stage's form, the pivots' outros (and the resumed section's second
# line) aside.
for stage in stages:
    seen = []
    for r in rows:
        if r[1] == stage and r[2] != 'OUTRO' and (not seen or seen[-1] != r[2]):
            seen.append(r[2])
    complete = stage < max(stages)
    if not any(seen == form[:len(seen)] and (len(seen) == len(form) or not complete) for form in FORMS):
        problems.append('stage %d form %s' % (stage, seen))
if len(stages) < 2:
    problems.append('only stages %s' % stages)

# Tracks: one style each, ended by an outro, about TRACK_SECONDS long.
tracks = []
for r, style in zip(rows, styles):
    if r[1] == 0:
        continue
    if not tracks or tracks[-1]['track'] != r[4]:
        tracks.append({'track': r[4], 'bar': r[5], 'styles': set(), 'bpm': r[3], 'last': None})
    t = tracks[-1]
    t['styles'].add(style)
    t['bpm'] = min(t['bpm'], r[3])
    t['last'] = r[2]
    t['style'] = style
lengths = []
for i in range(len(tracks) - 1):
    t, n = tracks[i], tracks[i + 1]
    bars = n['bar'] - t['bar']
    target = TRACK_SECONDS * t['bpm'] // 240
    lengths.append('%d/%d' % (bars, target))
    if len(t['styles']) != 1:
        problems.append('track %d changed style inside: %s' % (t['track'], sorted(t['styles'])))
    if t['last'] != 'OUTRO':
        problems.append('track %d ended in %s, not an outro' % (t['track'], t['last']))
    if abs(bars - target) > PHRASE_BARS + 1:
        problems.append('track %d lasted %d bars, its target %d' % (t['track'], bars, target))
    if n['style'] == t['style']:
        problems.append('track %d kept %s' % (n['track'], t['style']))
if len(tracks) < 2:
    problems.append('only %d track' % len(tracks))
for problem in problems:
    print('NEON-FLOW: ' + problem)

print('NEON-FLOW: seconds=%.0f quietest_window=%.1fdB gaps=%d sections=%d stages=%s tempos=%s tracks=%s' %
      (frames / rate, quietest, gaps, len(rows), stages, tempos, lengths))
for dip in dips:
    print('NEON-FLOW: dip ' + dip)
ok = gaps == 0 and not dips and not problems
print('NEON-FLOW: ' + ('PASS' if ok else 'FAIL'))
sys.exit(0 if ok else 1)
