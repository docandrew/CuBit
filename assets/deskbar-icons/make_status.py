"""Build native Deskbar artwork using the CuBit checkout's icon authoring API."""
from pathlib import Path
import argparse
import math
import sys

def network(level):
    """Two curved bands, with the dot and the outer span encoding four steps."""
    assert -1 <= level <= 4
    name = 'wifi' if level == 4 else 'wifi-disconnected' if level < 0 else f'wifi-{level}'
    icon = art.Icon(name)

    def arc(radius, offset, extent):
        return [(24 + radius * math.sin(math.radians(extent * k / 7)),
                 36.875 + offset - radius * math.cos(math.radians(extent * k / 7)))
                for k in range(-7, 8)]

    for radius, threshold in [(26.5, 4), (13.625, 2)]:
        if level < threshold:
            icon.line(arc(radius, .5, 38), '#C4D0DE', 4.125, silhouette=True, sil_w=6.75,
                      end_color='#798DA6', grad_dir='v')
        span = 38 if level >= threshold else 19 if threshold == 4 and level == 3 else 0
        if span:
            icon.line(arc(radius, 1.375, span), '#104491', 6, silhouette=True, sil_w=8.75)
            icon.line(arc(radius, 0, span), '#4EEDFF', 6, silhouette=True, sil_w=8.75,
                      end_color='#107AFA', grad_dir='v')
            icon.line(arc(radius, -1.5, span), '#D2FCFF', 1, alpha=190)
    if level > 0:
        icon.circle(24, 36.625, 4.5, '#46EEFF', '#1363E7', 'v', sil_w=2.75)
        icon.circle(22.875, 35, 1.25, '#E3FFFF', alpha=210, silhouette=False)
    else:
        icon.circle(24, 36.625, 4, '#BCCAD4', '#738399', 'v', sil_w=2.75)
    if level < 0:
        icon.line([(9, 9), (39, 39)], art.INK, 8)
        icon.line([(9, 9), (39, 39)], '#FF705C', 5, end_color='#ED1237', grad_dir='v')
    return icon


def bluetooth(state='on'):
    """Enamel badge with a white Bluetooth symbol."""
    assert state in ('on', 'off', 'connected')
    icon = art.Icon('bluetooth' if state == 'on' else 'bluetooth-' + state)
    off = state == 'off'
    top, bottom = ('#A9B8C8', '#4E6071') if off else ('#24B9FF', '#1044D8')
    edge = '#364556' if off else '#092A83'
    icon.rrect(9, 6, 30, 37.5, 15, edge, sil_w=3)
    icon.rrect(9, 4.5, 30, 37.5, 15, top, bottom, 'v', sil_w=3)
    icon.line([(13, 13.375), (14.75, 10.75), (17.625, 8.5), (21, 7.25), (24, 6.875)],
              '#D6FAFF', 1.125, alpha=175)
    rune = [(16.75, 16.25), (31.625, 30), (23.375, 36.5), (23.375, 10.5),
            (31.625, 17), (16.75, 30.75)]
    icon.line([(x, y + 1) for x,y in rune], edge, 3.375, alpha=180)
    icon.line(rune, '#FFFFFF', 3.375)
    if state == 'connected':
        for x in (5.875, 42.125):
            icon.circle(x, 23.625, 2.625, '#74FFEB', '#00CACE', 'v', sil_w=2.25)
    if off:
        icon.line([(9, 9), (39, 39)], art.INK, 7.75)
        icon.line([(9, 9), (39, 39)], '#FF705C', 5, end_color='#ED1237', grad_dir='v')
    return icon


def sound(level):
    if level == 'muted':
        return art.volume_muted()
    if level == 'medium':
        return art.volume()
    icon = art.volume()
    icon.name = 'volume-' + level
    assert [c[0] for c in icon.cvif[-2:]] == ['Shape_Polyline'] * 2
    if level == 'low':
        icon.cvif.pop()
    else:
        del icon.cvif[-2:]
        if level == 'high':
            for r in (10.25, 15.5, 20.75):
                arc = [(21.625 + r*math.cos(math.radians(a)), 24 + r*math.sin(math.radians(a)))
                       for a in range(-39, 40, 6)]
                icon.line(arc, '#61F0FF', 3.375, silhouette=True, sil_w=5.25,
                          end_color='#1379FF', grad_dir='v')
        else:
            assert level == 'zero'
    return icon

def battery(percent, low=False, mains=False):
    icon = art.battery()
    if percent == 100 and not low and not mains:
        return icon
    suffix = 'unknown' if percent is None else f'{percent:03d}'
    icon.name = 'battery-' + suffix + ('-low' if low else '') + ('-ac' if mains else '')
    assert len(icon.cvif) == 14
    del icon.cvif[5:]
    if percent is not None:
        colors = (('#FF955B','#E01132','#FFE681','#FF6736','#FFE8C1') if low else
                  ('#75FF9C','#00964F','#C8FF9E','#5BFF87','#E5FFCE'))
        for k, x in enumerate((8.625, 18, 27.375)):
            w = min(8, max(0, 24*percent/100 - 8*k))
            if not w:
                continue
            w = max(w, 1.5)
            icon.rrect(x, 15.25, w, 16.25, min(w/2, 1), *colors[:2], 'v', silhouette=False)
            icon.rrect(x, 16, w, 6.5, min(w/2, .875), *colors[2:4], 'v', alpha=150, silhouette=False)
            if w > 2.5:
                icon.line([(x+1.25,16.5), (x+w-1.25,16.5)], colors[4], .875)
    if percent is None:
        shift = 5 if low or mains else 0
        mark = [(17.75,20.25),(18.5,18.625),(20.5,17.625),(24,17.625),
                (26,19.25),(26,21.5),(22,24),(22,25)]
        icon.line([(x-shift,y) for x,y in mark], '#F5FAFF', 2.875)
        icon.circle(22-shift,29,1.625,'#F5FAFF',silhouette=False)
    if mains:
        edge = [(26,9.5),(15.375,25.25),(22.125,25.25),(18.75,38),
                (30.75,21),(23.875,21)]
        if percent is None:
            edge = [(x+10,y) for x,y in edge]
        icon.line(edge + [edge[0]],'#162336',3.125)
        icon.poly(edge,'#FFF8A1','#FFAB0D',silhouette=False)
    elif low:
        icon.circle(33,29,11.125,art.INK,sil_w=.5)
        icon.circle(33,29,9.75,'#FF6552','#DC0A26','v',silhouette=False)
        icon.line([(33,23.25),(33,29.25)],'#FFFFFF',3.625)
        icon.circle(33,34.375,1.875,'#FFFFFF',silhouette=False)
    return icon

def build(out):
    out.mkdir(parents=True,exist_ok=True)
    icons = [network(n) for n in range(-1,5)]
    icons += [bluetooth(s) for s in ('on', 'off', 'connected')]
    icons += [sound(n) for n in ('muted','zero','low','medium','high')]
    icons += [battery(n, low, mains) for n in range(0,101,5)
              for low in (False, True) for mains in (False, True)]
    icons += [battery(None, False, mains) for mains in (False,True)]
    icons.append(battery(None, True, False))
    entries = []
    core = []
    for i in icons:
        blob = cvif.encode_single_icon(art.icon_to_cvif_commands(i), ink=i.ink, tintable=False)
        (out/(i.name+'.cvif')).write_bytes(blob)
        record, tint = cvif.extract_icon_record_from_single_file(blob)
        entries.append((i.name, record, 0, tint))
        # Continuous battery fill only requires the empty and full endpoints.
        if not i.name.startswith('battery-') or i.name.split('-')[1] in ('000','100','unknown'):
            core.append(entries[-1])
    (out.parent/'status-states.cvif').write_bytes(cvif.build_pack(entries))
    (out.parent/'status-core.cvif').write_bytes(cvif.build_pack(core))
    print(len(icons),'status icons including',len(core),'runtime templates')

if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('checkout', type=Path)
    parser.add_argument('output', type=Path)
    args = parser.parse_args()
    sys.path.insert(0,str(args.checkout.resolve()/'assets/desktop-icons'))
    import make as art
    import cvif
    build(args.output.resolve())
