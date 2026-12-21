"""Reference selectors for Deskbar states. Input charge is in per mille."""

def wifi(connected, bars):
    if not connected:
        return 'wifi-disconnected'
    assert bars in range(5)
    return 'wifi' if bars == 4 else f'wifi-{bars}'

def bluetooth(available, enabled, connected):
    if not available:
        return None
    if not enabled:
        return 'bluetooth-off'
    return 'bluetooth-connected' if connected else 'bluetooth'

def volume(muted, level):
    assert level in range(101)
    if muted:
        return 'volume-muted'
    if not level:
        return 'volume-zero'
    if level <= 33:
        return 'volume-low'
    if level <= 66:
        return 'volume'
    return 'volume-high'

def battery(charge, low, mains, size):
    """Return (left template, right template, first column of right template)."""
    if charge is None:
        suffix = '-ac' if mains else '-low' if low else ''
        name = 'battery-unknown' + suffix
        return name, name, 0
    assert 0 <= charge <= 1000
    suffix = ('-low' if low else '') + ('-ac' if mains else '')
    full = 'battery-100' + suffix if suffix else 'battery'
    empty = 'battery-000' + suffix
    if charge in (0, 1000):
        return full, empty, 0 if not charge else size
    # Energised span on the 48-unit master is x=8.625 to 35.375.
    # Work in eighth units using the selected raster size, including HiDPI.
    first = 69 * size // 384
    end = (283 * size + 383) // 384
    fill = (charge * (end-first) + 999) // 1000
    return full, empty, first + min(end-first-1, fill)
