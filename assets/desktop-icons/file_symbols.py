"""CVIF file sheets. The tab is readable without a font at render time."""

# Strokes in a six by ten design cell. Separate pen strokes use spaces.
LETTERS = {
    'A': '0A306A 1555', 'B': '0A004061635505 4567694A0A',
    'C': '611001091A6A', 'D': '0A003061694A0A', 'E': '60000A6A 0555',
    'F': '60000A 0555', 'G': '611001091A5A696535', 'H': '000A 0565 606A',
    'I': '0060 303A 0A6A', 'J': '1060695A1A08', 'L': '000A6A',
    'M': '0A0036606A', 'N': '0A006A60', 'O': '105061695A1A090110',
    'P': '0A005061645505', 'R': '0A005061645505 356A',
    'S': '60100104155566695A0A', 'T': '0060 303A', 'U': '00091A5A6960',
    'V': '003A60', 'W': '000A346A60', 'X': '006A 600A', 'Y': '003560 353A',
    'Z': '00600A6A', '3': '005061645535 5566695A0A',
    '4': '000666 505A',
}

# Suffix, short tab, subject above tab, enamel gradient.
FORMATS = [
    ("txt", "TXT", "lines", "#479EEA", "#14519A"),
    ("md", "MD", "markdown", "#465985", "#202745"),
    ("pdf", "PDF", "lines", "#FF5144", "#B41330"),
    ("doc", "DOC", "lines", "#397BFF", "#2643AB"),
    ("log", "LOG", "lines", "#638193", "#2A4257"),
    ("csv", "CSV", "grid", "#26BD7A", "#006744"),
    ("ccl", "CCL", "code", "#9B69F5", "#5928B2"),
    ("ada", "ADA", "code", "#287BE5", "#123B92"),
    ("py", "PY", "code", "#408BCD", "#17507A"),
    ("sh", "SH", "term", "#348580", "#103841"),
    ("json", "JSON", "code", "#CC8212", "#874012"),
    ("xml", "XML", "code", "#EA6644", "#A63416"),
    ("html", "HTML", "code", "#FF7638", "#C43916"),
    ("css", "CSS", "code", "#339FF5", "#143DA7"),
    ("jpeg", "JPG", "photo", "#EF5A9D", "#AD165B"),
    ("png", "PNG", "photo", "#139DD4", "#075298"),
    ("gif", "GIF", "photo", "#9866DF", "#4E268F"),
    ("svg", "SVG", "path", "#E69B20", "#A74A0D"),
    ("cvif", "CVIF", "path", "#20BAAC", "#00666F"),
    ("audio", "AUD", "audio", "#EE5D87", "#A21555"),
    ("video", "VID", "play", "#9962DD", "#5226AF"),
    ("zip", "ZIP", "zip", "#DD861C", "#9F430E"),
    ("tar", "TAR", "zip", "#A5724B", "#663416"),
    ("bin", "BIN", "term", "#657785", "#283848"),
]


def label(i, word):
    scale = min(1.24, 30 / (10 * len(word) - 4))
    left = 24 - (10 * len(word) - 4) * scale / 2
    for n, letter in enumerate(word):
        for stroke in LETTERS[letter].split():
            points = [(left + (10*n + int(x)) * scale, 29 + int(y, 16))
                      for x, y in zip(stroke[::2], stroke[1::2])]
            i.line(points, "#FFFFFF", min(2.65, 2.85*scale))


def sheet(Icon, name, word, subject, bright, deep):
    i = Icon(("file-" + name) if name else ("sheet-" + ("md" if subject == "markdown" else subject)), ink="#14243C")
    i.poly([(7, 4), (29, 4), (40, 15), (40, 45), (7, 45)],
           "#AEC2DC", "#6F88A5", sil_w=3.4)
    i.poly([(7, 3), (29, 3), (40, 14), (40, 42), (7, 42)],
           "#FFFFFF", "#DBE8F6", sil_w=3)
    i.poly([(28, 4), (39, 15), (28, 15)], "#99ABC3", silhouette=False)
    i.poly([(29, 3.5), (39.5, 14), (29, 14)], "#E0F2FF", "#91B9DD", sil_w=1.6)
    if subject == "lines":
        for y, x in [(9, 23), (14, 23), (19, 33)]:
            i.line([(13, y), (x, y)], deep, 2.65)
    elif subject == "markdown":
        i.line([(12, 20), (12, 9), (17, 16), (22, 9), (22, 20)], deep, 3)
        i.poly([(28, 16), (35, 16), (31.5, 21)], deep, silhouette=False)
    elif subject == "grid":
        for x in [12, 18, 24]:
            for y in [8, 13, 18]:
                i.rrect(x, y, 5, 4, .5, deep if y == 8 else bright, silhouette=False)
    elif subject == "code":
        chevron = [(15, 10), (10.5, 14.5), (15, 19)]
        i.line(chevron, deep, 2.6)
        i.line([(22, 9), (18, 20)], bright, 2.75)
        i.line([(40 - x, y) for x, y in chevron], deep, 2.6)
    elif subject == "term":
        i.line([(12, 9), (18, 14), (12, 19)], deep, 3.3)
        i.line([(22, 19), (32, 19)], deep, 3)
    elif subject == "photo":
        i.circle(15, 10, 3.5, "#FFDB54", "#FF9809", silhouette=False)
        i.poly([(8, 22), (16, 15), (20, 18), (25, 11), (38, 23), (8, 25)],
               "#5FDBB7", "#077A7B", silhouette=False)
    elif subject == "path":
        i.bezier_stroke(12, 19, [dict(kind="Cubic_To", cx1=14, cy1=3,
                          cx2=22, cy2=8, x=31, y=20)], deep, 2.75)
        for x, y in [(12, 19), (19, 10), (31, 20)]:
            i.circle(x, y, 2.4, bright, sil_w=1.5)
    elif subject == "audio":
        i.line([(17, 18), (17, 10), (25, 8), (25, 16)], deep, 3.2)
        for x, y in [(14, 18), (22, 16)]:
            i.circle(x, y, 3.6, bright, deep, silhouette=False)
    elif subject == "play":
        i.poly([(15, 7), (28, 14), (15, 21)], bright, deep, sil_w=1.5)
    elif subject == "zip":
        for n in range(6):
            i.line([(17 + n%2*4, 5+n*2.5), (21 + n%2*4, 5+n*2.5)], deep, 2.25)
        i.rrect(17, 16, 8, 6, 1.5, "#F8FBFC", "#7891AC", sil_w=2)
    if word:
        i.rrect(4, 24, 40, 19, 3, bright, deep, sil_w=3)
        i.line([(7, 25.5), (41, 25.5)], "#FFFFFF", 1, alpha=115)
        label(i, word)
    return i


def file_symbols(Icon):
    # Plain subjects are reusable below any runtime ribbon. Keep named
    # standalone files for static consumers such as the taskbar.
    bases = {}
    for _, _, subject, bright, deep in FORMATS:
        if subject not in bases:
            bases[subject] = sheet(Icon, "", "", subject, bright, deep)
    return [sheet(Icon, *spec) for spec in FORMATS] + [
        sheet(Icon, "generic", "", "", "#FFFFFF", "#FFFFFF"), *bases.values()]
