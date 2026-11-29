#!/usr/bin/env python3
"""Generate level 4 (Caterpillar) tables.
Usage: gen_level4.py sprites.inc [preview.png] > level4.txt  (zone tables go to ./level4_zone.txt)

Y counts scanlines up from the ground: Y = 176 - line.
  Zone (Caterpillar + mushroom cap): lines 60-116, Y 116-60, playfield + mouth/hand (P0 at x 48)
  Alice band: lines 119-175, Y 57-1
Race-style sprites are drawn with (ptr),Y: tables are bottom row first with a
zero row below and above, and zero padding so a pointer can sweep the whole range.
"""
import sys, re, zlib, struct

ZONE_TOP_LINE, ZONE_BOTTOM_LINE = 60, 116
GROUND_LINE = 176
Y = lambda line: GROUND_LINE - line

# ---------------------------------------------------------------- playfield
CAT1, CAT2 = 0x86, 0x84        # caterpillar segments (alternating blue)
CAP, GILLS = 0x44, 0x2C        # red cap, cream underside
# Columns 0-15 of the playfield's left half (4 px each). The game draws an
# 8-pixel black strip down the left edge (an HMOVE on every line), so the
# art starts at column 4 (x 16). The Caterpillar (lines 60-99) is PF1 only,
# columns 4-11; the mushroom (lines 100-116) is PF1 and PF2, columns 4-15,
# and hides the left tree trunk (columns 13-14) behind it.
UPPER_END = 99
ZONE = [  # (16 columns, line count, color)
    (".........##.....", 2, CAT1),   # head
    ("........####....", 8, CAT1),   # face (mouth sprite just right of it)
    (".........##.....", 2, CAT2),   # neck
    ("........###.....", 4, CAT1),   # upright body, in segments
    ("........###.....", 4, CAT2),
    (".......####.....", 2, CAT1),
    (".......#####....", 2, CAT1),   # arm out to the hand on the hookah pipe
    (".......####.....", 4, CAT2),
    ("....##..####....", 2, CAT1),   # tail coiled along the cap
    ("....###.####....", 2, CAT1),
    ("....########....", 4, CAT2),
    ("....########....", 4, CAT1),
    (".....##########.", 2, CAP),
    ("....############", 12, CAP),
    (".....##########.", 3, GILLS),
]
zone_rows = []
for row, n, c in ZONE:
    zone_rows += [(row, c)] * n
assert len(zone_rows) == ZONE_BOTTOM_LINE - ZONE_TOP_LINE + 1, len(zone_rows)
for i, (row, c) in enumerate(zone_rows):
    line = ZONE_TOP_LINE + i
    used = [k for k, ch in enumerate(row) if ch == '#']
    assert min(used) >= 4, line                       # clear of the strip
    assert max(used) <= (11 if line <= UPPER_END else 15), line
    if line > UPPER_END:
        assert row[13] == row[14] == '#', line        # covers the trunk

def pf1(row):  # columns 4-11 -> PF1 bits 7-0
    return sum(1 << (7 - i) for i in range(8) if row[4 + i] == '#')
def pf2(row):  # columns 12-15 -> PF2 bits 0-3
    return sum(1 << i for i in range(4) if row[12 + i] == '#')

# ---------------------------------------------------------------- mouth / hand (P0 at x=48)
LIPS, HAND, PIPE = 0x46, 0x86, 0x22
def mouth_frame(blowing):
    rows = {}
    if blowing:
        rows.update({65: (".##.....", LIPS), 66: ("#..#....", LIPS), 67: ("#..#....", LIPS),
                     68: ("#..#....", LIPS), 69: (".##.....", LIPS)})
    else:
        rows.update({67: ("###.....", LIPS), 68: ("###.....", LIPS)})
    # hand holding the hookah pipe
    rows.update({80: ("..#.....", PIPE), 81: ("..#.....", PIPE), 82: ("###.....", HAND),
                 83: ("####....", HAND), 84: ("###.....", HAND), 85: ("..#.....", PIPE),
                 86: ("..#.....", PIPE), 87: ("..#.....", PIPE)})
    return [rows.get(l, ("........", HAND)) for l in range(ZONE_TOP_LINE, ZONE_BOTTOM_LINE + 1)]

b = lambda r: int(r.replace('.', '0').replace('#', '1'), 2)

# ---------------------------------------------------------------- Alice (level 1)
src = open(sys.argv[1]).read()
m = re.search(r"\.macro SIDE_SPRITES(.*?)\.endmacro", src, re.S)
pairs = [tuple(int(v.strip().replace('$', '0x'), 0) for v in l[5:].split(','))
         for l in m.group(1).splitlines() if l.startswith('.byte')]
frames = [pairs[i * 24:(i + 1) * 24] for i in range(3)]
alice = [frames[0][6:24], frames[1][6:24], frames[2][0:18]]
JUMP_HEIGHT, JUMP_LEN = 34, 40
ALICE_BAND_TOP_Y = Y(119)          # 57

# ---------------------------------------------------------------- smoke shapes
SHAPES = [  # name, color, good?, rows top to bottom
    ("O", 0x0C, True, ["..####..", ".##..##.", "##....##", "##....##",
                       "##....##", "##....##", ".##..##.", "..####.."]),
    ("R", 0x0C, True, ["#####...", "##..##..", "##..##..", "#####...",
                       "####....", "##.##...", "##..##..", "##...##."]),
    ("U", 0x0C, True, ["##....##", "##....##", "##....##", "##....##",
                       "##....##", "##....##", ".##..##.", "..####.."]),
    ("mushroom", 0x0A, True, ["..####..", ".######.", "##.##.##", "########",
                              "...##...", "...##...", "..####..", "........"]),
    ("ghost", 0x0E, False, ["..####..", ".######.", "##.##.##", "##.##.##",
                            "########", "########", "########", "#.#..#.#"]),
    ("crocodile", 0x08, False, ["......##", ".....###", "########", "##.#.###",
                                "#.#.#...", "#.#.#.#.", "########", "........"]),
    ("W", 0x0C, True, ["##....##", "##....##", "##....##", "##.##.##",
                       "##.##.##", "########", ".##..##.", ".##..##."]),
    ("H", 0x0C, True, ["##....##", "##....##", "##....##", "########",
                       "########", "##....##", "##....##", "##....##"]),
]
SMOKE_ROWS = 8
SMOKE_START_SY = Y(70)             # zero row just below the mouth
SMOKE_HIGH_SY = Y(137)             # flight heights (zero row line)
SMOKE_LOW_SY = Y(147)
BOB = 2
sy_min, sy_max = SMOKE_LOW_SY - BOB, SMOKE_START_SY
y_min, y_max = 0, Y(ZONE_TOP_LINE)
s_below = y_max - (-0) and (sy_max - y_min)      # most negative index magnitude
s_above = (y_max - sy_min) - (SMOKE_ROWS + 1)

# ---------------------------------------------------------------- sequence
# 36 launches, 1.75 s apart; good shapes at these launch numbers. The 10th
# good one is launch 26 (about 46.5 s in), and 3 more come before time is up.
GOOD_AT = [1, 3, 6, 8, 11, 14, 16, 19, 22, 26, 29, 31, 33]
# W-H-O-R-U over and over, with a mushroom now and then
W_, H_, O_, R_, U_, M_ = 6, 7, 0, 1, 2, 3
good_types = [W_, H_, O_, M_, R_, U_, W_, H_, M_, O_, R_, U_, W_]
bad_cycle = [4, 5, 4, 4, 5, 5, 4, 5]
heights = "HLLHLHHLHLLHHLHLLHLHHLHLLHHLHLHLLHLH"
seq = []
gi = bi = 0
for k in range(36):
    if k in GOOD_AT:
        t = good_types[gi]; gi += 1
    else:
        t = bad_cycle[bi % len(bad_cycle)]; bi += 1
    seq.append(t | (0x80 if heights[k] == 'H' else 0))

# ---------------------------------------------------------------- output
out = []
def label(n): out.append(f"{n}:")
def data(vals, per=8):
    for i in range(0, len(vals), per):
        out.append(".byte " + ",".join(f"${v:02X}" for v in vals[i:i + per]))
def block(rows):
    return [0] + [b(r) for r in reversed(rows)] + [0]

# Alice: Y - ALICE_Y over [-(JUMP_HEIGHT), 57]
a_below = JUMP_HEIGHT
a_above = ALICE_BAND_TOP_Y - 19
out.append("; Alice (level 1 sprite: standing, running, jumping), bottom row first")
data([0] * a_below)
for i, f in enumerate(alice):
    label(f"l4_alice_gfx_{i}")
    data(block([format(g, '08b').replace('0', '.').replace('1', '#') for _, g in f]))
    if i == 2:
        out.append("; l4_alice_blank: this padding runs into the smoke padding below")
        label("l4_alice_blank")
    data([0] * a_above)
out.append("")
out.append("; Smoke shapes, bottom row first; smoke_blank is all zeros for any Y")
label("smoke_blank")
first_pad = max(s_below, y_max + 1)
data([0] * first_pad)
for i, (name, col, good, rows) in enumerate(SHAPES):
    label(f"smoke_gfx_{i}")
    out[-1] += f"  ; {name}"
    data(block(rows))
    data([0] * (s_below if i < len(SHAPES) - 1 else s_above))
out.append("")
for i, f in enumerate(alice):
    label(f"l4_alice_col_{i}")
    cols = [c for c, _ in f]
    data([cols[-1]] + list(reversed(cols)) + [cols[0]])
label("smoke_colors")
data([c for _, c, _, _ in SHAPES])
label("smoke_good")
data([1 if g else 0 for _, _, g, _ in SHAPES])
label("smoke_lo")
out.append(".byte " + ",".join(f"<smoke_gfx_{i}" for i in range(len(SHAPES))))
label("smoke_hi")
out.append(".byte " + ",".join(f">smoke_gfx_{i}" for i in range(len(SHAPES))))
out.append("")
out.append(f"; Launch sequence: bits 0-2 shape, bit 7 = fly high")
label("smoke_sequence")
data(seq)
out.append("")
label("l4_jump_arc")
data([round(4 * JUMP_HEIGHT * t * (JUMP_LEN - t) / JUMP_LEN ** 2) for t in range(JUMP_LEN)])
print("\n".join(out))

# zone tables: indexed by Y (116..60) -> stored for Y = 60..116 ascending
zo = []
def zlabel(n): zo.append(f"{n}_data:")
zrows_by_y = list(reversed(zone_rows))           # Y 60 (line 116) first
for name, vals in (("zone_col", [c for _, c in zrows_by_y]),
                   ("zone_pf2", [pf2(r) for r, _ in zrows_by_y]),
                   ("zone_pf1", [pf1(r) for r, _ in zrows_by_y])):
    zlabel(name)
    for i in range(0, len(vals), 8):
        zo.append(".byte " + ",".join(f"${v:02X}" for v in vals[i:i + 8]))
for fi, blowing in enumerate((False, True)):
    fr = list(reversed(mouth_frame(blowing)))
    zo.append(f"mouth_gfx_{fi}:")
    for i in range(0, len(fr), 8):
        zo.append(".byte " + ",".join(f"${b(r):02X}" for r, _ in fr[i:i + 8]))
zlabel("mouth_col")
fr = list(reversed(mouth_frame(True)))
cols = [c for _, c in fr]
for i in range(0, len(cols), 8):
    zo.append(".byte " + ",".join(f"${v:02X}" for v in cols[i:i + 8]))
open('level4_zone.txt', 'w').write("\n".join(zo) + "\n")

consts = dict(L4_SMOKE_START_SY=SMOKE_START_SY, L4_SMOKE_HIGH_SY=SMOKE_HIGH_SY,
              L4_SMOKE_LOW_SY=SMOKE_LOW_SY, L4_JUMP_LEN=JUMP_LEN, L4_SEQ_LEN=len(seq))
print("; " + " ".join(f"{k}={v}" for k, v in consts.items()), file=sys.stderr)
print(f"; pads: alice below {a_below} above {a_above}, smoke first {first_pad} below {s_below} above {s_above}",
      file=sys.stderr)

if len(sys.argv) > 2:  # preview of the zone + shapes at 2600 aspect
    sy, sx = 3, 5
    W = 160
    img = []
    mf = mouth_frame(True)
    for i, (row, c) in enumerate(zone_rows):
        line = []
        for px in range(W):
            col = (60, 140, 60)
            if px < 48 and row[px // 4] == '#':
                col = (60, 60, 200) if c in (CAT1, CAT2) else ((200, 40, 40) if c == CAP else (230, 210, 150))
            if 44 <= px < 52 and mf[i][0][px - 44] == '#':
                col = (240, 120, 160) if mf[i][1] == LIPS else (100, 60, 20) if mf[i][1] == PIPE else (60, 60, 220)
            line += [col] * sx
        img += [line] * sy
    for name, col, good, rows in SHAPES:
        pass
    raw = b''.join(b'\x00' + bytes(v for p in r for v in p) for r in img)
    ch = lambda t, d: struct.pack('>I', len(d)) + t + d + struct.pack('>I', zlib.crc32(t + d))
    open(sys.argv[2], 'wb').write(b'\x89PNG\r\n\x1a\n' + ch(b'IHDR', struct.pack('>IIBBBBB', len(img[0]), len(img), 8, 2, 0, 0, 0))
                                  + ch(b'IDAT', zlib.compress(raw)) + ch(b'IEND', b''))
