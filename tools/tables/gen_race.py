#!/usr/bin/env python3
"""Generate the level 3 race tables: Alice (from sprites.inc), seagull, crab,
and the jump arc. Usage: gen_race.py sprites.inc [preview.png] > race.txt

Race sprites are drawn with (ptr),Y where Y counts scanlines down to the
ground, so every table is stored bottom row first, with a zero row at the
bottom and top, and padded with zeros so the pointer can sweep the whole
race band without reading anything else."""
import sys, re, zlib, struct, math

# Race band geometry (must match alice_bank2.asm)
ALICE_Y_REST = 1     # Y of Alice's bottom (zero) row when on the ground
ALICE_Y_MAX_IDX = 63 # highest Y - ALICE_Y index read (Y=64 at rest)
JUMP_HEIGHT = 22
JUMP_LEN = 32
GULL_JUMP_HEIGHT = 18
BAND_TOP_Y = 64

# --- Alice, from level 1 ---------------------------------------------------
src = open(sys.argv[1]).read()
m = re.search(r"\.macro SIDE_SPRITES(.*?)\.endmacro", src, re.S)
pairs = [tuple(int(v.strip().replace('$', '0x'), 0) for v in l[5:].split(','))
         for l in m.group(1).splitlines() if l.startswith('.byte')]
frames = [pairs[i * 24:(i + 1) * 24] for i in range(3)]
alice = [frames[0][6:24], frames[1][6:24], frames[2][0:18]]   # 18 rows each
ALICE_ROWS = 18

# --- Seagull: flying right, single colour per row -------------------------
G = 0x0E   # white
W = 0x08   # grey wing
B = 0x1C   # yellow beak
L = 0x2A   # orange legs
GULL_UP = [
    (".##.....", W),
    (".###....", W),
    ("..###...", W),
    ("..####..", W),
    ("...####.", W),
    ("...####.", W),
    ("....###.", W),
    ("....###.", W),
    (".....##.", G),
    ("....#.##", B),  # eye, beak
    ("##..####", G),
    ("########", G),
    (".#######", G),
    ("..######", G),
    ("..#####.", G),
    ("...###..", 0x0C),
    ("....#.#.", L),
    ("....#.#.", L),
    ("........", L),
    ("........", L),
]
GULL_DOWN = [
    ("........", W),
    ("........", W),
    ("........", W),
    ("........", W),
    ("........", W),
    ("........", W),
    ("........", W),
    ("........", W),
    (".....##.", G),
    ("....#.##", B),
    ("##..####", G),
    ("########", G),
    (".#######", G),
    ("..######", W),
    ("..#####.", W),
    ("..####..", W),
    ("...###..", W),
    ("...##...", W),
    ("....#.#.", L),
    ("....#.#.", L),
]
GULL_ROWS = len(GULL_UP)

# --- Crab: scuttling, two leg frames --------------------------------------
CRAB_A = ["#......#", "##....##", ".######.", "########", ".######.", "#.#..#.#"]
CRAB_B = ["#......#", "##....##", ".######.", "########", ".######.", ".#.##.#."]
CRAB_COLOR = 0x44
CRAB_ROWS = len(CRAB_A)


def b(row):
    return int(row.replace('.', '0').replace('#', '1'), 2)


def gfx_block(rows_top_down):
    """bottom-first bytes with zero rows below and above"""
    return [0] + [b(r) if isinstance(r, str) else r for r in reversed(rows_top_down)] + [0]


out = []
def label(n): out.append(f"{n}:")
def data(vals, per=8):
    for i in range(0, len(vals), per):
        out.append(".byte " + ",".join(f"${v:02X}" for v in vals[i:i + per]))

# Alice gfx: Y - ALICE_Y ranges over [1 - (rest+jump), 63]
a_below = ALICE_Y_REST + JUMP_HEIGHT - 1 + 1
a_frame = ALICE_ROWS + 2
a_above = ALICE_Y_MAX_IDX - (a_frame - 1)
out.append("; Alice (level 1 sprite: standing, running, jumping)")
out.append(f"; each frame: zero row, {ALICE_ROWS} rows bottom first, zero row; zero padded")
data([0] * a_below)
for i, f in enumerate(alice):
    label(f"alice_gfx_{i}")
    data(gfx_block([g for _, g in f]))
    if i == 2:
        out.append("; alice_blank: the padding here and below the seagulls is")
        out.append("; 65 zero bytes, so pointing here hides Alice for the whole band")
        label("alice_blank")
    data([0] * a_above)

# Gull gfx: gull band Y is 64..10, ground zero row at Y=10 at rest
g_frame = GULL_ROWS + 2
g_below = max(GULL_JUMP_HEIGHT + 2, BAND_TOP_Y + 1 - a_above)
g_above = (BAND_TOP_Y - 10) - (g_frame - 1)
out.append("")
out.append("; Seagull (flying right, wings up / wings down)")
data([0] * g_below)
for i, f in enumerate((GULL_UP, GULL_DOWN)):
    label(f"gull_gfx_{i}")
    data(gfx_block([r for r, _ in f]))
    data([0] * g_above)

out.append("")
for i, f in enumerate(alice):
    label(f"alice_col_{i}")
    cols = [c for c, _ in f]
    data([cols[-1]] + list(reversed(cols)) + [cols[0]])
for i, f in enumerate((GULL_UP, GULL_DOWN)):
    label(f"gull_col_{i}")
    cols = [c for _, c in f]
    data([cols[-1]] + list(reversed(cols)) + [cols[0]])

out.append("")
out.append("; Crab (two leg frames); indexed directly by Y - 1, Y = 7..0")
for i, f in enumerate((CRAB_A, CRAB_B)):
    data([0])
    label(f"crab_gfx_{i}")
    data(gfx_block(f))
data([CRAB_COLOR])
label("crab_col")
data([CRAB_COLOR] * (CRAB_ROWS + 2))

out.append("")
out.append(f"; Jump arc: height in scanlines for each frame of a jump ({JUMP_LEN} frames)")
label("jump_arc")
data([round(4 * JUMP_HEIGHT * t * (JUMP_LEN - t) / JUMP_LEN ** 2) for t in range(JUMP_LEN)])
label("gull_arc")
data([round(4 * GULL_JUMP_HEIGHT * t * (JUMP_LEN - t) / JUMP_LEN ** 2) for t in range(JUMP_LEN)])

print("\n".join(out))
print(f"; ALICE_ROWS={ALICE_ROWS} GULL_ROWS={GULL_ROWS} CRAB_ROWS={CRAB_ROWS}", file=sys.stderr)

if len(sys.argv) > 2:
    sy = 6
    def render(rows, colors, pw):
        img = []
        for r, c in zip(rows, colors):
            line = []
            for ch in r:
                v = (60, 60, 60) if ch == '#' else (230, 140, 70)
                line += [v] * int(pw * 1.6 * sy)
            img += [line] * sy
        return img
    asc = lambda g: format(g, '08b').replace('0', '.').replace('1', '#')
    imgs = [render([asc(g) for _, g in f], None or [0] * 18, 1) for f in alice]
    imgs += [render([r for r, _ in f], [0] * GULL_ROWS, 1) for f in (GULL_UP, GULL_DOWN)]
    imgs += [render(f, [0] * CRAB_ROWS, 1) for f in (CRAB_A, CRAB_B)]
    h = max(len(i) for i in imgs)
    rows = []
    for y in range(h):
        row = []
        for img in imgs:
            w = len(img[0]); off = h - len(img)
            row += (img[y - off] if y >= off else [(255, 255, 255)] * w) + [(255, 255, 255)] * 12
        rows.append(row)
    raw = b''.join(b'\x00' + bytes(v for p in r for v in p) for r in rows)
    ch = lambda t, d: struct.pack('>I', len(d)) + t + d + struct.pack('>I', zlib.crc32(t + d))
    open(sys.argv[2], 'wb').write(b'\x89PNG\r\n\x1a\n' + ch(b'IHDR', struct.pack('>IIBBBBB', len(rows[0]), len(rows), 8, 2, 0, 0, 0))
                                  + ch(b'IDAT', zlib.compress(raw)) + ch(b'IEND', b''))
