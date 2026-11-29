#!/usr/bin/env python3
"""Generate the level 6 (Mad Tea Party) tables for alice_bank5.asm.
Usage: gen_level6.py out.txt [seed]
Then:  splice.py alice_bank5.asm out.txt

Writes these sections:
  constants  screen geometry, positions and the playfield of the two
             lines between bands, shared with the kernel
  sprites    the Hatter, the March Hare, the Dormouse, Alice from behind
             and the thrown objects, with their pointer tables
  pages      the tables the kernel reads by line, at fixed addresses
             ($BC00-$BEFF) so that no read crosses a page, then the
             Hatter's throws and the flight tables; pointer tables and the
             hit test's masks fill the gaps
and prints a report on the throws: how many come in the 60 seconds, and
their speeds.

Screen lines (Y = 176 - line, as the kernel counts):
  19-47   band A: the woods, the Hatter (P1) and the far end of the table
  48      P1 is moved to the Dormouse (x 45; the Hare is its copy at 109)
  49-76   band B: the Dormouse and the Hare (P1, two copies)
  77-129  band C: the table
  130-131 Alice (P0 + P1) is positioned
  132-191 band D: Alice, 2 lines per row, over the near end of the table
The thrown object is P0 in bands A-C."""
import sys, os, random, math

seed = int(sys.argv[2]) if len(sys.argv) > 2 else 6

def Y(line): return 176 - line

TOP_Y = Y(19)               # 157
AB_Y = Y(48)                # 128
B_TOP_Y, B_BOT_Y = Y(49), Y(76)      # 127, 100
C_BOT_Y = Y(129)            # 47
D_LINE = 132                # first line of band D
D_ROWS = 30

HAT_X = 76
DORM_X = 45                 # RESP1 on cycle 36 of line 48
HARE_X = DORM_X + 64
HAND_X = 86                 # centre of a thrown object as it leaves the hand
HAND_Y = Y(29)              # centre line of the object as it leaves
END_Y = Y(123)              # centre line when it reaches Alice
ALICE_MIN_X, ALICE_MAX_X = 24, 104   # left edge of her 32 pixels
TARGET_MIN, TARGET_MAX = 40, 124   # so |dx| <= 46 (see l6_judge)

# ---- colours ---------------------------------------------------------------
WOODS = 0xC2
CROWN = 0xC0
TRUNK = 0xF0
CLOTH = 0x82
DRAPE = 0x80
LEGS = 0xF8

# ---- the table and the woods ---------------------------------------------
T_FAR, HW_FAR = 38, 20      # far edge: line, half width in pixels
T_NEAR, HW_NEAR = 164, 60   # near edge of the top
DRAPE_END = 172             # the cloth hangs down to here, then the legs
LEG_COLS = (5,)             # playfield column of the near legs

def table_cols(line):
    """(columns 0-19 of the left half that are cloth, COLUPF or None)"""
    if line < T_FAR:
        return set(), None
    if line < T_NEAR:
        hw = HW_FAR + (HW_NEAR - HW_FAR) * (line - T_FAR) / (T_NEAR - T_FAR)
        return set(range(20 - round(hw / 4), 20)), CLOTH
    if line < DRAPE_END:
        return set(range(20 - HW_NEAR // 4, 20)), DRAPE
    return set(LEG_COLS), LEGS

rnd = random.Random(seed)
# The woods above the table: (centre column, top line, column radius) of
# each tree's crown. The crowns are of different heights but all end on
# CROWN_END, where the trunks start; the trunks run down to the table's far
# edge.
CROWNS = [(1, 21, 2.2), (6, 24, 2.6), (11, 19, 2.3), (16, 23, 2.5)]
CROWN_END = 31
def woods_cols(line):
    """(columns of the trees, COLUPF) above the table"""
    if line > CROWN_END:
        return {round(cx) for cx, _, _ in CROWNS}, TRUNK
    cols = set()
    for cx, top, rx in CROWNS:
        ry = (CROWN_END - top) / 2 + 0.5
        cy = top + ry - 0.5
        for c in range(20):
            if ((c - cx) / rx) ** 2 + ((line - cy) / ry) ** 2 <= 1.0:
                cols.add(c)
    return cols, CROWN

def pf_bytes(cols):
    pf0 = sum(1 << (4 + c) for c in cols if c < 4)
    pf1 = sum(1 << (7 - (c - 4)) for c in cols if 4 <= c < 12)
    pf2 = sum(1 << (c - 12) for c in cols if 12 <= c)
    return pf0, pf1, pf2

def line_pf(line):
    cols, col = table_cols(line)
    if col is None:
        cols, col = woods_cols(line)
    return pf_bytes(cols) + (col,)

# ---- sprites: text art, top row first --------------------------------------
# The Hatter: 8 pixels wide, one line per row, band A lines 19-47
HAT_ROWS = {  # line: (colour, rest, arm raised, arm thrown); the arm is col 7
    21: (0x66, ".#####..", ".#####..", ".#####.."),
    22: (0x66, "..###...", "..###...", "..###..."),
    23: (0x66, "..###...", "..###...", "..###..."),
    24: (0x66, "..###...", "..###...", "..###..."),
    25: (0x66, "..###...", "..###...", "..###..."),
    26: (0x0E, "..####..", "..####..", "..####.."),   # hat band and the 10/6 card
    27: (0x66, "#######.", "#######.", "#######."),   # brim
    28: (0x34, ".#####..", ".#####.#", ".#####.."),   # hair
    29: (0x3C, ".#.#.#..", ".#.#.###", ".#.#.#.."),   # eyes (gaps); the raised hand
    30: (0x3C, ".#####..", ".######.", ".#####.."),
    31: (0x3C, ".##.##..", ".##.##.#", ".##.##.."),   # the grin
    32: (0x3C, "..###...", "..###..#", "..###.##"),   # chin; the thrown hand
    33: (0x1E, ".##.##..", ".##.##.#", ".##.###."),   # bow tie
    34: (0x44, "#######.", "#######.", "#######."),   # coat
    35: (0x44, "########", "#######.", "#######."),
    36: (0x44, "#######.", "#######.", "#######."),
    37: (0x44, "#######.", "#######.", "#######."),
}
HAT_BLINK = {29: ".#####"}              # eyes closed: columns 0-5 of the row

# The March Hare (right, facing the Hatter or Alice) and the Dormouse (left,
# awake or asleep on the table): band B lines 49-76, one line per row. The
# bottom line must stay blank (P1 is not cleared after band B).
HARE_COL = {}
HARE = {'alice': {}, 'hatter': {}}   # frame 0, 1 (HARE_LOOK)
for line, col, a, b in [
    (50, 0xF6, "...#.#..", "..#..#.."),   # ears
    (51, 0xF6, "...#.#..", "..#..#.."),
    (52, 0xF6, "..#.#...", "..#..#.."),
    (53, 0xF6, "..#.#...", "..#..#.."),
    (54, 0xF6, "..#.#...", "..#..#.."),
    (55, 0xF6, "..#.#...", "..#..#.."),
    (56, 0xF6, "..###...", "..####.."),
    (57, 0xF6, ".#####..", ".######."),   # head
    (58, 0xF6, "#.####..", ".#.##.#."),   # eyes
    (59, 0xF6, "######..", ".######."),
    (60, 0xF6, "#####...", "..####.."),   # muzzle
    (61, 0xF6, ".###....", "..#..#.."),
    (62, 0x0E, "..###...", "..####.."),   # collar
    (63, 0x1C, "..##....", "...##..."),   # bow tie
    (64, 0x94, ".#####..", ".######."),   # jacket
    (65, 0x94, "######..", "########"),
    (66, 0x94, "######..", "########"),
    (67, 0x94, "######..", "########"),
    (68, 0xF6, "##.###..", "#.####.#"),   # paws on the table
    (69, 0x94, ".#####..", ".######."),
    (70, 0x94, ".#####..", ".######."),
    (71, 0x94, ".#####..", ".######."),
    (72, 0x94, ".#####..", ".######."),
    (73, 0x94, "..###...", "..####.."),
]:
    HARE_COL[line] = col
    HARE['hatter'][line] = a
    HARE['alice'][line] = b

DORM_COL = {}
DORM = {'awake': {}, 'asleep': {}}
for line, col, a, b in [
    (57, 0x24, "..##....", "........"),   # ear
    (58, 0x24, ".####...", "........"),
    (59, 0x24, ".####...", "........"),
    (60, 0x24, "..#####.", "........"),   # head
    (61, 0x24, "..##.###", "........"),   # eye
    (62, 0x24, "..######", "........"),   # nose
    (63, 0x24, "...####.", "........"),
    (64, 0x24, "..####..", ".##....."),   # asleep: ear down,
    (65, 0x24, ".######.", "..######"),   #   head on the table,
    (66, 0x24, "########", ".#######"),   #   eyes shut
    (67, 0x24, "#######.", "#######."),   # body, paws on the table
    (68, 0x24, "#######.", "#######."),
    (69, 0x24, ".######.", ".######."),
    (70, 0x24, ".#####..", ".#####.."),
    (71, 0x24, "##.##...", "##.##..."),   # tail and feet
    (72, 0x24, "#.......", "#......."),
]:
    DORM_COL[line] = col
    DORM['awake'][line] = a
    DORM['asleep'][line] = b
DORM_COLOR = DORM_COL[min(DORM_COL)]
assert set(DORM_COL.values()) == {DORM_COLOR}, "the kernel gives the Dormouse one colour"

# Alice from behind: 16 columns of 2 pixels (P0 left, P1 right), 2 lines
# per row, band D (lines 132-191). Her hands are up by her shoulders.
ALICE_COL = []
ALICE_STAND = []
ALICE_STEP = []
for col, a, b in [
    (0x1C, "......####......", None),   # hair
    (0x00, ".....######.....", None),   # hairband
    (0x1C, ".....######.....", None),
    (0x1C, ".....######.....", None),
    (0x1C, ".....######.....", None),
    (0x1C, ".....######.....", None),   # cut straight across
    (0x3C, ".##....##....##.", None),   # hands and neck
    (0x96, ".##.########.##.", None),   # sleeves and shoulders
    (0x96, ".##.########.##.", None),
    (0x96, ".##..######..##.", None),
    (0x96, "..##.######.##..", None),   # elbows
    (0x96, "...##########...", None),
    (0x0E, ".....######.....", None),   # apron strings
    (0x0E, "....###..###....", None),   # the bow
    (0x96, ".....######.....", None),   # skirt
    (0x96, "....########....", None),
    (0x96, "....########....", None),
    (0x96, "...##########...", None),
    (0x96, "...##########...", None),
    (0x96, "..############..", None),
    (0x96, "..############..", None),
    (0x0E, "..############..", None),   # petticoat
    (0x0E, "......#..#......", "......#..#......"),   # stockings
    (0x0E, "......#..#......", "......#..#......"),
    (0x0E, "......#..#......", "......#..#......"),
    (0x0E, "......#..#......", "......#...#....."),
    (0x0E, "......#..#......", "......#...#....."),
    (0x0E, "......#..#......", ".....##...#....."),
    (0x00, ".....##..##.....", ".....##...##...."),   # shoes
    (0x00, "................", "................"),
]:
    ALICE_COL.append(col)
    ALICE_STAND.append(a)
    ALICE_STEP.append(b or a)
assert len(ALICE_STAND) == D_ROWS
def mirror(rows): return [r[::-1] for r in rows]
ALICE_FRAMES = [ALICE_STAND, ALICE_STEP, mirror(ALICE_STEP)]
# Standing is symmetric and the two steps mirror each other, so with P1
# reflected the left halves do for both players: frame f's right half is
# the left half of frame ALICE_RIGHT[f], reflected
assert ALICE_STAND == mirror(ALICE_STAND)
ALICE_RIGHT = [0, 2, 1]
for f, fr in enumerate(ALICE_FRAMES):
    assert [r[8:] for r in fr] == [r[:8][::-1] for r in ALICE_FRAMES[ALICE_RIGHT[f]]]

# The thrown things: teapot, teacup, cake and the pocket watch, each small
# (far), medium and large (near; drawn double width). 12 rows at most.
OBJ_COLORS = [0x9E, 0x0E, 0x4C, 0x1E]
OBJECTS = [
    [  # teapot
        ["..#.....", ".###....", "#####...", ".###...."],
        ["...#....", "..###...", "........", "#.###.#.", ".#####.#", "..####.#",
         "..#####.", "...###.."],
        ["...#....", "..###...", ".#####..", "........", "..###...", "#.####.#",
         "#######.", ".######.", "..#####.", "..####..", "...##..."],
    ],
    [  # teacup
        ["####....", ".##.....", "####...."],
        ["######..", "#####.#.", ".####.#.", "..###...", "#######."],
        ["######..", "######..", "######.#", "######.#", ".####.#.", ".####...",
         "..###...", "........", "#######.", ".#####.."],
    ],
    [  # cake
        ["..#.....", "####....", "####...."],
        ["...#....", "...#....", ".######.", "#.#.#.##", "########", "........",
         "########"],
        ["...#....", "...#....", "..###...", ".#####..", "#######.", "#.#.#.#.",
         "#######.", "#######.", "........", "#######.", "#######."],
    ],
    [  # pocket watch
        [".#......", "###.....", "#.#.....", "###....."],
        ["...#....", "..###...", ".#...#..", "#..#..#.", "#..##.#.", ".#...#..",
         "..###..."],
        ["...#....", "..###...", ".#####..", "##.#.##.", "#..#..#.", "#..##.#.",
         "#.....#.", "##...##.", ".#####..", "..###..."],
    ],
]
SLOT = 12
SIZE_HALF_X = (2, 4, 8)     # centre to left edge (small ones are 5 wide)
SIZE_NUSIZ = (0, 0, 5)
SIZE_HALF_Y = (2, 3, 6)     # centre line to the bottom row
SIZE_M_Y, SIZE_L_Y = 118, 84   # centre Y at or below which it is medium / large
for o in OBJECTS:
    for s in o:
        assert len(s) <= SLOT
# Its pixels at the end of its flight (large, double width) for the hit
# test: from its centre to its left edge, and its width
def large_reach(t):
    cols = [c for r in OBJECTS[t][2] for c, ch in enumerate(r) if ch == '#']
    left = SIZE_HALF_X[2] - 2 * min(cols)
    return left, 2 * (max(cols) - min(cols) + 1)

def bits(row): return int(row.replace('.', '0').replace('#', '1'), 2)

# ---- flight -----------------------------------------------------------------
# t = 0-63 (and 64 = arrived); the object comes towards Alice at a steady
# speed, so on screen it starts slowly and speeds up
RATIO = 2.0
def prog(u): return (RATIO / (RATIO - (RATIO - 1) * u) - 1) / (RATIO - 1)
FLY_Y = [round(HAND_Y - (HAND_Y - END_Y) * prog(t / 64)) for t in range(64)]
FLY_P = [round(256 * prog(t / 64)) for t in range(64)]
assert max(FLY_P) < 256

# The Hatter's throws: teapots and teacups at Alice (a little off), cakes
# to one side, so she has to run for them
THROWS = []
N_THROWS = 60
def pause_for(n): return 32 - (n >> 2)     # as l6_throw works it out
t = 0
bag = []    # teacups come twice as often as teapots: each 3 of them, 2 cups
while len(THROWS) < N_THROWS:
    n = len(THROWS)
    if n == 0 or (n > 1 and rnd.random() < 0.3):
        kind = 2
    else:
        if not bag:
            bag = [0, 1, 1]
            rnd.shuffle(bag)
            if n == 1:          # the first one of them is a teapot
                bag.sort()
        kind = bag.pop(0)
    if kind == 2:
        aim = rnd.choice((-1, 1)) * rnd.randint(22, 40)
    else:
        aim = rnd.randint(-8, 8)
    frac = min(1.0, t / 3000)
    speed = 6 + round(3 * frac + rnd.uniform(-0.4, 0.4))
    pause = pause_for(n)
    THROWS.append((kind, aim, speed, pause))
    t += math.ceil(256 / speed) + pause
THROWS_LOOP = len(THROWS) - 12
assert pause_for(N_THROWS - 1) > 0

# The hit test carries the path on down past the end of the flight, 2 lines
# (one of Alice's rows) a step: 5 + STEP_FRAC/256 pixels for each pixel of
# dx. It takes PATH_STEPS steps to reach the middle of her top row.
FLIGHT_LINES = (176 - END_Y) - (176 - HAND_Y)
step = 2 * 256 / FLIGHT_LINES
assert int(step) == 5
STEP_FRAC = round((step - 5) * 256)
assert 46 * 5 + 46 * STEP_FRAC // 256 < 256
PATH_STEPS = round((D_LINE + 0.5 - (176 - END_Y)) / 2)
PATH_START = D_ROWS - 1 + PATH_STEPS - 1

# ---- output -------------------------------------------------------------------
sections = {}
def section(name):
    sections[name] = []
    return sections[name]
def data(out, vals, per=8):
    for i in range(0, len(vals), per):
        out.append(".byte " + ",".join(f"${v & 0xFF:02X}" for v in vals[i:i + per]))

# constants
out = section('constants')
ab = line_pf(48)
cd = line_pf(129)
assert line_pf(130)[:3] == cd[:3] and line_pf(131)[:3] == cd[:3], "lines 130-131 keep line 129's playfield"
assert ab[0] == 0 and line_pf(47)[0] == 0 and line_pf(47)[3] == CLOTH
for k, v in [('L6_TOP_Y', TOP_Y), ('L6_AB_Y', AB_Y), ('L6_B_END_Y', B_BOT_Y - 1),
             ('L6_C_END_Y', C_BOT_Y - 1), ('L6_D_ROWS', D_ROWS),
             ('L6_HAT_X', HAT_X), ('L6_DORM_X', DORM_X),
             ('L6_HAND_X', HAND_X), ('L6_HAND_Y', HAND_Y), ('L6_END_Y', END_Y),
             ('L6_HARE_TURN_Y', B_BOT_Y - SIZE_HALF_Y[1]),
             ('L6_ALICE_MIN_X', ALICE_MIN_X), ('L6_ALICE_MAX_X', ALICE_MAX_X),
             ('L6_TARGET_MIN', TARGET_MIN), ('L6_TARGET_MAX', TARGET_MAX),
             ('L6_SIZE_M_Y', SIZE_M_Y), ('L6_SIZE_L_Y', SIZE_L_Y),
             ('L6_WOODS', WOODS), ('L6_AB_PF1', ab[1]), ('L6_AB_PF2', ab[2]),
             ('L6_THROWS', len(THROWS)), ('L6_THROWS_LOOP', THROWS_LOOP),
             ('L6_DORM_COLOR', DORM_COLOR), ('L6_STEP_FRAC', STEP_FRAC), ('L6_PATH_START', PATH_START)]:
    out.append(f"{k} = ${v:02X}" if k.endswith(('PF1', 'PF2', 'WOODS')) else f"{k} = {v}")

# sprites
out = section('sprites')
# The band frames are packed so that one's blank rows double as the next's
blocks = []
hat_labels = []
for arm in range(3):
    for blink in range(2):
        name = f"hat_gfx_{arm * 2 + blink}"
        hat_labels.append(name)
        rows = []
        for line in range(47, 18, -1):
            if line in HAT_ROWS:
                r = HAT_ROWS[line][1 + arm]
                if blink and line in HAT_BLINK:
                    r = HAT_BLINK[line] + r[6:]
                rows.append(bits(r))
            else:
                rows.append(0)
        blocks.append((name, rows))
for frames in (HARE, DORM):   # P1 keeps band B's last line into band C
    assert all(76 not in f for f in frames.values())
for who, frames in (('dorm', DORM), ('hare', HARE)):
    for i, key in enumerate(frames):
        blocks.append((f"{who}_gfx_{i}", [bits(frames[key].get(line, '........')) for line in range(76, 48, -1)]))
order = ['dorm_gfx_0', 'dorm_gfx_1'] + hat_labels + ['hare_gfx_0', 'hare_gfx_1']
blocks = dict(blocks)
out.append("; The Dormouse (awake, asleep) and the March Hare (looking at Alice, at")
out.append("; the Hatter), band B, bottom (line 76) first; the Hatter (arm at rest,")
out.append("; raised, thrown; eyes open, shut), band A, bottom (line 47) first.")
out.append("; Each frame's blank rows overlap the next one's.")
stream, at = [], {}
for name in order:
    b = blocks[name]
    k = max(k for k in range(len(b) + 1) if k <= len(stream) and stream[len(stream) - k:] == b[:k])
    at[name] = len(stream) - k
    stream += b[k:]
starts = sorted((v, n) for n, v in at.items())
for i, (pos, name) in enumerate(starts):
    end = starts[i + 1][0] if i + 1 < len(starts) else len(stream)
    out.append(f"{name}:")
    data(out, stream[pos:end])
out.append(f"; The thrown things in {SLOT}-row slots, bottom row first: teapot,")
out.append("; teacup, cake, watch; each small, medium, large")
obj_labels = []
for ti, o in enumerate(OBJECTS):
    for si, rows in enumerate(o):
        name = f"obj_gfx_{ti * 3 + si}"
        obj_labels.append(name)
        out.append(f"{name}:")
        data(out, [bits(r) for r in reversed(rows)] + [0] * (SLOT - len(rows)))
out.append("; Alice: standing, stepping (twice); left halves (P1 shows them")
out.append("; reflected for her right half), bottom row first. Line 131 reads their top")
out.append("; rows on fixed cycles, so none of them may cross a page.")
for i, fr in enumerate(ALICE_FRAMES):
    out.append(f"alice6_{i}:")
    data(out, [bits(r[:8]) for r in reversed(fr)])
for i in range(3):
    out.append(f".assert >alice6_{i} = >(alice6_{i} + {D_ROWS - 1}), error, \"alice6_{i} must not cross a page\"")
out.append("")
def ptrs(labels, off=None):
    o = f" - {off}" if off is not None else ""
    return [f"<({l}{o})" for l in labels], [f">({l}{o})" for l in labels]
POINTERS = [   # placed in the gaps of the page tables, below
    ('hat_ptr', ptrs(hat_labels, AB_Y + 1)),
    ('hare_ptr', ptrs(['hare_gfx_0', 'hare_gfx_1'], B_BOT_Y)),
    ('dorm_ptr', ptrs(['dorm_gfx_0', 'dorm_gfx_1'], B_BOT_Y)),
    ('alice6_l', ptrs([f'alice6_{i}' for i in range(3)])),
    ('alice6_r', ptrs([f'alice6_{ALICE_RIGHT[i]}' for i in range(3)])),
    ('obj_gfx', ptrs(obj_labels)),
]
out.append("obj_color: .byte " + ",".join(f"${c:02X}" for c in OBJ_COLORS))
assert all(large_reach(t)[0] - large_reach(t)[1] + 1 + ALICE_MIN_X >= 0 for t in range(3))
out.append("size_half_x: .byte " + ",".join(str(v) for v in SIZE_HALF_X))
out.append("size_half_y: .byte " + ",".join(str(v) for v in SIZE_HALF_Y))
out.append("size_nusiz: .byte " + ",".join(str(v) for v in SIZE_NUSIZ))

# pages: everything the kernel reads by line, so that no read crosses a page
out = section('pages')
lines_ac = range(19, 130)
pf = {l: line_pf(l) for l in range(19, 192)}
mem = {}
def place(page, label, base_off, values, comment):
    """values[i] at page + base_off + first + i; label = page + base_off"""
    for i, v in values:
        a = page * 256 + base_off + i
        assert 0 <= base_off + i < 256, (label, i)
        assert a not in mem, (label, hex(a))
        mem[a] = (v, label if i == values[0][0] else None, comment)
    return f"{label} = ${page * 256 + base_off:04X}"
labels = []
# $BC: the object's mask, 1s on its slot's rows. The kernel reads it at
# (Y - bottom row) for Y from 157 down to 46, and the bottom row is 47-145.
# With nothing in the air it is read where it is all zeros.
MASK_BELOW, MASK_ABOVE = 100, 112
assert MASK_BELOW >= 145 - 46 and MASK_ABOVE >= 157 - 47 - SLOT + 1
NONE_AT = MASK_BELOW + SLOT
assert MASK_BELOW + SLOT + MASK_ABOVE >= NONE_AT + 157 - 46 + 1
for i in range(MASK_BELOW + SLOT + MASK_ABOVE):
    mem[0xBC00 + i] = (0xFF if MASK_BELOW <= i < MASK_BELOW + SLOT else 0, None, None)
labels.append("mask6 = $BC00                 ; zeros first: Alice hidden")
labels.append(f"mask6_mid = mask6 + {MASK_BELOW}")
labels.append(f"mask6_none = mask6 + {NONE_AT} - 46")
# $BD: PF1 by Y (bands A-C), band A PF0 and COLUPF, the Hatter's colours, band D PF1
labels.append(place(0xBD, 'pf6_pf1', 0, [(Y(l), pf[l][1]) for l in lines_ac], 'pf1'))
labels.append(place(0xBD, 'pf6_pf0', 29, [(Y(l), pf[l][0]) for l in range(19, 48)], 'pf0'))
labels.append(place(0xBD, 'pf6_col', 58, [(Y(l), pf[l][3]) for l in range(19, 48)], 'colupf'))
labels.append(place(0xBD, 'hat_col', 87,
                    [(Y(l), HAT_ROWS[l][0] if l in HAT_ROWS else 0) for l in range(19, 48)], 'hatter'))
def drow(r): return D_LINE + 2 * (D_ROWS - 1 - r)
labels.append(place(0xBD, 'd6_pf1', 0, [(r, pf[drow(r)][1]) for r in range(D_ROWS)], 'band D pf1'))
# $BE: PF2 by Y, the Hare's and Dormouse's colours, band D PF2 and COLUPF
labels.append(place(0xBE, 'pf6_pf2', 0, [(Y(l), pf[l][2]) for l in lines_ac], 'pf2'))
labels.append(place(0xBE, 'hare_col', 58, [(Y(l), HARE_COL.get(l, 0)) for l in range(49, 77)], 'hare'))
labels.append(place(0xBE, 'd6_pf2', 0, [(r, pf[drow(r)][2]) for r in range(D_ROWS)], 'band D pf2'))
labels.append(place(0xBE, 'd6_col', 186, [(r, pf[drow(r)][3]) for r in range(D_ROWS)], 'band D colupf'))
# The gaps: pointer tables, the object colours and the hit test's masks
SHR = [0xFF >> c for c in range(9)]            # columns c-7 of the left half
SHL = [(0xFF << j) & 0xFF for j in range(9)]   # bits j-7 (the right half's columns 8+j up)
P = dict(POINTERS)
def table(page, off, label, vals):
    labels.append(place(page, label, off, list(enumerate(vals)), label))
    return off + len(vals)
MASK_END = MASK_BELOW + SLOT + MASK_ABOVE
assert MASK_END == 224
o = table(0xBC, MASK_END, 'shr6', SHR[:8])         # only 0-7 are read
o = table(0xBC, o, 'obj_gfx_lo', P['obj_gfx'][0])
table(0xBC, o, 'obj_gfx_hi', P['obj_gfx'][1])
o = table(0xBD, 30, 'hat_ptr_lo', P['hat_ptr'][0])
o = table(0xBD, o, 'hat_ptr_hi', P['hat_ptr'][1])
o = table(0xBD, o, 'hare_ptr_lo', P['hare_ptr'][0])
table(0xBD, o, 'hare_ptr_hi', P['hare_ptr'][1])
table(0xBD, 245, 'shl6', SHL)
o = table(0xBE, 30, 'alice6_l_lo', P['alice6_l'][0])
o = table(0xBE, o, 'alice6_l_hi', P['alice6_l'][1])
o = table(0xBE, o, 'alice6_r_lo', P['alice6_r'][0])
o = table(0xBE, o, 'alice6_r_hi', P['alice6_r'][1])
o = table(0xBE, o, 'dorm_ptr_lo', P['dorm_ptr'][0])
table(0xBE, o, 'dorm_ptr_hi', P['dorm_ptr'][1])
for l in range(19, 192):
    assert pf[l][0] == 0 or l < T_FAR, l
out.append("; Read by line, at fixed addresses (generated)")
out += labels
out.append(".res $BC00 - *, $FF")
addr = 0xBC00
end = max(mem) + 1
while addr < end:
    if addr in mem:
        run = []
        while addr in mem and len(run) < 8:
            run.append(mem[addr][0]); addr += 1
        out.append(".byte " + ",".join(v if isinstance(v, str) else f"${v:02X}" for v in run))
    else:
        n = 0
        while addr + n < end and addr + n not in mem:
            n += 1
        out.append(f".res {n}, $FF")
        addr += n
out.append(f".assert * = ${end:04X}, error, \"page tables misplaced\"")
out.append(f"; The Hatter's throws ({len(THROWS)}, then from {THROWS_LOOP} again):")
out.append("; kind = type (0 teapot, 1 teacup, 2 cake) + 4 * speed (quarter steps")
out.append("; a frame); aim from Alice's centre. The wait after each is worked out")
out.append("; from its number.")
out.append("throw_kind:")
data(out, [k + 4 * sp for k, a, sp, p in THROWS])
out.append("throw_aim:")
data(out, [a for k, a, sp, p in THROWS])
out.append("; The large teapot, teacup, cake for the hit test: its centre's x less")
out.append("; this is its right edge's distance from Alice's left edge; its width - 1")
out.append("obj_b: .byte " + ",".join(f"${(large_reach(t)[0] - large_reach(t)[1] + 1) & 0xFF:02X}" for t in range(3)))
out.append("obj_wm1: .byte " + ",".join(str(large_reach(t)[1] - 1) for t in range(3)))
out.append("; Flight: centre Y and progress (/256) for t = 0-63")
out.append("fly_y:")
data(out, FLY_Y)
out.append("fly_p:")
data(out, FLY_P)
out.append("alice6_col:")
data(out, list(reversed(ALICE_COL)))
out.append(".assert * <= $BFF4, error, \"throw tables run into the bank switch addresses\"")

# flight and throws

with open(sys.argv[1], 'w') as f:
    for name, lines in sections.items():
        f.write(f"; ---- {name} ----\n")
        f.write("\n".join(lines) + "\n")

# report
t = 0
n = 0
seen = []
while t < 3600:
    i = n if n < len(THROWS) else THROWS_LOOP + (n - len(THROWS)) % (len(THROWS) - THROWS_LOOP)
    k, a, s, p = THROWS[i]
    t += math.ceil(256 / s) + p
    seen.append(THROWS[i])
    n += 1
print(f"{n} throws in 60 s ({sum(1 for th in seen if th[0] == 2)} cakes); "
      f"flights {math.ceil(256 / seen[0][2])}-{math.ceil(256 / max(th[2] for th in seen))} frames",
      file=sys.stderr)

