#!/usr/bin/env python3
"""Generate the level 7 (Croquet with the Queen) tables for alice_bank6.asm.
Usage: gen_level7.py sprites.inc out.txt
Then:  splice.py alice_bank6.asm out.txt

Writes these sections:
  constants  screen geometry, positions and colours shared with the kernel
  sprites    the Queen of Hearts, her flamingo (upside down), Alice (from
             level 1; also carrying her flamingo, and swinging it), the
             walking flamingo, the hedgehog walking and curled up, the
             mask, and the pointer tables
  pages      the tables the kernel reads by line, at $DE00 and $DF00 so
             that no read crosses a page (only from the lowest Y read:
             the bytes below are free for the bank's code)

Screen lines (Y = 192 - line, as the kernel counts):
  19-55    the hedge (background) with its hearts (playfield)
  56-191   the grass; the stake (PF0, reflected: x 148-155) from line
           STAKE_TOP down to the ball's line, BALL_LINE; two wickets (PF2,
           reflected: x 52-67 and 92-107) above that line, and two more
           between them (x 72-87), higher and lower
  R_LINE   in the Queen's shot, P1 is moved from her flamingo (above) to
           her hedgehog (below); the playfield is the same from 2 lines
           above it to 1 below
Every sprite is read through the same mask, MASK_H rows high, and padded
to that height with zeros. P1 has one colour."""
import sys, re

def Y(line): return 192 - line

HEDGE_TOP, HEDGE_END = 19, 55        # hedge lines
GRASS_TOP = 56
STAKE_TOP = 100
BALL_LINE = 132                       # the ball's bottom row on the wickets' line
                                      # (midway between the high and low wickets)
WICKET_TOP = BALL_LINE - 15
WICKET_BAR_LINES = 2
R_LINE = WICKET_TOP - 3               # P1 is moved on this line (the Queen's shot)
G1_END = R_LINE - 2                   # last line of the upper grass loop
S_TOP = R_LINE + 2                    # first line of the wickets loop
MASK_H = 24

QUEEN_X = 12
QUEEN_FOOT = R_LINE - 1               # line of her bottom row
FLAM_X = QUEEN_X + 5                  # her flamingo
BALL_X = QUEEN_X + 10                 # her hedgehog, before it is hit
BALL_START = 127                      # line of its bottom row, then
BALL_STOP_X = 139                     # it rolls no further than this (x 146 is
                                      # its right edge, by the stake at 148)
ALICE_START_X = 8                     # her turn: at the far left, on the
ALICE_START_YB = Y(BALL_LINE)         # wickets' line

# ---- colours ---------------------------------------------------------------
HEDGE = 0xC2
GRASS = 0xC8
HEART = 0x44
RED, BLACK, BROWN = 0x44, 0x00, 0xF2
WICKET = 0x0E
FLAMINGO = 0x4A
HEDGEHOG = 0xF4
PINK = FLAMINGO
SCORE_COLOR = 0x46

# ---- the hedge's hearts ----------------------------------------------------
HEART_ART = ['.#.#.', '#####', '#####', '.###.', '..#..']
HEART_LINES = 2                        # lines per row
# (first line, left column) of each heart in the left half (columns 4-19:
# PF1 and PF2; the right half is its mirror image)
HEARTS = [(24, 5), (24, 13), (40, 9)]
def hedge_cols(line):
    cols = set()
    for top, left in HEARTS:
        r = (line - top) // HEART_LINES
        if 0 <= line - top < len(HEART_ART) * HEART_LINES:
            for c, ch in enumerate(HEART_ART[r]):
                if ch == '#':
                    assert left + c < 20
                    cols.add(left + c)
    return cols
def pf1(cols): return sum(0x80 >> (c - 4) for c in cols if 4 <= c < 12)
def pf2(cols): return sum(1 << (c - 12) for c in cols if 12 <= c < 20)

# ---- the stake and the wickets ---------------------------------------------
FOOT_LINES = 3
def stake_color(line):
    if line < STAKE_TOP or line > BALL_LINE: return 0
    if line < STAKE_TOP + 4 or line > BALL_LINE - FOOT_LINES: return BROWN
    return RED if ((line - (STAKE_TOP + 4)) // 4) % 2 == 0 else BLACK
WICKET_BAR = 0x1E          # columns 13-16: x 52-67 (and 92-107 mirrored: L7_W1_X, L7_W2_X)
WICKET_LEGS = 0x12
# The two more wickets, between those across: columns 18-19 and their
# mirror image (x 72-87), one higher up the ground and one lower
MID_BAR, MID_LEGS = 0xC0, 0x40
WICKET_HIGH = 90                      # their foot lines
WICKET_LOW = 175
WICKET_LINES = BALL_LINE - WICKET_TOP + 1
def wicket_pf2(line):
    for foot, bar, legs in ((BALL_LINE, WICKET_BAR, WICKET_LEGS),
                            (WICKET_HIGH, MID_BAR, MID_LEGS), (WICKET_LOW, MID_BAR, MID_LEGS)):
        top = foot - WICKET_LINES + 1
        if top <= line <= foot:
            return bar if line < top + WICKET_BAR_LINES else legs
    return 0
# (left edge x, foot Y) of each wicket, for the game
WICKETS = [(52, Y(BALL_LINE)), (92, Y(BALL_LINE)), (72, Y(WICKET_HIGH)), (72, Y(WICKET_LOW))]

# ---- sprites (top row first; '#' set) --------------------------------------
QUEEN = [
    ('..#.#.#.', 0x1E),
    ('..#####.', 0x1E),
    ('.######.', 0x02),
    ('.#.####.', 0x3C),
    ('.#..####', 0x3C),
    ('.#.####.', 0x3C),
    ('...###..', 0x3C),
    ('....#...', 0x3C),
    ('..#####.', 0x44),
    ('.#######', 0x44),
    ('.######.', 0x44),
    ('.#####..', 0x0E),
    ('.#####..', 0x44),
    ('.#####..', 0x44),
    ('######..', 0x02),
    ('######..', 0x44),
    ('#######.', 0x44),
    ('#######.', 0x0E),
    ('#######.', 0x44),
    ('########', 0x44),
    ('########', 0x02),
    ('########', 0x44),
    ('########', 0x44),
    ('.##..##.', 0x02),
]
QUEEN_TOP = QUEEN_FOOT - len(QUEEN) + 1

# Her flamingo, upside down: feet up at her hands, its head down by the ball
HELD = {
    'rest': ['..#..#..', '..#..#..', '...##...', '...##...', '..####..', '.######.',
             '.######.', '..####..', '....#...', '....#...', '.....#..', '.....#..',
             '.....#..', '.....##.', '.....###', '......#.'],
    'back': ['..#..#..', '..#..#..', '...##...', '...##...', '..####..', '.######.',
             '.######.', '..####..', '...#....', '..#.....', '..#.....', '.#......',
             '.#......', '##......', '###.....', '.#......'],
    'hit':  ['..#..#..', '..#..#..', '...##...', '...##...', '..####..', '.######.',
             '.######.', '..####..', '....#...', '.....#..', '.....#..', '......#.',
             '......#.', '......##', '.......#', '........'],
}
FLAM_FOOT = R_LINE - 1                # its head's bottom row
BALL = [['..#..#..', '.#.##.#.', '.######.', '########', '########', '########',
         '########', '.######.', '.######.', '..####..'],
        ['.#.#..#.', '..#..#.#', '.######.', '########', '########', '########',
         '########', '.######.', '.######.', '..####..']]
assert BALL_START - len(BALL[0]) + 1 >= R_LINE + 3, "the ball must start below line R + 2"
assert (BALL_STOP_X - 9 + 19) // 15 <= 9, "line R runs too long"

FLAMINGO_WALK = [
    ['.....##.', '.....###', '.....#..', '....#...', '....#...', '....#...', '...#....',
     '.####...', '######..', '.#####..', '..##....', '...#....', '...#....', '...#....',
     '...#....', '...#....', '...#....', '..##....'],
    ['.....##.', '.....###', '.....#..', '....#...', '....#...', '....#...', '...#....',
     '.####...', '######..', '.#####..', '..##....', '...#....', '...#....', '..#.#...',
     '..#.#...', '.#...#..', '.#...#..', '##...##.'],
]
HEDGEHOG_WALK = [
    ['..#.#.#.', '.#.#.#.#', '########', '#######.', '########', '#######.', '######.#',
     '.######.', '.#....#.'],
    ['.#.#.#..', '#.#.#.#.', '########', '#######.', '########', '#######.', '######.#',
     '.######.', '..#..#..'],
]

# Alice, from level 1 (standing, running), and carrying her flamingo under
# her arm (its body pink, its head forward), and swinging it
src = open(sys.argv[1]).read()
m = re.search(r"\.macro SIDE_SPRITES(.*?)\.endmacro", src, re.S)
pairs = [tuple(int(v.strip().replace('$', '0x'), 0) for v in l[5:].split(','))
         for l in m.group(1).splitlines() if l.startswith('.byte')]
lvl1 = [pairs[i * 24:(i + 1) * 24] for i in range(2)]
ALICE = [[(format(g, '08b').replace('0', '.').replace('1', '#'), c) for c, g in f[6:24]]
         for f in lvl1]
def carry(frame, swing=False):
    rows = list(frame)
    rows[6] = ('##..##..', PINK)
    rows[7] = ('#######.', PINK)
    rows[8] = ('.#####.#', PINK)
    if swing:
        rows[7] = ('######..', PINK)
        rows[8] = ('.#####..', PINK)
        rows[14] = (rows[14][0][:6] + '##', PINK)
        rows[15] = (rows[15][0][:7] + '#', PINK)
    return rows
ALICE_FRAMES = ALICE + [carry(ALICE[0]), carry(ALICE[1]), carry(ALICE[1], True)]

def b(row): return int(row.replace('.', '0').replace('#', '1'), 2)

sections = {}
out = []
def label(n): out.append(f"{n}:")
def data(vals, per=12):
    for i in range(0, len(vals), per):
        out.append(".byte " + ",".join(f"${v:02X}" for v in vals[i:i + per]))
def gfx(rows):          # bottom row first, padded to the mask's height
    assert len(rows) <= MASK_H
    return [b(r) for r in reversed(rows)] + [0] * (MASK_H - len(rows))

# ---- constants -------------------------------------------------------------
consts = dict(
    L7_TOP_Y=Y(HEDGE_TOP), L7_GRASS_Y=Y(GRASS_TOP), L7_STAKE_Y=Y(STAKE_TOP),
    L7_G1_END_Y=Y(G1_END + 1),
    L7_S_END_Y=Y(BALL_LINE + 1), L7_R_Y=Y(R_LINE),
    L7_MASK_H=MASK_H, L7_QUEEN_X=QUEEN_X, L7_FLAM_X=FLAM_X, L7_BALL_X=BALL_X,
    L7_BALL_STOP_X=BALL_STOP_X, L7_QUEEN_YB=Y(QUEEN_FOOT), L7_FLAM_YB=Y(FLAM_FOOT),
    L7_BALL_YB=Y(BALL_START), L7_PATH_YB=Y(BALL_LINE), L7_ALICE_START_X=ALICE_START_X,
    L7_ALICE_START_YB=ALICE_START_YB, L7_HEDGE=HEDGE, L7_GRASS=GRASS, L7_HEART=HEART,
    L7_WICKET=WICKET, L7_FLAM_COLOR=FLAMINGO, L7_HOG_COLOR=HEDGEHOG,
    L7_SCORE_COLOR=SCORE_COLOR, L7_R_STAKE=stake_color(R_LINE),
    L7_W1_X=52, L7_W2_X=92, L7_W_YB=Y(BALL_LINE))
HEX = ('_COLOR', 'HEDGE', 'GRASS', 'HEART', 'WICKET', 'STAKE')
out = [f"{k} = ${v:02X}" if k.endswith(HEX) else f"{k} = {v}" for k, v in consts.items()]
sections['constants'] = out

# ---- sprites ---------------------------------------------------------------
out = []
out.append("; Bottom row first, padded to the mask's height (see the kernel)")
p0 = []     # (label, gfx, colours)
p0.append(('queen7', gfx([r for r, _ in QUEEN]), [c for _, c in reversed(QUEEN)]))
names = ['alice7_stand', 'alice7_run', 'alice7_carry', 'alice7_carry_run', 'alice7_swing']
for n, f in zip(names, ALICE_FRAMES):
    p0.append((n, gfx([r for r, _ in f]), [c for _, c in reversed(f)]))
p1 = []
for held in ('rest', 'back', 'hit'):
    p1.append((f"held7_{held}", gfx(HELD[held])))
for i, f in enumerate(FLAMINGO_WALK):
    p1.append((f"flam7_{i}", gfx(f)))
for i, f in enumerate(HEDGEHOG_WALK):
    p1.append((f"hog7_{i}", gfx(f)))
for i, f in enumerate(BALL):
    p1.append((f"ball7_{i}", gfx(f)))

col_label = {}
for n, g, c in p0:
    label(n)
    data(g)
for n, g in p1:
    label(n)
    data(g)
cols = {}
for n, g, c in p0:
    key = tuple(c)
    if key not in cols:
        cols[key] = n + "_col"
        label(cols[key])
        data(c)
    col_label[n] = cols[key]
out.append("; P0 frames (0 Queen, 1 standing, 2 running, 3-4 carrying, 5 swinging)")
out.append("p0_gfx_lo: .byte " + ",".join(f"<{n}" for n, _, _ in p0))
out.append("p0_gfx_hi: .byte " + ",".join(f">{n}" for n, _, _ in p0))
out.append("p0_col_lo: .byte " + ",".join(f"<{col_label[n]}" for n, _, _ in p0))
out.append("p0_col_hi: .byte " + ",".join(f">{col_label[n]}" for n, _, _ in p0))
out.append("; P1 frames (0-2 the Queen's flamingo at rest, back, hitting; 3-4")
out.append("; flamingo; 5-6 hedgehog; 7-8 curled up)")
out.append("p1_gfx_lo: .byte " + ",".join(f"<{n}" for n, _ in p1))
out.append("p1_gfx_hi: .byte " + ",".join(f">{n}" for n, _ in p1))
# The mask: reads go from mask7 - Yb to mask7 - Yb + 173 (Y 0-173, Yb
# up to 128). A hidden sprite is read through mask7 (Yb 0) from graphics
# in its leading zeros, mask7_zeros.
YB_MAX = 128
LEAD = YB_MAX
TRAIL = Y(HEDGE_TOP) + 1 - MASK_H
out.append(f"; {LEAD} zeros, {MASK_H} ones, {TRAIL} zeros")
out.append("mask7_zeros = *")
out.append(f".res {LEAD}, 0")
label("mask7")
out.append(f".res {MASK_H}, $FF")
out.append(f".res {TRAIL}, 0")
out.append("; The wickets: left edge x and foot Y (Alice can't walk into them)")
out.append("wick_x:  .byte " + ",".join(str(x) for x, _ in WICKETS))
out.append("wick_yb: .byte " + ",".join(str(y) for _, y in WICKETS))
out.append("wick_m:  .byte " + ",".join(str(x + 8) for x, _ in WICKETS) + "   ; their middles")
sections['sprites'] = out

# ---- pages -----------------------------------------------------------------
# pf7_a, by Y: PF1 in the hedge, PF0 in the upper grass, PF2 on the wickets'
# lines. pf7_b: PF2 in the hedge, COLUPF (the stake) in the grass.
A = [0] * 256
B = [0] * 256
for line in range(HEDGE_TOP, HEDGE_END + 1):
    cols = hedge_cols(line)
    A[Y(line)] = pf1(cols)
    B[Y(line)] = pf2(cols)
assert A[Y(HEDGE_END)] == 0 and B[Y(HEDGE_END)] == 0, "the hedge's last line must be clear"
for line in range(GRASS_TOP, STAKE_TOP):      # PF2: the high wicket
    A[Y(line)] = wicket_pf2(line)
assert A[Y(STAKE_TOP - 1)] == 0
for line in range(STAKE_TOP, G1_END + 1):
    A[Y(line)] = 0x60                              # x 148-155 (and 8-11)
    B[Y(line)] = stake_color(line)
    assert wicket_pf2(line) == 0
for line in range(G1_END, S_TOP):       # lines that keep the playfield
    assert stake_color(line) == stake_color(G1_END) and wicket_pf2(line) == 0, line
assert STAKE_TOP <= G1_END
for line in range(S_TOP, BALL_LINE + 1):
    A[Y(line)] = wicket_pf2(line)
    B[Y(line)] = stake_color(line)
for line in range(BALL_LINE + 1, 192):          # PF2: the low wicket
    A[Y(line)] = wicket_pf2(line)
out = []
out.append("; Read by line (Y), at fixed pages so that no read crosses one")
LOW = 1                # pf7_a is read down to Y 1; pf7_b only to Y(BALL_LINE)
assert not A[0] and not any(B[:Y(BALL_LINE)])
out.append(f"pf7_a = $DE00                   ; read from pf7_a + {LOW}, pf7_b + {Y(BALL_LINE)}")
out.append(f".res pf7_a + {LOW} - *, $FF")
data(A[LOW:Y(HEDGE_TOP) + 1])
out.append("L7_FILL_A")
out.append(f"pf7_b = $DF00")
out.append(f".res pf7_b + {Y(BALL_LINE)} - *, $FF")
data(B[Y(BALL_LINE):Y(HEDGE_TOP) + 1])
out.append("L7_FILL_B")
out.append(".assert * <= $DFF4, error, \"data runs into the bank switch addresses\"")
sections['pages'] = out

with open(sys.argv[2], 'w') as f:
    for name, lines in sections.items():
        f.write(f"; ---- {name} ----\n")
        f.write("\n".join(lines) + "\n")
