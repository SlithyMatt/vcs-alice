#!/usr/bin/env python3
"""Generate the level 8 (the trial) and final screen tables for alice_bank7.asm.
Usage: gen_level8.py sprites.inc alice.asm out.txt
Then:  splice.py alice_bank7.asm out.txt

Writes these sections:
  constants  screen geometry, positions and colours shared with the kernels
  arc        Alice's jump (it fills the space before the kernel)
  data       at the end of the bank (L8_DATA), laid out by pack(): the
             tables the court's bands read by line (the tapestries and the
             thrones, the hearts on the tapestries, the King and the Queen
             of Hearts), the suits on the cards, Alice (from level 1), the
             mask she is read through, the tart and the floor; and for the
             final screen, the trees (from level 1's playfield), Alice's
             sister, and "WAKE UP, ALICE" for the 48-pixel text kernel

The court is drawn in bands, and each band counts its own lines down to 1
in Y. A table read by Y in a band is read as "label-1,y" (Y = N..1 gives
label+0..N-1, top line first in the band, so the tables are stored
bottom line first: entry 0 is the band's last line). pack() puts each such
table where those reads stay in one page, and fills the gaps with the
blocks that can go anywhere.

Screen lines (the level):
  0-17     score (left) and timer (right)
  18       the wall starts
  19-41    K1: the tapestries' tops and their hearts (P0, P1), the
           thrones' backs (playfield, reflected)
  42-43    R1: P0 and P1 are moved to the King and the Queen
  44-73    K2: the King (P0) and the Queen (P1) on their thrones
  74-109   K3: the seats, the thrones' legs and the dais, the tapestries'
           ends; the tart (M1) from line 75
  110-111  R2: P0 and P1 are moved to the cards
  112-131  K4: the cards (playfield, not reflected: each can go), the red
           suits (P0, two copies) and the black (P1, two copies)
  132-133  R3: P0 is moved to Alice
  134-177  K5: Alice (P0) and the tart (M1)
  178-191  K6: the floor
"""
import re, sys

sprites_inc, alice_asm, out_fn = sys.argv[1:4]

# ---- geometry --------------------------------------------------------------
K1_TOP, K1_END = 19, 41
K2_TOP, K2_END = 44, 73
K3_TOP, K3_END = 74, 109
K4_TOP, K4_END = 112, 131
K5_TOP, K5_END = 134, 177
K6_TOP, K6_END = 178, 191
def band_y(top, end, line): return end + 1 - line      # Y = N at the top, 1 at the end
N1, N2, N3 = K1_END - K1_TOP + 1, K2_END - K2_TOP + 1, K3_END - K3_TOP + 1
N4, N5, N6 = K4_END - K4_TOP + 1, K5_END - K5_TOP + 1, K6_END - K6_TOP + 1

HEART_X, HEART_X1 = 24, 120         # tapestry hearts (double width)
KING_X, QUEEN_X = 58, 86             # the royals (double width)
CARD_X = [28, 60, 92, 124]           # suits: heart, club (P0, P1), then their copies
CARD_C = [x + 4 for x in CARD_X]     # card middles: 32, 64, 96, 128
ALICE_MIN_X, ALICE_MAX_X, ALICE_START_X = 8, 148, 76
JUMP_H, JUMP_LEN = 27, 38            # her highest jump: her head on K5's top line
TART_X0 = 80                          # thrown from the Queen's hand,
TART_L0 = 80                          # bottom row on this line (rows 75-80)
TART_FLOOR = K5_END                   # and lands on the floor
TART_H = 6

# ---- colours ---------------------------------------------------------------
WALL = 0x06
TAPESTRY = 0x0E
HEART = 0x44
THRONE, GOLD = 0x16, 0x1E         # gold, with bright gold trim
CARD, RED_SUIT, BLACK_SUIT = 0x0E, 0x44, 0x00
TART = 0x36
FLOOR_A, FLOOR_B = 0x02, 0x0C
SCORE_COLOR = 0x46

# ---- the court (left half; the right half is its mirror image) -------------
# 20 columns of 4 pixels: '.' wall, 'T' tapestry, 'R' throne, 'G' throne
# in gold. Each line's throne colour is one colour. On every line the
# playfield colour is switched from the tapestries' to the thrones' between
# x 44 and 56 and back between x 104 and 116, so tapestries stay in
# columns 0-10 and thrones in 14-19.
def court_line(line):
    row = ['.'] * 20
    color = THRONE
    if 20 <= line <= 88:
        for c in range(5, 11): row[c] = 'T'
    if line == 20:
        row[4] = 'T'                      # the rod
    if line in (89, 90):                  # the fringe
        for c in (5, 7, 9): row[c] = 'T'
    # the thrones: rounded backs, the seats and legs, the dais
    if line == 27:
        for c in (15, 16, 17): row[c] = 'R'
        color = GOLD
    elif 28 <= line <= 79:
        for c in range(14, 19): row[c] = 'R'
        if line in (28, 74): color = GOLD
    elif 80 <= line <= 90:
        row[14] = row[18] = 'R'
    elif 91 <= line <= 95:
        for c in range(14, 20): row[c] = 'R'
        color = GOLD if line == 91 else THRONE
    return row, color

def pf_bytes(row):
    for c in range(20):
        if row[c] == 'T': assert c <= 10, row
        if row[c] == 'R': assert c >= 14, row
        if c < 4: assert row[c] == '.'
    pf1 = sum(0x80 >> (c - 4) for c in range(4, 12) if row[c] != '.')
    pf2 = sum(1 << (c - 12) for c in range(12, 20) if row[c] != '.')
    return pf1, pf2

# Hearts on the tapestries (P0 and P1, double width), 2 lines a row
HEART_ART = ['.##..##.', '########', '########', '########', '.######.', '..####..', '...##...']
HEART_TOP = 23

# The King and the Queen (double width), 2 lines a row; P1 (the Queen)
# has the three frames of her throw: at rest, the tart held up, thrown
KING = [
    ('.#.##.#.', 0x1E), ('.######.', 0x1C), ('.######.', 0x3C), ('.######.', 0x3C),
    ('.######.', 0x0E), ('..####..', 0x0E), ('########', 0x44), ('########', 0x46),
    ('########', 0x0E), ('########', 0x44), ('#######.', 0x44), ('#######.', 0x42),
    ('.######.', 0x42), ('.##..##.', 0x42), ('.##..##.', 0x00),
]
QUEEN_REST = [
    ('..#..#..', 0x1E), ('..####..', 0x1E), ('.######.', 0x00), ('.######.', 0x3C),
    ('..####..', 0x3C), ('.######.', 0x0E), ('.######.', 0x44), ('########', 0x44),
    ('########', 0x0E), ('########', 0x44), ('.#######', 0x00), ('.#######', 0x44),
    ('.######.', 0x44), ('.##..##.', 0x44), ('.##..##.', 0x00),
]
def arm(rows, cols_rows):
    r = [list(g) for g, _ in rows]
    for row, col, ch in cols_rows:
        r[row][col] = ch
    return [(''.join(g), c) for g, (_, c) in zip(r, rows)]
# held up: her arm (column 0) raised beside her head; thrown: out low
QUEEN_UP = arm(QUEEN_REST, [(1, 0, '#'), (2, 0, '#'), (3, 0, '#'), (4, 0, '#'), (5, 0, '#'),
                            (7, 0, '.')])
QUEEN_THROW = arm(QUEEN_REST, [(7, 0, '.'), (8, 0, '.'), (9, 0, '#'), (10, 0, '#')])
for q in (QUEEN_REST, QUEEN_UP, QUEEN_THROW):
    assert len(q) * 2 == N2
assert len(KING) * 2 == N2

# ---- the cards --------------------------------------------------------------
SUITS = {
    'heart':   ['........', '.##..##.', '########', '########', '########', '.######.',
                '..####..', '...##...'],
    'club':    ['...##...', '..####..', '..####..', '##.##.##', '########', '##.##.##',
                '...##...', '..####..'],
    'diamond': ['...##...', '..####..', '.######.', '########', '########', '.######.',
                '..####..', '...##...'],
    'spade':   ['...##...', '..####..', '.######.', '########', '########', '##.##.##',
                '...##...', '..####..'],
}
SUIT_TOP = K4_TOP + 2             # first line of the suits (2 lines a row)

# ---- Alice ------------------------------------------------------------------
src = open(sprites_inc).read()
m = re.search(r"\.macro SIDE_SPRITES(.*?)\.endmacro", src, re.S)
pairs = [tuple(int(v.strip().replace('$', '0x'), 0) for v in l[5:].split(','))
         for l in m.group(1).splitlines() if l.startswith('.byte')]
lvl1 = [pairs[i * 24:(i + 1) * 24] for i in range(3)]
ALICE = [lvl1[0][6:24], lvl1[1][6:24], lvl1[2][0:17]]      # standing, running, jumping
MASK_H = 18                          # Alice's height standing

def b(row): return int(row.replace('.', '0').replace('#', '1'), 2)

sections = {}
out = []
def label(n): out.append(f"{n}:")
def data(vals, per=12):
    for i in range(0, len(vals), per):
        out.append(".byte " + ",".join(f"${v:02X}" for v in vals[i:i + per]))
# The data at the end of the bank is laid out by pack(), below: tables read
# by Y (each must stay in its page) and blocks that can go anywhere
GUARDED, FREE, ALIASES = [], [], []
def table(name, vals, lead0=False):
    """A table read as name-1,y (Y = len..1), kept in one page; lead0: with
    a 0 before it, read as well (Y = 0)"""
    GUARDED.append((name, list(vals), lead0))
def block(name, size, lines):
    """size bytes that can go anywhere"""
    FREE.append((name, size, lines))

# ---- constants -------------------------------------------------------------
consts = dict(
    L8_N1=N1, L8_N2=N2, L8_N3=N3, L8_N4=N4, L8_N5=N5, L8_N6=N6,
    L8_HEART_X=HEART_X, L8_HEART_X1=HEART_X1, L8_KING_X=KING_X, L8_QUEEN_X=QUEEN_X,
    L8_CARD0_X=CARD_X[0], L8_CARD1_X=CARD_X[1],
    L8_ALICE_MIN_X=ALICE_MIN_X, L8_ALICE_MAX_X=ALICE_MAX_X, L8_ALICE_START_X=ALICE_START_X,
    L8_JUMP_H=JUMP_H, L8_JUMP_LEN=JUMP_LEN, L8_MASK_H=MASK_H,
    L8_TART_X0=TART_X0, L8_TART_L0=TART_L0, L8_TART_FLOOR=TART_FLOOR, L8_TART_H=TART_H,
    L8_K3_BASE=K3_END + 1, L8_K5_BASE=K5_END + 1, L8_K3_FIRST=K3_TOP + 1,
    L8_K5_TOP=K5_TOP,
    L8_WALL=WALL, L8_TAPESTRY=TAPESTRY, L8_HEART=HEART, L8_THRONE=THRONE,
    L8_CARD=CARD, L8_RED_SUIT=RED_SUIT, L8_BLACK_SUIT=BLACK_SUIT, L8_TART=TART,
    L8_FLOOR_A=FLOOR_A, L8_FLOOR_B=FLOOR_B, L8_SCORE_COLOR=SCORE_COLOR,
)
HEX = ('WALL', 'TAPESTRY', 'HEART', 'THRONE', 'CARD', 'SUIT', 'TART', 'FLOOR_A',
       'FLOOR_B', 'COLOR')
lines = [f"{k} = ${v:02X}" if k.endswith(HEX) else f"{k} = {v}" for k, v in consts.items()]
lines.append("; card middles (x), for taking them")
lines.append("L8_CARD_C0 = %d\nL8_CARD_C1 = %d\nL8_CARD_C2 = %d\nL8_CARD_C3 = %d" % tuple(CARD_C))
sections['constants'] = lines

# ---- court ------------------------------------------------------------------
def band_tables(prefix, top, end, extra=None):
    pf1s, pf2s, cols = [], [], []
    for line in range(end, top - 1, -1):            # bottom line first
        row, color = court_line(line)
        p1, p2 = pf_bytes(row)
        pf1s.append(p1); pf2s.append(p2); cols.append(color)
    table(prefix + "_pf1", pf1s)
    table(prefix + "_pf2", pf2s)
    table(prefix + "_thr", cols)

# The lines R1 keeps the playfield of K1's last line
for line in (K1_END + 1, K1_END + 2):
    assert court_line(line) == court_line(K1_END), line
# R2 and the cards have none
for line in range(K3_END - 1, K4_END + 1):
    row, _ = court_line(line)
    assert row == ['.'] * 20, line

band_tables("k1", K1_TOP, K1_END)
hearts = []
for line in range(K1_END, K1_TOP - 1, -1):
    r = (line - HEART_TOP) // 2
    hearts.append(b(HEART_ART[r]) if 0 <= line - HEART_TOP < 2 * len(HEART_ART) else 0)
assert hearts[0] == 0
table("k1_heart", hearts)

k2 = set()
for line in range(K2_TOP, K2_END + 1):
    row, color = court_line(line)
    k2.add(pf_bytes(row) + (color,))
assert len(k2) == 1, "K2's playfield is the same on every line"
K2_PF1, K2_PF2, K2_THR = k2.pop()
def by_line(rows, pick):
    v = []
    for row in rows:
        v += [pick(row)] * 2
    return list(reversed(v))                       # bottom line first
table("king8_gfx", by_line(KING, lambda r: b(r[0])), lead0=True)
table("king8_col", by_line(KING, lambda r: r[1]))
# The Queen's colours (the same in every frame); her last rows' colour is
# the tart's, which COLUP1 keeps into K3
qcol = by_line(QUEEN_REST, lambda r: r[1])
assert by_line(QUEEN_UP, lambda r: r[1]) == qcol
table("queen8_col", qcol)
for n, q in (('rest', QUEEN_REST), ('up', QUEEN_UP), ('throw', QUEEN_THROW)):
    table(f"queen8_{n}", by_line(q, lambda r: b(r[0])), lead0=True)
block("queen8_lo", 3, ["queen8_lo: .byte <(queen8_rest-1), <(queen8_up-1), <(queen8_throw-1)"])
block("queen8_hi", 3, ["queen8_hi: .byte >(queen8_rest-1), >(queen8_up-1), >(queen8_throw-1)"])

band_tables("k3", K3_TOP, K3_END)

# ---- sprites ----------------------------------------------------------------
out = []
out.append("; The suits on the cards, read through pointers as label-1,y (Y 20-1)")
for n, art in SUITS.items():
    v = [0] * N4
    for i, row in enumerate(art):
        for k in range(2):
            line = SUIT_TOP + 2 * i + k
            v[band_y(K4_TOP, K4_END, line) - 1] = b(row)
    table(f"suit8_{n}", v)
table("suit8_none", [0] * N4)
block("suit8_lo", 4, ["suit8_lo: .byte <(suit8_heart-1), <(suit8_club-1), <(suit8_diamond-1), <(suit8_spade-1)"])
block("suit8_hi", 4, ["suit8_hi: .byte >(suit8_heart-1), >(suit8_club-1), >(suit8_diamond-1), >(suit8_spade-1)"])

# Alice: bottom row first, padded to the mask's height; read through the
# mask, pre-offset by her bottom row (Y 1 when she stands)
def byte_block(name, vals, comment=None):
    global out
    out = [f"; {comment}"] if comment else []
    label(name)
    data(vals)
    block(name, len(vals), out)
for n, f in zip(('stand', 'run', 'jump'), ALICE):
    byte_block(f"alice8_{n}", [g for _, g in reversed(f)] + [0] * (MASK_H - len(f)),
               f"Alice ({n}, from level 1), bottom row first")
assert [c for c, _ in ALICE[0]] == [c for c, _ in ALICE[1]]   # one colour table for both
for n, f in zip(('stand', 'jump'), (ALICE[0], ALICE[2])):
    byte_block(f"alice8_{n}_col", [c for c, _ in reversed(f)] + [0] * (MASK_H - len(f)))
block("alice8_lo", 3, ["alice8_lo: .byte <alice8_stand, <alice8_run, <alice8_jump"])
block("alice8_hi", 3, ["alice8_hi: .byte >alice8_stand, >alice8_run, >alice8_jump"])
block("alice8_col_lo", 3, ["alice8_col_lo: .byte <alice8_stand_col, <alice8_stand_col, <alice8_jump_col"])
block("alice8_col_hi", 3, ["alice8_col_hi: .byte >alice8_stand_col, >alice8_stand_col, >alice8_jump_col"])
# Reads go from mask8 - Yb + 1 to mask8 - Yb + N5 (Yb 1 to JUMP_H + 1);
# Alice is hidden by reading through mask8 - N5 - 1, all in the lead
LEAD = N5 + 1
TRAIL = N5 - MASK_H
# The tart: ENAM1 (bit 1) and NUSIZ1 (bits 4-5, its width; bits 0-2 are
# 7, one quad-width copy of P1, which shows nothing there, as bit 1 has to
# be set) in one byte, bottom row first, with zeros either side for the
# reads of K3 and K5 (those after it are the mask's lead)
# The tart, top row first: (width, offset from its left edge), symmetric:
# the cherry on top, the crust's rim, then its base. M1 is one run of 1,
# 2, 4 or 8 pixels from its left edge, so the narrower rows are moved over
# by HMM1, a line at a time.
TART_ART = [(2, 3), (8, 0), (8, 0), (8, 0), (4, 2), (4, 2)]
assert len(TART_ART) == TART_H
assert all(w + 2 * o == 8 for w, o in TART_ART), "the tart is symmetric"
WIDTH_BITS = {1: 0x00, 2: 0x10, 4: 0x20, 8: 0x30}
TART_ROWS = [WIDTH_BITS[w] | 0x07 for w, o in reversed(TART_ART)]     # bottom first
# HMM1 for the line into each row (from the line above), bottom first,
# from the line below the tart (its left edge back where it was) to its top
offs = [0] + [o for w, o in reversed(TART_ART)] + [0]
HM_ROWS = [((offs[i + 1] - offs[i]) & 0xF) << 4 for i in range(TART_H + 1)]
PAD = N5 + 1
out = []
out.append(f"; The tart (ENAM1 and NUSIZ1), bottom row first, {PAD} zeros either side")
label("tart8_zeros")
out.append(f".res {PAD}, 0")
label("tart8")
data(TART_ROWS)
out.append(f"; The tart's moves (HMM1) into each row, bottom first (from the line")
out.append(f"; below it); {PAD - 1} zeros before them")
out.append(f".res {PAD - 1}, 0")
data(HM_ROWS[:1])
label("hm8")
data(HM_ROWS[1:])
assert LEAD >= PAD
out.append(f"; The mask: {LEAD} zeros, {MASK_H} ones, {TRAIL} zeros")
out.append(f".res {LEAD}, 0")
label("mask8")
out.append(f".res {MASK_H}, $FF")
out.append(f".res {TRAIL}, 0")
block("mask8", PAD + TART_H + PAD + TART_H + LEAD + MASK_H + TRAIL, out)

# The floor: tiles 8 pixels across (PF0, PF1, PF2 reflected), 4 lines deep
fl = []
for line in range(K6_END, K6_TOP - 1, -1):
    fl.append((line - K6_TOP) // 4 % 2)
table("floor8_pf0", [(0x30, 0xC0)[v] for v in fl])
table("floor8_pf1", [(0xCC, 0x33)[v] for v in fl])
table("floor8_pf2", [(0x33, 0xCC)[v] for v in fl])

# Alice's jump: her height (lines) on each frame, a parabola
arc = [round(JUMP_H * 4 * t * (JUMP_LEN - t) / JUMP_LEN ** 2) for t in range(JUMP_LEN)]
assert max(arc) == JUMP_H and arc[0] == 0
assert JUMP_LEN % 2 == 0 and all(arc[t] == arc[JUMP_LEN - t] for t in range(1, JUMP_LEN))
arc = arc[:JUMP_LEN // 2 + 1]        # symmetric: l8_height reads the first half
out = []          # (its own section: it fills the space before the kernel)
assert JUMP_H + 1 + len(ALICE[2]) - 1 == N5, "her head reaches K5's top line"
out.append(f"; Alice's jump: her height on the first {len(arc)} of its {JUMP_LEN} frames")
label("jump8_arc")
data(arc)
sections['arc'] = out

# ---- the final screen ------------------------------------------------------
out = []
asm = open(alice_asm).read()
start = asm.index('lda #$C4 ; dark green')
end = asm.index('lda #$14 ; medium brown')
canopy = []
for n, l0, l1, l2 in re.findall(r'PFLINE (\d+),(\w+),(\$?\w+),(\$?\w+)\s*$', asm[start:end], re.M):
    canopy += [(int(l1.replace('$', '0x'), 0), int(l2.replace('$', '0x'), 0))] * int(n)
start = asm.index('lda #$C8 ; light green\n   sta COLUBK\n   PFLINE 36')
roots = []
for n, l0, l1, l2 in re.findall(r'PFLINE (\d+),(\w+),(\$?\w+),(\$?\w+)\s*$',
                               asm[start:asm.index('sta NUSIZ0', start)], re.M)[1:]:
    roots += [(int(l1.replace('$', '0x'), 0), int(l2.replace('$', '0x'), 0))] * int(n)
CANOPY_N, ROOTS_N = len(canopy), len(roots)
out.append(f"; The trees, from level 1 ({CANOPY_N} lines of leaves, {ROOTS_N} of roots), bottom first")
table("fin_leaf_pf1", [p for p, _ in reversed(canopy)])
table("fin_leaf_pf2", [p for _, p in reversed(canopy)])
table("fin_root_pf1", [p for p, _ in reversed(roots)])
table("fin_root_pf2", [p for _, p in reversed(roots)])

# Alice's sister: (colour, graphics) pairs, top row first, as level 1
# draws its sprites
SISTER = [
    ('...###..', 0xF4), ('..#####.', 0xF4), ('..#####.', 0x3C), ('..####..', 0x3C),
    ('...###..', 0xF4), ('...##...', 0x3C), ('..####..', 0x86), ('.######.', 0x86),
    ('##.####.', 0x86), ('##.####.', 0x86), ('##.####.', 0x0E), ('...####.', 0x86),
    ('..#####.', 0x86), ('..#####.', 0x86), ('..######', 0x86), ('.#######', 0x86),
    ('.#######', 0x86), ('########', 0x86), ('########', 0x84), ('########', 0x84),
    ('########', 0x0E), ('..#..#..', 0x3C), ('..#..#..', 0x3C), ('.##.##..', 0x00),
]
assert len(SISTER) == 24
# (bottom row first, read as label-1,y for Y 24-1, beside Alice's
# standing frame read through her mask)
table("sister8_gfx", [b(g) for g, _ in reversed(SISTER)])
table("sister8_col", [c for _, c in reversed(SISTER)])

# "WAKE UP," and "ALICE": 5 x 7 letters 6 pixels apart, 48 pixels a row,
# 2 lines a row of the letters, sliced into the six 8-pixel columns the
# 48-pixel kernel stores
FONT = {
    'W': ['#...#', '#...#', '#...#', '#.#.#', '#.#.#', '##.##', '#...#'],
    'A': ['.###.', '#...#', '#...#', '#####', '#...#', '#...#', '#...#'],
    'K': ['#...#', '#..#.', '#.#..', '##...', '#.#..', '#..#.', '#...#'],
    'E': ['#####', '#....', '#....', '####.', '#....', '#....', '#####'],
    'U': ['#...#', '#...#', '#...#', '#...#', '#...#', '#...#', '.###.'],
    'P': ['####.', '#...#', '#...#', '####.', '#....', '#....', '#....'],
    ',': ['.....', '.....', '.....', '.....', '.##..', '..#..', '.#...'],
    'L': ['#....', '#....', '#....', '#....', '#....', '#....', '#####'],
    'I': ['.###.', '..#..', '..#..', '..#..', '..#..', '..#..', '.###.'],
    'C': ['.###.', '#...#', '#....', '#....', '#....', '#...#', '.###.'],
    ' ': ['.....'] * 7,
}
def text_rows(text):
    width = 6 * len(text) - 1
    left = (48 - width) // 2
    rows = []
    for r in range(7):
        bits = ['.'] * 48
        for i, ch in enumerate(text):
            for k, p in enumerate(FONT[ch][r]):
                bits[left + 6 * i + k] = p
        rows.append(''.join(bits))
    return rows
TEXT_LINES = 14
for n, text in (('wake', 'WAKE UP,'), ('alice', 'ALICE')):
    rows = text_rows(text)
    for col in range(6):
        v = []
        for r in rows:
            v += [b(r[8 * col:8 * col + 8])] * 2
        if not any(v):                           # a blank column: no table
            ALIASES.append(f"fin_{n}{col} = suit8_none")
            assert TEXT_LINES <= N4
            continue
        table(f"fin_{n}{col}", list(reversed(v)))

# ---- the data: packed into the end of the bank -----------------------------
END = 0xFFF4                       # the bank switch addresses
def fits(addr, vals, lead0):
    n = len(vals)
    return (addr >> 8) == ((addr + n) >> 8) if lead0 else ((addr - 1) >> 8) == ((addr + n - 1) >> 8)
def pack(start):
    """Lay the tables out from start: each table read by Y where it stays in
    its page, the free blocks in the gaps; returns (end, layout)"""
    gs = sorted(GUARDED, key=lambda g: -len(g[1]))
    fs = sorted(FREE, key=lambda f: -f[1])
    addr, layout = start, []
    while gs or fs:
        for g in gs:
            if fits(addr, g[1], g[2]):
                gs.remove(g)
                layout.append(('g', g))
                addr += len(g[1]) + g[2]
                break
        else:
            room = 0x100 - (addr & 0xFF)
            f = next((f for f in fs if f[1] <= room), None) if gs else (fs[0] if fs else None)
            if f:
                fs.remove(f)
                layout.append(('f', f))
                addr += f[1]
            else:
                layout.append(('pad', 1))
                addr += 1
    return addr, layout
# Reads of Alice and her colours run up to N5 bytes past their tables,
# and reading $FFF4-$FFFB switches banks: the tart and mask block, which
# reads never run past, goes last, after everything else
LAST = next(f for f in FREE if f[0] == 'mask8')
FREE.remove(LAST)
assert LAST[1] > N5
total = sum(len(g[1]) + g[2] for g in GUARDED) + sum(f[1] for f in FREE) + LAST[1]
start = END - total
while pack(start)[0] + LAST[1] > END:
    start -= 1
end, layout = pack(start)
layout.append(('f', LAST))
end += LAST[1]
out = [f"; {end - start} bytes from L8_DATA (tables read by Y each stay in their page;",
       f"; {sum(1 for k, _ in layout if k == 'pad')} bytes of padding)",
       ".assert * <= L8_DATA, error, \"bank 7's code runs into its data\"",
       ".res L8_DATA - *, $FF"]
pads = 0
for kind, item in layout:
    if kind == 'pad':
        pads += 1
        continue
    if pads:
        out.append(f".res {pads}, 0")
        pads = 0
    if kind == 'g':
        name, vals, lead0 = item
        if lead0:
            out.append(".byte 0")
        label(name)
        data(vals)
        # (read from name-1 up to name-1+len: the leading 0 is name-1)
        out.append(f".assert >(*-{len(vals)}-1) = >(*-1), error, \"{name} crosses a page\"")
    else:
        out += item[2]
out += ALIASES
sections['data'] = out
sections['constants'] += [f"L8_DATA = ${start:04X}",
                          f"L8_HM_D = {TART_H + PAD}           ; hm8 - tart8",
                          f"L8_K2_PF1 = ${K2_PF1:02X}", f"L8_K2_PF2 = ${K2_PF2:02X}",
                          f"L8_K2_THRONE = ${K2_THR:02X}",
                          f"FIN_CANOPY_N = {CANOPY_N}", f"FIN_ROOTS_N = {ROOTS_N}",
                          f"FIN_TEXT_N = {TEXT_LINES}"]

with open(out_fn, 'w') as f:
    for name, lines in sections.items():
        f.write(f"; ---- {name} ----\n")
        f.write("\n".join(lines) + "\n")
