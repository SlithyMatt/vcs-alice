#!/usr/bin/env python3
"""Generate the level 5 (Cheshire Cat) tables for alice_bank4.asm.
Usage: gen_level5.py sprites.inc out.txt [seed]
Then:  splice.py alice_bank4.asm out.txt

Writes the sprite block (Alice and the Cat, zero padded for the band), the
forest playfield tables and the Cat's flight path as named sections, and
prints a report from a simple model of Alice chasing the Cat: the dips in
the first 30 seconds, how long each stays in reach, and when the model
makes its 10th touch.

The path is a closed Catmull-Rom spline through random waypoints (seeded,
so it is repeatable), alternating high (H) and low (L) points. These
environment variables override the defaults it was tuned with:
  PATTERN  H/L waypoint sequence        LOW_N, HIGH_N  16-frame samples per waypoint
  LOW_Y    range of the dips' Y         MAX_DX   horizontal reach between waypoints
  SPEED    time scale (>1 = faster)"""
import sys, re, math, random, os

BAND_TOP_Y = 157        # Y of line 19; the band ends at Y 1 (line 175)
CAT_MIN_Y = 22          # cat's bottom (blank) row: above standing Alice
CAT_MAX_Y = 128
CAT_MAX_X = 144         # 16 pixels wide
ALICE_MAX_X = 152
REACH_Y = 54            # the cat re-arms (turns blue) at or above this
GRAY_MIN = 8
SEG_FRAMES = 16
TIME = 30 * 60
JUMP_ARC = [0, 3, 6, 9, 12, 15, 17, 20, 22, 24, 26, 27, 29, 30, 31, 32, 33, 33, 34, 34,
            34, 34, 34, 33, 33, 32, 31, 30, 29, 27, 26, 24, 22, 20, 17, 15, 12, 9, 6, 3]
JUMP_MAX = max(JUMP_ARC)

# --- Alice, from level 1 ---------------------------------------------------
src = open(sys.argv[1]).read()
m = re.search(r"\.macro SIDE_SPRITES(.*?)\.endmacro", src, re.S)
pairs = [tuple(int(v.strip().replace('$', '0x'), 0) for v in l[5:].split(','))
         for l in m.group(1).splitlines() if l.startswith('.byte')]
frames = [pairs[i * 24:(i + 1) * 24] for i in range(3)]
alice = [frames[0][6:24], frames[1][6:24], frames[2][0:18]]   # 18 rows each, top first

# --- The Cheshire Cat: top first, one colour per line ---------------------
# L / D = light / dark stripe of the fur, W = the grin
CAT_OPEN = [
    ("#......#", 'L'), ("#......#", 'L'),          # ears
    ("##....##", 'L'), ("##....##", 'L'),
    ("###..###", 'L'), ("###..###", 'L'),
    ("########", 'D'), ("########", 'D'),          # stripe
    ("########", 'L'), ("########", 'L'),
    ("#..##..#", 'L'), ("#..##..#", 'L'),          # eyes
    ("#..##..#", 'L'), ("#..##..#", 'L'),
    ("########", 'D'), ("########", 'D'),          # cheeks
    ("#......#", 'W'), ("##....##", 'W'),          # the grin
    ("########", 'W'),
    ("##.##.##", 'W'), (".#.##.#.", 'W'),
    (".######.", 'J'), (".######.", 'J'),          # lower jaw
    ("..####..", 'J'),
]
CAT_CLOSED = list(CAT_OPEN)
CAT_CLOSED[10:14] = [("########", 'L'), ("########", 'L'), ("#..##..#", 'L'), ("########", 'L')]
CAT_ROWS = len(CAT_OPEN)
BLUE = {'L': 0x88, 'D': 0x84, 'W': 0x0E, 'J': 0x84}
GRAY = {'L': 0x08, 'D': 0x04, 'W': 0x0E, 'J': 0x04}
# fading into the woods after the win: a third and two thirds of the way
# from gray to the forest's dark green
FADE1 = {'L': 0xC6, 'D': 0xC4, 'W': 0xCA, 'J': 0xC4}
FADE2 = {'L': 0xC2, 'D': 0xC2, 'W': 0xC4, 'J': 0xC2}

def b(row): return int(row.replace('.', '0').replace('#', '1'), 2)

out = []
def label(n): out.append(f"{n}:")
def data(vals, per=8):
    for i in range(0, len(vals), per):
        out.append(".byte " + ",".join(f"${v:02X}" for v in vals[i:i + per]))
def zeros(n, why=None):
    if why: out.append(f"; {n} zero bytes: {why}")
    data([0] * n)

def block(rows):   # bottom first, blank row below and above
    return [0] + [r for r in reversed(rows)] + [0]

# Alice: index Y - jump height, Y 0-157, height 0-34
a_frame = len(alice[0]) + 2
a_below = JUMP_MAX
a_above = BAND_TOP_Y - (a_frame - 1)
# cat: index Y - cat Y, cat Y 22-128
c_frame = CAT_ROWS + 2
c_below = CAT_MAX_Y
c_above = BAND_TOP_Y - CAT_MIN_Y - (c_frame - 1)
blank_len = BAND_TOP_Y + 1

out.append("; Alice (level 1 sprite: standing, running, jumping) and the Cheshire")
out.append("; Cat (eyes open, blinking), bottom row first, zero padded so the band")
out.append("; can read them at any Y")
zeros(a_below)
for i, f in enumerate(alice):
    label(f"l5_alice_gfx_{i}")
    data(block([g for _, g in f]))
    if i < 2:
        zeros(a_above)
label("l5_alice_blank")
zeros(max(blank_len, c_below), "Alice hidden; also the padding below the cat")
for i, f in enumerate((CAT_OPEN, CAT_CLOSED)):
    label(f"cat_gfx_{i}")
    data(block([b(r) for r, _ in f]))
    zeros(c_below if i == 0 else c_above)

out.append("")
for i, f in enumerate(alice):
    label(f"l5_alice_col_{i}")
    cols = [c for c, _ in f]
    data([cols[-1]] + list(reversed(cols)) + [cols[0]])
for name, pal in (("cat_blue", BLUE), ("cat_gray", GRAY), ("cat_fade1", FADE1), ("cat_fade2", FADE2)):
    label(name)
    cols = [pal[k] for _, k in CAT_OPEN]
    data([cols[-1]] + list(reversed(cols)) + [cols[0]])
sprite_block = out
out = []

# --- Forest: PF1 and PF2 by Y (the playfield repeats on the right half) ---
# Columns 0-19 of each half are 4 pixels wide: 0-3 PF0, 4-11 PF1, 12-19 PF2
PF0_TRUNK = 1                       # col 1, the whole height (PF0 is constant)
TRUNKS = [(6, 7), (13, 13), (17, 18)]
# Crowns: (centre column, centre depth in lines below the band top,
# column radius, line radius); depth 0 is Y 157 (line 19)
CROWNS = [(2.5, 10, 3.0, 13), (9, 22, 2.6, 12), (13.5, 6, 2.8, 14)]
BRANCHES = [  # (column, depth from, depth to): bare twigs below the crowns
    (4, 22, 25), (5, 26, 29), (7, 24, 30),
    (11, 35, 38), (12, 37, 40), (14, 33, 36),
    (16, 19, 22), (17, 23, 25), (11, 19, 21),
]
def forest_cols(yy):
    """set of columns (4-19) drawn at Y yy"""
    cols = set()
    for t in TRUNKS:
        cols.update(range(t[0], t[1] + 1))
    depth = BAND_TOP_Y - yy          # 0 at the top
    rnd = random.Random(yy * 7 + 3)
    for c in range(4, 20):
        i = c - 4
        for cx, cy, rx, ry in CROWNS:
            d = ((i - cx) / rx) ** 2 + ((depth - cy) / ry) ** 2
            # solid inside, ragged leafy edge
            if d < 0.55 or (d < 1.0 and rnd.random() < 1.15 - d):
                cols.add(c)
    for c, d0, d1 in BRANCHES:
        if d0 <= depth <= d1:
            cols.add(c)
    if yy <= 3:                      # roots
        for t in TRUNKS:
            cols.update(c for c in (t[0] - 1, t[1] + 1) if 4 <= c <= 19)
    return cols

pf1 = [0] * (BAND_TOP_Y + 1)
pf2 = [0] * (BAND_TOP_Y + 1)
for yy in range(1, BAND_TOP_Y + 1):
    cs = forest_cols(yy)
    pf1[yy] = sum(1 << (7 - (c - 4)) for c in cs if 4 <= c <= 11)
    pf2[yy] = sum(1 << (c - 12) for c in cs if 12 <= c <= 19)
pf0_value = 1 << (4 + PF0_TRUNK)

# --- The cat's path -------------------------------------------------------
seed = int(sys.argv[3]) if len(sys.argv) > 3 else 22
rnd = random.Random(seed)
# Waypoints: (x, y, samples to the next waypoint). Lows are dips Alice can
# reach by jumping; highs float about the trees.
pattern = os.environ.get('PATTERN', "HLHHLHLHHLHHLHLHHLHHLHLHHLHHLHLHHLHHLHLHHL")
LOW_N = tuple(int(v) for v in os.environ.get('LOW_N', '3').split(','))
HIGH_N = tuple(int(v) for v in os.environ.get('HIGH_N', '3,4').split(','))
LOW_Y = tuple(int(v) for v in os.environ.get('LOW_Y', '26,34').split(','))
MAX_DX = int(os.environ.get('MAX_DX', 50))   # horizontal reach between waypoints
wps = []
px = 70
for k in pattern:
    lo, hi = max(0, px - MAX_DX), min(CAT_MAX_X, px + MAX_DX)
    x = rnd.randint(lo, hi)
    if k == 'L':
        x = max(4, min(CAT_MAX_X - 4, x))
        y = rnd.randint(*LOW_Y)
        n = rnd.choice(LOW_N)
    else:
        y = rnd.randint(70, CAT_MAX_Y)
        n = rnd.choice(HIGH_N)
    wps.append((x, y, n))
    px = x

def catmull(p0, p1, p2, p3, t):
    return 0.5 * ((2 * p1) + (-p0 + p2) * t + (2 * p0 - 5 * p1 + 4 * p2 - p3) * t * t
                  + (-p0 + 3 * p1 - 3 * p2 + p3) * t ** 3)

# SPEED > 1 runs the same curve faster: the loop is resampled into fewer
# 16-frame segments
SPEED = float(os.environ.get('SPEED', '1.1'))
W = len(wps)
starts = [0]
for w in wps:
    starts.append(starts[-1] + w[2])
T = starts[-1]
M = round(T / SPEED)
samples = []
for j in range(M):
    t_all = j * T / M
    i = max(k for k in range(W) if starts[k] <= t_all)
    p0, p1, p2, p3 = (wps[(i + j2 - 1) % W] for j2 in range(4))
    t = (t_all - starts[i]) / p1[2]
    x = catmull(p0[0], p1[0], p2[0], p3[0], t)
    y = catmull(p0[1], p1[1], p2[1], p3[1], t)
    samples.append((max(0, min(CAT_MAX_X, round(x))), max(CAT_MIN_Y, min(CAT_MAX_Y, round(y)))))
N = len(samples)
assert N <= 255
dx = [samples[(i + 1) % N][0] - samples[i][0] for i in range(N)]
dy = [samples[(i + 1) % N][1] - samples[i][1] for i in range(N)]
assert max(map(abs, dx + dy)) * 16 < 32768

def v16(d):
    v = (d * 256 // SEG_FRAMES) & 0xFFFF
    return v & 0xFF, v >> 8

consts = [f"L5_CAT_START_X = {samples[0][0]}",
          f"L5_CAT_START_Y = {samples[0][1]}",
          f"L5_CAT_SEGS = {N}",
          f"L5_FOREST_PF0 = ${pf0_value:02X}"]

path = []
path.append(f"; The cat's flight: {N} segments of {SEG_FRAMES} frames, a closed loop")
path.append(f"; ({N * SEG_FRAMES / 60:.1f} s). Each segment moves x and y by whole pixels, so the")
path.append("; 8.8 velocities below add up exactly.")
for name, d in (("cat_vx", dx), ("cat_vy", dy)):
    for part in (0, 1):
        path.append(f"{name}_{'lo' if part == 0 else 'hi'}:")
        vals = [v16(v)[part] for v in d]
        for i in range(0, N, 8):
            path.append(".byte " + ",".join(f"${v:02X}" for v in vals[i:i + 8]))

forest = {}
for name, t in (("forest_pf1", pf1), ("forest_pf2", pf2)):
    lines = ["; forest_pf1 / forest_pf2: PF1 and PF2 for Y 0-157 (0 unused)"] if name == "forest_pf1" else []
    lines.append(f"{name}:")
    for i in range(0, len(t), 8):
        lines.append(".byte " + ",".join(f"${v:02X}" for v in t[i:i + 8]))
    forest[name] = lines

with open(sys.argv[2], 'w') as f:
    for name, lines in (("constants", consts), ("path", path), ("sprites", sprite_block),
                        ("forest_pf1", forest["forest_pf1"]), ("forest_pf2", forest["forest_pf2"])):
        f.write(f"; ---- {name} ----\n" + "\n".join(lines) + "\n")

# --- Model of Alice chasing the cat -------------------------------------
def cat_mask(cy, closed=False):
    """set of (Y, px offset) the cat covers"""
    rows = CAT_CLOSED if closed else CAT_OPEN
    s = set()
    for i, (r, _) in enumerate(reversed(rows)):
        for c, ch in enumerate(r):
            if ch == '#':
                s.add((cy + 1 + i, 2 * c)); s.add((cy + 1 + i, 2 * c + 1))
    return s

def alice_mask(ay, frame):
    s = set()
    for i, (_, g) in enumerate(reversed(alice[frame])):
        for c in range(8):
            if g >> (7 - c) & 1: s.add((ay + 1 + i, c))
    return s

def model(policy_lead=0, verbose=False):
    cx, cy = samples[0][0] * 256, samples[0][1] * 256
    seg = 0; tick = 0
    ax = 90; jt = 0; gray = 0; touches = 0; released = True
    dips = []; dwell = []; inreach = False
    for f in range(TIME):
        icx, icy = cx >> 8, cy >> 8
        # Alice
        target = icx + 4
        if target > ax + 1 and ax < ALICE_MAX_X: ax += 1
        elif target < ax - 1 and ax > 0: ax -= 1
        if jt: jt = jt + 1 if jt + 1 < len(JUMP_ARC) else 0
        elif not gray and icy <= 44 and abs(ax - target) <= 8: jt = 1
        ay = JUMP_ARC[jt]
        # collision
        if not gray:
            am = {(yy, ax + c) for yy, c in alice_mask(ay, 2 if jt else 0)}
            cm = {(yy, icx + c) for yy, c in cat_mask(icy)}
            if am & cm:
                touches += 1; gray = GRAY_MIN + 1
                if verbose: print(f"  touch {touches} at {f / 60:.1f}s x={icx} y={icy}")
                if touches == 10:
                    if verbose: print(f"  dwell (frames in reach) {dwell}, avg {sum(dwell)/len(dwell):.0f}")
                    return f
        elif gray > 1: gray -= 1
        elif icy >= REACH_Y: gray = 0
        r = icy <= 48
        if r and not inreach: dips.append(f); dwell.append(0)
        if r: dwell[-1] += 1
        inreach = r
        # cat
        cx += dx[seg] * 16; cy += dy[seg] * 16
        tick += 1
        if tick % SEG_FRAMES == 0: seg = (seg + 1) % N
    if verbose: print("  dips at", [round(d / 60, 1) for d in dips], "dwell", dwell)
    return None

def dips_in_30s():
    cy = samples[0][1] * 256; seg = 0; n = 0; was = False; dw = []
    for f in range(TIME):
        r = (cy >> 8) <= 48
        if r and not was: n += 1; dw.append(0)
        if r: dw[-1] += 1
        was = r
        cy += dy[seg] * 16
        if (f + 1) % SEG_FRAMES == 0: seg = (seg + 1) % N
    return n, dw
nd, dw = dips_in_30s()
print(f"dips in 30 s: {nd}, dwell {dw}", file=sys.stderr)
res = model(verbose=True)
sp = [math.hypot(a, b) / SEG_FRAMES for a, b in zip(dx, dy)]
print(f"speed px/frame avg {sum(sp)/len(sp):.2f} max {max(sp):.2f}", file=sys.stderr)
print(f"seed {seed}: {N} segments, loop {N * SEG_FRAMES / 60:.1f}s, model wins at",
      f"{res / 60:.1f}s" if res else "never", file=sys.stderr)
