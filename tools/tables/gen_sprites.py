#!/usr/bin/env python3
"""Generate the level 3 Dodo and Mouse tables (and a preview PNG).
Usage: gen_sprites.py [preview.png] > l3_sprites.txt
Rows are listed top to bottom here and emitted bottom to top, because the
kernel indexes them with Y counting down. Both frames of a character share
one color table, so each row's color must suit both frames."""
import sys, zlib, struct

# Dodo: drawn double width, so each column is ~3x as wide as a row is tall.
DODO_HEAD = [
    (".....##.", 0x0C),  # grey crown
    ("....####", 0x0C),
    ("....####", 0x9A),  # bare blue-grey face
    ("....#.##", 0x9A),  # eye
    ("....#.##", 0x9A),
    ("....####", 0x9A),
    ("....####", 0x1A),  # big hooked beak
    (".....###", 0x1A),
    (".....#.#", 0x1A),
]
DODO_WINGS_DOWN = [
    (".....#..", 0x0A),
    (".....#..", 0x0A),
    ("....##..", 0x0A),
    ("...###..", 0x0A),
    ("..####..", 0x08),
    (".#####..", 0x08),
    (".######.", 0x08),
    ("########", 0x08),
    ("########", 0x08),
    ("#.######", 0x06),
    ("#.######", 0x06),
    ("##.#####", 0x06),
    ("##.#####", 0x06),
    ("###.####", 0x06),
    ("########", 0x06),
    ("########", 0x06),
    (".######.", 0x06),
    ("..####..", 0x06),
]
DODO_WINGS_UP = [
    ("#....#..", 0x0A),
    ("##...#..", 0x0A),
    ("##..##..", 0x0A),
    (".##.##..", 0x0A),
    ("..####..", 0x08),
    (".#####..", 0x08),
    (".######.", 0x08),
    ("########", 0x08),
    ("########", 0x08),
    ("########", 0x06),
    ("########", 0x06),
    ("########", 0x06),
    ("########", 0x06),
    ("########", 0x06),
    ("########", 0x06),
    ("########", 0x06),
    (".######.", 0x06),
    ("..####..", 0x06),
]
DODO_LEGS = [
    ("...#.#..", 0x2A),
    ("...#.#..", 0x2A),
    ("...#.#..", 0x2A),
    ("...#.#..", 0x2A),
    ("..##.##.", 0x2A),
]

# Mouse: normal width, each column ~1.6x as wide as a row is tall.
# The tail snakes up behind the body in an S (two curves); the two frames
# swap which way each curve bulges, so the tail ripples.
MOUSE_TAIL_UP = [
    ("#.......", 0x06),  # tail tip
    (".#......", 0x06),
    ("..#.....", 0x06),  # first curve
    (".#....#.", 0x08),  # ear
    ("#....###", 0x08),  # second curve
    ("#...##.#", 0x06),  # eye
    (".#.#####", 0x06),  # nose
    ("..######", 0x06),
    ("..#####.", 0x06),
    ("..#..#..", 0x04),  # feet
]
MOUSE_TAIL_DOWN = [
    ("..#.....", 0x06),
    (".#......", 0x06),
    ("#.......", 0x06),
    (".#....#.", 0x08),
    ("..#..###", 0x08),
    ("..#.##.#", 0x06),
    (".#.#####", 0x06),
    ("..######", 0x06),
    ("..#####.", 0x06),
    ("...#..#.", 0x04),
]


def emit(label, frames, comment):
    out = [f"; {comment}", "; stored bottom row first (indexed by a down-counting Y)", f"{label}:"]
    for name, rows in frames:
        out.append(f"; {name}")
        for r, _ in reversed(rows):
            out.append(f".byte %{r.replace('.', '0').replace('#', '1')}")
    return out


def preview(fn, chars):
    # chars: list of (rows, px_per_col); rendered at 2600 aspect (px 1.6:1)
    scale_y = 6
    imgs = []
    for rows, pw in chars:
        w = int(8 * pw * 1.6 * scale_y / 1.0 / 1.0) // 1
        img = []
        for r, c in rows:
            line = []
            for ch in r:
                v = (60, 60, 60) if ch == '#' else (230, 140, 70)
                line += [v] * int(pw * 1.6 * scale_y)
            img += [line] * scale_y
        imgs.append(img)
    h = max(len(i) for i in imgs)
    rows = []
    for y in range(h):
        row = []
        for img in imgs:
            w = len(img[0])
            row += (img[y] if y < len(img) else [(255, 255, 255)] * w) + [(255, 255, 255)] * 12
        rows.append(row)
    w = len(rows[0])
    raw = b''.join(b'\x00' + bytes(v for p in r for v in p) for r in rows)
    ch = lambda t, d: struct.pack('>I', len(d)) + t + d + struct.pack('>I', zlib.crc32(t + d))
    open(fn, 'wb').write(b'\x89PNG\r\n\x1a\n' + ch(b'IHDR', struct.pack('>IIBBBBB', w, len(rows), 8, 2, 0, 0, 0))
                         + ch(b'IDAT', zlib.compress(raw)) + ch(b'IEND', b''))


dodo0 = DODO_HEAD + DODO_WINGS_DOWN + DODO_LEGS
dodo1 = DODO_HEAD + DODO_WINGS_UP + DODO_LEGS
mouse0, mouse1 = MOUSE_TAIL_UP, MOUSE_TAIL_DOWN
for a, b in ((dodo0, dodo1), (mouse0, mouse1)):
    assert len(a) == len(b)
    assert [c for _, c in a] == [c for _, c in b]
    assert all(len(r) == 8 for r, _ in a + b)

if len(sys.argv) > 1:
    preview(sys.argv[1], [(mouse0, 1), (mouse1, 1)])

lines = [f"; Dodo, facing right ({len(dodo0)} rows)"]
lines += emit("dodo_gfx", [("wings down", dodo0), ("wings up", dodo1)], "Dodo graphics")
lines += ["", "dodo_colors:"] + [f".byte ${c:02X}" for _, c in reversed(dodo0)]
lines += ["", f"; Mouse, facing right ({len(mouse0)} rows)"]
lines += emit("mouse_gfx", [("tail up", mouse0), ("tail down", mouse1)], "Mouse graphics")
lines += ["", "mouse_colors:"] + [f".byte ${c:02X}" for _, c in reversed(mouse0)]
print("\n".join(lines))
print(f"; DODO_HEIGHT={len(dodo0)} MOUSE_HEIGHT={len(mouse0)}", file=sys.stderr)
