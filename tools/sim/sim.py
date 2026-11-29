#!/usr/bin/env python3
"""A small cycle-counting Atari 2600 simulator for checking this game's
kernels: a 6502, the F4 (32K) bank switching, the RIOT timer and enough of
the TIA (playfield, players with NUSIZ/REFP/VDELP, missiles, ball, the
P0-P1, P0-ball and M1-player collisions, HMOVE, NTSC palette) to render
frames and time scanlines.
An HMOVE in the horizontal blank blacks out the first 8 pixels of its line,
as on the real thing; one on cycle 73 or later (a "cycle 74 HMOVE") leaves
no black but moves objects 8 pixels further left.
No sound output: the audio registers are just stored, for the debug trace.

Usage: sim.py rom.bin bank start_addr nframes [png_frames,...] [outdir]
  e.g. sim.py alice_level5.bin 0 1000 600 100,300 out
Prints the scanline count of each frame (VSYNC to VSYNC; it should always
be 262), and writes out/frameN.png (the frame as drawn) and out/bgN.png
(background and playfield only) for each frame listed. Frame images are
320 pixels wide (2 per color clock) and start at VSYNC, so the visible
picture begins 40 lines down.

Input, through environment variables:
  INPUT=right:0-500,fire:120-121,left:600-700   held on those frames
  AUTO=1    level 3 autopilot: keeps pace with the gulls and jumps crabs
            (JMIN/JMAX: jump distance, NOFIRE_FROM/NOFIRE_TO: frames to
            skip jumping, to test dying)
  AUTO4=1   level 4 autopilot: catches the good smoke shapes (J: lead in
            pixels, SKIP=n,m: catches to skip, BADJUMP=1: jump into bad ones)
  AUTO5=1   level 5 autopilot: chases the Cat and jumps when he dips
            (IDLE_UNTIL: frame to start at, JY: highest Cat Y to jump at)
  AUTO6=1   level 6 autopilot: dodges teapots and teacups, runs for cakes
            (NODODGE=n,m: throws, by number, it lets hit it)
  AUTO7=1   level 7 autopilot: heads straight for the flamingo, then the
            hedgehog, going round a wicket when it gets stuck on one
            (IDLE_UNTIL: frame to start at)
  AUTO8=1   level 8 autopilot: goes for the nearest card and jumps for it,
            stepping out of the way of tarts about to land on her
            (IDLE_UNTIL: frame to start at, NODODGE=1: no stepping aside)
Debugging:
  RAMDBG=1  print the level's state every frame on stderr (L4=1 for level 4,
            L5=1 for level 5, L6=1 for level 6, L7=1 for level 7, L8=1 for
            level 8, otherwise level 3)
  DBG=1     print player positions at every HMOVE
  PCTRACE=D300,D3CA  print the frame, line, cycle and registers each time
            the program counter reaches one of these addresses
  WTRACE=E9  print each write to these RAM addresses"""
import sys, colorsys, struct, zlib

rom = open(sys.argv[1], 'rb').read()
bank = int(sys.argv[2])
pc = int(sys.argv[3], 16)
nframes = int(sys.argv[4])
snap = set(int(x) for x in sys.argv[5].split(',')) if len(sys.argv) > 5 and sys.argv[5] else set()
outdir = sys.argv[6] if len(sys.argv) > 6 else '.'

import os
os.makedirs(outdir, exist_ok=True)

import os
DBG = bool(os.environ.get('DBG'))
ram = bytearray(128)
a = x = y = 0; sp = 0xFD; P = 0x24
cyc = 0
tia = bytearray(64)
timer = 0; tim_div = 1024; tim_set_cyc = 0
frame_start = 0; frame_lines = []; frame_no = 0
vsync_on = False
pix = None  # current frame image: dict line->list
bgpix = None
ppos = [0, 0]
mpos = [0, 0]   # missiles
bpos = [0]
grp_new = [0, 0]  # GRP0/GRP1 as written, and the copies VDELP0/VDELP1 show
grp_old = [0, 0]
render_pos = 0  # color clock position (absolute) rendered so far
hmove_blank = set()  # lines of this frame with an HMOVE in the horizontal blank

NTSC = ['000000', '404040', '6C6C6C', '909090', 'B0B0B0', 'C8C8C8', 'DCDCDC', 'ECECEC', '444400', '646410', '848424', 'A0A034', 'B8B840', 'D0D050', 'E8E85C', 'FCFC68', '702800', '844414', '985C28', 'AC783C', 'BC8C4C', 'CCA05C', 'DCB468', 'ECC878', '841800', '983418', 'AC5030', 'C06848', 'D0805C', 'E09470', 'ECA880', 'FCBC94', '880000', '9C2020', 'B03C3C', 'C05858', 'D07070', 'E08888', 'ECA0A0', 'FCB4B4', '78005C', '8C2074', 'A03C88', 'B0589C', 'C070B0', 'D084C0', 'DC9CD0', 'ECB0E0', '480078', '602090', '783CA4', '8C58B8', 'A070CC', 'B484DC', 'C49CEC', 'D4B0FC', '140084', '302098', '4C3CAC', '6858C0', '7C70D0', '9488E0', 'A8A0EC', 'BCB4FC', '000088', '1C209C', '3840B0', '505CC0', '6874D0', '7C8CE0', '90A4EC', 'A4B8FC', '00187C', '1C3890', '3854A8', '5070BC', '6888CC', '7C9CDC', '90B4EC', 'A4C8FC', '002C5C', '1C4C78', '386890', '5084AC', '689CC0', '7CB4D4', '90CCE8', 'A4E0FC', '003C2C', '1C5C48', '387C64', '509C80', '68B494', '7CD0AC', '90E4C0', 'A4FCD4', '003C00', '205C20', '407C40', '5C9C5C', '74B474', '8CD08C', 'A4E4A4', 'B8FCB8', '143800', '345C1C', '507C38', '6C9850', '84B468', '9CCC7C', 'B4E490', 'C8FCA4', '2C3000', '4C501C', '687034', '848C4C', '9CA864', 'B4C078', 'CCD488', 'E0EC9C', '442800', '644818', '846830', 'A08444', 'B89C58', 'D0B46C', 'E8CC7C', 'FCE08C']
def palette(c):
    v = NTSC[(c >> 1) & 0x7F]
    return (int(v[0:2],16), int(v[2:4],16), int(v[4:6],16))

def pf_bit(px):
    # px 0..159
    half = px // 80; p = (px % 80) // 4
    if half and (tia[0x0A] & 1):
        p = 19 - p
    if p < 4: return (tia[0x0D] >> (4 + p)) & 1
    if p < 12: return (tia[0x0E] >> (7 - (p - 4))) & 1
    return (tia[0x0F] >> (p - 12)) & 1

coll = [0, 0, 0, 0]  # P0-P1, P0-BL, M1-P0, M1-P1
INPUT = os.environ.get('INPUT', '')  # e.g. "right:0-500,fire:120-121,left:600-700"
AUTO7_STATE = {}
def held(name):
    if os.environ.get('AUTO8') and bank == 7:
        ax, jt, cards, st = ram[0x46], ram[0x48], ram[0x61], ram[0x64]
        tarts = [(ram[0x66 + i], ram[0x4E + i]) for i in (0, 1) if ram[0x52 + i]]
        if frame_no < int(os.environ.get('IDLE_UNTIL', 0)) or st != 0: return False
        nofire = os.environ.get('NODODGE')
        mids = [m for i, m in enumerate((32, 64, 96, 128)) if not cards & (1 << i)]
        want = min(mids, key=lambda m: abs(m - 4 - ax)) - 4 if mids else ax
        # where the nearest tart will land (they fly straight from x 80, line 80)
        lands = []
        for i in (0, 1):
            if ram[0x52 + i]:
                vx = ram[0x6A + i] | (ram[0x6C + i] << 8)
                if vx >= 0x8000: vx -= 0x10000
                lands.append(ram[0x66 + i] + vx * (177 - ram[0x4E + i]) / 256)
        land = min(lands, key=lambda l: abs(l - ax)) if lands else None
        danger = land is not None and abs(land - ax) < 18
        if danger and not nofire:
            go = land - 22 if ax <= land else land + 22
            want = max(8, min(148, go))
        if name == 'right': return want > ax + 1
        if name == 'left': return want < ax - 1
        if name == 'fire':
            return abs(want - ax) <= 1 and jt == 0 and not danger and frame_no % 2 == 0
        return False
    if os.environ.get('AUTO7') and bank == 6:
        ax, ay, ox, oy, st = ram[0x3A], ram[0x3B], ram[0x3D], ram[0x3E], ram[0x64]
        if frame_no < int(os.environ.get('IDLE_UNTIL', 0)) or st not in (5, 6): return False
        # stuck against a wicket: go round it, up or down, for a while
        if AUTO7_STATE.get('frame') != frame_no:
            if AUTO7_STATE.get('pos') == (ax, ay) and (ox, oy) != (ax, ay) and not AUTO7_STATE.get('detour'):
                AUTO7_STATE['detour'] = (20, 'up' if ay >= 52 else 'down')
            elif AUTO7_STATE.get('detour'):
                n, d = AUTO7_STATE['detour']
                AUTO7_STATE['detour'] = (n - 1, d) if n > 1 else None
            AUTO7_STATE['pos'] = (ax, ay); AUTO7_STATE['frame'] = frame_no
        if AUTO7_STATE.get('detour'):
            return name == AUTO7_STATE['detour'][1]
        if name == 'right': return ox > ax
        if name == 'left': return ox < ax
        if name == 'up': return oy > ay
        if name == 'down': return oy < ay
        return False
    if os.environ.get('AUTO6'):
        ax, typ, dx, idx = ram[0x34], ram[0x33], ram[0x41], ram[0x46]
        dx = dx - 256 if dx > 127 else dx
        ac, t = ax + 16, 83 + dx
        nododge = os.environ.get('NODODGE', '')
        want = ac
        if typ in (0, 1) and str(idx - 1) not in nododge.split(','):   # idx: the next throw
            if abs(t - ac) < 30:
                go_right = t < ac
                if ax >= 100: go_right = False
                if ax <= 28: go_right = True
                want = ac + (40 if go_right else -40)
        elif typ == 2:
            want = t
        elif typ == 255:
            want = 80
        if name == 'right': return want > ac + 1
        if name == 'left': return want < ac - 1
        return False
    if os.environ.get('AUTO5'):
        ax, jt, cx, cy, gray = ram[0x34], ram[0x36], ram[0x5D], ram[0x5E], ram[0x62]
        if frame_no < int(os.environ.get('IDLE_UNTIL', 0)): return False
        target = cx + 4
        if name == 'right': return target > ax + 1
        if name == 'left': return target < ax - 1
        if name == 'fire':
            return (not gray and cy <= int(os.environ.get('JY', 44)) and abs(ax - target) <= 8
                    and jt == 0 and frame_no % 2 == 0)
        return False
    if os.environ.get('AUTO4'):
        ax, jt, sx, sy, st, tgt = ram[0x34], ram[0x36], ram[0x5D], ram[0x5E], ram[0x60], ram[0x5F]
        J = int(os.environ.get('J', 18)); skip = os.environ.get('SKIP', '')
        good = sx and st in (0, 1, 2, 3, 6, 7) and str(ram[0x63]) not in skip.split(',')
        want = min(151, sx + J + 20) if good and sx < 120 else ax
        if name == 'right': return want > ax + 1
        if name == 'left': return want < ax - 1
        if name == 'fire':
            if os.environ.get('BADJUMP') and sx and st in (4, 5) and sy == tgt and 0 <= ax - sx <= J: return frame_no % 2 == 0
            return bool(good and sy == tgt and J - 2 <= ax - sx <= J + 2 and frame_no % 2 == 0)
        return False
    if os.environ.get('AUTO'):
        alice, gull, crab = ram[0x34], ram[0x3D], ram[0x43]
        off = (alice - gull) % 160
        ds = [(crab - alice) % 160, (crab + 64 - alice) % 160]
        if name == 'right':
            return off < 30 or any(8 <= d <= 22 for d in ds)
        if name == 'fire' and ram[0x51] == 2:
            return frame_no % 40 < 2
        if name == 'fire':
            if frame_no >= int(os.environ.get('NOFIRE_FROM', 999999)) and frame_no < int(os.environ.get('NOFIRE_TO', 0)): return False
            return any(int(os.environ.get('JMIN', 9)) <= d <= int(os.environ.get('JMAX', 12)) for d in ds) and frame_no % 2 == 0
        return False
    for part in INPUT.split(','):
        if not part: continue
        n, rng = part.split(':'); a_, b_ = rng.split('-')
        if n == name and int(a_) <= frame_no <= int(b_): return True
    return False

def copies(i):
    mode = tia[0x04 + i] & 7
    return {1: [0, 16], 2: [0, 32], 3: [0, 16, 32], 4: [0, 64], 6: [0, 32, 64]}.get(mode, [0])

def grp(i):
    return grp_old[i] if tia[0x25 + i] & 1 else grp_new[i]

def player_on(i, px):
    scale = {0: 1, 5: 2, 7: 4}.get(tia[0x04 + i] & 7, 1)
    for o in copies(i):
        dx = (px - ppos[i] - o) % 160
        if dx < 8 * scale:
            idx = dx // scale
            g = grp(i)
            return (g >> idx) & 1 if tia[0x0B + i] & 8 else (g >> (7 - idx)) & 1
    return 0

def missile_on(i, px):
    if not (tia[0x1D + i] & 2): return 0
    w = 1 << ((tia[0x04 + i] >> 4) & 3)
    for o in copies(i):
        if (px - mpos[i] - o) % 160 < w: return 1
    return 0

def ball_on(px):
    if not (tia[0x1F] & 2): return 0
    w = 1 << ((tia[0x0A] >> 4) & 3)
    return 1 if (px - bpos[0]) % 160 < w else 0

def render_to(cc):
    global render_pos
    while render_pos < cc:
        line = (render_pos - frame_start*3) // 228
        h = (render_pos - frame_start*3) % 228
        if h >= 68 and not (tia[0x01] & 2) and (grp(0) or grp(1)):
            px = h - 68
            p0 = player_on(0, px)
            if p0 and player_on(1, px): coll[0] = 1
            if p0 and tia[0x1F] & 2 and ball_on(px): coll[1] = 1
            if tia[0x1E] & 2 and missile_on(1, px):
                if p0: coll[2] = 1
                if player_on(1, px): coll[3] = 1
        if pix is None:
            render_pos += 1
            continue
        line = (render_pos - frame_start*3) // 228
        h = (render_pos - frame_start*3) % 228
        if h >= 68 and 0 <= line < 300:
            px = h - 68
            if tia[0x01] & 2: col = (0, 0, 0)
            elif pf_bit(px) or ball_on(px): col = palette(tia[0x08])
            else: col = palette(tia[0x09])
            bgpix[line][px] = col
            for i in (1, 0):
                if tia[0x01] & 2: break
                if player_on(i, px) or missile_on(i, px): col = palette(tia[0x06 + i])
            pix[line][px] = col
        render_pos += 1

def write_png(fn, rows):
    w = 320; h = len(rows)
    raw = b''.join(b'\x00' + bytes(v for p in r for v in (p + p)) for r in rows)
    def chunk(t, d): return struct.pack('>I', len(d)) + t + d + struct.pack('>I', zlib.crc32(t + d))
    png = b'\x89PNG\r\n\x1a\n' + chunk(b'IHDR', struct.pack('>IIBBBBB', w, h, 8, 2, 0, 0, 0)) + chunk(b'IDAT', zlib.compress(raw)) + chunk(b'IEND', b'')
    open(fn, 'wb').write(png)

def intim():
    el = (cyc - tim_set_cyc) // tim_div
    v = timer - el
    if v >= 0: return v & 0xFF
    # after underflow, counts down every cycle
    over = (cyc - tim_set_cyc) - (timer + 1) * tim_div
    return (0xFF - over) & 0xFF if over < 256 else 0

def read(addr):
    global bank
    addr &= 0x1FFF
    if addr & 0x1000:
        o = addr & 0xFFF
        if 0xFF4 <= o <= 0xFFB: bank = o - 0xFF4
        return rom[bank * 0x1000 + o]
    if (addr & 0x1280) == 0x80: return ram[addr & 0x7F]
    if (addr & 0x1280) == 0x280:
        r = addr & 0x7
        if r == 0: return (0xFF & ~(0x80 if held('right') else 0) & ~(0x40 if held('left') else 0)
                           & ~(0x20 if held('down') else 0) & ~(0x10 if held('up') else 0))
        if r == 2: return 0x0B  # SWCHB
        if r == 4: return intim()
        return 0
    r = addr & 0x0F
    render_to(cyc * 3)
    if r == 0x0C: return 0 if held('fire') else 0x80
    if r == 0x07: return 0x80 if coll[0] else 0  # CXPPMM
    if r == 0x02: return 0x40 if coll[1] else 0  # CXP0FB (P0-BL only)
    if r == 0x01: return (0x80 if coll[2] else 0) | (0x40 if coll[3] else 0)  # CXM1P
    return 0

def write(addr, v):
    global bank, cyc, vsync_on, frame_start, frame_no, pix, bgpix, timer, tim_div, tim_set_cyc
    addr &= 0x1FFF
    if addr & 0x1000:
        o = addr & 0xFFF
        if 0xFF4 <= o <= 0xFFB: bank = o - 0xFF4
        return
    if (addr & 0x1280) == 0x80:
        if WTRACE and (addr & 0xFF) in WTRACE:
            print('W %02X=%02X pc %04X frame %d' % (addr & 0xFF, v, pc, frame_no), file=sys.stderr)
        ram[addr & 0x7F] = v; return
    if (addr & 0x1280) == 0x280:
        r = addr & 0x1F
        if r >= 0x14:
            tim_div = {0x14: 1, 0x15: 8, 0x16: 64, 0x17: 1024}[r & 0x17]
            timer = v; tim_set_cyc = cyc
        return
    r = addr & 0x3F
    render_to(cyc * 3)
    if r == 0x02:  # WSYNC
        cyc = (cyc + 75) // 76 * 76
        return
    if r in (0x10, 0x11):  # RESP0/1
        h = cyc * 3 - frame_start * 3
        h %= 228
        ppos[r - 0x10] = 3 if h < 68 else (h - 68 + 5) % 160
    if r in (0x12, 0x13):  # RESM0/1
        h = (cyc * 3 - frame_start * 3) % 228
        mpos[r - 0x12] = 2 if h < 68 else (h - 68 + 4) % 160
    if r in (0x1B, 0x1C):  # GRP0/1, and the vertical delay copies
        i = r - 0x1B
        grp_new[i] = v
        grp_old[1 - i] = grp_new[1 - i]
    if r == 0x2A:  # HMOVE
        hh = (cyc * 3 - frame_start * 3) % 228
        late = 8 if hh >= 3 * 73 else 0     # at the end of the line: no HMOVE blank
        if hh < 68 and pix is not None:
            hmove_blank.add((cyc - frame_start) // 76)
        for i in (0, 1):
            m = tia[0x20 + i] >> 4
            if m >= 8: m -= 16
            ppos[i] = (ppos[i] - m - late) % 160
            m = tia[0x22 + i] >> 4
            if m >= 8: m -= 16
            mpos[i] = (mpos[i] - m - late) % 160
        m = tia[0x24] >> 4
        if m >= 8: m -= 16
        bpos[0] = (bpos[0] - m - late) % 160
        if DBG: print("HMOVE", ram[0x32], ppos, file=sys.stderr)
    if r == 0x2C: coll[:] = [0, 0, 0, 0]  # CXCLR
    if r == 0x14:  # RESBL
        h = (cyc * 3 - frame_start * 3) % 228
        bpos[0] = 2 if h < 68 else (h - 68 + 4) % 160
    if r == 0x2B:  # HMCLR
        for k in range(0x20, 0x25): tia[k] = 0
    if r == 0x00:
        if v & 2 and not vsync_on:
            vsync_on = True
            lines = (cyc // 76 * 76 - frame_start) / 76.0
            if frame_no > 0: frame_lines.append(lines)
            if pix is not None and (frame_no - 1) in snap:
                for ln in hmove_blank:
                    for xx in range(8):
                        if ln < 300: pix[ln][xx] = bgpix[ln][xx] = (0, 0, 0)
                write_png(f'{outdir}/frame{frame_no-1}.png', [pix[i] for i in range(min(300, int(lines)))])
                write_png(f'{outdir}/bg{frame_no-1}.png', [bgpix[i] for i in range(min(300, int(lines)))])
            frame_no += 1
            if os.environ.get('RAMDBG') and os.environ.get('L8'):
                print('F%d L8 state=%d tick=%d alice=%d jt=%d tarts=%d,%d,%d/%d,%d,%d wait=%d queen=%d cards=%X timer=%02X score=%02X%02X%02X bank=%d audv1=%d' % (frame_no, ram[0x64], ram[0x62], ram[0x46], ram[0x48], ram[0x66], ram[0x4E], ram[0x52], ram[0x67], ram[0x4F], ram[0x53], ram[0x5D], ram[0x5F], ram[0x61], ram[0x5B], ram[0x0F], ram[0x0E], ram[0x0D], bank, tia[0x1A]), file=sys.stderr)
            elif os.environ.get('RAMDBG') and os.environ.get('L7'):
                print('F%d L7 state=%d tick=%d alice=%d,%d obj=%d,%d head=%d,%d ball=%d timer=%02X score=%02X%02X%02X bank=%d audv0=%d audv1=%d' % (frame_no, ram[0x64], ram[0x42], ram[0x3A], ram[0x3B], ram[0x3D], ram[0x3E], ram[0x47] - 256 * (ram[0x47] > 127), ram[0x48] - 256 * (ram[0x48] > 127), ram[0x43], ram[0x5B], ram[0x0F], ram[0x0E], ram[0x0D], bank, tia[0x19], tia[0x1A]), file=sys.stderr)
            elif os.environ.get('RAMDBG') and os.environ.get('L6'):
                print('F%d L6 alice=%d obj=%d cx=%d y=%d t=%d dx=%d state=%d timer=%02X dead=%d idx=%d wait=%d hare=%d score=%02X%02X%02X bank=%d audf0=%d audv0=%d audv1=%d' % (frame_no, ram[0x34], ram[0x33] if ram[0x33] < 128 else -1, ram[0x35], ram[0x43], ram[0x36], ram[0x41] - 256 * (ram[0x41] > 127), ram[0x64], ram[0x5B], ram[0x22], ram[0x46], ram[0x47], ram[0x49], ram[0x0F], ram[0x0E], ram[0x0D], bank, tia[0x17], tia[0x19], tia[0x1A]), file=sys.stderr)
            elif os.environ.get('RAMDBG') and os.environ.get('L5'):
                print('F%d L5 alice=%d jt=%d cat=%d,%d gray=%d seg=%d state=%d touches=%d timer=%02X dead=%d score=%02X%02X%02X bank=%d audf0=%d audv0=%d' % (frame_no, ram[0x34], ram[0x36], ram[0x5D], ram[0x5E], ram[0x62], ram[0x61], ram[0x64], ram[0x63], ram[0x5B], ram[0x22], ram[0x0F], ram[0x0E], ram[0x0D], bank, tia[0x17], tia[0x19]), file=sys.stderr)
            elif os.environ.get('RAMDBG'):
                print('F%d L4 alice=%d jt=%d smoke=%d,%d type=%d state=%d catches=%d timer=%02X score=%02X%02X%02X bank=%d' % (frame_no, ram[0x34], ram[0x36], ram[0x5D], ram[0x5E], ram[0x60], ram[0x64], ram[0x63], ram[0x5B], ram[0x0F], ram[0x0E], ram[0x0D], bank) + ' audf0=%d audv0=%d' % (tia[0x17], tia[0x19]), file=sys.stderr) if os.environ.get('L4') else print('F%d alice=%d jt=%d gull=%d gjt=%d crab=%d dead=%d jumped=%d won=%d score=%02X%02X%02X' % (frame_no, ram[0x34], ram[0x36], ram[0x3D], ram[0x3E], ram[0x43], ram[0x22], ram[0x50], ram[0x51], ram[0x0F], ram[0x0E], ram[0x0D]) + ' bank=%d audv0=%d audf0=%d exit=%d' % (bank, tia[0x19], tia[0x17], ram[0x54]), file=sys.stderr)
            frame_start = cyc // 76 * 76
            hmove_blank.clear()
            pix = [[(255, 0, 255)] * 160 for _ in range(300)] if (frame_no - 1) in snap else None
            bgpix = [[(255, 0, 255)] * 160 for _ in range(300)] if (frame_no - 1) in snap else None
            render_to(cyc * 3)
        elif not (v & 2):
            vsync_on = False
    tia[r] = v

def setnz(v):
    global P
    P = (P & 0x7D) | (v & 0x80) | (0 if v else 2)
    return v

def push(v):
    global sp
    write(0x100 + sp, v); sp = (sp - 1) & 0xFF
def pop():
    global sp
    sp = (sp + 1) & 0xFF; return read(0x100 + sp)

# addressing modes return (addr, extra_cycle_on_page_cross)
def rd16(a_): return read(a_) | (read((a_ + 1) & 0xFFFF) << 8)

ops = {}
def op(code, name, mode, cycles, pagex=False):
    ops[code] = (name, mode, cycles, pagex)

for name, base in [('ORA',0x00),('AND',0x20),('EOR',0x40),('ADC',0x60),('STA',0x80),('LDA',0xA0),('CMP',0xC0),('SBC',0xE0)]:
    st = name == 'STA'
    op(base+0x01, name, 'izx', 6)
    op(base+0x05, name, 'zp', 3)
    if not st: op(base+0x09, name, 'imm', 2)
    op(base+0x0D, name, 'abs', 4)
    op(base+0x11, name, 'izy', 6 if st else 5, not st)
    op(base+0x15, name, 'zpx', 4)
    op(base+0x19, name, 'aby', 5 if st else 4, not st)
    op(base+0x1D, name, 'abx', 5 if st else 4, not st)
for name, base in [('ASL',0x00),('ROL',0x20),('LSR',0x40),('ROR',0x60)]:
    op(base+0x06, name, 'zp', 5); op(base+0x0A, name, 'acc', 2); op(base+0x0E, name, 'abs', 6)
    op(base+0x16, name, 'zpx', 6); op(base+0x1E, name, 'abx', 7)
for name, base in [('DEC',0xC0),('INC',0xE0)]:
    op(base+0x06, name, 'zp', 5); op(base+0x0E, name, 'abs', 6); op(base+0x16, name, 'zpx', 6); op(base+0x1E, name, 'abx', 7)
op(0xA2,'LDX','imm',2); op(0xA6,'LDX','zp',3); op(0xAE,'LDX','abs',4); op(0xB6,'LDX','zpy',4); op(0xBE,'LDX','aby',4,True)
op(0xA0,'LDY','imm',2); op(0xA4,'LDY','zp',3); op(0xAC,'LDY','abs',4); op(0xB4,'LDY','zpx',4); op(0xBC,'LDY','abx',4,True)
op(0x86,'STX','zp',3); op(0x8E,'STX','abs',4); op(0x96,'STX','zpy',4)
op(0x84,'STY','zp',3); op(0x8C,'STY','abs',4); op(0x94,'STY','zpx',4)
op(0xE0,'CPX','imm',2); op(0xE4,'CPX','zp',3); op(0xEC,'CPX','abs',4)
op(0xC0,'CPY','imm',2); op(0xC4,'CPY','zp',3); op(0xCC,'CPY','abs',4)
op(0x24,'BIT','zp',3); op(0x2C,'BIT','abs',4)
for c, n in [(0x10,'BPL'),(0x30,'BMI'),(0x50,'BVC'),(0x70,'BVS'),(0x90,'BCC'),(0xB0,'BCS'),(0xD0,'BNE'),(0xF0,'BEQ')]:
    op(c, n, 'rel', 2)
op(0x4C,'JMP','abs',3); op(0x6C,'JMP','ind',5); op(0x20,'JSR','abs',6); op(0x60,'RTS','imp',6); op(0x40,'RTI','imp',6)
for c, n in [(0xAA,'TAX'),(0x8A,'TXA'),(0xA8,'TAY'),(0x98,'TYA'),(0xBA,'TSX'),(0x9A,'TXS'),(0xCA,'DEX'),(0xE8,'INX'),
             (0x88,'DEY'),(0xC8,'INY'),(0x18,'CLC'),(0x38,'SEC'),(0x58,'CLI'),(0x78,'SEI'),(0xB8,'CLV'),(0xD8,'CLD'),
             (0xF8,'SED'),(0xEA,'NOP')]:
    op(c, n, 'imp', 2)
op(0x48,'PHA','imp',3); op(0x08,'PHP','imp',3); op(0x68,'PLA','imp',4); op(0x28,'PLP','imp',4)

def adc(v):
    global a, P
    c = P & 1
    if P & 8:
        lo = (a & 0xF) + (v & 0xF) + c
        hi = (a >> 4) + (v >> 4)
        if lo > 9: lo -= 10; hi += 1
        r = ((hi << 4) | (lo & 0xF)) & 0xFF
        P = (P & ~1) | (1 if hi > 9 else 0)
        if hi > 9: r = (r + 0x60) & 0xFF
        a = setnz(r); return
    s = a + v + c
    P = (P & ~0x41) | (1 if s > 0xFF else 0) | (0x40 if (~(a ^ v) & (a ^ s) & 0x80) else 0)
    a = setnz(s & 0xFF)

def sbc(v):
    global a, P
    if P & 8:
        c = P & 1
        lo = (a & 0xF) - (v & 0xF) - (1 - c)
        hi = (a >> 4) - (v >> 4)
        if lo < 0: lo += 10; hi -= 1
        P = (P & ~1) | (0 if hi < 0 else 1)
        if hi < 0: hi += 10
        a = setnz(((hi << 4) | lo) & 0xFF); return
    adc(v ^ 0xFF)

steps = 0
WTRACE = set(int(v, 16) for v in os.environ.get('WTRACE', '').split(',') if v)
PCTRACE = set(int(v, 16) for v in os.environ.get('PCTRACE', '').split(',') if v)
while frame_no <= nframes:
    if PCTRACE and pc in PCTRACE:
        print('PC %04X frame %d line %d cycle %d a=%02X x=%02X y=%02X' % (pc, frame_no, (cyc - frame_start) // 76, (cyc - frame_start) % 76, a, x, y), file=sys.stderr)
    code = read(pc)
    if code not in ops:
        print(f'Unknown opcode {code:02X} at {pc:04X} bank {bank}'); break
    name, mode, cycles, pagex = ops[code]
    pc1 = (pc + 1) & 0xFFFF
    extra = 0; addr = None
    if mode in ('imp', 'acc'): npc = pc1
    elif mode == 'imm': addr = pc1; npc = pc1 + 1
    elif mode == 'rel': npc = pc1 + 1
    elif mode == 'zp': addr = read(pc1); npc = pc1 + 1
    elif mode == 'zpx': addr = (read(pc1) + x) & 0xFF; npc = pc1 + 1
    elif mode == 'zpy': addr = (read(pc1) + y) & 0xFF; npc = pc1 + 1
    elif mode in ('abs', 'abx', 'aby', 'ind'):
        base = rd16(pc1); npc = pc1 + 2
        if mode == 'abs': addr = base
        elif mode == 'ind': addr = rd16(base)
        else:
            addr = (base + (x if mode == 'abx' else y)) & 0xFFFF
            if pagex and (addr & 0xFF00) != (base & 0xFF00): extra = 1
    elif mode == 'izx':
        z = (read(pc1) + x) & 0xFF; addr = read(z) | (read((z + 1) & 0xFF) << 8); npc = pc1 + 1
    elif mode == 'izy':
        z = read(pc1); base = read(z) | (read((z + 1) & 0xFF) << 8); addr = (base + y) & 0xFFFF; npc = pc1 + 1
        if pagex and (addr & 0xFF00) != (base & 0xFF00): extra = 1
    # stores: write happens at last cycle
    cyc += cycles + extra - 1
    if name == 'STA': write(addr, a)
    elif name == 'STX': write(addr, x)
    elif name == 'STY': write(addr, y)
    cyc += 1
    if name in ('STA', 'STX', 'STY'): pass
    elif name == 'LDA': a = setnz(read(addr))
    elif name == 'LDX': x = setnz(read(addr))
    elif name == 'LDY': y = setnz(read(addr))
    elif name == 'ORA': a = setnz(a | read(addr))
    elif name == 'AND': a = setnz(a & read(addr))
    elif name == 'EOR': a = setnz(a ^ read(addr))
    elif name == 'ADC': adc(read(addr))
    elif name == 'SBC': sbc(read(addr))
    elif name in ('CMP', 'CPX', 'CPY'):
        r = {'CMP': a, 'CPX': x, 'CPY': y}[name]; v = read(addr)
        P = (P & ~1) | (1 if r >= v else 0); setnz((r - v) & 0xFF)
    elif name == 'BIT':
        v = read(addr); P = (P & 0x3D) | (v & 0xC0) | (0 if (a & v) else 2)
    elif name in ('ASL', 'ROL', 'LSR', 'ROR', 'INC', 'DEC'):
        v = a if mode == 'acc' else read(addr)
        c = P & 1
        if name == 'ASL': P = (P & ~1) | (v >> 7); v = (v << 1) & 0xFF
        elif name == 'ROL': P = (P & ~1) | (v >> 7); v = ((v << 1) | c) & 0xFF
        elif name == 'LSR': P = (P & ~1) | (v & 1); v >>= 1
        elif name == 'ROR': P = (P & ~1) | (v & 1); v = (v >> 1) | (c << 7)
        elif name == 'INC': v = (v + 1) & 0xFF
        else: v = (v - 1) & 0xFF
        setnz(v)
        if mode == 'acc': a = v
        else: write(addr, v)
    elif mode == 'rel':
        flag = {'BPL': (0x80, 0), 'BMI': (0x80, 1), 'BVC': (0x40, 0), 'BVS': (0x40, 1), 'BCC': (1, 0), 'BCS': (1, 1), 'BNE': (2, 0), 'BEQ': (2, 1)}[name]
        off = read(pc1); off = off - 256 if off > 127 else off
        if bool(P & flag[0]) == bool(flag[1]):
            tgt = (npc + off) & 0xFFFF
            cyc += 1 + (1 if (tgt & 0xFF00) != (npc & 0xFF00) else 0)
            npc = tgt
    elif name == 'JMP': npc = addr
    elif name == 'JSR':
        ret = (npc - 1) & 0xFFFF; push(ret >> 8); push(ret & 0xFF); npc = addr
    elif name == 'RTS': lo = pop(); hi = pop(); npc = ((hi << 8) | lo) + 1
    elif name == 'TAX': x = setnz(a)
    elif name == 'TXA': a = setnz(x)
    elif name == 'TAY': y = setnz(a)
    elif name == 'TYA': a = setnz(y)
    elif name == 'TSX': x = setnz(sp)
    elif name == 'TXS': sp = x
    elif name == 'DEX': x = setnz((x - 1) & 0xFF)
    elif name == 'INX': x = setnz((x + 1) & 0xFF)
    elif name == 'DEY': y = setnz((y - 1) & 0xFF)
    elif name == 'INY': y = setnz((y + 1) & 0xFF)
    elif name == 'CLC': P &= ~1
    elif name == 'SEC': P |= 1
    elif name == 'CLD': P &= ~8
    elif name == 'SED': P |= 8
    elif name == 'CLV': P &= ~0x40
    elif name in ('CLI', 'SEI', 'NOP'): pass
    elif name == 'PHA': push(a)
    elif name == 'PHP': push(P | 0x30)
    elif name == 'PLA': a = setnz(pop())
    elif name == 'PLP': P = pop()
    else:
        print('unimpl', name); break
    pc = npc & 0xFFFF

for i, l in enumerate(frame_lines):
    print(i, l)
