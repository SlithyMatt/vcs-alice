#!/usr/bin/env python3
"""Level 6 music, Twinkle, Twinkle, Little Bat, for alice_bank5.asm.
Usage: gen_l6_music.py > music.txt; then splice.py alice_bank5.asm music.txt

The Hatter's song at the tea party, sung to the tune of "Twinkle, Twinkle,
Little Star", in A. Durations are in quarter notes (Q frames each); a note
followed by the same pitch is cut short by GAP frames so the repeat is
heard."""
Q = 24      # frames per quarter
GAP = 2
# The scale of A from A4 to F#5: (AUDF, AUDC), all within 20 cents
NOTES = {
    'A4': (11, 12),     # 436 Hz
    'B4': (31, 4),      # 491 Hz
    'C#5': (27, 4),     # 561 Hz
    'D5': (8, 12),      # 581 Hz
    'E5': (23, 4),      # 654 Hz
    'F#5': (6, 12),     # 748 Hz
}
def phrase(a, b, c, d):   # four notes twice each, then one held
    return [(a, 1), (a, 1), (b, 1), (b, 1), (c, 1), (c, 1), (d, 2)]
first = phrase('A4', 'E5', 'F#5', 'E5') + phrase('D5', 'C#5', 'B4', 'A4')
middle = phrase('E5', 'D5', 'C#5', 'B4')
song = ([('; Twinkle, twinkle, little bat! How I wonder what you\'re at!',)] + first +
        [('; Up above the world you fly, like a tea-tray in the sky.',)] + middle + middle +
        [('; Twinkle, twinkle, little bat! How I wonder what you\'re at!',)] + first +
        [('REST', 2)])
notes = [n for n in song if len(n) == 2]
assert sum(d for _, d in notes) % 2 == 0

out = ['; ---- music ----',
       '; Twinkle, Twinkle, Little Bat (Lewis Carroll, to the tune of',
       '; Twinkle, Twinkle, Little Star)', 'l6_music:']
for i, n in enumerate(song):
    if len(n) == 1:
        out.append(n[0]); continue
    p, d = n
    frames = d * Q
    if p == 'REST':
        out.append(f'REST {frames}')
        continue
    nxt = next((m for m in song[i + 1:] if len(m) == 2), None)
    f, c = NOTES[p]
    if nxt and nxt[0] == p:
        out.append(f'.byte {f},{c},MUSIC_VOLUME,{frames - GAP}   ; {p}')
        out.append(f'REST {GAP}')
    else:
        out.append(f'.byte {f},{c},MUSIC_VOLUME,{frames}   ; {p}')
out.append('END_MUSIC l6_music')
print('\n'.join(out))
