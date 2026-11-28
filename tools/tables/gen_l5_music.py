#!/usr/bin/env python3
"""Level 5 music, Pussy Cat, Pussy Cat, for alice_bank4.asm.
Usage: gen_l5_music.py > music.txt; then splice.py alice_bank4.asm music.txt

Notes use the macros in music.inc. Durations here are in eighth notes (E
frames each); a note followed by the same pitch is cut short by GAP frames
so the repeat is heard."""
E = 20      # frames per eighth
GAP = 2
first = [  # Pussy cat, pussy cat, where have you been? (2/4, in F)
    ('A5', 1), ('G5', 1), ('G5', 2),
    ('G5', 1), ('F5', 1), ('F5', 2),
    ('F5', 1), ('F5', 1), ('D5', 1), ('F5', 3), ('REST', 1),
]
song = [
    ('; Pussy cat, pussy cat, where have you been?',)] + first + [('C5', 1),
    ('; I\'ve been to London to visit the Queen.',),
    ('D5', 2), ('F5', 2),
    ('E5', 1), ('C5', 2), ('REST', 1),
    ('F5', 1), ('F5', 1), ('D5', 1), ('F5', 3), ('REST', 2),
    ('; Pussy cat, pussy cat, what did you there?',)] + first + [('C5', 1),
    ('; I frightened a little mouse under her chair.',),
    ('D5', 1), ('D5', 1), ('F5', 1), ('F5', 1),
    ('E5', 1), ('C5', 2), ('REST', 1),
    ('F5', 1), ('F5', 1), ('D5', 1), ('F5', 3), ('REST', 2),
    ('REST', 4),
]
notes = [n for n in song if len(n) == 2]
total = sum(d for _, d in notes)
assert total % 4 == 0, total   # whole bars of 2/4
# Sung in F, played a major third lower (the game's C#): the notes below
# are the best-tuned set for the melody, all within 20 cents
KEY = {'C5': 'G_SHARP4', 'D5': 'A_SHARP4', 'E5': 'L5_LEADING', 'F5': 'C_SHARP5',
       'G5': 'D_SHARP5', 'A5': 'F5', 'REST': 'REST'}
out = ['; ---- music ----', '; The leading tone: C5 (541 Hz) is 36 cents flat for this key',
       '.macro L5_LEADING duration',
       '.byte 27,4,MUSIC_VOLUME,duration   ; 561 Hz',
       '.endmacro',
       '',
       '; Pussy Cat, Pussy Cat (J. W. Elliott, 1870)', 'l5_music:']
for i, n in enumerate(song):
    if len(n) == 1:
        out.append(n[0]); continue
    p, d = n
    nxt = next((m for m in song[i + 1:] if len(m) == 2), None)
    frames = d * E
    if p != 'REST' and nxt and nxt[0] == p:
        out.append(f'{KEY[p]} {frames - GAP}')
        out.append(f'REST {GAP}')
    else:
        out.append(f'{KEY[p]} {frames}')
out.append('END_MUSIC l5_music')
print('\n'.join(out))
