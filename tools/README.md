# Tools

Python 3 scripts (standard library only) used to make and check levels 3-8.

## tables: table generators

Each script draws its sprites, playfield or music as text in Python and
writes the ca65 `.byte` tables for the bank, along with the zero padding,
bottom-first row order and page alignment that the kernels expect. Run them
from the repository root.

| Script | Level | Makes |
| --- | --- | --- |
| `gen_sprites.py [preview.png]` | 3 | the Dodo and the Mouse |
| `gen_race.py sprites.inc [preview.png]` | 3 | Alice, the seagulls, the crabs and the jump arcs |
| `gen_level4.py sprites.inc [preview.png]` | 4 | Alice, the smoke shapes, the launch sequence; the Caterpillar's zone tables go to `./level4_zone.txt` |
| `gen_level5.py sprites.inc out.txt [seed]` | 5 | Alice, the Cheshire Cat, the forest and the Cat's flight path |
| `gen_l5_music.py` | 5 | "Pussy Cat, Pussy Cat" |
| `gen_level6.py out.txt [seed]` | 6 | the Hatter, the March Hare, the Dormouse, Alice from behind, the thrown things, the table and the woods, the flight and the Hatter's throws |
| `gen_l6_music.py` | 6 | "Twinkle, Twinkle, Little Bat" |
| `gen_level7.py sprites.inc out.txt` | 7 | the Queen and her flamingo, Alice (also carrying her flamingo), the flamingo and the hedgehog, the hedge, the wickets and the stake |
| `gen_level8.py sprites.inc alice.asm out.txt` | 8 | the court (tapestries, thrones, hearts, the King and the Queen), the cards, Alice, the tart, the floor, Alice's jump; the end screen's trees (from level 1), Alice's sister and "WAKE UP, ALICE" |
| `splice.py bank.asm generated.txt ...` | 5-8 | puts generated sections into the bank |

The level 3 and 4 scripts print their tables to stdout; those were pasted
into `alice_bank2.asm` and `alice_bank3.asm`, and the scripts still
reproduce them exactly.

Level 5's, 6's, 7's and 8's tables live in marked regions of
`alice_bank4.asm` to `alice_bank7.asm` (`; >>> generated: NAME` to
`; <<< generated: NAME`), and `splice.py` replaces them:

```sh
python3 tools/tables/gen_level5.py sprites.inc /tmp/level5.txt
python3 tools/tables/gen_l5_music.py > /tmp/music.txt
python3 tools/tables/splice.py alice_bank4.asm /tmp/level5.txt /tmp/music.txt

python3 tools/tables/gen_level6.py /tmp/level6.txt
python3 tools/tables/gen_l6_music.py > /tmp/music6.txt
python3 tools/tables/splice.py alice_bank5.asm /tmp/level6.txt /tmp/music6.txt

python3 tools/tables/gen_level7.py sprites.inc /tmp/level7.txt
python3 tools/tables/splice.py alice_bank6.asm /tmp/level7.txt

python3 tools/tables/gen_level8.py sprites.inc alice.asm /tmp/level8.txt
python3 tools/tables/splice.py alice_bank7.asm /tmp/level8.txt
./build.sh
```

`gen_level5.py` also prints a report on the Cat's path: how many dips come
in the first 30 seconds, how many frames each stays within Alice's reach,
and when a simple model of a player chasing him makes the 10th touch. The
path's tuning (waypoint pattern, timing, speed, random seed) can be changed
with environment variables; see the script's docstring.

`gen_level6.py` lays out the tables the level 6 kernel reads by line at
fixed addresses at the end of the bank, so that none of those reads crosses
a page, and prints how many throws come in the 60 seconds. The throws are
drawn from a seeded random sequence (teapots and teacups aimed near Alice,
cakes to one side, getting faster), and the art is text in the script. It
also makes the tables for the hit test, which carries each thing's path on
down through Alice's rows and checks it against her pixels.

`gen_level7.py` draws the croquet ground's playfield into two tables read
by line at $DE00 and $DF00 (the ends of those pages hold data the bank
defines in its `L7_FILL_A` and `L7_FILL_B` macros), and pads every sprite
to the height of the one mask they are all read through.

`gen_level8.py` draws the court a band at a time. Each band counts its own
lines, so its tables are short. The script lays out all the bank's data
itself, at a fixed address at the end of the bank: each table read by line
goes where no read from it crosses a page, and blocks that can go anywhere
fill the gaps. The tart and mask block goes last, because Alice's sprite
reads run past her tables and must never reach the bank switch addresses
at $FFF4. The tart is one missile, a single run of 1, 2, 4 or 8 pixels per
line from its left edge; to keep its shape symmetric, a second table moves
it sideways a line at a time with HMM1. The script checks that the
tapestries and thrones stay clear of the gap where the kernel changes the
playfield colour in mid-line. It takes the trees for the end screen from
level 1's playfield in `alice.asm`, and lays out "WAKE UP," and "ALICE" in
5x7 letters as the six 8-pixel columns of a 48-pixel sprite kernel.

## sim: simulator

`sim.py` is a small cycle-counting simulator for this ROM: a 6502, F4
bank switching, the RIOT timer and enough of the TIA to draw frames,
detect the collisions the game uses and count scanlines. It is not an
emulator for playing; it is for checking that every frame is exactly 262
lines, for seeing a frame without Stella, and for playing a level
automatically with one of the autopilots. It also models missiles and
vertical delay, which level 8 and the end screen use.

```sh
# 600 frames of level 5 with the autopilot; save frames 100 and 300
AUTO5=1 python3 tools/sim/sim.py alice_level5.bin 0 1000 600 100,300 /tmp/out
# the scanline count of each frame is printed; all should be 262
python3 tools/sim/screenshot.py /tmp/out/frame300.png level5.png
```

See the docstring at the top of `sim.py` for the input and debugging
options (scripted joystick input, the level 3-8 autopilots, per-frame
state traces). `screenshot.py` crops a frame to the visible picture and
scales it like the README's Stella captures; `pngio.py` reads and writes
the frame images.
