# vcs-alice
"Slithy Games: Alice In Wonderland" for the Atari VCS/2600

![Title Screen](alice_title.png)

## The Levels

### Level 1: Follow the White Rabbit

![Level 1](level1.png)

Chase the White Rabbit across the meadow, jumping up for the bottles along
the way (10 points each). Catch the Rabbit for 100 points.

### Level 2: Down the Rabbit Hole

![Level 2](level2.png)

![Level 2: catching an umbrella](level2_umbrella.png)

As Alice falls down the rabbit hole, catch cakes (25 points) and get the umbrella (200 points) to land safely.

### Level 3: The Caucus Race

![Level 3](level3.png)

Alice runs the Caucus Race on an island, watched over by the Dodo and the
Mouse. Keep pace between two seagulls racing left to right, and jump the crabs
scuttling the other way (50 points each). Touching a gull or a crab sends
Alice back to the start with her score reset. Jump 10 crabs to win, then
jump up to take the thimble from the Dodo (100 points).

### Level 4: Advice from a Caterpillar

![Level 4](level4.png)

The Caterpillar sits on his mushroom blowing smoke shapes that drift over
Alice's head. Jump up to catch the letters W, H, O, R and U and the
mushrooms (100 points each), but don't touch the ghosts or the crocodiles.
Collect 1000 points before the 60-second timer runs out.

### Level 5: The Cheshire Cat

![Level 5](level5.png)

The Cheshire Cat's grinning head floats about a dark forest, now and then
drifting low enough for Alice to jump up and touch him (100 points). Each
touch turns him gray until he floats out of reach. Touch him 10 times in
30 seconds to win.

### Level 6: A Mad Tea Party

![Level 6](level6.png)

At the far end of the tea table, the Mad Hatter throws teapots, teacups and
cakes at Alice, while the March Hare watches each one fly and the Dormouse
dozes off. Catch the cakes (100 points each), but keep out of the way of the
teapots and teacups: being hit sends Alice back to the start with her score
reset. Last 60 seconds, then catch the Hatter's pocket watch (200 points).

### Level 7: Croquet with the Queen

![Level 7](level7.png)

The Queen of Hearts plays first, hitting her hedgehog with her flamingo
through the wickets up to the stake. Then it is Alice's turn: in 20 seconds
she has to catch her flamingo (1000 points), then her hedgehog, which
appears across a wicket from her. Catch it and she knocks it off past the
stake (2000 points). The flamingo and the hedgehog can run through the
wickets, but Alice has to go round them. If the time runs out, she loses
her score and starts her turn again.

### Level 8: The Trial

![Level 8](level8.png)

The King and Queen of Hearts preside from their thrones, between white
tapestries hung with red hearts. Below them hang four cards: a heart, a
club, a diamond and a spade. In 30 seconds, Alice has to jump up and take
all four (2250 points each) while the Queen throws cherry tarts at her,
up to two at a time (they flicker when there are two). Once
Alice leaves the floor she can't change direction until she lands. If a tart
hits her, or the time runs out, she loses her score and the trial starts
again.

### The End

![The end](final.png)

With the fourth card, Alice wakes up on the bank beside her sister, under
the trees where it all began. Press fire to play again.

The level 1 and 2 screenshots are from Stella; levels 3-8 and the end are
from the simulator in [tools/sim](tools/sim).

## Build Instructions
Install cc65 and put the bin directory in your path. Then, run **build.sh** and a new **alice.bin** will be generated.

**build.sh** also makes debug ROMs that start straight at a later level:
**alice_level3.bin** to **alice_level8.bin**, and **alice_final.bin**,
which starts at the end screen.

The [tools](tools) directory has the Python scripts that generate the
sprite, playfield and music tables for levels 3-8, and a small simulator
used to check the kernels' timing and take the screenshots above.

## Installation Instructions
Simply open **alice.bin** (either your own build or a [release](https://github.com/SlithyMatt/vcs-alice/releases)) with your favorite Atari 2600 emulator. It will need to be able to support Atari 32k banked ROMs.
