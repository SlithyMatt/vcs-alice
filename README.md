# vcs-alice
"Slithy Games: Alice In Wonderland" for the Atari VCS/2600

![Title Screen](alice_title.png)

## The Levels So Far

### Level 1: Follow the White Rabbit

![Level 1](level1.png)

Chase the White Rabbit across the meadow, jumping up for the bottles along
the way (10 points each). Catch the Rabbit for 100 points.

### Level 2: Down the Rabbit Hole

![Level 2](level2.png)

![Level 2: catching an umbrella](level2_umbrella.png)

As Alice falls down the rabbit hole, catch cakes (25 points) and umbrellas
(200 points), and keep clear of the furniture falling with you.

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

Still to come: more levels with varying gameplay to help Alice make her way
through Wonderland and back home.

The level 1 and 2 screenshots are from Stella; levels 3-5 are from the
simulator in [tools/sim](tools/sim).

## Build Instructions
Install cc65 and put the bin directory in your path. Then, run **build.sh** and a new **alice.bin** will be generated.

**build.sh** also makes debug ROMs that start straight at a later level:
**alice_level3.bin**, **alice_level4.bin** and **alice_level5.bin**.

The [tools](tools) directory has the Python scripts that generate the
sprite, playfield and music tables for levels 3-5, and a small simulator
used to check the kernels' timing and take the screenshots above.

## Installation Instructions
Simply open **alice.bin** (either your own build or a [release](https://github.com/SlithyMatt/vcs-alice/releases)) with your favorite Atari 2600 emulator. It will need to be able to support Atari 32k banked ROMs.
