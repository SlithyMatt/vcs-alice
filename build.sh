#!/bin/sh

cl65 -t atari2600 -C atari2600_32k.cfg -o alice.bin -l alice.list alice.asm

# Debug ROM that boots straight into level 3
cl65 -t atari2600 -C atari2600_32k.cfg --asm-define START_LEVEL3=1 -o alice_level3.bin -l alice_level3.list alice.asm

# Debug ROM that boots straight into level 4
cl65 -t atari2600 -C atari2600_32k.cfg --asm-define START_LEVEL4=1 -o alice_level4.bin -l alice_level4.list alice.asm

# Debug ROM that boots straight into level 5
cl65 -t atari2600 -C atari2600_32k.cfg --asm-define START_LEVEL5=1 -o alice_level5.bin -l alice_level5.list alice.asm

# Debug ROM that boots straight into level 6
cl65 -t atari2600 -C atari2600_32k.cfg --asm-define START_LEVEL6=1 -o alice_level6.bin -l alice_level6.list alice.asm

# Debug ROM that boots straight into level 7
cl65 -t atari2600 -C atari2600_32k.cfg --asm-define START_LEVEL7=1 -o alice_level7.bin -l alice_level7.list alice.asm

# Debug ROM that boots straight into level 8
cl65 -t atari2600 -C atari2600_32k.cfg --asm-define START_LEVEL8=1 -o alice_level8.bin -l alice_level8.list alice.asm

# Debug ROM that boots straight into the final screen
cl65 -t atari2600 -C atari2600_32k.cfg --asm-define START_FINAL=1 -o alice_final.bin -l alice_final.list alice.asm
