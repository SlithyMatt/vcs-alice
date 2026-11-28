#!/usr/bin/env python3
"""Turn a sim.py frame into a screenshot like the README's Stella captures.
Usage: screenshot.py frameN.png out.png

Keeps the 192 visible lines with a black border of BORDER lines above and
below, and scales each pixel 6x3 (960 pixels wide)."""
import os, sys
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from pngio import load, save

FIRST_VISIBLE = 40      # 3 lines of VSYNC + 37 of vertical blank
BORDER = 12

rows = load(sys.argv[1])
black = [(0, 0, 0)] * 160
pic = [black] * BORDER + rows[FIRST_VISIBLE:FIRST_VISIBLE + 192] + [black] * BORDER
save(sys.argv[2], pic, 6, 3)
