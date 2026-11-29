.ifndef RAM_INC
RAM_INC = 1

; RAM Variables
PTR1        = $80 ; scratch pointer address
PTR2        = $82 ; scratch pointer address
FRAME_CTR   = $84
OFFSET      = $85
JUMP_CD     = $86
RELEASED    = $87
START       = $88
COUNTER     = $89
PF0_R       = $8A
PF1_R       = $8B
PF2_R       = $8C
SCORE_1     = $8D
SCORE_100   = $8E
SCORE_10K   = $8F
SCORE_PF0   = $90 ; 5 bytes
SCORE_PF1   = $95 ; 5 bytes
SCORE_PF2   = $9A ; 5 bytes
SHOW_BL     = $9F
SHOW_M0     = $A0
SHOW_M1     = $A1
DEAD        = $A2
LAST        = $A3
INDEX       = $A4
HIDE_CAKE_12 = SHOW_BL
HIDE_CAKE_34 = SHOW_M0
HIDE_UMBRELLA = SHOW_M1
LINE        = $A5
HEIGHT      = $A6
MUSIC_PTR   = $A7 ; music pointer address
MUSIC_CTR   = $A9
SFX_PTR     = $AA ; sound effect pointer address
SFX_CTR     = $AC
WINNING     = $AD
; Level 3
DODO_PTR    = $AE ; dodo graphics pointer
MOUSE_PTR   = $B0 ; mouse graphics pointer
MOUSE_X     = $B2 ; mouse horizontal position
MOUSE_DIR   = $B3 ; 0 = walking right, 8 = walking left (REFP1 value)
ALICE_X     = $B4
ALICE_REFP  = $B5 ; 0 = facing right, 8 = facing left (REFP0 value)
ALICE_JT    = $B6 ; jump timer, 0 = on the ground
ALICE_PTR   = $B7 ; Alice graphics pointer (pre-offset by her height)
ALICE_CPTR  = $B9 ; Alice colors pointer (pre-offset by her height)
ALICE_COARSE = $BB ; RESP0 delay loop count for Alice
ALICE_FINE  = $BC ; HMP0 value for Alice
GULL_X      = $BD ; first seagull; the second is 64 pixels to the right
GULL_JT     = $BE ; seagull jump timer
GULL_PTR    = $BF
GULL_CPTR   = $C1
CRAB_X      = $C3 ; first crab; the second is 64 pixels to the right
CRAB_PTR    = $C4
CRAB_CPTR   = $C6
CRAB_COARSE = $C8
CRAB_FINE   = $C9
MOUSE_COARSE = $CA
MOUSE_FINE  = $CB
L3_T0       = $CC ; kernel temporaries
L3_T1       = $CD
ALICE_MOVING = $CE ; joystick direction: 1 = right, $FF = left, 0 = none
RACE_CTR    = $CF ; frame counter for the racers (stops when they freeze)
CRABS_JUMPED = $D0 ; crabs jumped since Alice last died
WON         = $D1 ; nonzero once Alice has won the race
CRAB_LAST_D = $D2 ; 2 bytes: last (crab - Alice) mod 160 for each crab
L3_EXIT     = $D4 ; countdown to the next level after taking the thimble
L3_BALL_COLOR = $D5 ; thimble color, or the beach color to hide it
; Level 4 (also uses ALICE_*, L3_T0, DEAD, RELEASED from level 3)
SMOKE_PTR   = GULL_PTR ; smoke shape pointer (pre-offset by its height)
MOUTH_PTR   = GULL_CPTR ; Caterpillar's mouth/hand pointer
TIMER_PF2   = $D6 ; 5 bytes: timer digits for the right half of PF2
L4_TIMER    = $DB ; seconds left, BCD
TIMER_FRAMES = $DC ; frames left in the current second
SMOKE_X     = $DD ; 0 = no shape in the air
SMOKE_Y     = $DE ; Y of the shape's bottom (blank) row
SMOKE_TARGET = $DF ; flight height (SMOKE_Y)
SMOKE_TYPE  = $E0 ; 0-3 good (O, R, U, mushroom), 4-5 bad (ghost, crocodile)
SMOKE_IDX   = $E1 ; next entry in smoke_sequence
SMOKE_TIMER = $E2 ; frames to the next launch
L4_CATCHES  = $E3 ; good shapes caught since the level (re)started
L4_STATE    = $E4
MOUTH_TIMER = $E5 ; frames left with the Caterpillar's mouth open
; Level 5 (also uses ALICE_*, L3_T0/L3_T1, DEAD, RELEASED, TIMER_PF2,
; TIMER_FRAMES from levels 3 and 4)
CAT_PTR     = SMOKE_PTR ; Cheshire Cat graphics pointer (pre-offset by CAT_Y)
CAT_CPTR    = MOUTH_PTR ; Cheshire Cat colors pointer
CAT_X       = SMOKE_X
CAT_Y       = SMOKE_Y   ; Y of the Cat's bottom (blank) row
CAT_XF      = SMOKE_TARGET ; fractions of CAT_X and CAT_Y (8.8)
CAT_YF      = SMOKE_TYPE
CAT_SEG     = SMOKE_IDX ; current segment of the Cat's path
CAT_TICK    = MOUTH_TIMER ; frames into the segment (low 4 bits)
CAT_GRAY    = SMOKE_TIMER ; 0 = blue (can be touched), else gray
L5_TOUCHES  = L4_CATCHES
L5_STATE    = L4_STATE
L5_TIMER    = L4_TIMER  ; seconds left, BCD
; Level 6 (also uses ALICE_X, ALICE_PTR, ALICE_COARSE, ALICE_FINE,
; ALICE_MOVING, L3_T0/L3_T1, DEAD, TIMER_PF2, TIMER_FRAMES from levels 3-5)
HAT_PTR     = DODO_PTR  ; the Hatter's graphics (pre-offset by band A's bottom)
OBJ_PTR     = MOUSE_PTR ; the thrown object's graphics (pre-offset by its bottom row)
OBJ_X       = MOUSE_X   ; its left edge
OBJ_TYPE    = MOUSE_DIR ; 0 teapot, 1 teacup, 2 cake, 3 watch; $FF none
OBJ_CX      = ALICE_REFP ; its centre
OBJ_T       = ALICE_JT  ; time in the air, in quarter steps (64 steps)
ALICE_PTR2  = ALICE_CPTR ; Alice's right half (ALICE_PTR is her left half)
MASK_PTR    = GULL_X    ; 2 bytes: the object's mask (pre-offset by its bottom row)
DORM_PTR    = GULL_PTR  ; the Dormouse's graphics (pre-offset by band B's bottom)
OBJ_DX      = GULL_CPTR ; where it is aimed, from the Hatter's hand (signed)
OBJ_SPEED   = GULL_CPTR+1 ; quarter steps a frame
OBJ_Y       = CRAB_X    ; its centre line (Y)
HARE_PTR    = CRAB_PTR  ; the March Hare's graphics (pre-offset by band B's bottom)
THROW_IDX   = CRAB_CPTR ; next entry in the throw tables
THROW_WAIT  = CRAB_CPTR+1 ; frames to the next throw
ARM_TIMER   = CRAB_COARSE ; frames left with the Hatter's arm thrown forward
HARE_LOOK   = CRAB_FINE ; 0 = at Alice, 1 = up at the Hatter
OBJ_NUSIZ   = MOUSE_COARSE ; NUSIZ0 for the object (double width when near)
ALICE_FINE1 = MOUSE_FINE ; HMP1 for Alice's right half
L6_STATE    = L4_STATE
L6_TIMER    = L4_TIMER  ; seconds left, BCD
LANDED      = CRABS_JUMPED ; 1: it has landed; 2: l6_judge is part way
PATH_XF     = WON       ; the landed thing's path carried on past Alice: x (8.8)
PATH_X      = CRAB_LAST_D
PATH_SF     = CRAB_LAST_D+1 ; its step a row (8.8, signed)
PATH_S      = L3_EXIT
PATH_B      = L3_BALL_COLOR ; x less this = its right edge from Alice's left edge
PATH_LIM    = SMOKE_X   ; below this, it is level with her
PATH_W1     = SMOKE_Y   ; its width - 1
PATH_M      = SMOKE_TARGET ; mask scratch
PATH_ROW    = SMOKE_TYPE ; the next row to test (counting the steps before her)
PATH_N      = MOUTH_TIMER ; rows left to test this frame
; Level 7 (also uses L3_T0/L3_T1, TIMER_PF2, TIMER_FRAMES from levels 3-6)
P0_GFX      = $AE ; P0 (the Queen, Alice): graphics, mask and colours,
P0_MSK      = $B0 ; each pre-offset by her bottom row (Y)
P0_COL      = $B2
P1_GFX      = $B4 ; P1 (flamingo, hedgehog): graphics and mask, the same way
P1_MSK      = $B6
R_VEC       = $B8 ; the kernel's code for line 114 (P1 moved, or not)
A7_X        = $BA ; P0's left edge
A7_YB       = $BB ; and bottom row (Y)
A7_REFP     = $BC ; 0 = facing right, 8 = facing left
O7_X        = $BD ; P1's left edge
O7_YB       = $BE ; and bottom row (Y)
O7_REFP     = $BF
HH_COARSE   = $C0 ; the Queen's hedgehog, placed on line 114: RESP1 loop count
HH_FINE     = $C1 ; and HMP1 (0 when P1 is not moved)
L7_TICK     = $C2 ; frames left in a timed state
BALL_X7     = $C3 ; the Queen's hedgehog: x (8.8)
BALL_XF     = $C4
BALL_V      = $C5 ; and speed (8.8)
BALL_VH     = $C6
O7_HX       = $C7 ; the flamingo's or hedgehog's heading: -1, 0, 1 in x
O7_HY       = $C8 ; and in Y
O7_TURN     = $C9 ; frames to its next change of heading
RAND7       = $CA
A7_MOVING   = $CB ; nonzero while the joystick moves Alice
O7_COLOR    = $CE ; COLUP1
O7_KIND     = $CF ; P1 frame of what Alice is chasing (flamingo, hedgehog)
B7_GFX      = $D0 ; the Queen's hedgehog: P1's graphics and mask below line 115
B7_MSK      = $D2
BALL_YB7    = $D4 ; and its bottom row (Y)
O7_ACC      = $D5 ; the flamingo's or hedgehog's steps (its speed is added)
L7_BEST     = $E6 ; l7_heading: the best way so far,
L7_SCORE    = $E7 ; how far from Alice it leads,
L7_DIR      = $E8 ; the way being tried
L7_N        = $E9 ; and how many are left
R1_COL      = $EA ; COLUP1 from line 114
L7_CLAMP    = $EB ; l7_heading: how far from Alice the way being tried leads,
L7_FX       = $EC ; and where it leads
L7_FY       = $ED
L7_SIDE     = $EE
L7_TURN_NEXT = $EF ; O7_TURN once the way is chosen
L7_CALL     = $DD ; frames to the flamingo's honk or the hedgehog's snuffle
L7_BUMP     = $DE ; nonzero while Alice is against a wicket (one clank)
L7_WALLED   = $DF ; l7_walk: she was stopped by a wicket this frame
L7_STATE    = L4_STATE
L7_TIMER    = L4_TIMER  ; seconds left, BCD
; Level 8 (also uses L3_T0/L3_T1, TIMER_PF2, TIMER_FRAMES from levels 3-7)
P8_GFX      = $AE ; Alice: graphics, mask and colours, each pre-offset by
P8_MSK      = $B0 ; her bottom row (Y in her band)
P8_COL      = $B2
TG3         = $B4 ; the tart (ENAM1 and NUSIZ1) in band K3, pre-offset the same way
TG5         = $B6 ; and in band K5
Q8_PTR      = $B8 ; the Queen's frame
H8_PTR      = $BA ; the suits: heart, club, diamond, spade (or none)
C8_PTR      = $BC
D8_PTR      = $BE
S8_PTR      = $C0
C8_PF1L     = $C2 ; the cards' playfield: the heart (PF1, left),
C8_PF2L     = $C3 ; the club (PF2, left),
C8_PF2R     = $C4 ; the diamond (PF2, right)
C8_PF1R     = $C5 ; and the spade (PF1, right)
A8_X        = $C6 ; Alice's left edge
A8_REFP     = $C7 ; 0 = facing right, 8 = facing left
A8_JT       = $C8 ; frames into her jump, 0 = on the floor
A8_MOVING   = $C9 ; nonzero while the joystick moves her
A8_COARSE   = $CA ; RESP0 loop count for her (line R3)
A8_FINE     = $CB ; and HMP0
T8_L        = $CE ; the tarts (2 each): the line of the bottom row (8.8),
T8_LF       = $D0
T8_ON       = $D2 ; nonzero while in the air
T8_V        = $D4 ; the speed of the last thrown, lines a frame (8.8)
T8_VH       = $D5
T8_X        = $E6 ; x (8.8)
T8_XF       = $E8
T8_VX       = $EA ; the step across each line (8.8, signed)
T8_VXH      = $EC
T8_SX       = $EE ; the tart drawn this frame: x,
T8_SHOWN    = $EF ; and nonzero if there is one
T8_SLOT     = INDEX ; l8_tart: the slot thrown into
D8_STOP     = HEIGHT ; l8_parts: the digit part to stop at
TH3         = $A0 ; the tart's moves (HMM1) in band K3, and in K5
TH5         = $A2 ; (the same distance after TG3, TG5 as the moves from the shape)
L8_TIMER    = L4_TIMER  ; seconds left, BCD
T8_WAIT     = $DD ; frames to the Queen's next throw
Q8_FRAME    = $DF ; the Queen: 0 at rest, 1 tart held up, 2 thrown
Q8_TICK     = $E0 ; frames left in her throw
CARDS8      = $E1 ; cards taken (bits 0-3: heart, club, diamond, spade)
L8_TICK     = $E2 ; frames left in a timed state
RAND8       = $E3
L8_STATE    = L4_STATE
A8_YB       = $E5 ; Alice's bottom row (Y in band K5)


.endif
