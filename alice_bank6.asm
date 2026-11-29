.ifndef VSYNC
.include "atari2600.inc"
.endif
.include "bank.inc"
.include "ram.inc"
.include "sprites.inc"
.include "playfield.inc"

.org $D000
.segment "BANK6"
Reset6:
   bit BANK0
   nop
   nop
   nop
jump_b6_b1:
   bit BANK1
   nop
   nop
   nop
jump_b6_b2:
   bit BANK2
   ; Bank 6 entry: bank 5 arrives at offset 39, the level 7 debug ROM's
   ; bank 0 anywhere from offset 15
.repeat 24
   nop
.endrepeat
.assert * - Reset6 = 39, error, "bank 6 entry misplaced"
.if .defined(START_LEVEL8) .or .defined(START_FINAL)
   jmp jump_b6_b7                ; debug builds: on to level 8
.else
   jmp start_bank6
.endif
jump_b6_b7:
   bit BANK7

   ; Graphics Data

digits1_6:
   DIGITS_1

digits02_6:
   DIGITS_02

; Level 7: Croquet with the Queen
;
; The croquet ground: the hedge at the far side, hung with hearts, and the
; grass, with two wickets and, at the right end, the stake. The Queen of
; Hearts plays first: with her flamingo upside down in front of her, she
; hits her hedgehog through the wickets up to the stake, and is gone. Then
; Alice starts at the far left, and her flamingo runs off from between
; the far wicket and the stake: in 20 seconds she has to catch it, by
; touching it (1000 points), then her hedgehog, which appears across a
; wicket from her (she knocks it off past the stake: 2000 points). Both can run through the wickets; Alice
; has to go round them. If the time runs out, her score is lost and she
; starts her turn again.
;
; Visible scanline map (Y = 192 - line):
;   0-17     score (left) and timer (right): digits on lines 8-17
;  18        the hedge starts; the first line is loaded
;  19-55     the hedge (COLUBK) and its hearts (PF1, PF2)
;  56-99     the grass, and the high wicket (PF2, x 72-87, lines 75-90)
;  100-112   the stake (PF0, x 148-155)
;  113-115   the playfield stays as it is: in the Queen's shot, P1 is moved
;            from her flamingo to her hedgehog on line 114, and its
;            pointers are changed on line 115
;  116-132   the wickets across (PF2, white, lines 117-132) and the stake
;            (COLUPF late in the line)
;  133-191   the grass, and the low wicket (PF2, x 72-87, lines 160-175)
; P0 (the Queen, Alice) and P1 (a flamingo, a hedgehog) can be anywhere from
; line 19 down. Both are read through a mask so that their graphics need
; no zero padding; P1 is vertically delayed, so that its graphics can be
; stored at any time in the line before, and has one colour. Every line
; from 18 down starts with an HMOVE (the black strip down the left edge),
; so that the one that moves P1 on line 115 leaves no notch.
;
; The regions between "; >>> generated: NAME" and "; <<< generated: NAME"
; come from tools/tables/gen_level7.py (see
; tools/README.md): change those scripts and splice their output back in.

L7_VBLANK_TIM   = 43
L7_OSCAN_TIM    = 35
L7_TIME         = $20       ; seconds, BCD
L7_ALICE_MIN_X  = 8
L7_ALICE_MAX_X  = 152
L7_OBJ_MIN_X    = 8
L7_OBJ_MAX_X    = 148
L7_YB_MIN       = 2         ; bottom rows (Y): line 190
L7_YB_MAX       = 128       ; line 64
L7_YB_MID       = (L7_YB_MIN + L7_YB_MAX) / 2
L7_FIRST_CALL   = 40        ; frames to the flamingo's first honk
L7_GRACE        = 30        ; frames before what she chases can be caught
L7_TURN_MASK    = $1F       ; frames between changes of heading: 16-47,
L7_TURN_MIN     = $10
L7_NEAR_TURN    = $0F       ; or 8-15 when Alice is near
L7_NEAR_TURN_MIN = $08
L7_NEAR         = 64        ; she is near within this, across and up or down
L7_LOOK         = 40        ; how far ahead it looks, to choose its way
L7_TRIES        = 3         ; ways it tries in a vertical blank
L7_ROOM         = 16        ; and how much it likes room from the sides,
L7_W_BONUS      = 24        ; and likes ending across a wicket from her,
L7_W_NEAR       = 8         ; near the wickets' line
L7_ALICE_H      = 18        ; Alice can't overlap a wicket at all: her
L7_WICKET_H     = 16        ; height and a wicket's (rows)
L7_STAKE_X      = 148
L7_FLAM_START_X = (L7_W2_X + 16 + L7_STAKE_X) / 2 - 4 ; between the far
                            ; wicket and the stake
L7_HOG_LEFT_X   = L7_W1_X - 16 ; the hedgehog appears across a wicket from her
L7_HOG_RIGHT_X  = L7_W2_X + 24
L7_FLAM_AMBLE   = 192       ; speeds, /256 pixels a frame (Alice: 256):
L7_FLAM_RUN     = 320       ; the flamingo ambles away, and runs when she
L7_HOG_AMBLE    = 256       ; is near; the hedgehog is quicker
L7_HOG_RUN      = 384
L7_BALL_V0      = 670       ; the Queen's shot: speed (8.8)
L7_BALL_DEC     = 7         ; and slowing, a frame
L7_SWING_FRAMES = 20
L7_FLY_STEP     = 4         ; pixels a frame, off past the stake
L7_OFF_X        = 152       ; past this, it is gone
L7_WIN_FRAMES   = 60
L7_OUT_FRAMES   = 90
L7_P1_FLAM      = 3         ; P1 frames
L7_P1_HOG       = 5
L7_P1_BALL      = 7

; L7_STATE
L7_Q_READY      = 0         ; the Queen, about to play
L7_Q_BACK       = 1         ; her flamingo swung back
L7_Q_ROLL       = 2         ; her hedgehog rolls up to the stake
L7_Q_DONE       = 3
L7_Q_GONE       = 4         ; only the wickets are left
L7_FLAMINGO     = 5         ; Alice chases her flamingo
L7_HEDGEHOG     = 6         ; then her hedgehog
L7_HIT          = 7         ; she has hit it
L7_WON          = 8
L7_OUT          = 9         ; out of time
L7_STARTING     = $FF

; >>> generated: constants
L7_TOP_Y = 173
L7_GRASS_Y = 136
L7_STAKE_Y = 92
L7_G1_END_Y = 79
L7_S_END_Y = 59
L7_R_Y = 78
L7_MASK_H = 24
L7_QUEEN_X = 12
L7_FLAM_X = 17
L7_BALL_X = 22
L7_BALL_STOP_X = 139
L7_QUEEN_YB = 79
L7_FLAM_YB = 79
L7_BALL_YB = 65
L7_PATH_YB = 60
L7_ALICE_START_X = 8
L7_ALICE_START_YB = 60
L7_HEDGE = $C2
L7_GRASS = $C8
L7_HEART = $44
L7_WICKET = $0E
L7_FLAM_COLOR = $4A
L7_HOG_COLOR = $F4
L7_SCORE_COLOR = $46
L7_R_STAKE = $44
L7_W1_X = 52
L7_W2_X = 92
L7_W_YB = 60
; <<< generated: constants

; (Ahead of the kernel, so that its loops fall in pages of their own)

; Data kept in the ends of the pages of pf7_a and pf7_b (see the generated
; pages, which use these)
.macro L7_FILL_A
l7_honk_sfx:
.byte 12,1,8,6
.byte 0,0,0,5
.byte 14,1,6,10
STOP_SFX

l7_clank_sfx:
.byte 1,12,12,2
.byte 2,4,8,3
.byte 1,12,4,4
END_SFX

; Carry set if the place L7_FX, L7_FY is near a wicket's foot, with that
; wicket between it and Alice, who would have to go round (X kept)
l7_across:
   ldy #3
@wicket:
   lda L7_FY
   sec
   sbc wick_yb,y
   clc
   adc #L7_W_NEAR
   cmp #2 * L7_W_NEAR + 1
   bcs @next
   lda L7_FX                     ; either side of its middle from her?
   cmp wick_m,y
   lda #0
   rol
   sta L7_SIDE
   lda A7_X
   cmp wick_m,y
   lda #0
   rol
   eor L7_SIDE
   bne @yes
@next:
   dey
   bpl @wicket
   clc
   rts
@yes:
   sec
   rts

; The 8 ways, and L7_LOOK pixels (lines) along each
way_x:  .byte 1, 1, 0, $FF, $FF, $FF, 0, 1
way_y:  .byte 0, 1, 1, 1, 0, $FF, $FF, $FF
look_x: .byte L7_LOOK, L7_LOOK, 0, <-L7_LOOK, <-L7_LOOK, <-L7_LOOK, 0, L7_LOOK
look_y: .byte 0, L7_LOOK, L7_LOOK, L7_LOOK, 0, <-L7_LOOK, <-L7_LOOK, <-L7_LOOK

; Speeds (8.8): flamingo near, far; hedgehog near, far
flee_lo:
.byte <L7_FLAM_RUN, <L7_FLAM_AMBLE, <L7_HOG_RUN, <L7_HOG_AMBLE
flee_hi:
.byte >L7_FLAM_RUN, >L7_FLAM_AMBLE, >L7_HOG_RUN, >L7_HOG_AMBLE

; Frames in each state of the Queen's shot (from the state before)
q_ticks:
.byte 60, 20, 16, 60, 40

; Sound effects
l7_win_sfx:
.byte 19,4,8,8
.byte 15,4,8,8
.byte 12,4,8,8
.byte 9,4,8,24
END_SFX

.endmacro

.macro L7_FILL_B
l7_catch_sfx:
.byte 12,4,8,4
.byte 9,4,8,4
.byte 7,4,8,8
END_SFX

l7_stop_sfx:
STOP_SFX

l7_swing_sfx:
.byte 8,8,12,2
.byte 3,2,8,3
.byte 6,2,4,4
END_SFX

l7_out_sfx:
.byte 6,8,12,6
.byte 12,8,10,8
.byte 18,12,8,10
.byte 24,12,8,12
.byte 31,12,6,20
END_SFX
.endmacro

start_bank6:
   ; Everything else is set up in the first frame's vertical blank
   ; (l7_setup), so the transition frame keeps its exact length
   lda #L7_STARTING
   sta L7_STATE
   jmp level7

level7:
   sta WSYNC
   lda #2
   sta VBLANK
   sta VSYNC
; 3 scanlines of VSYNC
   sta WSYNC
   sta WSYNC
   sta WSYNC
   lda #0
   sta VSYNC
   lda #L7_VBLANK_TIM
   sta TIM64T

; 37 scanlines of vertical blank, timed by RIOT
   inc FRAME_CTR
   lda L7_STATE
   cmp #L7_STARTING
   bne :+
   jsr l7_setup
:  lda O7_TURN                   ; what Alice chases picks a new way
   bne :+
   lda L7_STATE
   cmp #L7_FLAMINGO
   beq @heading
   cmp #L7_HEDGEHOG
   bne :+
@heading:
   jsr l7_heading
:  jsr l7_prepare

   lda A7_X
   ldy #0
   jsr l7_vb_pos
   lda O7_X
   ldy #1
   jsr l7_vb_pos
   sta WSYNC
   sta HMOVE
   lda #0
   sta NUSIZ0
   sta NUSIZ1
   sta CTRLPF                    ; the score is not reflected
   sta GRP1
   sta GRP0
   lda A7_REFP
   sta REFP0
   lda O7_REFP
   sta REFP1
   lda O7_COLOR
   sta COLUP1
   ldx L7_STATE                  ; P1's colour from line 114: the Queen's
   cpx #L7_Q_GONE                ; hedgehog's in her shot
   bcs :+
   lda #L7_HOG_COLOR
:  sta R1_COL
   lda #1
   sta VDELP1
   sta HMCLR                     ; 45: no motion for the strip's HMOVEs
   sta CXCLR                     ; collisions from the screen about to be drawn

@vblank_wait:
   lda INTIM
   bne @vblank_wait
   sta WSYNC
   sta VBLANK                    ; A = 0: start drawing

; 192 visible scanlines
   ; lines 0-7: black, above the digits
   sta COLUBK
   sta PF0
   sta PF1
   sta PF2
   lda #L7_SCORE_COLOR
   sta COLUPF
   ldx #8
@above_score:
   sta WSYNC
   dex
   bne @above_score

   ; lines 8-17: score (PF1, PF2 left, PF0 right) and timer (PF2 right),
   ; as in levels 4-6
   ldx #0
   ldy #2
@digit_line:
   lda SCORE_PF1,x
   sta PF1                       ; 12
   lda SCORE_PF2,x
   sta PF2                       ; 19
   lda SCORE_PF0,x
   DELAY 8
   sta PF0                       ; 34: right PF0 (the score's last digit)
   lda #0
   nop
   sta PF1                       ; 41: blank right PF1
   lda TIMER_PF2,x
   nop
   nop
   sta PF2                       ; 52: right PF2 = timer
   lda #0
   sta PF0                       ; 57: right PF0 already drawn
   dey
   bne @same_row
   inx
   ldy #2
@same_row:
   sta WSYNC
   cpx #5
   bne @digit_line
   jmp l7_kernel

; A random number (8-bit Galois LFSR)
l7_rand:
   lda RAND7
   lsr
   bcc :+
   eor #$B4
:  sta RAND7
   rts

; Same as calc_pos in bank 2 (RESPx on cycle 17 + 5 * coarse)
; A = x -> X = coarse (1-11), A = HMxx value
l7_calc_pos:
   cmp #156
   bcc @near
   sbc #141
   bcs @divide
@near:
   adc #19
@divide:
   ldx #0
   sec
@loop:
   inx
   sbc #15
   bcs @loop
   dex
   eor #$FF
   sec
   sbc #7
   asl
   asl
   asl
   asl
   rts

; Same as vb_pos in bank 2: object Y (0 = P0, 1 = P1) to x = A
l7_vb_pos:
   jsr l7_calc_pos
   sta HMP0,y
   sta WSYNC
   DELAY 13
@loop:
   dex
   bne @loop
.assert >@loop = >*, error, "l7_vb_pos loop must not cross a page"
   sta RESP0,y
   rts


; Score and timer digits for the playfield (as in level 6)
l7_digits:
   lda SCORE_10K
   and #$0F
   asl
   asl
   asl
   tax
   ldy #0
:  lda digits1_6,x
   and #$F0
   sta SCORE_PF1,y
   inx
   iny
   cpy #5
   bne :-
   lda SCORE_100
   and #$F0
   lsr
   tax
   ldy #0
:  lda digits1_6,x
   and #$0F
   ora SCORE_PF1,y
   sta SCORE_PF1,y
   inx
   iny
   cpy #5
   bne :-
   lda SCORE_100
   and #$0F
   asl
   asl
   asl
   tax
   ldy #0
:  lda digits02_6,x
   and #$0F
   sta SCORE_PF2,y
   inx
   iny
   cpy #5
   bne :-
   lda SCORE_1
   and #$F0
   lsr
   tax
   ldy #0
:  lda digits02_6,x
   and #$F0
   ora SCORE_PF2,y
   sta SCORE_PF2,y
   inx
   iny
   cpy #5
   bne :-
   lda SCORE_1
   and #$0F
   asl
   asl
   asl
   tax
   ldy #0
:  lda digits02_6,x
   and #$F0
   sta SCORE_PF0,y
   inx
   iny
   cpy #5
   bne :-
   ; timer: tens in the low nibble (left), ones in the high nibble
   lda L7_TIMER
   and #$F0
   lsr
   tax
   ldy #0
:  lda digits02_6,x
   and #$0F
   sta TIMER_PF2,y
   inx
   iny
   cpy #5
   bne :-
   lda L7_TIMER
   and #$0F
   asl
   asl
   asl
   tax
   ldy #0
:  lda digits02_6,x
   and #$F0
   ora TIMER_PF2,y
   sta TIMER_PF2,y
   inx
   iny
   cpy #5
   bne :-
   rts


; ---- lines 114-115 in the Queen's shot (see the field, below) ----
   ; Nothing is drawn on them (GRP1 for lines 114-116 is 0); on line 114
   ; P1 is placed for her hedgehog, 3 cycles later than l7_vb_pos would (the
   ; coarse and fine values are for its x - 9), line 115's HMOVE moves it,
   ; and from there P1 is read through the hedgehog's pointers. As on every
   ; line of the stake, COLUPF is the grass's until the stake's reflection
   ; on the left (x 8-11) has gone by, then the stake's.
l7_q_line_r:
   sta WSYNC
   sta HMOVE                     ; 3
   sta GRP0                      ; 6
   dey                           ; 8
   lda #L7_GRASS
   sta COLUPF                    ; 13
   lda #L7_R_STAKE               ; 15
   ldx HH_COARSE                 ; 18
@coarse:
   dex
   bne @coarse                   ; 17 + 5 * coarse
.assert >@coarse = >*, error, "the hedgehog's positioning loop must not cross a page"
   sta RESP1                     ; 20 + 5 * coarse
   sta COLUPF                    ; 23 + 5 * coarse (coarse <= 9: 68, before
                                 ; the stake at x 148, cycle 72)
   sta WSYNC
   sta HMOVE                     ; 3
   lda #L7_GRASS
   sta COLUPF                    ; 8
   lda #0
   sta GRP0                      ; 13
   lda B7_GFX
   sta P1_GFX
   lda B7_GFX+1
   sta P1_GFX+1
   lda B7_MSK
   sta P1_MSK
   lda B7_MSK+1
   sta P1_MSK+1                  ; 37
   dey
   lda #L7_R_STAKE
   sta COLUPF                    ; 44
   lda (P0_GFX),y                ; (GRP1 for line 116 stays 0)
   and (P0_MSK),y
   sta HMCLR                     ; 59 at most: 24 cycles after the HMOVE
   jmp l7_wickets


; ---- the field ----
; From line 18, every line: Y = the line's Y, A = its GRP0, and GRP1 has
; been stored in the line before (VDELP1). The tables read by Y never
; cross a page; the (indirect),Y reads may, at a cycle each.
.res <($100 - <*), $FF          ; to a page of its own
   ; ---- lines 19-55: the hedge ----
l7_hedge:
   sta WSYNC
   sta HMOVE                     ; 3
   sta GRP0                      ; 6 (and GRP1, through VDELP1)
   lda (P0_COL),y
   sta COLUP0                    ; 15 at most: before P0 (x >= 8, cycle 25.3)
   lda pf7_a,y
   sta PF1                       ; 22: before left PF1 (cycle 28)
   lda pf7_b,y
   sta PF2                       ; 29: before left PF2 (cycle 38.7)
   dey
   lda (P1_GFX),y
   and (P1_MSK),y
   sta GRP1
   lda (P0_GFX),y
   and (P0_MSK),y
   cpy #L7_GRASS_Y
   bne l7_hedge                  ; 63 at most
.assert >l7_hedge = >*, error, "the hedge loop must not cross a page"
   ldx #L7_GRASS

   ; ---- lines 56-99: the grass (X), and the high wicket (PF2, white) ----
@high:
   sta WSYNC
   sta HMOVE                     ; 3
   sta GRP0                      ; 6
   lda (P0_COL),y
   sta COLUP0                    ; 15
   stx COLUBK                    ; 18: in the horizontal blank
   lda #L7_WICKET
   sta COLUPF                    ; 23
   lda pf7_a,y
   sta PF2                       ; 30: before left PF2 (cycle 38.7)
   dey
   lda (P1_GFX),y
   and (P1_MSK),y
   sta GRP1
   lda (P0_GFX),y
   and (P0_MSK),y
   cpy #L7_STAKE_Y
   bne @high                     ; 64 at most
.assert >@high = >*, error, "the high wicket's loop must not cross a page"

   ; ---- lines 100-112: the grass (X), and the stake ----
@grass:
   sta WSYNC
   sta HMOVE                     ; 3
   sta GRP0                      ; 6
   lda (P0_COL),y
   sta COLUP0                    ; 15
   stx COLUPF                    ; 18: before the stake's reflection (x 8, 25.3)
   lda pf7_a,y
   sta PF0                       ; 28
   lda pf7_b,y
   sta COLUPF                    ; 35: after it (x 11, 26.7)
   dey
   lda (P1_GFX),y
   and (P1_MSK),y
   sta GRP1
   lda (P0_GFX),y
   and (P0_MSK),y
   cpy #L7_G1_END_Y
   bne @grass                    ; 66 at most
.assert >@grass = >*, error, "the grass loop must not cross a page"

   jmp l7_line113

   ; ---- lines 114-115 otherwise: as in the grass loop ----
l7_a_lines:
   sta WSYNC
   sta HMOVE                     ; 3
   sta GRP0                      ; 6
   lda (P0_COL),y
   sta COLUP0                    ; 15
   ldx #L7_GRASS
   stx COLUPF                    ; 20
   ldx #L7_R_STAKE
   dey
   lda (P1_GFX),y
   and (P1_MSK),y
   sta GRP1
   lda (P0_GFX),y
   and (P0_MSK),y
   stx COLUPF                    ; 52 at most
   cpy #L7_R_Y - 2
   bne l7_a_lines
.assert >l7_a_lines = >*, error, "l7_a_lines must not cross a page"

   ; ---- lines 116-132: grass, the wickets (white), then the stake (X) ----
l7_wickets:
   sta WSYNC
   sta HMOVE                     ; 3
   sta GRP0                      ; 6
   lda (P0_COL),y
   sta COLUP0                    ; 15
   lda #L7_GRASS
   sta COLUPF                    ; 20: before the stake's reflection (x 8)
   lda pf7_a,y
   sta PF2                       ; 27: before left PF2 (cycle 38.7)
   lda #L7_WICKET
   sta COLUPF                    ; 32: after the reflection, before the
                                 ; first wicket (x 52, cycle 40)
   ldx pf7_b,y
   dey
   lda (P1_GFX),y
   and (P1_MSK),y
   sta GRP1
   lda (P0_GFX),y
   and (P0_MSK),y
   cpy #L7_S_END_Y
   stx COLUPF                    ; 65-70: after the second wicket (x 107,
                                 ; cycle 58.3), before the stake (x 148, 72)
   bne l7_wickets                ; 73 at most
.assert >l7_wickets = >*, error, "the wickets loop must not cross a page"

   ; ---- lines 133-191: the grass, and the low wicket (PF2, white) ----
l7_lower:
   sta WSYNC
   sta HMOVE                     ; 3
   sta GRP0                      ; 6
   lda #0
   sta PF0                       ; 11: before the stake's reflection (x 8)
   lda (P0_COL),y
   sta COLUP0                    ; 20
   lda #L7_WICKET
   sta COLUPF                    ; 25
   lda pf7_a,y
   sta PF2                       ; 32: before left PF2 (cycle 38.7)
   dey
   lda (P1_GFX),y
   and (P1_MSK),y
   sta GRP1
   lda (P0_GFX),y
   and (P0_MSK),y
   cpy #0
   bne l7_lower
.assert >l7_lower = >*, error, "the lower grass loop must not cross a page"

; 30 lines overscan, timed by RIOT
   sta WSYNC
   lda #2
   sta VBLANK
   lda #L7_OSCAN_TIM
   sta TIM64T
   lda #0
   sta GRP1
   sta GRP0
   sta VDELP1
   sta PF0
   sta PF1
   sta PF2
   sta COLUBK

   jsr l7_update
   jsr l7_digits
   PLAY_SFX

   ; Won and the pause is over: on to the next level
   lda L7_STATE
   cmp #L7_WON
   bne @oscan_wait
   lda L7_TICK
   bne @oscan_wait
   lda #0
   sta AUDV0
   sta AUDV1
   sta REFP0
   sta REFP1
   sta CTRLPF
@exit_wait:
   lda INTIM
   bne @exit_wait
   jmp jump_b6_b7

@oscan_wait:
   lda INTIM
   bne @oscan_wait
   jmp level7

; Line 18 (the kernel's start) and line 113, outside the kernel's page
l7_kernel:
   ; line 18: the hedge; the playfield reflected from here on
   sta HMOVE                     ; 3
   lda #L7_HEDGE
   sta COLUBK
   lda #0
   sta PF0
   sta PF1
   sta PF2
   lda #L7_HEART
   sta COLUPF
   lda #1
   sta CTRLPF
   ldy #L7_TOP_Y
   lda (P1_GFX),y
   and (P1_MSK),y
   sta GRP1
   lda (P0_GFX),y
   and (P0_MSK),y
   jmp l7_hedge                  ; (the loops start on the next page)

l7_line113:
   ; ---- line 113: HMP1 for line 115 (0 unless P1 is moved), and COLUP1
   ; from line 114 (the Queen's hedgehog's) ----
   sta WSYNC
   sta HMOVE                     ; 3
   sta GRP0                      ; 6
   lda (P0_COL),y
   sta COLUP0                    ; 15
   stx COLUPF                    ; 18
   lda HH_FINE
   sta HMP1                      ; 24: after this line's HMOVE
   dey
   lda (P1_GFX),y
   and (P1_MSK),y
   sta GRP1
   lda (P0_GFX),y
   and (P0_MSK),y
   ldx #L7_R_STAKE
   stx COLUPF                    ; 61 at most
   ldx R1_COL
   stx COLUP1                    ; 67: after the Queen's flamingo
   jmp (R_VEC)                   ; 72 at most: l7_q_line_r or l7_a_lines



; First frame of level 7: clear what the previous level left behind
l7_setup:
   lda #0
   sta FRAME_CTR
   ldx #CXCLR                    ; every TIA register from NUSIZ0 up (the
@clear:                          ; strobes among them do no harm here)
   sta 0,x
   dex
   cpx #NUSIZ0
   bcs @clear
   sta A7_REFP
   sta O7_REFP
   sta A7_MOVING
   sta BALL_XF
   sta AUDV0
   lda #$A5
   sta RAND7
   lda #L7_QUEEN_X
   sta A7_X
   lda #L7_QUEEN_YB
   sta A7_YB
   lda #L7_FLAM_X
   sta O7_X
   lda #L7_FLAM_YB
   sta O7_YB
   lda #L7_BALL_X
   sta BALL_X7
   lda #L7_BALL_YB
   sta BALL_YB7
   lda #L7_TIME
   sta L7_TIMER
   lda #L7_P1_FLAM
   sta O7_KIND
   lda #L7_Q_READY
   sta L7_STATE
   lda q_ticks
   sta L7_TICK
   START_SFX l7_stop_sfx
   rts

; Alice's turn (again): she starts at the far left on the wickets' line,
; and her flamingo by the stake
l7_a_start:
   lda #L7_ALICE_START_X
   sta A7_X
   lda #L7_ALICE_START_YB
   sta A7_YB
   lda #L7_FLAM_START_X          ; the flamingo starts by the stake
   sta O7_X
   lda #L7_W_YB
   sta O7_YB
   lda #0
   sta A7_REFP
   sta O7_REFP
   sta A7_MOVING
   lda #1                        ; the flamingo sets off up or down to the right
   sta O7_HX
   jsr l7_rand
   and #2
   sec
   sbc #1                        ; 1 or -1
   sta O7_HY
   lda #L7_GRACE
   sta O7_TURN
   sta L7_TICK
   lda #0
   sta L7_N
   lda #L7_P1_FLAM
   sta O7_KIND
   lda #L7_TIME
   sta L7_TIMER
   lda #60
   sta TIMER_FRAMES
   lda #L7_FLAMINGO
   sta L7_STATE
   lda #<l7_stop_sfx             ; channel 0 quiet,
   sta MUSIC_PTR
   lda #>l7_stop_sfx
   sta MUSIC_PTR+1
   lda #1
   sta MUSIC_CTR
   sta L7_BUMP                   ; no clank for where she starts
   lda #L7_FIRST_CALL            ; the first call a little after she starts
   sta L7_CALL
   rts

; One frame of the game (in the overscan)
l7_update:
   lda L7_STATE
   cmp #L7_FLAMINGO
   bcs @alice
   cmp #L7_Q_ROLL
   bne @q_tick
   jmp l7_roll
@q_tick:
   dec L7_TICK
   bne @done
   ldx L7_STATE
   inx
   stx L7_STATE
   cpx #L7_FLAMINGO
   bne :+
   jmp l7_a_start
:  lda q_ticks,x
   sta L7_TICK
   cpx #L7_Q_ROLL
   bne @done
   ; the Queen hits her hedgehog
   lda #<L7_BALL_V0
   sta BALL_V
   lda #>L7_BALL_V0
   sta BALL_VH
   START_SFX l7_swing_sfx
@done:
   rts

@alice:
   cmp #L7_HIT
   bcc l7_chase
   bne :+
   jmp l7_fly
:  dec L7_TICK                   ; won or out of time: everything waits
   bne @done
   cmp #L7_OUT
   bne @done                     ; won: the overscan code moves on
   lda #0                        ; out of time costs Alice her whole score
   sta SCORE_1
   sta SCORE_100
   sta SCORE_10K
   jmp l7_a_start

; Alice chases her flamingo, then her hedgehog
l7_chase:
   ; the clock
   dec TIMER_FRAMES
   bne @clock_done
   lda #60
   sta TIMER_FRAMES
   sed
   lda L7_TIMER
   sec
   sbc #1
   sta L7_TIMER
   cld
   bne @clock_done
   lda #L7_OUT                   ; out of time
   sta L7_STATE
   lda #L7_OUT_FRAMES
   sta L7_TICK
   lda #0
   sta AUDV0
   START_SFX l7_out_sfx
   rts
@clock_done:
   jsr l7_walk
   jsr l7_flee
   jsr l7_call
   lda L7_TICK
   beq @catch
   dec L7_TICK                   ; it has only just appeared
   rts
@catch:
   bit CXPPMM                    ; caught when she and it touched on the
   bpl @done                     ; screen just drawn
   lda L7_STATE
   cmp #L7_HEDGEHOG
   beq @hit
   ; she has her flamingo: her hedgehog appears on the wickets' line,
   ; across a wicket from her
   ADD_SCORE 1000
   START_SFX l7_catch_sfx
   lda #L7_HEDGEHOG
   sta L7_STATE
   lda #L7_P1_HOG
   sta O7_KIND
   ldx #L7_HOG_RIGHT_X
   lda A7_X
   cmp #80
   bcc :+
   ldx #L7_HOG_LEFT_X
:  stx O7_X
   lda #L7_W_YB
   sta O7_YB
   lda #L7_GRACE
   sta L7_TICK
   lda #0
   sta O7_TURN                   ; it picks its way next frame
   sta L7_N
@done:
   rts
@hit:
   ; she hits it
   lda #L7_HIT
   sta L7_STATE
   lda #L7_SWING_FRAMES
   sta L7_TICK
   lda #0
   sta AUDV0
   START_SFX l7_swing_sfx
   rts

; The Queen's hedgehog rolls, slowing, up to the stake
l7_roll:
   lda L7_TICK
   beq :+
   dec L7_TICK                   ; her flamingo's follow-through
:  lda BALL_YB7
   cmp #L7_PATH_YB
   beq :+
   dec BALL_YB7                  ; down onto the wickets' line
:  lda BALL_XF
   clc
   adc BALL_V
   sta BALL_XF
   lda BALL_X7
   adc BALL_VH
   cmp #L7_BALL_STOP_X
   bcs @stop
   sta BALL_X7
   lda BALL_V
   sec
   sbc #L7_BALL_DEC
   sta BALL_V
   lda BALL_VH
   sbc #0
   sta BALL_VH
   bpl @done
   rts
@stop:
   lda #L7_BALL_STOP_X
   sta BALL_X7
   lda #L7_Q_DONE
   sta L7_STATE
   lda q_ticks + L7_Q_DONE
   sta L7_TICK
@done:
   rts

; Alice has hit her hedgehog: it flies off to the right, towards the
; stake's line and on past it
l7_fly:
   lda L7_TICK
   beq :+
   dec L7_TICK                   ; her swing
:  lda O7_X
   clc
   adc #L7_FLY_STEP
   bcs @gone
   cmp #L7_OFF_X
   bcs @gone
   sta O7_X
   lda O7_YB
   cmp #L7_BALL_YB
   beq @done
   bcc :+
   dec O7_YB
   rts
:  inc O7_YB
@done:
   rts
@gone:
   lda #L7_OFF_X
   sta O7_X
   ADD_SCORE 2000
   lda #L7_WON
   sta L7_STATE
   lda #L7_WIN_FRAMES
   sta L7_TICK
   START_SFX l7_win_sfx
   rts

; Now and then the flamingo honks or the hedgehog snuffles, on channel 0
; (MUSIC_PTR, MUSIC_CTR: there is no music), in the same form as the
; sound effects on channel 1
l7_call:
   dec L7_CALL
   bne @play
   jsr l7_rand
   and #$3F
   ora #$40                      ; again in 64-127 frames
   sta L7_CALL
   lda L7_STATE
   cmp #L7_HEDGEHOG
   beq :+
   lda #<l7_honk_sfx
   ldx #>l7_honk_sfx
   bne @start
:  lda #<l7_snuffle_sfx
   ldx #>l7_snuffle_sfx
@start:
   sta MUSIC_PTR
   stx MUSIC_PTR+1
   lda #1
   sta MUSIC_CTR
@play:
   dec MUSIC_CTR
   bne @done
   ldy #0
   lda (MUSIC_PTR),y
   bmi @stop
   sta AUDF0
   iny
   lda (MUSIC_PTR),y
   sta AUDC0
   iny
   lda (MUSIC_PTR),y
   sta AUDV0
   iny
   lda (MUSIC_PTR),y
   sta MUSIC_CTR
   lda MUSIC_PTR
   clc
   adc #4
   sta MUSIC_PTR
   bcc @done
   inc MUSIC_PTR+1
@done:
   rts
@stop:
   lda #0
   sta AUDV0
   lda #1                        ; stays on the stop
   sta MUSIC_CTR
   rts

; The hedgehog's snuffle (the flamingo's honk is in L7_FILL_A)
l7_snuffle_sfx:
.byte 1,8,4,3
.byte 0,0,0,5
.byte 1,8,5,3
.byte 0,0,0,5
.byte 2,8,3,4
STOP_SFX

; Joystick: Alice walks in any of 8 directions, a pixel (or a line) a
; frame, but not into a wicket
l7_walk:
   lda #0
   sta A7_MOVING
   sta L7_WALLED
   lda SWCHA
   sta L3_T0
   ldx A7_X
   asl L3_T0                     ; right
   bcs :+
   cpx #L7_ALICE_MAX_X
   bcs :+
   inx
   lda #0
   sta A7_REFP
:  asl L3_T0                     ; left
   bcs :+
   cpx #L7_ALICE_MIN_X + 1
   bcc :+
   dex
   lda #8
   sta A7_REFP
:  cpx A7_X
   beq @y
   lda A7_YB
   sta L3_T1
   txa
   jsr l7_blocked
   bcs @y
   stx A7_X
   inc A7_MOVING
@y:
   ldx A7_YB
   asl L3_T0                     ; down
   bcs :+
   cpx #L7_YB_MIN + 1
   bcc :+
   dex
:  asl L3_T0                     ; up
   bcs :+
   cpx #L7_YB_MAX
   bcs :+
   inx
:  cpx A7_YB
   beq @done
   stx L3_T1
   lda A7_X
   jsr l7_blocked
   bcs @done
   stx A7_YB
   inc A7_MOVING
@done:
   lda L7_WALLED                 ; she has just walked into a wicket: clank
   beq :+
   lda L7_BUMP
   bne :+
   START_SFX l7_clank_sfx
:  lda L7_WALLED
   sta L7_BUMP
   rts

; A = how soon Alice could be at x A, Y Y: the more of how far across and
; how far up or down (she goes diagonally as fast as straight) (X kept)
l7_reach:
   sec
   sbc A7_X
   bcs :+
   eor #$FF
   adc #1
:  sta L3_T0
   tya
   sec
   sbc A7_YB
   bcs :+
   eor #$FF
   adc #1
:  cmp L3_T0
   bcs :+
   lda L3_T0
:  rts

; A = the room L7_FX, L7_FY has from the nearest side of the ground, at
; most L7_ROOM (X kept)
l7_room:
   lda L7_FX
   sec
   sbc #L7_OBJ_MIN_X
   sta L7_SIDE
   lda #L7_OBJ_MAX_X
   jsr @less
   lda L7_FY
   sec
   sbc #L7_YB_MIN
   cmp L7_SIDE
   bcs :+
   sta L7_SIDE
:  lda #L7_YB_MAX
   sec
   sbc L7_FY
   jsr @min
   lda L7_SIDE
   cmp #L7_ROOM
   bcc :+
   lda #L7_ROOM
:  rts
@less:
   sec
   sbc L7_FX
@min:
   cmp L7_SIDE
   bcs :+
   sta L7_SIDE
:  sec
   rts

; Carry set if Alice at x A, bottom row L3_T1 would overlap a wicket
; (X kept)
l7_blocked:
   sta L7_FX                     ; (l7_heading's, in the vertical blank)
   ldy #3
@wicket:
   lda L3_T1                     ; her rows and its rows overlap,
   sec
   sbc wick_yb,y
   clc
   adc #L7_ALICE_H - 1
   cmp #L7_ALICE_H + L7_WICKET_H - 1
   bcs @next
   lda L7_FX                     ; and across it
   clc
   adc #7
   sec
   sbc wick_x,y
   cmp #8 + 16 - 1
   bcc @blocked
@next:
   dey
   bpl @wicket
   clc
   rts
@blocked:
   inc L7_WALLED
   sec
   rts

; How far Alice is from what she chases, across (l7_adx) and up or down
; (l7_ady): A = the distance
l7_adx:
   lda A7_X
   sec
   sbc O7_X
   bcs :+
   eor #$FF
   adc #1
:  rts
l7_ady:
   lda A7_YB
   sec
   sbc O7_YB
   bcs :+
   eor #$FF
   adc #1
:  rts

; Is she near it? Carry clear if so
l7_near:
   jsr l7_adx
   cmp #L7_NEAR
   bcs :+
   jsr l7_ady
   cmp #L7_NEAR
:  rts

; The flamingo or the hedgehog keeps away from Alice: it ambles away from
; her, and runs when she is near; now and then it picks a new way
l7_flee:
   ldx #0                        ; the speed: flamingo or hedgehog,
   lda L7_STATE
   cmp #L7_HEDGEHOG
   bne :+
   ldx #2
:  jsr l7_near
   bcc :+
   inx                           ; ambling or running
:  lda O7_TURN                   ; at 0, the next vertical blank picks a
   beq :+                        ; new way (l7_heading)
   dec O7_TURN
:  lda flee_lo,x                 ; steps this frame
   clc
   adc O7_ACC
   sta O7_ACC
   lda flee_hi,x
   adc #0
   beq @done
   sta L3_T1                     ; (L7_N is l7_heading's)
@step:
   jsr l7_step
   dec L3_T1
   bne @step
@done:
   rts

; One step of the flamingo or hedgehog along its way
l7_step:
   lda O7_HX
   beq @y
   clc
   adc O7_X
   cmp #L7_OBJ_MIN_X
   bcc @x_wall
   cmp #L7_OBJ_MAX_X + 1
   bcs @x_wall
   sta O7_X
   ldx #0
   lda O7_HX
   bpl :+
   ldx #8
:  stx O7_REFP
   jmp @y
@x_wall:
   lda #0                        ; a new way next frame
   sta O7_TURN
@y:
   lda O7_HY
   beq @done
   clc
   adc O7_YB
   cmp #L7_YB_MIN
   bcc @y_wall
   cmp #L7_YB_MAX + 1
   bcs @y_wall
   sta O7_YB
   rts
@y_wall:
   lda #0
   sta O7_TURN
@done:
   rts

; A new heading: it looks L7_LOOK pixels ahead each of the 8 ways
; (stopping at the edges of the ground) and takes the one that keeps it
; furthest from her, both there and halfway there, with room from the
; sides; it thinks again sooner when
; she is near. It likes best to end up near the wickets' line
; with a wicket between them, as Alice has to go round. The flamingo only
; goes diagonally then, so it zigzags. It tries L7_TRIES ways a frame, so
; the hedgehog takes two frames over its choice.
l7_heading:
   lda L7_N
   bne @more                     ; part way through the ways
   jsr l7_rand
   sta L3_T1
   jsr l7_near
   lda L3_T1
   bcc @near
   and #L7_TURN_MASK
   ora #L7_TURN_MIN
   bne :+
@near:
   and #L7_NEAR_TURN
   ora #L7_NEAR_TURN_MIN
:  sta L7_TURN_NEXT
   lda #0
   sta L7_SCORE
   lda #8
   sta L7_N
   lda L3_T1                     ; ties go to the first way tried
   and #7
   ldx L7_STATE
   cpx #L7_FLAMINGO
   bne :+
   ora #1                        ; the flamingo zigzags: only the 4 diagonals
   lsr L7_N
:  sta L7_DIR
   sta L7_BEST
@more:
   lda #L7_TRIES                 ; ways tried this frame
   sta L3_T1
@try:
   ldx L7_DIR
   lda O7_X                      ; across, L7_LOOK ahead
   clc
   adc look_x,x
   ldy look_x,x
   bmi @x_back
   bcs @x_max
   cmp #L7_OBJ_MAX_X + 1
   bcc @x_ok
@x_max:
   lda #L7_OBJ_MAX_X
   bne @x_ok
@x_back:
   bcc @x_min
   cmp #L7_OBJ_MIN_X
   bcs @x_ok
@x_min:
   lda #L7_OBJ_MIN_X
@x_ok:
   sta L7_FX
   lda O7_YB                     ; up or down, the same way
   clc
   adc look_y,x
   ldy look_y,x
   bmi @y_back
   bcs @y_max
   cmp #L7_YB_MAX + 1
   bcc @y_ok
@y_max:
   lda #L7_YB_MAX
   bne @y_ok
@y_back:
   bcc @y_min
   cmp #L7_YB_MIN
   bcs @y_ok
@y_min:
   lda #L7_YB_MIN
@y_ok:
   sta L7_FY
   tay                           ; how soon Alice could be there,
   lda L7_FX
   jsr l7_reach
   sta L7_CLAMP
   lda L7_FY                     ; or halfway there: the sooner
   clc
   adc O7_YB
   ror
   tay
   lda L7_FX
   clc
   adc O7_X
   ror
   jsr l7_reach
   cmp L7_CLAMP
   bcs :+
   sta L7_CLAMP
:  jsr l7_room                   ; more for room from the sides of the ground
   clc
   adc L7_CLAMP
   pha                           ; and if it puts a wicket between them
   jsr l7_across
   pla
   bcc :+
   adc #L7_W_BONUS - 1
:  cmp L7_SCORE
   bcc @next
   beq @next
   sta L7_SCORE
   stx L7_BEST
@next:
   inx
   lda L7_STATE
   cmp #L7_FLAMINGO
   bne :+
   inx
:  txa
   and #7
   sta L7_DIR
   dec L7_N
   beq @chosen
   dec L3_T1
   beq @later                    ; the rest next frame (O7_TURN is still 0)
   jmp @try
@chosen:
   lda L7_TURN_NEXT
   sta O7_TURN
   ldx L7_BEST
   lda way_x,x
   sta O7_HX
   lda way_y,x
   sta O7_HY
@later:
   rts

; Pointers, colours and positions for this frame
l7_prepare:
   ; ---- P0: the Queen (in her shot), or Alice ----
   lda L7_STATE
   cmp #L7_Q_GONE
   beq @p0_none
   bcs @alice
   ldx #0                        ; the Queen
   beq @p0_frame
@alice:
   ldx #1                        ; standing, or carrying her flamingo
   lda O7_KIND
   cmp #L7_P1_HOG
   bne :+
   ldx #3
:  lda A7_MOVING
   beq :+
   lda FRAME_CTR
   and #$08
   beq :+
   inx                           ; stepping
:  lda L7_STATE
   cmp #L7_HIT
   bne @not_hit
   lda L7_TICK
   beq @p0_frame
   ldx #5                        ; swinging
   bne @p0_frame
@not_hit:
   cmp #L7_OUT
   bne @p0_frame
   lda FRAME_CTR                 ; out of time: she blinks
   and #$04
   bne @p0_none
@p0_frame:
   lda p0_gfx_lo,x
   sec
   sbc A7_YB
   sta P0_GFX
   lda p0_gfx_hi,x
   sbc #0
   sta P0_GFX+1
   lda p0_col_lo,x
   sec
   sbc A7_YB
   sta P0_COL
   lda p0_col_hi,x
   sbc #0
   sta P0_COL+1
   lda #<mask7
   sec
   sbc A7_YB
   sta P0_MSK
   lda #>mask7
   sbc #0
   sta P0_MSK+1
   jmp @p1
@p0_none:
   lda #<mask7                   ; (Yb 0) over zeros
   sta P0_MSK
   lda #>mask7
   sta P0_MSK+1
   lda #<mask7_zeros
   sta P0_GFX
   lda #>mask7_zeros
   sta P0_GFX+1

   ; ---- P1: the Queen's flamingo over her hedgehog, or what Alice chases ----
@p1:
   lda #0
   sta HH_FINE
   lda #<l7_a_lines
   sta R_VEC
   lda #>l7_a_lines
   sta R_VEC+1
   lda L7_STATE
   cmp #L7_Q_GONE
   bcs @p1_alice
   ldx #L7_P1_BALL               ; her hedgehog, turning as it rolls
   lda BALL_X7
   and #$04
   beq :+
   inx
:  lda p1_gfx_lo,x
   sec
   sbc BALL_YB7
   sta B7_GFX
   lda p1_gfx_hi,x
   sbc #0
   sta B7_GFX+1
   lda #<mask7
   sec
   sbc BALL_YB7
   sta B7_MSK
   lda #>mask7
   sbc #0
   sta B7_MSK+1
   ldx #0                        ; her flamingo at rest,
   lda L7_STATE
   cmp #L7_Q_BACK
   bne :+
   ldx #1                        ; swung back,
:  cmp #L7_Q_ROLL
   bne :+
   lda L7_TICK
   beq :+
   ldx #2                        ; or following through
:  stx L3_T1
   lda #L7_FLAM_COLOR
   sta O7_COLOR
   lda #<l7_q_line_r
   sta R_VEC
   lda #>l7_q_line_r
   sta R_VEC+1
   lda BALL_X7
   sec
   sbc #9
   jsr l7_calc_pos
   stx HH_COARSE
   sta HH_FINE
   ldx L3_T1
@p1_frame:
   lda p1_gfx_lo,x
   sec
   sbc O7_YB
   sta P1_GFX
   lda p1_gfx_hi,x
   sbc #0
   sta P1_GFX+1
   lda #<mask7
   sec
   sbc O7_YB
   sta P1_MSK
   lda #>mask7
   sbc #0
   sta P1_MSK+1
   rts
@p1_alice:
   beq @p1_none                  ; nobody on the ground
   cmp #L7_WON
   beq @p1_none
   cmp #L7_HIT
   bne @p1_chase
   lda O7_X                      ; flying, curled up
   cmp #L7_OFF_X
   bcs @p1_none
   lda #L7_HOG_COLOR
   sta O7_COLOR
   lda FRAME_CTR
   lsr
   lsr
   and #1
   ora #L7_P1_BALL
   tax
   bne @p1_frame
@p1_chase:
   ldx #L7_FLAM_COLOR
   lda O7_KIND
   cmp #L7_P1_FLAM
   beq :+
   ldx #L7_HOG_COLOR
:  stx O7_COLOR
   ldx L7_STATE
   cpx #L7_OUT
   beq :+
   sta L3_T1                     ; walking
   lda FRAME_CTR
   lsr
   lsr
   lsr
   and #1
   ora L3_T1
:  tax
   bne @p1_frame
@p1_none:
   lda #<mask7
   sta P1_MSK
   lda #>mask7
   sta P1_MSK+1
   lda #<mask7_zeros
   sta P1_GFX
   lda #>mask7_zeros
   sta P1_GFX+1
   rts

; >>> generated: sprites
; Bottom row first, padded to the mask's height (see the kernel)
queen7:
.byte $66,$FF,$FF,$FF,$FF,$FE,$FE,$FE,$FC,$FC,$7C,$7C
.byte $7C,$7E,$7F,$3E,$08,$1C,$5E,$4F,$5E,$7E,$3E,$2A
alice7_stand:
.byte $0C,$08,$08,$3F,$3F,$3F,$1E,$1E,$1E,$0C,$0C,$0C
.byte $0C,$14,$1C,$1C,$1E,$0C,$00,$00,$00,$00,$00,$00
alice7_run:
.byte $13,$12,$0C,$3F,$3F,$3F,$1E,$1E,$1E,$0C,$0C,$0C
.byte $0C,$14,$1C,$1C,$1E,$0C,$00,$00,$00,$00,$00,$00
alice7_carry:
.byte $0C,$08,$08,$3F,$3F,$3F,$1E,$1E,$1E,$7D,$FE,$CC
.byte $0C,$14,$1C,$1C,$1E,$0C,$00,$00,$00,$00,$00,$00
alice7_carry_run:
.byte $13,$12,$0C,$3F,$3F,$3F,$1E,$1E,$1E,$7D,$FE,$CC
.byte $0C,$14,$1C,$1C,$1E,$0C,$00,$00,$00,$00,$00,$00
alice7_swing:
.byte $13,$12,$0D,$3F,$3F,$3F,$1E,$1E,$1E,$7C,$FC,$CC
.byte $0C,$14,$1C,$1C,$1E,$0C,$00,$00,$00,$00,$00,$00
held7_rest:
.byte $02,$07,$06,$04,$04,$04,$08,$08,$3C,$7E,$7E,$3C
.byte $18,$18,$24,$24,$00,$00,$00,$00,$00,$00,$00,$00
held7_back:
.byte $40,$E0,$C0,$40,$40,$20,$20,$10,$3C,$7E,$7E,$3C
.byte $18,$18,$24,$24,$00,$00,$00,$00,$00,$00,$00,$00
held7_hit:
.byte $00,$01,$03,$02,$02,$04,$04,$08,$3C,$7E,$7E,$3C
.byte $18,$18,$24,$24,$00,$00,$00,$00,$00,$00,$00,$00
flam7_0:
.byte $30,$10,$10,$10,$10,$10,$10,$30,$7C,$FC,$78,$10
.byte $08,$08,$08,$04,$07,$06,$00,$00,$00,$00,$00,$00
flam7_1:
.byte $C6,$44,$44,$28,$28,$10,$10,$30,$7C,$FC,$78,$10
.byte $08,$08,$08,$04,$07,$06,$00,$00,$00,$00,$00,$00
hog7_0:
.byte $42,$7E,$FD,$FE,$FF,$FE,$FF,$55,$2A,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00
hog7_1:
.byte $24,$7E,$FD,$FE,$FF,$FE,$FF,$AA,$54,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00
ball7_0:
.byte $3C,$7E,$7E,$FF,$FF,$FF,$FF,$7E,$5A,$24,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00
ball7_1:
.byte $3C,$7E,$7E,$FF,$FF,$FF,$FF,$7E,$25,$52,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00
queen7_col:
.byte $02,$44,$44,$02,$44,$44,$0E,$44,$44,$02,$44,$44
.byte $0E,$44,$44,$44,$3C,$3C,$3C,$3C,$3C,$02,$1E,$1E
alice7_stand_col:
.byte $12,$0E,$0E,$96,$96,$96,$96,$96,$96,$0E,$0E,$0E
.byte $0E,$1C,$1C,$1C,$1C,$1C
alice7_carry_col:
.byte $12,$0E,$0E,$96,$96,$96,$96,$96,$96,$4A,$4A,$4A
.byte $0E,$1C,$1C,$1C,$1C,$1C
alice7_swing_col:
.byte $12,$0E,$4A,$4A,$96,$96,$96,$96,$96,$4A,$4A,$4A
.byte $0E,$1C,$1C,$1C,$1C,$1C
; P0 frames (0 Queen, 1 standing, 2 running, 3-4 carrying, 5 swinging)
p0_gfx_lo: .byte <queen7,<alice7_stand,<alice7_run,<alice7_carry,<alice7_carry_run,<alice7_swing
p0_gfx_hi: .byte >queen7,>alice7_stand,>alice7_run,>alice7_carry,>alice7_carry_run,>alice7_swing
p0_col_lo: .byte <queen7_col,<alice7_stand_col,<alice7_stand_col,<alice7_carry_col,<alice7_carry_col,<alice7_swing_col
p0_col_hi: .byte >queen7_col,>alice7_stand_col,>alice7_stand_col,>alice7_carry_col,>alice7_carry_col,>alice7_swing_col
; P1 frames (0-2 the Queen's flamingo at rest, back, hitting; 3-4
; flamingo; 5-6 hedgehog; 7-8 curled up)
p1_gfx_lo: .byte <held7_rest,<held7_back,<held7_hit,<flam7_0,<flam7_1,<hog7_0,<hog7_1,<ball7_0,<ball7_1
p1_gfx_hi: .byte >held7_rest,>held7_back,>held7_hit,>flam7_0,>flam7_1,>hog7_0,>hog7_1,>ball7_0,>ball7_1
; 128 zeros, 24 ones, 150 zeros
mask7_zeros = *
.res 128, 0
mask7:
.res 24, $FF
.res 150, 0
; The wickets: left edge x and foot Y (Alice can't walk into them)
wick_x:  .byte 52,92,72,72
wick_yb: .byte 60,60,102,17
wick_m:  .byte 60,100,80,80   ; their middles
; <<< generated: sprites

; >>> generated: pages
; Read by line (Y), at fixed pages so that no read crosses one
pf7_a = $DE00                   ; read from pf7_a + 1, pf7_b + 60
.res pf7_a + 1 - *, $FF
.byte $00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$40,$40,$40,$40,$40,$40,$40,$40
.byte $40,$40,$40,$40,$40,$40,$C0,$C0,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$12
.byte $12,$12,$12,$12,$12,$12,$12,$12,$12,$12,$12,$12
.byte $12,$1E,$1E,$00,$00,$00,$00,$60,$60,$60,$60,$60
.byte $60,$60,$60,$60,$60,$60,$60,$60,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$40,$40,$40,$40,$40,$40,$40
.byte $40,$40,$40,$40,$40,$40,$40,$C0,$C0,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$01,$01
.byte $03,$03,$07,$07,$07,$07,$02,$02,$00,$00,$00,$00
.byte $00,$00,$10,$10,$38,$38,$7C,$7C,$7C,$7C,$28,$28
.byte $00,$00,$00,$00,$00
L7_FILL_A
pf7_b = $DF00
.res pf7_b + 60 - *, $FF
.byte $F2,$F2,$F2,$44,$44,$00,$00,$00,$00,$44,$44,$44
.byte $44,$00,$00,$00,$00,$00,$00,$00,$44,$00,$00,$00
.byte $00,$44,$44,$44,$44,$F2,$F2,$F2,$F2,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$01,$01,$03,$03,$03,$03,$01,$01,$00,$00,$00
.byte $00,$00,$00,$08,$08,$1C,$1C,$3E,$3E,$3E,$3E,$14
.byte $14,$00,$00,$00,$00,$00
L7_FILL_B
.assert * <= $DFF4, error, "data runs into the bank switch addresses"
; <<< generated: pages

.org $DFFA
.segment "VECTORS6"
.word Reset6          ; NMI
.word Reset6          ; RESET
.word Reset6          ; IRQ
