.ifndef VSYNC
.include "atari2600.inc"
.endif
.include "bank.inc"
.include "ram.inc"
.include "sprites.inc"
.include "playfield.inc"

.org $F000
.segment "BANK7"
Reset7:
   bit BANK0
   nop
   nop
   nop
jump_b7_b1:
   bit BANK1
   nop
   nop
   nop
jump_b7_b2:
   bit BANK2
   nop
   nop
   nop
jump_b7_b3:
   bit BANK3
   nop
   nop
   nop
jump_b7_b4:
   bit BANK4
   nop
   nop
   nop
jump_b7_b5:
   bit BANK5
   nop
   nop
   nop
jump_b7_b6:
   bit BANK6
   ; Bank 7 entry: bank 6 arrives at offset 45, the level 8 debug ROM's
   ; bank 0 anywhere from offset 39
   nop
   nop
   nop
   nop
   nop
   nop
.assert * - Reset7 = 45, error, "bank 7 entry misplaced"
   jmp start_bank7

   ; Graphics Data

digits1_7:
   DIGITS_1

digits02_7:
   DIGITS_02

; Level 8: the Trial
;
; The King and the Queen of Hearts preside on their thrones, between white
; tapestries hung with red hearts on the gray wall of the court. Below
; them, four cards hang in a row: a heart, a club, a diamond and a spade.
; Alice, on the floor below the cards, has 30 seconds to take all four,
; jumping up to them (2250 points each), while the Queen throws cherry
; tarts at her. If a tart hits her, or the time runs out, her score is
; lost and the trial starts again. When she has the fourth card, she wakes
; up on the bank by her sister: the final screen.
;
; Visible scanline map: the court is drawn in bands, each counting its own
; lines in Y, down to 1 on its last line (see tools/tables/gen_level8.py):
;   0-17     score (left) and timer (right): digits on lines 8-17
;  18        the wall starts; the playfield is reflected from here
;  19-41     K1: the tapestries' tops, with a heart on each (P0, P1, double
;            width), and the thrones' backs
;  42-43     R1: P0 and P1 are moved to the King and the Queen
;  44-73     K2: the King (P0) and the Queen (P1), double width, on their
;            thrones
;  74-109    K3: the seats and legs of the thrones, the dais, the ends of
;            the tapestries; the tart (M1) from line 75
;  110-111   R2: P0 and P1 are moved to the cards
;  112-131   K4: the cards (PF1, PF2, each half stored in the line, so that
;            each can go), the red suits (P0, two copies) and the black
;            (P1, two copies), each copy stored in the line
;  132-133   R3: P0 is moved to Alice
;  134-177   K5: Alice (P0) and the tart (M1)
; There can be two tarts in the air, but M1 draws one: with two, each is
; drawn every other frame (l8_prepare).
;  178-191   K6: the floor
; Every line from 18 down starts with an HMOVE (the black strip down the
; left edge), so that moving P0 and P1 leaves no notch. In the court, the
; playfield is the tapestries' colour on the left, the thrones' from x 44-56
; (cycle 39-42) and the tapestries' again from x 104-116 (cycle 59-62).
; The tables read by Y are each kept in a page, as are the suits
; and the Queen's frames, read through pointers: the kernel's timing is
; exact except where the tart and Alice are read. Writes that must fall
; between two things on the line are placed a cycle or more from either
; end of the gap.
;
; The regions between "; >>> generated: NAME" and "; <<< generated: NAME"
; come from tools/tables/gen_level8.py (see tools/README.md): change that
; script and splice its output back in.

L8_VBLANK_TIM   = 43
L8_OSCAN_TIM    = 35
L8_TIME         = $30       ; seconds, BCD
L8_POS_ADJ      = 0         ; l8_vb_pos and l8_calc_pos place a player at
L8_MPOS_ADJ     = 1         ; x (a missile a pixel left of it)
L8_FIRST_WAIT   = 40        ; frames to the Queen's first throw
L8_ARM_FRAMES   = 20        ; she holds the tart up this long before throwing
L8_THROW_FRAMES = 16        ; and her arm stays out this long after
L8_WAIT_MASK    = $0F       ; frames between throws: 16-31, then she holds
L8_WAIT_MIN     = $10       ; the next tart up for L8_ARM_FRAMES
L8_TART_V0      = $0200     ; the tarts' speed (lines a frame, 8.8) at first,
L8_TART_DV      = $0018     ; faster each throw,
L8_TART_VMAX    = $0400     ; up to this
L8_TART_MIN_X   = 16        ; where it can be aimed
L8_TART_MAX_X   = 148
L8_SLOTS        = 2         ; tarts in the air at once
L8_LEAD         = 28        ; aimed this far ahead of her when she moves
L8_REACH        = L8_JUMP_H - 2 ; she takes a card this high in her jump
L8_CARD_NEAR    = 8         ; and this near its middle (her middle: x + 4)
L8_HIT_FRAMES   = 90
L8_OUT_FRAMES   = 90
L8_WIN_FRAMES   = 120

; L8_STATE
L8_PLAY         = 0
L8_HIT          = 1         ; a tart has hit her
L8_OUT          = 2         ; out of time
L8_WON          = 3
L8_FINAL        = 4         ; the final screen
L8_STARTING     = $FF

; >>> generated: constants
L8_N1 = 23
L8_N2 = 30
L8_N3 = 36
L8_N4 = 20
L8_N5 = 44
L8_N6 = 14
L8_HEART_X = 24
L8_HEART_X1 = 120
L8_KING_X = 58
L8_QUEEN_X = 86
L8_CARD0_X = 28
L8_CARD1_X = 60
L8_ALICE_MIN_X = 8
L8_ALICE_MAX_X = 148
L8_ALICE_START_X = 76
L8_JUMP_H = 27
L8_JUMP_LEN = 38
L8_MASK_H = 18
L8_TART_X0 = 80
L8_TART_L0 = 80
L8_TART_FLOOR = 177
L8_TART_H = 6
L8_K3_BASE = 110
L8_K5_BASE = 178
L8_K3_FIRST = 75
L8_K5_TOP = 134
L8_WALL = $06
L8_TAPESTRY = $0E
L8_HEART = $44
L8_THRONE = $16
L8_CARD = $0E
L8_RED_SUIT = $44
L8_BLACK_SUIT = $00
L8_TART = $36
L8_FLOOR_A = $02
L8_FLOOR_B = $0C
L8_SCORE_COLOR = $46
; card middles (x), for taking them
L8_CARD_C0 = 32
L8_CARD_C1 = 64
L8_CARD_C2 = 96
L8_CARD_C3 = 128
L8_DATA = $FB91
L8_HM_D = 51           ; hm8 - tart8
L8_K2_PF1 = $7E
L8_K2_PF2 = $7C
L8_K2_THRONE = $16
FIN_CANOPY_N = 42
FIN_ROOTS_N = 7
FIN_TEXT_N = 14
; <<< generated: constants


start_bank7:
   ; Everything else is set up in the first frame's vertical blank
   ; (l8_setup), so the transition frame keeps its exact length
   lda #L8_STARTING
   sta L8_STATE
.ifdef START_FINAL
   jsr l8_setup                  ; the debug build that starts at the end
   jsr fin_start
.endif
   jmp level8

level8:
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
   lda #L8_VBLANK_TIM
   sta TIM64T

; 37 scanlines of vertical blank, timed by RIOT
   inc FRAME_CTR
   lda L8_STATE
   cmp #L8_STARTING
   bne :+
   jsr l8_setup
   jmp @first                    ; (the digits wait a frame)
:  lda L8_STATE
   cmp #L8_FINAL
   bne :+
   jmp fin_vblank
:  jsr l8_score_digits
@first:
   jsr l8_prepare

   lda #L8_HEART_X + L8_POS_ADJ
   ldy #0
   jsr l8_vb_pos
   lda #L8_HEART_X1 + L8_POS_ADJ
   ldy #1
   jsr l8_vb_pos
   lda T8_SX
   clc
   adc #L8_MPOS_ADJ
   ldy #3
   jsr l8_vb_pos
   sta WSYNC
   sta HMOVE
   lda #5                        ; the hearts: double width
   sta NUSIZ0
   sta NUSIZ1
   lda #0
   sta CTRLPF                    ; the score is not reflected
   sta GRP0
   sta GRP1
   sta ENAM1
   sta REFP0
   sta REFP1
   sta VDELP0
   sta VDELP1
   lda #L8_HEART
   sta COLUP0
   sta COLUP1
   sta HMCLR                     ; no motion for the strip's HMOVEs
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
   lda #L8_SCORE_COLOR
   sta COLUPF
   ldx #8
@above_score:
   sta WSYNC
   dex
   bne @above_score
   jsr l8_score_lines            ; lines 8-17
   jmp l8_kernel

; Lines of score (PF1, PF2 left, PF0 right) and timer (PF2 right), as in
; levels 4-7: 10 lines, from the start of the first; it returns early in
; the line after, which has started with an HMOVE
l8_score_lines:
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
   dey                           ; 59
   bne @same_row                 ; 62
   inx
   ldy #2
   cpx #5
   beq @done                     ; 69: not taken
@same_row:
   sta WSYNC                     ; 72 at most
   nop                           ; (the 5 cycles the loop always took here)
   jmp @digit_line
@done:
   sta WSYNC
   sta HMOVE                     ; 3: the next line's HMOVE (line 18's, in
   rts                           ; the level: a late one moves the hearts
                                 ; and the tart, placed in the vertical blank)

; A random number (8-bit Galois LFSR)
l8_rand:
   lda RAND8
   lsr
   bcc :+
   eor #$B4
:  sta RAND8
   rts

; Same as calc_pos in bank 2 (RESPx on cycle 17 + 5 * coarse)
; A = x -> X = coarse (1-11), A = HMxx value
l8_calc_pos:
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

; Same as vb_pos in bank 2: object Y (0 = P0, 1 = P1, 3 = M1) to x = A
l8_vb_pos:
   jsr l8_calc_pos
   sta HMP0,y
   sta WSYNC
   DELAY 13
@loop:
   dex
   bne @loop
.assert >@loop = >*, error, "l8_vb_pos loop must not cross a page"
   sta RESP0,y
   rts

; Score and timer digits for the playfield: each part is a BCD nibble's
; digit (5 rows), masked to one half of its playfield byte and ORed in
; (the timer's parts come last, and are left blank on the final screen)
; Each half costs several lines, so the score's is done in the vertical
; blank and the timer's in the overscan.
l8_score_digits:
   lda #0
   ldx #14
:  sta SCORE_PF0,x               ; SCORE_PF0, SCORE_PF1, SCORE_PF2
   dex
   bpl :-
   ldx #4                        ; parts 4-0
   lda #$FF
   bne l8_parts
l8_timer_digits:
   lda #0
   ldx #4
:  sta TIMER_PF2,x
   dex
   bpl :-
   lda L8_STATE
   cmp #L8_FINAL
   beq @none
   ldx #6                        ; parts 6-5
   lda #4
   bne l8_parts
@none:
   rts
l8_parts:
   sta D8_STOP
   lda #0
   sta PTR2+1
@part:
   lda d8_dst,x
   sta PTR2
   lda d8_mask,x
   sta L3_T0
   ldy d8_src,x
   lda 0,y
   ldy d8_hi,x
   bne @hi
   and #$0F                      ; low nibble: digit * 8
   asl
   asl
   asl
   bpl @got
@hi:
   and #$F0                      ; high nibble: digit * 8
   lsr
@got:
   clc
   adc d8_tab,x
   adc #4
   stx L3_T1
   tax
   ldy #4
@row:
   lda digits1_7,x
   and L3_T0
   ora (PTR2),y
   sta (PTR2),y
   dex
   dey
   bpl @row
   ldx L3_T1
   dex
   cpx D8_STOP
   bne @part
   rts

.assert SCORE_PF1 = SCORE_PF0 + 5 .and SCORE_PF2 = SCORE_PF1 + 5, error, "score digits"
D8_02 = digits02_7 - digits1_7
d8_src:  .byte SCORE_10K, SCORE_100, SCORE_100, SCORE_1, SCORE_1, L8_TIMER, L8_TIMER
d8_hi:   .byte 0, 1, 0, 1, 0, 1, 0
d8_tab:  .byte 0, 0, D8_02, D8_02, D8_02, D8_02, D8_02
d8_mask: .byte $F0, $0F, $0F, $F0, $F0, $0F, $F0
d8_dst:  .byte SCORE_PF1, SCORE_PF1, SCORE_PF2, SCORE_PF2, SCORE_PF0, TIMER_PF2, TIMER_PF2

; A = Alice's height on this frame of her jump (Y changed): the arc is
; symmetric, and only its first half is kept
l8_height:
   lda A8_JT
   cmp #L8_JUMP_LEN / 2 + 1
   bcc :+
   eor #$FF
   adc #L8_JUMP_LEN              ; (carry set) L8_JUMP_LEN - A8_JT
:  tay
   lda jump8_arc,y
   rts

; >>> generated: arc
; Alice's jump: her height on the first 20 of its 38 frames
jump8_arc:
.byte $00,$03,$05,$08,$0A,$0C,$0E,$10,$12,$14,$15,$16
.byte $17,$18,$19,$1A,$1A,$1B,$1B,$1B
; <<< generated: arc

; The kernel starts where none of its loops crosses a page (the tables
; above fill the space before it)
.assert * >= $F281 .and * <= $F291, error, "the kernel must start at $F281-$F291"

; ---- line 18, the kernel's start ----
l8_kernel:                       ; (its HMOVE is l8_score_lines')
   lda #L8_WALL
   sta COLUBK
   lda #0
   sta PF0
   sta PF1
   sta PF2
   lda #L8_TAPESTRY
   sta COLUPF
   lda #1
   sta CTRLPF
   ldy #L8_N1
   jmp k1_loop

; ---- the court and the cards ----
; Cycle counts are at the end of each instruction; a write ending on
; cycle c shows from pixel 3c - 71.
   ; ---- K1, lines 19-41: the tapestries' hearts (P0, P1) ----
k1_loop:
   sta WSYNC
   sta HMOVE                     ; 3
   lda k1_heart-1,y
   sta GRP0                      ; 10: before the heart (x 24, cycle 31)
   sta GRP1                      ; 13
   lda k1_pf1-1,y
   sta PF1                       ; 20: before the rod (x 16, cycle 29)
   lda k1_pf2-1,y
   sta PF2                       ; 27
   ldx k1_thr-1,y                ; 31
   DELAY 6
   stx COLUPF                    ; 40: the thrones' colour (x 49)
   ldx #L8_TAPESTRY              ; 42
   dey                           ; 44
   DELAY 13
   stx COLUPF                    ; 60: the tapestries' (x 109)
   bne k1_loop                   ; 63
.assert >k1_loop = >*, error, "K1 must not cross a page"

   ; ---- R1a, line 42: P0 and P1 to the King and the Queen; the
   ; playfield stays as it was ----
   sta WSYNC
   sta HMOVE                     ; 3
   lda #0
   sta GRP0                      ; 8
   sta GRP1                      ; 11
   ldx #L8_THRONE                ; 13
   lda #$50                      ; 15
   DELAY 11                      ; 26
   sta HMP0                      ; 29: (after the HMOVE's 24 cycles) 5 left
   lda #$40
   sta HMP1                      ; 34: 4 left
   nop
   stx COLUPF                    ; 39
   sta RESP0                     ; 42: x 63, then 58
   ldx #L8_TAPESTRY              ; 44
   DELAY 4
   sta RESP1                     ; 51: x 90, then 86
   DELAY 6
   stx COLUPF                    ; 60

   ; ---- R1b, line 43: moved; the first line of K2 is loaded, and K2's
   ; playfield (the same on all its lines) ----
   sta WSYNC
   sta HMOVE                     ; 3
   ldx #L8_THRONE                ; 5
   ldy #L8_N2                    ; 7
   lda #L8_K2_PF1
   sta PF1                       ; 12
   lda #L8_K2_PF2
   sta PF2                       ; 17
   DELAY 10
   sta HMCLR                     ; 30
   DELAY 6
   stx COLUPF                    ; 39
   lda king8_gfx-1+L8_N2         ; 43
   ldx #L8_TAPESTRY              ; 45
   DELAY 4
   sta GRP0                      ; 52: after the King (x 58-73)
   lda (Q8_PTR),y                ; 57
   stx COLUPF                    ; 60
   sta GRP1                      ; 63: after the Queen (x 86-101)
   jmp k2_loop                   ; 66

   ; ---- K2, lines 44-73: the King (P0) and the Queen (P1); GRP0 and
   ; GRP1 are stored for the line after, once each has been drawn ----
k2_loop:
   sta WSYNC
   sta HMOVE                     ; 3
   ldx #L8_K2_THRONE             ; 5
   lda king8_col-1,y
   sta COLUP0                    ; 12: before the King (x 58, cycle 43)
   lda queen8_col-1,y
   sta COLUP1                    ; 19: before the Queen (x 86, cycle 52)
   DELAY 18
   stx COLUPF                    ; 40
   dey                           ; 42
   lda king8_gfx-1,y             ; 46
   ldx #L8_TAPESTRY              ; 48
   sta GRP0                      ; 51: after the King (cycle 49)
   lda (Q8_PTR),y                ; 56
   stx COLUPF                    ; 59
   sta GRP1                      ; 62: after the Queen (cycle 58)
   cpy #0
   bne k2_loop                   ; 67
.assert >k2_loop = >*, error, "K2 must not cross a page"
   lda #0                        ; no tart on K3's first line (GRP0 and
                                 ; GRP1 are 0: the tables' leading zeros)
   ldy #L8_N3                    ; 71

   ; ---- K3, lines 74-109: the seats, legs and dais; the tart (M1), read
   ; for the line after once the thrones are done ----
k3_loop:
   sta WSYNC
   sta HMOVE                     ; 3
   sta ENAM1                     ; 6
   sta NUSIZ1                    ; 9
   lda #L8_TART
   sta COLUP1                    ; 14
   lda k3_pf1-1,y
   sta PF1                       ; 21
   lda k3_pf2-1,y
   sta PF2                       ; 28
   ldx k3_thr-1,y                ; 32
   DELAY 5
   stx COLUPF                    ; 40
   ldx #L8_TAPESTRY              ; 42
   dey                           ; 44
   lda (TH3),y                   ; 49 (50 across a page)
   sta HMM1                      ; 52 (53): the tart's move into the line after
   DELAY 4
   stx COLUPF                    ; 59 (60)
   lda (TG3),y                   ; 64 (66)
   cpy #0
   bne k3_loop                   ; 69 (71)
.assert >k3_loop = >*, error, "K3 must not cross a page"

   ; ---- R2a, line 110: P0 and P1 to the cards (two copies, 64 apart) ----
   sta WSYNC
   sta HMOVE                     ; 3
   lda #0
   sta ENAM1                     ; 8
   sta PF1                       ; 11
   sta PF2                       ; 14
   lda #4
   sta NUSIZ0                    ; 19
   sta NUSIZ1                    ; 22
   DELAY 6
   sta RESP0                     ; 31: x 30, then 28
   lda #$20
   sta HMP0                      ; 36: 2 left
   DELAY 3
   sta RESP1                     ; 42: x 63, then 60
   lda #$30
   sta HMP1                      ; 3 left
   lda #L8_RED_SUIT
   sta COLUP0
   lda #L8_BLACK_SUIT
   sta COLUP1
   lda #L8_CARD
   sta COLUPF

   ; ---- R2b, line 111: moved ----
   sta WSYNC
   sta HMOVE                     ; 3
   DELAY 24
   sta HMCLR                     ; 30
   ldy #L8_N4
   jmp k4_loop

   ; ---- K4, lines 112-131: the cards; each copy of P0 and P1, and each
   ; half of PF1 and PF2, is stored in the line ----
k4_loop:
   sta WSYNC
   sta HMOVE                     ; 3
   lda (H8_PTR),y
   sta GRP0                      ; 11: the heart (x 28, cycle 33)
   lda (C8_PTR),y
   sta GRP1                      ; 19: the club (x 60, cycle 43)
   lda C8_PF1L
   sta PF1                       ; 25: the heart's card (x 24, cycle 31)
   lda C8_PF2L
   sta PF2                       ; 31: the club's (x 56, cycle 42)
   lda (D8_PTR),y
   sta GRP0                      ; 39: after the heart (cycle 36), before
                                 ; the diamond (x 92, cycle 54)
   ldx C8_PF2R                   ; 42
   lda (S8_PTR),y                ; 47
   stx PF2                       ; 50: after the club's card (cycle 48),
                                 ; before the diamond's (x 88, cycle 53)
   sta GRP1                      ; 53: after the club (cycle 47), before
                                 ; the spade (x 124, cycle 65)
   lda C8_PF1R
   sta PF1                       ; 59: the spade's card (x 120, cycle 63)
   dey
   bne k4_loop                   ; 64
.assert >k4_loop = >*, error, "K4 must not cross a page"
   lda A8_FINE
   sta HMP0                      ; 69: Alice's fine move, on R3b
   lda #0                        ; 71

   ; ---- R3a, line 132: P0 to Alice (RESP0 on cycle 17 + 5 * coarse,
   ; as l8_vb_pos) ----
   sta WSYNC
   sta HMOVE                     ; 3
   sta PF1                       ; 6
   sta PF2                       ; 9
   sta GRP0                      ; 12
   ldx A8_COARSE                 ; 15
@coarse:
   dex
   bne @coarse
.assert >@coarse = >*, error, "Alice's positioning loop must not cross a page"
   sta RESP0                     ; 17 + 5 * coarse (72 at most)

   ; ---- R3b, line 133: moved; the first line of K5 is loaded ----
   sta WSYNC
   sta HMOVE                     ; 3
   lda #0
   sta NUSIZ0                    ; 8
   lda #L8_TART
   sta COLUP1                    ; 13
   lda A8_REFP
   sta REFP0                     ; 19
   ldy #L8_N5                    ; 21
   DELAY 6
   sta HMCLR                     ; 30
   lda (P8_GFX),y
   and (P8_MSK),y
   jmp k5_loop

   ; ---- K5, lines 134-177: Alice (P0) and the tart (M1) ----
k5_loop:
   sta WSYNC
   sta HMOVE                     ; 3
   sta GRP0                      ; 6
   lda (P8_COL),y
   sta COLUP0                    ; 14 (15): before Alice (x 8, cycle 26)
   lda (TG5),y
   sta ENAM1
   sta NUSIZ1                    ; 25 (27): before the tart (x 16, cycle 28)
   dey
   lda (TH5),y
   sta HMM1                      ; the tart's move into the line after
   lda (P8_GFX),y
   and (P8_MSK),y
   cpy #0
   bne k5_loop                   ; 54 at most
.assert >k5_loop = >*, error, "K5 must not cross a page"
   lda #L8_FLOOR_B
   sta COLUPF
   ldx #0
   ldy #L8_N6

   ; ---- K6, lines 178-191: the floor ----
k6_loop:
   sta WSYNC
   sta HMOVE                     ; 3
   stx GRP0                      ; 6
   stx ENAM1                     ; 9
   lda #L8_FLOOR_A
   sta COLUBK                    ; 14
   lda floor8_pf0-1,y
   sta PF0                       ; 21
   lda floor8_pf1-1,y
   sta PF1                       ; 28
   lda floor8_pf2-1,y
   sta PF2                       ; 35
   dey
   bne k6_loop
.assert >k6_loop = >*, error, "K6 must not cross a page"

; 30 lines overscan, timed by RIOT
   sta WSYNC
   lda #2
   sta VBLANK
   lda #L8_OSCAN_TIM
   sta TIM64T
   lda #0
   sta GRP0
   sta GRP1
   sta ENAM1
   sta PF0
   sta PF1
   sta PF2
   sta COLUBK

   jsr l8_update
   jsr l8_timer_digits
   jsr l8_sfx

@oscan_wait:
   lda INTIM
   bne @oscan_wait
   jmp level8


; Sound effects, on channel 1
l8_sfx:
   PLAY_SFX
   rts

; First frame of level 8: clear what the previous level left behind
l8_setup:
   lda #0
   sta FRAME_CTR
   ldx #CXCLR                    ; every TIA register from NUSIZ0 up (the
@clear:                          ; strobes among them do no harm here)
   sta 0,x
   dex
   cpx #NUSIZ0
   bcs @clear
   sta AUDV0
   lda #$A5
   sta RAND8
   START_SFX l8_stop_sfx
   ; fall through

; The trial (again): all the cards back, Alice in the middle, the full 30 seconds
l8_start:
   lda #L8_ALICE_START_X
   sta A8_X
   lda #0
   sta A8_REFP
   sta A8_JT
   sta A8_MOVING
   sta CARDS8
   sta T8_ON
   sta T8_ON+1
   sta Q8_FRAME
   sta Q8_TICK
   sta RELEASED
   lda #<L8_TART_V0
   sta T8_V
   lda #>L8_TART_V0
   sta T8_VH
   lda #L8_FIRST_WAIT
   sta T8_WAIT
   lda #L8_TIME
   sta L8_TIMER
   lda #60
   sta TIMER_FRAMES
   lda #L8_PLAY
   sta L8_STATE
   rts

; One frame of the game (in the overscan)
l8_update:
   lda L8_STATE
   beq l8_play
   cmp #L8_WON
   beq @won
   dec L8_TICK                   ; hit, or out of time: everything waits,
   bne @done
   lda #0                        ; then her score is lost and the trial
   sta SCORE_1                   ; starts again
   sta SCORE_100
   sta SCORE_10K
   jmp l8_start
@won:
   dec L8_TICK
   bne @done
   jmp fin_start
@done:
   rts

l8_play:
   ; hit by the tart on the screen just drawn?
   lda T8_SHOWN
   beq :+
   bit CXM1P
   bpl :+
   lda #L8_HIT
   sta L8_STATE
   lda #L8_HIT_FRAMES
   sta L8_TICK
   START_SFX l8_splat_sfx
   rts
   ; the clock
:  dec TIMER_FRAMES
   bne @clock_done
   lda #60
   sta TIMER_FRAMES
   sed
   lda L8_TIMER
   sec
   sbc #1
   sta L8_TIMER
   cld
   bne @clock_done
   lda #L8_OUT                   ; out of time
   sta L8_STATE
   lda #L8_OUT_FRAMES
   sta L8_TICK
   START_SFX l8_out_sfx
   rts
@clock_done:
   jsr l8_walk
   jsr l8_jump
   jsr l8_take
   jmp l8_tart

; Joystick: Alice walks right and left, a pixel a frame; in a jump she
; keeps going the way she was when she jumped
l8_walk:
   lda A8_JT
   beq @floor
   lda A8_MOVING
   beq @done
   lda A8_REFP
   bne @go_left
   beq @go_right
@floor:
   lda #0
   sta A8_MOVING
   lda SWCHA
   bmi @left                     ; bit 7 clear = right
   lda #0
   sta A8_REFP
   inc A8_MOVING
@go_right:
   lda A8_X
   cmp #L8_ALICE_MAX_X
   bcs @done
   inc A8_X
   rts
@left:
   asl                           ; bit 6 clear = left
   bmi @done
   lda #8
   sta A8_REFP
   inc A8_MOVING
@go_left:
   lda A8_X
   cmp #L8_ALICE_MIN_X + 1
   bcc @done
   dec A8_X
@done:
   rts

; Fire jumps, once per press; the jump goes on to its end
l8_jump:
   lda A8_JT
   beq @floor
   inc A8_JT
   lda A8_JT
   cmp #L8_JUMP_LEN
   bne @done
   lda #0
   sta A8_JT
@floor:
   bit INPT4
   bpl @fire
   lda #1
   sta RELEASED
   rts
@fire:
   lda A8_JT
   bne @done
   lda RELEASED
   beq @done
   lda #0
   sta RELEASED
   lda #1
   sta A8_JT
   START_SFX l8_jump_sfx
@done:
   rts

; At the top of her jump, she takes the card above her
l8_take:
   jsr l8_height
   cmp #L8_REACH
   bcc @done
   ldx #3
@card:
   lda A8_X
   clc
   adc #4
   sec
   sbc card8_c,x
   bcs :+
   eor #$FF
   adc #1
:  cmp #L8_CARD_NEAR
   bcs @next
   lda bit8,x
   bit CARDS8
   bne @next                     ; already taken
   ora CARDS8
   sta CARDS8
   ADD_SCORE 2250
   lda CARDS8
   cmp #$0F
   beq @won
   START_SFX l8_card_sfx
   rts
@next:
   dex
   bpl @card
@done:
   rts
@won:
   lda #L8_WON
   sta L8_STATE
   lda #L8_WIN_FRAMES
   sta L8_TICK
   lda #0
   sta T8_ON                     ; the tarts in the air are gone
   sta T8_ON+1
   START_SFX l8_win_sfx
   rts

card8_c: .byte L8_CARD_C0, L8_CARD_C1, L8_CARD_C2, L8_CARD_C3
bit8:    .byte 1, 2, 4, 8

; The Queen and her tarts: she holds one up, throws it at Alice (a little
; ahead of her if she is moving), and it flies in a straight line to the
; floor. She throws again after a short wait, with up to two tarts in the
; air (L8_SLOTS), each faster than the last.
l8_tart:
   lda Q8_TICK                   ; her arm comes back down
   beq :+
   dec Q8_TICK
   bne :+
   lda #0
   sta Q8_FRAME
:  ldx #L8_SLOTS - 1             ; the tarts in the air
@each:
   lda T8_ON,x
   beq :+
   jsr l8_fly
:  dex
   bpl @each
   dec T8_WAIT                   ; the next throw
   beq @ready
   lda T8_WAIT
   cmp #L8_ARM_FRAMES
   bne :+
   lda #1                        ; she holds the tart up
   sta Q8_FRAME
:  rts
@ready:
   ldx #L8_SLOTS - 1             ; a free slot?
:  lda T8_ON,x
   beq @throw
   dex
   bpl :-
   inc T8_WAIT                   ; no: she waits, arm up
   rts
@throw:
   stx T8_SLOT
   lda #2
   sta Q8_FRAME
   lda #L8_THROW_FRAMES
   sta Q8_TICK
   lda #L8_TART_X0
   sta T8_X,x
   lda #$80
   sta T8_XF,x
   lda #L8_TART_L0
   sta T8_L,x
   lda #0
   sta T8_LF,x
   lda #1
   sta T8_ON,x
   jsr l8_rand                   ; the wait for the next
   and #L8_WAIT_MASK
   ora #L8_WAIT_MIN
   clc
   adc #L8_ARM_FRAMES
   sta T8_WAIT
   lda T8_VH                     ; faster each throw
   cmp #>L8_TART_VMAX
   bcs :+
   lda T8_V
   clc
   adc #<L8_TART_DV
   sta T8_V
   lda T8_VH
   adc #>L8_TART_DV
   sta T8_VH
   ; where it is aimed
:  lda A8_X
   ldx A8_MOVING
   beq @aimed
   ldx A8_REFP
   bne :+
   clc
   adc #L8_LEAD
   bne @aimed
:  sec
   sbc #L8_LEAD
   bcs @aimed
   lda #0
@aimed:
   cmp #L8_TART_MIN_X
   bcs :+
   lda #L8_TART_MIN_X
:  cmp #L8_TART_MAX_X
   bcc :+
   lda #L8_TART_MAX_X
   ; its step a line: (aim - start) * 2.5625 / 256 (over the 97 lines to
   ; the floor), at most 72 * 2.5625 < 256
:  sec
   sbc #L8_TART_X0
   php
   bcs :+
   eor #$FF
   adc #1
:  sta L3_T0                     ; |aim - start|
   asl
   sta L3_T1                     ; * 2
   lda L3_T0
   lsr
   pha
   clc
   adc L3_T1
   sta L3_T1                     ; * 2.5
   pla
   lsr
   lsr
   lsr
   clc
   adc L3_T1                     ; * 2.5625
   ldx #0
   plp
   bcs :+
   eor #$FF                      ; to the left
   clc
   adc #1
   ldx #$FF
:  ldy T8_SLOT
   sta T8_VX,y
   stx T8_VXH,y
   START_SFX l8_throw_sfx
   rts

; Tart X in the air: down a line at a time, across by its step each line
; (X kept)
l8_fly:
   lda T8_LF,x
   clc
   adc T8_V
   sta T8_LF,x
   lda T8_VH
   adc #0
   beq @done
   sta L3_T0
@line:
   lda T8_XF,x
   clc
   adc T8_VX,x
   sta T8_XF,x
   lda T8_X,x
   adc T8_VXH,x
   sta T8_X,x
   inc T8_L,x
   lda T8_L,x
   cmp #L8_TART_FLOOR
   bcs @landed
   dec L3_T0
   bne @line
@done:
   rts
@landed:
   lda #0                        ; it lands on the floor and is gone
   sta T8_ON,x
   rts

; Pointers and the cards' playfield for this frame (in the vertical blank)
l8_prepare:
   ; ---- Alice: standing, walking (alternating) or jumping ----
   ldx #2
   lda A8_JT
   bne @alice
   ldx #0
   lda A8_MOVING
   beq @alice
   lda FRAME_CTR
   and #$08
   beq @alice
   ldx #1
@alice:
   jsr l8_height
   clc
   adc #1
   sta A8_YB                     ; her bottom row (Y 1: on the floor)
   lda alice8_lo,x
   sec
   sbc A8_YB
   sta P8_GFX
   lda alice8_hi,x
   sbc #0
   sta P8_GFX+1
   lda alice8_col_lo,x
   sec
   sbc A8_YB
   sta P8_COL
   lda alice8_col_hi,x
   sbc #0
   sta P8_COL+1
   lda L8_STATE
   cmp #L8_HIT
   beq @blink
   cmp #L8_OUT
   bne @shown
@blink:
   lda FRAME_CTR                 ; hit, or out of time: she blinks
   and #$04
   beq @shown
   lda #<(mask8 - L8_N5 - 1)     ; read through the mask's lead: zeros
   sta P8_MSK
   lda #>(mask8 - L8_N5 - 1)
   sta P8_MSK+1
   jmp @placed
@shown:
   lda #<mask8
   sec
   sbc A8_YB
   sta P8_MSK
   lda #>mask8
   sbc #0
   sta P8_MSK+1
@placed:
   lda A8_X
   clc
   adc #L8_POS_ADJ
   jsr l8_calc_pos
   stx A8_COARSE
   sta A8_FINE

   ; ---- the tart, in K3 and K5: pre-offset by its bottom row there
   ; (K3: Y = 110 - line, K5: Y = 178 - line), or none ----
   lda #<tart8_zeros
   sta TG3
   sta TG5
   lda #>tart8_zeros
   sta TG3+1
   sta TG5+1
   ; with two in the air, each is drawn every other frame
   lda FRAME_CTR
   and #1
   tax
   lda T8_ON,x
   bne :+
   txa
   eor #1
   tax
:  lda T8_X,x
   sta T8_SX
   lda T8_ON,x
   sta T8_SHOWN
   beq @queen
   lda T8_L,x
   cmp #L8_K3_BASE + L8_TART_H - 1
   bcs @k5                       ; below K3
   clc
   adc #<(tart8 - L8_K3_BASE)
   sta TG3
   lda #>(tart8 - L8_K3_BASE)
   adc #0
   sta TG3+1
   jmp @queen
@k5:
   cmp #L8_K5_TOP + L8_TART_H
   bcc @queen                    ; between them (it shows in K5 only when
                                 ; all of it is there, below its first line,
                                 ; so that its moves start from its top row)
   clc
   adc #<(tart8 - L8_K5_BASE)
   sta TG5
   lda #>(tart8 - L8_K5_BASE)
   adc #0
   sta TG5+1

   ; ---- the tart's moves (HMM1), the same distance on from its shape ----
@queen:
   ldx #2
:  lda TG3,x
   clc
   adc #<L8_HM_D
   sta TH3,x
   lda TG3+1,x
   adc #>L8_HM_D
   sta TH3+1,x
   dex
   dex
   bpl :-

   ; ---- the Queen's frame ----
   ldx Q8_FRAME
   lda queen8_lo,x
   sta Q8_PTR
   lda queen8_hi,x
   sta Q8_PTR+1

   ; ---- the cards: each suit, or none, and each card's playfield ----
   ldx #3
   ldy #6
@suit:
   lda bit8,x
   bit CARDS8
   beq @there
   lda #<(suit8_none-1)
   sta H8_PTR,y
   lda #>(suit8_none-1)
   sta H8_PTR+1,y
   lda #0
   beq @card
@there:
   lda suit8_lo,x
   sta H8_PTR,y
   lda suit8_hi,x
   sta H8_PTR+1,y
   lda #$3C                      ; 16 pixels about its middle
@card:
   sta C8_PF1L,x
   dey
   dey
   dex
   bpl @suit
   rts

; Sound effects
l8_stop_sfx:
STOP_SFX

l8_jump_sfx:
.byte 14,4,9,5
.byte 13,4,9,3
.byte 12,4,9,4
END_SFX

l8_card_sfx:
.byte 8,4,8,4
.byte 6,4,8,4
.byte 10,4,8,4
.byte 5,4,8,8
END_SFX

l8_throw_sfx:
.byte 4,8,4,3
.byte 8,8,3,3
.byte 12,8,2,4
END_SFX

l8_splat_sfx:
.byte 20,8,12,4
.byte 31,8,8,10
.byte 12,8,10,8
.byte 24,12,8,12
.byte 31,12,6,20
END_SFX

l8_out_sfx:
.byte 20,12,10,8
.byte 24,12,10,8
.byte 28,12,10,8
.byte 31,12,10,16
END_SFX

l8_win_sfx:
.byte 19,4,8,8
.byte 15,4,8,8
.byte 12,4,8,8
.byte 9,4,8,8
.byte 12,4,8,8
.byte 9,4,8,32
END_SFX


; Final screen: Alice wakes up on the bank, by her sister, under the trees
; of level 1, and "WAKE UP, ALICE" is written over them. Level 1's music
; plays; after a while, fire starts the game again from the title.
;
; Visible scanline map:
;   0-3      sky
;   4-17     "WAKE UP," (P0 and P1, three copies each, vertically delayed:
;            the 48-pixel text kernel)
;  18-20     sky
;  21-34     "ALICE"
;  35-37     sky; P0 and P1 are moved to Alice and her sister
;  38-79     the trees' leaves (PF1, PF2, repeated on the right)
;  80-106    the trunks against the sky
;  107-126   the trunks against the grass
;  127-133   the roots
;  134-136   grass
;  137-164   the path: Alice (P0) and her sister (P1), lines 139-162
;  165-170   grass
;  171-174   black
;  175-184   the score
;  185-191   black

FIN_TEXT_X      = 59        ; the text's left edge (48 pixels)
FIN_SKY         = $9C
FIN_LEAVES      = $C4
FIN_TRUNK       = $14
FIN_GRASS       = $C8
FIN_PATH        = $18
FIN_WAKE_COLOR  = $44
FIN_ALICE_COLOR = $86
FIN_WAIT        = 240       ; frames before fire starts the game again
FIN_T           = L3_T0     ; the text kernel's temporaries
FIN_LINE        = L3_T1

; Into the final screen (from the overscan, or from start_bank7 in the
; START_FINAL debug build)
fin_start:
   lda #L8_FINAL
   sta L8_STATE
   lda #FIN_WAIT
   sta L8_TICK
   lda #0
   sta AUDV0
   sta RELEASED
   INIT_MUSIC fin_music
   rts

; The 48-pixel text: six 8-pixel columns from P0, P1, P0 copies and so on,
; GRP0 and GRP1 vertically delayed; the last four stored on cycles 45, 48,
; 51 and 54, as each copy before has been drawn (x 64, 73, 82, 91)
.macro FIN_TEXT t0, t1, t2, t3, t4, t5
.local loop, go
.if >* <> >(* + 47)              ; the loop would cross a page: skip to
   jmp go                        ; the next
   .res <($100 - <*), $FF
go:
.endif
   ldy #FIN_TEXT_N
loop:
   sta WSYNC
   lda t0-1,y
   sta GRP0                      ; 7
   lda t1-1,y
   sta GRP1                      ; 14
   lda t2-1,y
   sta GRP0                      ; 21
   lda t5-1,y
   sta FIN_T                     ; 28
   ldx t4-1,y                    ; 32
   lda t3-1,y                    ; 36
   sty FIN_LINE                  ; 39
   ldy FIN_T                     ; 42
   sta GRP1                      ; 45
   stx GRP0                      ; 48
   sty GRP1                      ; 51
   sta GRP0                      ; 54
   ldy FIN_LINE
   dey
   bne loop
.assert >loop = >*, error, "the text kernel must not cross a page"
   lda #0
   sta GRP1
   sta GRP0
   sta GRP1
.endmacro

fin_vblank:
   PLAY_MUSIC                    ; 2 lines
   lda #FIN_TEXT_X
   ldy #0
   jsr l8_vb_pos
   lda #FIN_TEXT_X + 8
   ldy #1
   jsr l8_vb_pos
   sta WSYNC
   sta HMOVE
   lda #3                        ; three copies close
   sta NUSIZ0
   sta NUSIZ1
   lda #1
   sta VDELP0
   sta VDELP1
   lda #0
   sta CTRLPF
   sta REFP0
   sta REFP1
   sta ENAM1
   sta GRP0
   sta GRP1
   sta GRP0
   sta PF0
   sta PF1
   sta PF2
   lda #FIN_WAKE_COLOR
   sta COLUP0
   sta COLUP1
   lda #FIN_SKY
   sta COLUBK
   sta HMCLR
   ; after a while, fire (pressed after being let go) starts again
   lda L8_TICK
   beq @fire
   dec L8_TICK
   jmp @wait
@fire:
   bit INPT4
   bpl :+
   lda #1
   sta RELEASED
   bne @wait
:  lda RELEASED
   beq @wait
@restart:
   lda INTIM                     ; finish the frame's vertical blank
   bne @restart
   jmp Reset7                    ; to bank 0, and the title
@wait:
   lda INTIM
   bne @wait
   sta WSYNC
   sta VBLANK                    ; A = 0: start drawing

   ; ---- lines 0-3: sky ----
   sta WSYNC
   sta WSYNC
   sta WSYNC
   ; ---- lines 4-17: "WAKE UP," ----
   FIN_TEXT fin_wake0, fin_wake1, fin_wake2, fin_wake3, fin_wake4, fin_wake5
   ; ---- lines 18-20: sky ----
   lda #FIN_ALICE_COLOR
   sta COLUP0
   sta COLUP1
   sta WSYNC
   sta WSYNC
   ; ---- lines 21-34: "ALICE" ----
   FIN_TEXT fin_alice0, fin_alice1, fin_alice2, fin_alice3, fin_alice4, fin_alice5
   ; ---- lines 35-37: sky; P0 and P1 to Alice and her sister ----
   sta WSYNC
   lda #0                        ; 2
   sta VDELP0                    ; 5
   sta VDELP1                    ; 8
   sta GRP0                      ; 11
   sta GRP1                      ; 14
   sta NUSIZ0                    ; 17
   sta NUSIZ1                    ; 20
   DELAY 20
   sta RESP0                     ; 43: x 63
   DELAY 4
   sta RESP1                     ; 50: x 84
   lda #8
   sta REFP1                     ; her sister faces Alice
   sta WSYNC
   lda #FIN_LEAVES
   sta COLUPF
   sta WSYNC
   ; ---- lines 38-79: the leaves ----
   ldy #FIN_CANOPY_N
@leaf:
   sta WSYNC
   lda fin_leaf_pf1-1,y
   sta PF1
   lda fin_leaf_pf2-1,y
   sta PF2
   dey
   bne @leaf
   ; ---- lines 80-106: the trunks against the sky ----
   sta WSYNC
   lda #FIN_TRUNK
   sta COLUPF
   lda #$03
   sta PF1
   lda #$01
   sta PF2
   ldx #27
@trunk:
   sta WSYNC
   dex
   bne @trunk
   ; ---- lines 107-126: against the grass ----
   lda #FIN_GRASS
   sta COLUBK
   ldx #20
@grass:
   sta WSYNC
   dex
   bne @grass
   ; ---- lines 127-133: the roots ----
   ldy #FIN_ROOTS_N
@root:
   lda fin_root_pf1-1,y
   sta PF1
   lda fin_root_pf2-1,y
   sta PF2
   sta WSYNC
   dey
   bne @root
   ; ---- lines 134-136: grass ----
   sty PF1
   sty PF2
   sta WSYNC
   sta WSYNC
   sta WSYNC
   ; ---- lines 137-164: the path, Alice and her sister ----
   lda #FIN_PATH
   sta COLUBK
   sta WSYNC
   sta WSYNC
   ldy #24
@sprite:
   lda alice8_stand_col-1,y
   sta COLUP0
   lda sister8_col-1,y
   sta COLUP1
   lda alice8_stand-1,y          ; (her 18 rows, through her mask)
   and mask8-1,y
   sta GRP0
   lda sister8_gfx-1,y
   sta GRP1
   sta WSYNC
   dey
   bne @sprite
   lda #0
   sta GRP0
   sta GRP1
   sta WSYNC
   sta WSYNC
   ; ---- lines 165-170: grass ----
   lda #FIN_GRASS
   sta COLUBK
   ldx #6
@grass2:
   sta WSYNC
   dex
   bne @grass2
   ; ---- lines 171-174: black ----
   lda #0
   sta COLUBK
   lda #L8_SCORE_COLOR
   sta COLUPF
   sta WSYNC
   sta WSYNC
   sta WSYNC
   sta WSYNC
   ; ---- lines 175-184: the score ----
   jsr l8_score_lines            ; (and line 185's HMOVE: it is black)
   ; ---- lines 185-191: black ----
   lda #0
   sta PF0
   sta PF1
   sta PF2
   ldx #7
@black:
   sta WSYNC
   dex
   bne @black

   ; overscan
   lda #2
   sta VBLANK
   lda #L8_OSCAN_TIM
   sta TIM64T
   jsr l8_score_digits
   jsr l8_timer_digits
   jsr l8_sfx
@oscan_wait:
   lda INTIM
   bne @oscan_wait
   jmp level8


; Level 1's music (its second half, which ends on the home note)
fin_music:
D_SHARP5 EIGHTH
D5 EIGHTH
D_SHARP5 EIGHTH
A_SHARP4 D_QUARTER
G4 D_QUARTER
F4 EIGHTH
E4 EIGHTH
F4 EIGHTH
C5 D_HALF
A_SHARP4 EIGHTH
D5 EIGHTH
C5 (EIGHTH - 5)
REST 5
C5 EIGHTH
A_SHARP4 EIGHTH
G_SHARP4 (EIGHTH - 5)
REST 5
G_SHARP4 EIGHTH
G4 EIGHTH
F4 EIGHTH
D_SHARP4 HALF
REST EIGHTH
END_MUSIC fin_music

; >>> generated: data
; 1123 bytes from L8_DATA (tables read by Y each stay in their page;
; 4 bytes of padding)
.assert * <= L8_DATA, error, "bank 7's code runs into its data"
.res L8_DATA - *, $FF
fin_leaf_pf1:
.byte $57,$BF,$7F,$7F,$BF,$5F,$FF,$5F,$7F,$BF,$7F,$BF
.byte $FF,$5F,$BF,$7F,$3F,$7F,$7F,$5F,$7F,$3F,$7F,$3F
.byte $5F,$3F,$3F,$1F,$3F,$3F,$3F,$17,$1F,$0F,$1F,$15
.byte $0B,$0D,$02,$07,$01,$02
.assert >(*-42-1) = >(*-1), error, "fin_leaf_pf1 crosses a page"
fin_leaf_pf2:
.byte $AB,$5F,$FF,$FF,$7F,$DF,$3F,$FF,$BF,$5F,$FF,$5F
.byte $BF,$7F,$3F,$7F,$5F,$7F,$7F,$3F,$7F,$3F,$7F,$5F
.byte $7F,$3F,$3F,$1F,$3F,$3F,$3F,$17,$1F,$0B,$1F,$16
.byte $0D,$0B,$07,$05,$00,$01
.assert >(*-42-1) = >(*-1), error, "fin_leaf_pf2 crosses a page"
sister8_gfx:
.byte $6C,$24,$24,$FF,$FF,$FF,$FF,$7F,$7F,$3F,$3E,$3E
.byte $1E,$DE,$DE,$DE,$7E,$3C,$18,$1C,$3C,$3E,$3E,$1C
.assert >(*-24-1) = >(*-1), error, "sister8_gfx crosses a page"
queen8_lo: .byte <(queen8_rest-1), <(queen8_up-1), <(queen8_throw-1)
.byte 0
king8_gfx:
.byte $66,$66,$66,$66,$7E,$7E,$FE,$FE,$FE,$FE,$FF,$FF
.byte $FF,$FF,$FF,$FF,$FF,$FF,$3C,$3C,$7E,$7E,$7E,$7E
.byte $7E,$7E,$7E,$7E,$5A,$5A
.assert >(*-30-1) = >(*-1), error, "king8_gfx crosses a page"
k3_pf1:
.byte $00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$54,$54,$7E,$7E,$7E
.byte $7E,$7E,$7E,$7E,$7E,$7E,$7E,$7E,$7E,$7E,$7E,$7E
.assert >(*-36-1) = >(*-1), error, "k3_pf1 crosses a page"
k3_pf2:
.byte $00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$FC,$FC,$FC,$FC,$FC,$44,$44,$44,$44,$44
.byte $44,$44,$44,$44,$44,$44,$7C,$7C,$7C,$7C,$7C,$7C
.assert >(*-36-1) = >(*-1), error, "k3_pf2 crosses a page"
k3_thr:
.byte $16,$16,$16,$16,$16,$16,$16,$16,$16,$16,$16,$16
.byte $16,$16,$16,$16,$16,$16,$1E,$16,$16,$16,$16,$16
.byte $16,$16,$16,$16,$16,$16,$16,$16,$16,$16,$16,$1E
.assert >(*-36-1) = >(*-1), error, "k3_thr crosses a page"
king8_col:
.byte $00,$00,$42,$42,$42,$42,$42,$42,$44,$44,$44,$44
.byte $0E,$0E,$46,$46,$44,$44,$0E,$0E,$0E,$0E,$3C,$3C
.byte $3C,$3C,$1C,$1C,$1E,$1E
.assert >(*-30-1) = >(*-1), error, "king8_col crosses a page"
queen8_col:
.byte $00,$00,$44,$44,$44,$44,$44,$44,$00,$00,$44,$44
.byte $0E,$0E,$44,$44,$44,$44,$0E,$0E,$3C,$3C,$3C,$3C
.byte $00,$00,$1E,$1E,$1E,$1E
.assert >(*-30-1) = >(*-1), error, "queen8_col crosses a page"
.byte 0
queen8_rest:
.byte $66,$66,$66,$66,$7E,$7E,$7F,$7F,$7F,$7F,$FF,$FF
.byte $FF,$FF,$FF,$FF,$7E,$7E,$7E,$7E,$3C,$3C,$7E,$7E
.byte $7E,$7E,$3C,$3C,$24,$24
.assert >(*-30-1) = >(*-1), error, "queen8_rest crosses a page"
sister8_col:
.byte $00,$3C,$3C,$0E,$84,$84,$86,$86,$86,$86,$86,$86
.byte $86,$0E,$86,$86,$86,$86,$3C,$F4,$3C,$3C,$F4,$F4
.assert >(*-24-1) = >(*-1), error, "sister8_col crosses a page"
.res 2, 0
.byte 0
queen8_up:
.byte $66,$66,$66,$66,$7E,$7E,$7F,$7F,$7F,$7F,$FF,$FF
.byte $FF,$FF,$7F,$7F,$7E,$7E,$FE,$FE,$BC,$BC,$FE,$FE
.byte $FE,$FE,$BC,$BC,$24,$24
.assert >(*-30-1) = >(*-1), error, "queen8_up crosses a page"
.byte 0
queen8_throw:
.byte $66,$66,$66,$66,$7E,$7E,$7F,$7F,$FF,$FF,$FF,$FF
.byte $7F,$7F,$7F,$7F,$7E,$7E,$7E,$7E,$3C,$3C,$7E,$7E
.byte $7E,$7E,$3C,$3C,$24,$24
.assert >(*-30-1) = >(*-1), error, "queen8_throw crosses a page"
k1_pf1:
.byte $7E,$7E,$7E,$7E,$7E,$7E,$7E,$7E,$7E,$7E,$7E,$7E
.byte $7E,$7E,$7E,$7E,$7E,$7E,$7E,$7E,$7E,$FE,$00
.assert >(*-23-1) = >(*-1), error, "k1_pf1 crosses a page"
k1_pf2:
.byte $7C,$7C,$7C,$7C,$7C,$7C,$7C,$7C,$7C,$7C,$7C,$7C
.byte $7C,$7C,$38,$00,$00,$00,$00,$00,$00,$00,$00
.assert >(*-23-1) = >(*-1), error, "k1_pf2 crosses a page"
k1_thr:
.byte $16,$16,$16,$16,$16,$16,$16,$16,$16,$16,$16,$16
.byte $16,$1E,$1E,$16,$16,$16,$16,$16,$16,$16,$16
.assert >(*-23-1) = >(*-1), error, "k1_thr crosses a page"
k1_heart:
.byte $00,$00,$00,$00,$00,$18,$18,$3C,$3C,$7E,$7E,$FF
.byte $FF,$FF,$FF,$FF,$FF,$66,$66,$00,$00,$00,$00
.assert >(*-23-1) = >(*-1), error, "k1_heart crosses a page"
suit8_heart:
.byte $00,$00,$18,$18,$3C,$3C,$7E,$7E,$FF,$FF,$FF,$FF
.byte $FF,$FF,$66,$66,$00,$00,$00,$00
.assert >(*-20-1) = >(*-1), error, "suit8_heart crosses a page"
suit8_club:
.byte $00,$00,$3C,$3C,$18,$18,$DB,$DB,$FF,$FF,$DB,$DB
.byte $3C,$3C,$3C,$3C,$18,$18,$00,$00
.assert >(*-20-1) = >(*-1), error, "suit8_club crosses a page"
suit8_diamond:
.byte $00,$00,$18,$18,$3C,$3C,$7E,$7E,$FF,$FF,$FF,$FF
.byte $7E,$7E,$3C,$3C,$18,$18,$00,$00
.assert >(*-20-1) = >(*-1), error, "suit8_diamond crosses a page"
suit8_spade:
.byte $00,$00,$3C,$3C,$18,$18,$DB,$DB,$FF,$FF,$FF,$FF
.byte $7E,$7E,$3C,$3C,$18,$18,$00,$00
.assert >(*-20-1) = >(*-1), error, "suit8_spade crosses a page"
suit8_none:
.byte $00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.assert >(*-20-1) = >(*-1), error, "suit8_none crosses a page"
.res 2, 0
; Alice (stand, from level 1), bottom row first
alice8_stand:
.byte $0C,$08,$08,$3F,$3F,$3F,$1E,$1E,$1E,$0C,$0C,$0C
.byte $0C,$14,$1C,$1C,$1E,$0C
floor8_pf0:
.byte $C0,$C0,$30,$30,$30,$30,$C0,$C0,$C0,$C0,$30,$30
.byte $30,$30
.assert >(*-14-1) = >(*-1), error, "floor8_pf0 crosses a page"
floor8_pf1:
.byte $33,$33,$CC,$CC,$CC,$CC,$33,$33,$33,$33,$CC,$CC
.byte $CC,$CC
.assert >(*-14-1) = >(*-1), error, "floor8_pf1 crosses a page"
floor8_pf2:
.byte $CC,$CC,$33,$33,$33,$33,$CC,$CC,$CC,$CC,$33,$33
.byte $33,$33
.assert >(*-14-1) = >(*-1), error, "floor8_pf2 crosses a page"
fin_wake0:
.byte $8A,$8A,$DA,$DA,$AA,$AA,$AB,$AB,$8A,$8A,$8A,$8A
.byte $89,$89
.assert >(*-14-1) = >(*-1), error, "fin_wake0 crosses a page"
fin_wake1:
.byte $28,$28,$29,$29,$2A,$2A,$EC,$EC,$2A,$2A,$29,$29
.byte $C8,$C8
.assert >(*-14-1) = >(*-1), error, "fin_wake1 crosses a page"
fin_wake2:
.byte $BE,$BE,$20,$20,$20,$20,$3C,$3C,$20,$20,$20,$20
.byte $BE,$BE
.assert >(*-14-1) = >(*-1), error, "fin_wake2 crosses a page"
fin_wake3:
.byte $01,$01,$02,$02,$02,$02,$02,$02,$02,$02,$02,$02
.byte $02,$02
.assert >(*-14-1) = >(*-1), error, "fin_wake3 crosses a page"
fin_wake4:
.byte $C8,$C8,$28,$28,$28,$28,$2F,$2F,$28,$28,$28,$28
.byte $2F,$2F
.assert >(*-14-1) = >(*-1), error, "fin_wake4 crosses a page"
fin_wake5:
.byte $10,$10,$08,$08,$18,$18,$00,$00,$80,$80,$80,$80
.byte $00,$00
.assert >(*-14-1) = >(*-1), error, "fin_wake5 crosses a page"
fin_alice1:
.byte $45,$45,$45,$45,$45,$45,$7D,$7D,$45,$45,$45,$45
.byte $39,$39
.assert >(*-14-1) = >(*-1), error, "fin_alice1 crosses a page"
fin_alice2:
.byte $F3,$F3,$01,$01,$01,$01,$01,$01,$01,$01,$01,$01
.byte $03,$03
.assert >(*-14-1) = >(*-1), error, "fin_alice2 crosses a page"
fin_alice3:
.byte $8E,$8E,$11,$11,$10,$10,$10,$10,$10,$10,$11,$11
.byte $8E,$8E
.assert >(*-14-1) = >(*-1), error, "fin_alice3 crosses a page"
fin_alice4:
.byte $7C,$7C,$40,$40,$40,$40,$78,$78,$40,$40,$40,$40
.byte $7C,$7C
.assert >(*-14-1) = >(*-1), error, "fin_alice4 crosses a page"
fin_root_pf1:
.byte $10,$18,$0C,$0F,$07,$07,$07
.assert >(*-7-1) = >(*-1), error, "fin_root_pf1 crosses a page"
fin_root_pf2:
.byte $08,$0C,$06,$07,$03,$03,$03
.assert >(*-7-1) = >(*-1), error, "fin_root_pf2 crosses a page"
; Alice (run, from level 1), bottom row first
alice8_run:
.byte $13,$12,$0C,$3F,$3F,$3F,$1E,$1E,$1E,$0C,$0C,$0C
.byte $0C,$14,$1C,$1C,$1E,$0C
; Alice (jump, from level 1), bottom row first
alice8_jump:
.byte $10,$18,$3F,$3F,$3F,$1E,$1E,$1E,$0C,$0C,$1C,$2C
.byte $14,$1C,$1C,$1E,$0C,$00
alice8_stand_col:
.byte $12,$0E,$0E,$96,$96,$96,$96,$96,$96,$0E,$0E,$0E
.byte $0E,$1C,$1C,$1C,$1C,$1C
alice8_jump_col:
.byte $12,$0E,$96,$96,$96,$96,$96,$96,$0E,$0E,$0E,$0E
.byte $1C,$1C,$1C,$1C,$1C,$00
suit8_lo: .byte <(suit8_heart-1), <(suit8_club-1), <(suit8_diamond-1), <(suit8_spade-1)
suit8_hi: .byte >(suit8_heart-1), >(suit8_club-1), >(suit8_diamond-1), >(suit8_spade-1)
queen8_hi: .byte >(queen8_rest-1), >(queen8_up-1), >(queen8_throw-1)
alice8_lo: .byte <alice8_stand, <alice8_run, <alice8_jump
alice8_hi: .byte >alice8_stand, >alice8_run, >alice8_jump
alice8_col_lo: .byte <alice8_stand_col, <alice8_stand_col, <alice8_jump_col
alice8_col_hi: .byte >alice8_stand_col, >alice8_stand_col, >alice8_jump_col
; The tart (ENAM1 and NUSIZ1), bottom row first, 45 zeros either side
tart8_zeros:
.res 45, 0
tart8:
.byte $27,$27,$37,$37,$37,$17
; The tart's moves (HMM1) into each row, bottom first (from the line
; below it); 44 zeros before them
.res 44, 0
.byte $20
hm8:
.byte $00,$E0,$00,$00,$30,$D0
; The mask: 45 zeros, 18 ones, 26 zeros
.res 45, 0
mask8:
.res 18, $FF
.res 26, 0
fin_alice0 = suit8_none
fin_alice5 = suit8_none
; <<< generated: data

.assert * <= $FFF4, error, "bank 7 runs into the bank switch addresses"

.org $FFFA
.segment "VECTORS7"
.word Reset7          ; NMI
.word Reset7          ; RESET
.word Reset7          ; IRQ
