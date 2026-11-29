.ifndef VSYNC
.include "atari2600.inc"
.endif
.include "bank.inc"
.include "ram.inc"
.include "sprites.inc"
.include "playfield.inc"

.org $B000
.segment "BANK5"
Reset5:
   bit BANK0
   nop
   nop
   nop
jump_b5_b1:
   bit BANK1
   nop
   nop
   nop
jump_b5_b2:
   bit BANK2
   nop
   nop
   nop
jump_b5_b3:
   bit BANK3
   ; Bank 5 entry: bank 4 arrives at offset 33, the level 6 debug ROM's
   ; bank 0 at offset 24
   nop
   nop
   nop
   nop
   nop
   nop
   nop
   nop
   nop
   nop
   nop
   nop
.assert * - Reset5 = 33, error, "bank 5 entry misplaced"
   jmp start_bank5
jump_b5_b6:
   bit BANK6

   ; Graphics Data

digits1_5:
   DIGITS_1

digits02_5:
   DIGITS_02

; Level 6: the Mad Tea Party
;
; The table runs away from us up the screen, with the Hatter at the far
; end, the March Hare and the Dormouse at its sides and Alice, seen from
; behind, at the near end. The Hatter throws teapots, teacups and cakes at
; her: she must keep out of the way of the teapots and teacups, and catch
; the cakes (100 points each). The Hare looks up at the Hatter at every
; throw, then turns to watch it come down; the Dormouse puts his head on
; the table after 10 seconds. If Alice lasts the 60 seconds she stops, the
; Dormouse wakes, and the Hatter's pocket watch flies to her (200 points).
; The music is "Twinkle, Twinkle, Little Bat".
;
; Visible scanline map (Y = 176 - line, down to band D):
;   0-17     score (left) and timer (right): digits on lines 8-17
;  18        the woods start; the band's first line is loaded
;  19-47     band A: the trees, the Hatter (P1) and the far end of the table
;  48        P1 moves to the Dormouse (two copies: the Hare is the second)
;  49-76     band B: the Dormouse and the Hare (P1)
;  77-129    band C: the table
;  130-131   Alice's two players are placed
;  132-191   band D: Alice (P0 and P1, double width, 2 lines per row; P1
;            reflected) at the near end of the table and its legs
; The thrown object is P0 (one colour) in bands A-C, read through a mask so
; that its graphics need no zero padding. The playfield is reflected below
; the score.
;
; The regions between "; >>> generated: NAME" and "; <<< generated: NAME"
; come from tools/tables/gen_level6.py and gen_l6_music.py (see
; tools/README.md): change those scripts and splice their output back in.

L6_VBLANK_TIM   = 43
L6_OSCAN_TIM    = 35
L6_SCORE_COLOR  = $96
L6_TIME         = $60       ; seconds, BCD
L6_SLEEP_TIME   = $50       ; the Dormouse falls asleep below this
L6_ALICE_START_X = 64       ; her centre is 16 pixels right of this
L6_FIRST_THROW  = 60        ; frames before the first throw
L6_WINDUP       = 14        ; frames the Hatter's arm is up before a throw
L6_ARM_FRAMES   = 10        ; frames it stays forward after
L6_WATCH_STEP   = 2         ; lines a frame
L6_DEATH_FRAMES = 90
L6_WIN_FRAMES   = 60
L6_CAKE         = 2         ; OBJ_TYPE
L6_WATCH        = 3
L6_JUDGE_ROWS   = 10        ; rows of the hit test a frame (at most ~140 cycles each)

; L6_STATE
L6_PLAYING      = 0
L6_DYING        = 1         ; hit by a teapot or a teacup
L6_TIMES_UP     = 2         ; the watch is on its way
L6_WON          = 3
L6_STARTING     = $FF

; >>> generated: constants
L6_TOP_Y = 157
L6_AB_Y = 128
L6_B_END_Y = 99
L6_C_END_Y = 46
L6_D_ROWS = 30
L6_HAT_X = 76
L6_DORM_X = 45
L6_HAND_X = 86
L6_HAND_Y = 147
L6_END_Y = 53
L6_HARE_TURN_Y = 97
L6_ALICE_MIN_X = 24
L6_ALICE_MAX_X = 104
L6_TARGET_MIN = 40
L6_TARGET_MAX = 124
L6_SIZE_M_Y = 118
L6_SIZE_L_Y = 84
L6_WOODS = $C2
L6_AB_PF1 = $00
L6_AB_PF2 = $FC
L6_THROWS = 60
L6_THROWS_LOOP = 48
L6_DORM_COLOR = 36
L6_STEP_FRAC = 114
L6_PATH_START = 33
; <<< generated: constants

; (Ahead of the kernel, so that its loops fall in one page)

; Sound effects
l6_stop_sfx:
STOP_SFX

l6_throw_sfx:
.byte 4,8,4,3
.byte 7,8,3,3
.byte 10,8,2,4
END_SFX

l6_catch_sfx:
.byte 12,4,8,4
.byte 9,4,8,4
.byte 7,4,8,8
END_SFX

l6_crash_sfx:
.byte 2,8,8,3
.byte 4,8,6,3
.byte 6,8,3,4
END_SFX

l6_hit_sfx:
.byte 6,8,12,6
.byte 12,8,10,8
.byte 18,12,8,10
.byte 24,12,8,12
.byte 31,12,6,20
END_SFX

l6_watch_sfx:
.byte 11,4,6,4
.byte 0,0,0,8
.byte 11,4,6,4
.byte 0,0,0,8
.byte 11,4,6,4
END_SFX

l6_win_sfx:
.byte 19,4,8,8
.byte 15,4,8,8
.byte 12,4,8,8
.byte 9,4,8,24
END_SFX

; A = L3_T0 * L3_T1 / 256 (L3_T1 is lost)
l6_mul:
   lda #0
   ldx #8
   lsr L3_T1
@loop:
   bcc :+
   clc
   adc L3_T0
:  ror
   ror L3_T1
   dex
   bne @loop
   rts

start_bank5:
   ; Everything else is set up in the first frame's vertical blank
   ; (l6_setup), so the transition frame keeps its exact length
   lda #L6_STARTING
   sta L6_STATE
   jmp level6

level6:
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
   lda #L6_VBLANK_TIM
   sta TIM64T

; 37 scanlines of vertical blank, timed by RIOT
   inc FRAME_CTR
   lda L6_STATE
   cmp #L6_STARTING
   bne :+
   jsr l6_setup
:  lda LANDED
   beq :+
   jsr l6_judge
:  jsr l6_prepare

   ; Position the thrown object (P0) and the Hatter (P1)
   lda OBJ_X
   ldy #0
   jsr l6_vb_pos
   lda #L6_HAT_X
   ldy #1
   jsr l6_vb_pos
   sta WSYNC
   sta HMOVE

@vblank_wait:
   lda INTIM
   bne @vblank_wait
   sta HMCLR                     ; no motion for the strip's HMOVEs
   lda OBJ_NUSIZ
   sta NUSIZ0
   lda #0
   sta NUSIZ1
   sta REFP1
   sta CTRLPF                    ; the score is not reflected
   sta WSYNC
   sta VBLANK                    ; A = 0: start drawing

; 192 visible scanlines
   ; lines 0-7: black, above the digits
   sta COLUBK
   sta PF0
   sta PF1
   sta PF2
   lda #L6_SCORE_COLOR
   sta COLUPF
   ldx #8
@above_score:
   sta WSYNC
   dex
   bne @above_score

   ; lines 8-17: score (PF1, PF2 left, PF0 right) and timer (PF2 right),
   ; as in levels 4 and 5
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

   ; line 18: the woods, the playfield reflected from here on; the first
   ; band line is loaded.
   ; From here to the bottom every line starts with an HMOVE, which blacks
   ; out its first 8 pixels: a clean black strip down the left edge, so the
   ; one that places Alice (line 131) leaves no notch. HMxx is 0 except
   ; from line 129 to line 131.
   sta HMOVE                     ; 3
   lda #L6_WOODS
   sta COLUBK
   lda #0
   sta PF0
   sta PF1
   sta PF2
   lda #1
   sta CTRLPF
   ldy #L6_TOP_Y
   lda (OBJ_PTR),y
   and (MASK_PTR),y
   tax
   lda (HAT_PTR),y

   ; ---- band A: lines 19-47 ----
   ; Pipeline: X = GRP0 (the object), A = GRP1 (the Hatter), read on the
   ; line before. The tables read by Y never cross a page.
@band_a:
   sta WSYNC
   sta HMOVE                     ; 3
   sta GRP1                      ; 6
   lda pf6_col,y
   sta COLUPF                    ; 13
   lda pf6_pf0,y
   sta PF0                       ; 20: before left PF0 past the strip (25.3)
   lda pf6_pf1,y
   sta PF1                       ; 27: before left PF1 (cycle 28)
   lda pf6_pf2,y
   sta PF2                       ; 34: before left PF2 (cycle 38.7)
   stx GRP0                      ; 37: the object is near the Hatter's hand
                                 ;     in band A (x 60 or more, cycle 42.7)
   lda hat_col,y
   sta COLUP1                    ; 44: before the Hatter (cycle 48)
   dey
   lda (OBJ_PTR),y
   and (MASK_PTR),y
   tax
   lda (HAT_PTR),y
   cpy #L6_AB_Y
   bne @band_a                   ; 68, 71 with every page crossing
.assert >@band_a = >*, error, "band A loop must not cross a page"

   ; ---- line 48: P1 moves to the Dormouse ----
   sta WSYNC
   sta HMOVE                     ; 3
   stx GRP0                      ; 6
   lda #0
   sta GRP1                      ; 11
   lda #L6_AB_PF1
   sta PF1                       ; 16
   lda #L6_AB_PF2
   sta PF2                       ; 21
   lda #4                        ; two copies, 64 pixels apart
   sta NUSIZ1                    ; 26
   DELAY 7
   sta RESP1                     ; 36: x = 3 * 36 - 63 = 45
.assert L6_DORM_X = 3 * 36 - 63, error, "the Dormouse is placed on cycle 36"
   dey
   lda (OBJ_PTR),y
   and (MASK_PTR),y
   tax
   lda (DORM_PTR),y

   ; ---- band B: lines 49-76 ----
   ; GRP1 is the Dormouse (x 45-52) until it has been drawn, then the
   ; Hare (the second copy, x 109-116)
@band_b:
   sta WSYNC
   sta HMOVE                     ; 3
   stx GRP0                      ; 6
   sta GRP1                      ; 9: the Dormouse
   lda #L6_DORM_COLOR
   sta COLUP1                    ; 14
   lda pf6_pf1,y
   sta PF1                       ; 21
   lda pf6_pf2,y
   sta PF2                       ; 28
   lda (HARE_PTR),y
   tax
   lda hare_col,y
   stx GRP1                      ; 42-43: the Hare (after cycle 40, before 59)
   sta COLUP1                    ; 45-46
   dey
   lda (OBJ_PTR),y
   and (MASK_PTR),y
   tax
   lda (DORM_PTR),y
   cpy #L6_B_END_Y
   bne @band_b                   ; 69, 73 with every page crossing
.assert >@band_b = >*, error, "band B loop must not cross a page"

   ; ---- band C: lines 77-129 ----
   ; GRP1 is left blank by the last line of band B
@band_c:
   sta WSYNC
   sta HMOVE                     ; 3
   stx GRP0                      ; 6
   lda pf6_pf1,y
   sta PF1                       ; 13
   lda pf6_pf2,y
   sta PF2                       ; 20
   dey
   lda (OBJ_PTR),y
   and (MASK_PTR),y
   tax
   cpy #L6_C_END_Y + 1
   bne @band_c                   ; 39
.assert >@band_c = >*, error, "band C loop must not cross a page"

   ; line 129, the last of band C: Alice's fine motion goes into HMP0 and
   ; HMP1 (24 cycles after this line's HMOVE). Line 130's HMOVE moves the
   ; players before they are placed, which does not matter; line 131's
   ; moves them to her.
   sta WSYNC
   sta HMOVE                     ; 3
   stx GRP0                      ; 6
   lda pf6_pf1,y
   sta PF1                       ; 13
   lda pf6_pf2,y
   sta PF2                       ; 20
   ldx #0                        ; for line 130's GRP0
   lda ALICE_FINE
   sta HMP0                      ; 28
   lda ALICE_FINE1
   sta HMP1                      ; 34

   ; ---- lines 130-131: Alice's players (the playfield stays as it is) ----
   ; RESP0 on cycle 17 + 5 * coarse, as in l6_vb_pos, and RESP1 5 cycles
   ; (15 pixels) later; ALICE_FINE1 moves P1 one pixel more to the right
   sta WSYNC
   sta HMOVE                     ; 3
   stx GRP0                      ; 6
   ldx ALICE_COARSE              ; 9
   lda #5                        ; both double width
   sta a:NUSIZ0                  ; 15
@coarse:
   dex
   bne @coarse
.assert >@coarse = >*, error, "Alice's positioning loop must not cross a page"
   sta RESP0                     ; 17 + 5 * coarse (coarse <= 8: 57)
   nop
   sta RESP1                     ; 62 at most
.assert (L6_ALICE_MAX_X + 19) / 15 <= 8, error, "Alice's positioning line runs too long"
   sta NUSIZ1                    ; 65
   sta WSYNC
   sta HMOVE                     ; 3
   lda #8                        ; P1 shows her left half reflected
   sta REFP1
   ldy #L6_D_ROWS - 1
   lda (ALICE_PTR2),y
   sta L3_T0
   lda alice6_col,y
   sta L3_T1
   ldx d6_col,y
   lda (ALICE_PTR),y
   sta HMCLR                     ; 37: over 24 cycles after HMOVE

   ; ---- band D: lines 132-191, 2 lines per row ----
   ; Pipeline: X = COLUPF, A = GRP0, L3_T0 = GRP1, L3_T1 = her colour
@band_d:
   sta WSYNC
   sta HMOVE                     ; 3
   stx COLUPF                    ; 6
   sta GRP0                      ; 9
   lda L3_T0
   sta GRP1                      ; 15
   lda d6_pf1,y
   sta PF1                       ; 22: before left PF1 (cycle 28)
   lda L3_T1
   sta COLUP0                    ; 28: before her left half (x >= 24, cycle 30.7)
   sta COLUP1                    ; 31: before her right half (x >= 40, cycle 36)
   lda d6_pf2,y
   sta PF2                       ; 38: before left PF2 (cycle 38.7)
   dey
   bmi @band_d_done
   lda (ALICE_PTR2),y
   sta L3_T0
   lda alice6_col,y
   sta L3_T1
   ldx d6_col,y
   lda (ALICE_PTR),y
   sta WSYNC                     ; the row's second line
   sta HMOVE
   jmp @band_d
@band_d_done:
   sta WSYNC
   sta HMOVE

; 30 lines overscan, timed by RIOT
   sta WSYNC
   lda #2
   sta VBLANK
   lda #L6_OSCAN_TIM
   sta TIM64T
   lda #0
   sta GRP0
   sta GRP1
   sta PF0
   sta PF1
   sta PF2
   sta COLUBK

   jsr l6_update
   jsr l6_digits
   PLAY_SFX

   ; Won and the pause is over: on to the next level
   lda L6_STATE
   cmp #L6_WON
   bne @oscan_wait
   lda DEAD
   bne @oscan_wait
   lda #0
   sta AUDV0
   sta AUDV1
   sta NUSIZ0
   sta NUSIZ1
   sta REFP1
   sta CTRLPF
@exit_wait:
   lda INTIM
   bne @exit_wait
   jmp jump_b5_b6

@oscan_wait:
   lda INTIM
   bne @oscan_wait
   jmp level6

; First frame of level 6: clear what the previous level left behind
l6_setup:
   lda #0
   sta FRAME_CTR
   ldx #CXCLR                    ; every TIA register from NUSIZ0 up (the
@clear:                          ; strobes among them do no harm here)
   sta 0,x
   dex
   cpx #NUSIZ0
   bcs @clear
   ; fall through

; Start (or restart) level 6
l6_start:
   lda #L6_TIME
   sta L6_TIMER
   lda #60
   sta TIMER_FRAMES
   lda #L6_ALICE_START_X
   sta ALICE_X
   lda #$FF
   sta OBJ_TYPE                  ; nothing in the air
   lda #L6_FIRST_THROW
   sta THROW_WAIT
   lda #0
   sta THROW_IDX
   sta ARM_TIMER
   sta HARE_LOOK
   sta ALICE_MOVING
   sta DEAD
   sta LANDED
   lda #L6_PLAYING
   sta L6_STATE
   START_SFX l6_stop_sfx
   INIT_MUSIC l6_music
   rts

; One frame of the game (in the overscan)
l6_update:
   lda ARM_TIMER
   beq :+
   dec ARM_TIMER
:  lda L6_STATE
   beq @play
   cmp #L6_TIMES_UP
   bne :+
   jmp l6_watch_tick
:  dec DEAD                      ; dying or won: everything waits
   bne @done
   lda L6_STATE
   cmp #L6_DYING
   bne @done                     ; won: the overscan code moves on
   lda #0                        ; dying costs Alice her whole score
   sta SCORE_1
   sta SCORE_100
   sta SCORE_10K
   jmp l6_start
@done:
   rts

@play:
   ; The clock
   dec TIMER_FRAMES
   bne @clock_done
   lda #60
   sta TIMER_FRAMES
   sed
   lda L6_TIMER
   sec
   sbc #1
   sta L6_TIMER
   cld
   bne @clock_done
   jmp l6_times_up
@clock_done:
   PLAY_MUSIC                    ; 2 lines
   jsr l6_walk
   ; fall through

; The Hatter's throws, and the thing in the air
l6_throw:
   lda LANDED
   bne @done                     ; still being judged
   lda OBJ_TYPE
   bpl @flying
   dec THROW_WAIT
   bne @done
   ; he throws the next one
   ldx THROW_IDX
   lda throw_kind,x
   and #3
   sta OBJ_TYPE
   lda throw_kind,x
   lsr
   lsr
   sta OBJ_SPEED
   txa                           ; the wait after it comes down:
   lsr                           ; 32 - its number / 4
   lsr
   eor #$FF
   sec
   adc #32
   sta THROW_WAIT
   lda ALICE_X
   clc
   adc #16                       ; her centre
   clc
   adc throw_aim,x               ; (signed, and never takes it below 0)
   cmp #L6_TARGET_MIN
   bcs :+
   lda #L6_TARGET_MIN
:  cmp #L6_TARGET_MAX + 1
   bcc :+
   lda #L6_TARGET_MAX
:  sec
   sbc #L6_HAND_X
   sta OBJ_DX
   lda #L6_HAND_X
   sta OBJ_CX
   lda #L6_HAND_Y
   sta OBJ_Y
   lda #0
   sta OBJ_T
   lda #L6_ARM_FRAMES
   sta ARM_TIMER
   lda #1
   sta HARE_LOOK                 ; the Hare looks up at the Hatter
   inx
   cpx #L6_THROWS
   bne :+
   ldx #L6_THROWS_LOOP
:  stx THROW_IDX
   START_SFX l6_throw_sfx
@done:
   rts

@flying:
   lda OBJ_T
   clc
   adc OBJ_SPEED
   bcs l6_land
   sta OBJ_T
   lsr
   lsr
   tax                           ; step 0-63
   lda fly_y,x
   sta OBJ_Y
   cmp #L6_HARE_TURN_Y
   bcs :+
   lda #0
   sta HARE_LOOK                 ; and turns to watch it come down
:  lda fly_p,x
   sta L3_T1
   lda OBJ_DX
   bpl :+
   eor #$FF
   clc
   adc #1
:  sta L3_T0                     ; |dx|
   jsr l6_mul                    ; A = |dx| * progress / 256
   ldx OBJ_DX
   bmi @left
   clc
   adc #L6_HAND_X
   sta OBJ_CX
   rts
@left:
   eor #$FF
   sec
   adc #L6_HAND_X                ; L6_HAND_X - A
   sta OBJ_CX
   rts

; It has come down at the end of its flight, just above Alice. Whether it
; hits her is worked out in the next vertical blank (l6_judge).
l6_land:
   lda #L6_END_Y
   sta OBJ_Y
   lda #L6_HAND_X
   clc
   adc OBJ_DX
   sta OBJ_CX                    ; where it was aimed
   lda #0
   sta HARE_LOOK
   lda #1
   sta LANDED
   rts

; Carry its path on down through Alice's rows (2 lines each) and see whether
; it crosses any of her pixels as she is drawn: a teapot or a teacup that
; does has hit her, and stays where it hit; a cake that does is caught.
; L6_JUDGE_ROWS rows a frame, so it takes a few frames.
l6_judge:
   lda LANDED
   cmp #1
   bne @resume
   inc LANDED
   ; the step a row: |dx| * (5 + L6_STEP_FRAC / 256) / 256 pixels
   lda OBJ_DX
   bpl :+
   eor #$FF
   clc
   adc #1
:  sta L3_T0                     ; |dx| <= 46
   lda #L6_STEP_FRAC
   sta L3_T1
   jsr l6_mul
   sta PATH_SF
   lda L3_T0
   asl
   asl
   adc L3_T0
   adc PATH_SF                   ; at most 250
   ldx #0
   bit OBJ_DX
   bpl :+
   eor #$FF
   clc
   adc #1
   beq :+
   dex
:  sta PATH_SF
   stx PATH_S
   lda OBJ_CX
   sta PATH_X
   lda #$80
   sta PATH_XF
   ldx OBJ_TYPE
   lda ALICE_X
   clc
   adc obj_b,x
   sta PATH_B
   lda obj_wm1,x
   sta PATH_W1
   clc
   adc #32
   sta PATH_LIM
   lda #L6_PATH_START
   sta PATH_ROW
@resume:
   lda #L6_JUDGE_ROWS
   sta PATH_N
   ldy PATH_ROW
@row:
   clc
   lda PATH_XF
   adc PATH_SF
   sta PATH_XF
   lda PATH_X
   adc PATH_S
   sta PATH_X
   cpy #L6_D_ROWS
   bcs @next                     ; not down to her yet
   sec
   sbc PATH_B                    ; its right edge, from her left edge
   cmp PATH_LIM
   bcs @next                     ; not level with her
   tax
   cmp #32
   bcc :+
   lda #31
:  lsr
   sta L3_T1                     ; the last of her columns it covers
   txa
   sec
   sbc PATH_W1
   bcs :+
   lda #0
:  lsr
   sta L3_T0                     ; the first
   ; her left half (P0): columns 0-7 are bits 7-0
   cmp #8
   bcs @right
   tax
   lda shr6,x
   ldx L3_T1
   cpx #7
   bcs :+
   eor shr6+1,x
:  and (ALICE_PTR),y
   bne @hit
@right:
   ; her right half (P1, reflected): column 8 + j is bit j
   lda L3_T1
   sec
   sbc #8
   bcc @next
   tax
   lda shl6+1,x
   sta PATH_M
   lda L3_T0
   sec
   sbc #8
   bcs :+
   lda #0
:  tax
   lda shl6,x
   eor PATH_M
   and (ALICE_PTR2),y
   bne @hit
@next:
   dey
   bmi @missed
   dec PATH_N
   bne @row
   sty PATH_ROW                  ; more next frame
   rts
@missed:
   lda #0
   sta LANDED
   lda OBJ_TYPE                  ; it missed her
   cmp #L6_CAKE
   beq @gone
   START_SFX l6_crash_sfx        ; and smashes
@gone:
   lda #$FF
   sta OBJ_TYPE
   rts
@hit:
   lda #0
   sta LANDED
   lda OBJ_TYPE
   cmp #L6_CAKE
   bne @hurt
   ADD_SCORE 100
   START_SFX l6_catch_sfx
   jmp @gone
@hurt:
   lda #0
   sta AUDV0                     ; the music stops
   lda #L6_DYING
   sta L6_STATE
   lda #L6_DEATH_FRAMES
   sta DEAD
   START_SFX l6_hit_sfx
   rts                           ; it stays where it hit her

; Joystick: walk right / left, 1.5 pixels a frame, along the table's end
l6_walk:
   lda #0
   sta ALICE_MOVING
   ldx #1
   lda FRAME_CTR
   lsr
   bcc :+
   inx
:  stx L3_T0
   lda SWCHA
   bmi @check_left               ; bit 7 clear = right
   inc ALICE_MOVING
   lda ALICE_X
   clc
   adc L3_T0
   cmp #L6_ALICE_MAX_X + 1
   bcc @moved
   lda #L6_ALICE_MAX_X
   bne @moved
@check_left:
   asl                           ; bit 6 clear = left
   bmi @done
   inc ALICE_MOVING
   lda ALICE_X
   sec
   sbc L3_T0
   cmp #L6_ALICE_MIN_X
   bcs @moved
   lda #L6_ALICE_MIN_X
@moved:
   sta ALICE_X
@done:
   rts

; Time is up: Alice has won. The music stops and the Hatter's pocket watch
; takes the place of whatever is in the air (or he throws it).
l6_times_up:
   lda #0
   sta AUDV0
   sta HARE_LOOK
   sta LANDED                    ; whatever had landed is forgotten
   lda #L6_TIMES_UP
   sta L6_STATE
   lda OBJ_TYPE
   bpl :+
   lda #L6_HAND_X
   sta OBJ_CX
   lda #L6_HAND_Y
   sta OBJ_Y
   lda #L6_ARM_FRAMES
   sta ARM_TIMER
:  lda #L6_WATCH
   sta OBJ_TYPE
   START_SFX l6_watch_sfx
   rts

; The watch flies straight down to Alice, closing an eighth of the gap to
; her centre each frame
l6_watch_tick:
   lda OBJ_Y
   sec
   sbc #L6_WATCH_STEP
   cmp #L6_END_Y
   bcs :+
   lda #L6_END_Y
:  sta OBJ_Y
   lda ALICE_X
   clc
   adc #16
   sec
   sbc OBJ_CX
   beq @aimed
   bcc @left
   lsr
   lsr
   lsr
   bne :+
   lda #1
:  clc
   adc OBJ_CX
   sta OBJ_CX
   bne @aimed                    ; (always: it is never at x 0)
@left:
   eor #$FF
   adc #1                        ; carry is clear: the distance
   lsr
   lsr
   lsr
   bne :+
   lda #1
:  sta L3_T0
   lda OBJ_CX
   sec
   sbc L3_T0
   sta OBJ_CX
@aimed:
   lda OBJ_Y
   cmp #L6_END_Y
   bne @done
   lda #$FF                      ; she has it
   sta OBJ_TYPE
   ADD_SCORE 200
   lda #L6_WON
   sta L6_STATE
   lda #L6_WIN_FRAMES
   sta DEAD
   START_SFX l6_win_sfx
@done:
   rts

; Pointers and positions for this frame
l6_prepare:
   ; The thrown object: small, medium or large by how near it is
   lda OBJ_TYPE
   bpl @object
   lda #<mask6_none              ; zeros on every line
   sta MASK_PTR
   sta OBJ_PTR
   lda #>mask6_none
   sta MASK_PTR+1
   sta OBJ_PTR+1
   lda #0
   sta OBJ_X
   sta OBJ_NUSIZ
   beq @object_done
@object:
   ldx #0
   lda OBJ_Y
   cmp #L6_SIZE_M_Y + 1
   bcs @size
   inx
   cmp #L6_SIZE_L_Y + 1
   bcs @size
   inx
@size:
   lda OBJ_CX
   sec
   sbc size_half_x,x
   sta OBJ_X
   lda size_nusiz,x
   sta OBJ_NUSIZ
   lda OBJ_Y
   sec
   sbc size_half_y,x
   sta L3_T1                     ; Y of its bottom row
   stx L3_T0
   ldy OBJ_TYPE
   tya
   asl
   adc OBJ_TYPE
   adc L3_T0
   tax                           ; type * 3 + size
   lda obj_gfx_lo,x
   sec
   sbc L3_T1
   sta OBJ_PTR
   lda obj_gfx_hi,x
   sbc #0
   sta OBJ_PTR+1
   lda #<mask6_mid
   sec
   sbc L3_T1
   sta MASK_PTR
   lda #>mask6_mid
   sbc #0
   sta MASK_PTR+1
   lda obj_color,y
   sta COLUP0
@object_done:

   ; The Hatter: arm at rest, raised (about to throw) or thrown forward;
   ; he blinks every 128 frames
   ldx #4
   lda ARM_TIMER
   bne @arm
   ldx #0
   lda L6_STATE
   bne @arm
   lda OBJ_TYPE
   bpl @arm
   lda THROW_WAIT
   cmp #L6_WINDUP
   bcs @arm
   ldx #2
@arm:
   lda FRAME_CTR
   and #$7F
   cmp #6
   bcs :+
   inx
:  lda hat_ptr_lo,x
   sta HAT_PTR
   lda hat_ptr_hi,x
   sta HAT_PTR+1

   ; The Hare looks at Alice or the Hatter
   ldx HARE_LOOK
   lda hare_ptr_lo,x
   sta HARE_PTR
   lda hare_ptr_hi,x
   sta HARE_PTR+1

   ; The Dormouse sleeps from 10 seconds in until the time is up
   ldx #0
   lda L6_STATE
   cmp #L6_TIMES_UP
   bcs @dormouse
   lda L6_TIMER
   cmp #L6_SLEEP_TIME
   bcs @dormouse
   inx
@dormouse:
   lda dorm_ptr_lo,x
   sta DORM_PTR
   lda dorm_ptr_hi,x
   sta DORM_PTR+1

   ; Alice: standing, or stepping while she walks; she blinks while dying
   ldx #0
   lda L6_STATE
   bne @alice_frame
   lda ALICE_MOVING
   beq @alice_frame
   inx
   lda FRAME_CTR
   and #$08
   beq @alice_frame
   inx
@alice_frame:
   lda alice6_l_lo,x
   sta ALICE_PTR
   lda alice6_l_hi,x
   sta ALICE_PTR+1
   lda alice6_r_lo,x
   sta ALICE_PTR2
   lda alice6_r_hi,x
   sta ALICE_PTR2+1
   lda L6_STATE
   cmp #L6_DYING
   bne @alice_shown
   lda FRAME_CTR
   and #$04
   beq @alice_shown
   lda #<mask6                   ; zeros
   sta ALICE_PTR
   sta ALICE_PTR2
   lda #>mask6
   sta ALICE_PTR+1
   sta ALICE_PTR2+1
@alice_shown:
   lda ALICE_X
   jsr l6_calc_pos
   stx ALICE_COARSE
   sta ALICE_FINE
   sec
   sbc #$10                      ; P1: one pixel further right
   sta ALICE_FINE1
   rts

; Score and timer digits for the playfield (in the overscan, leaving the
; vertical blank's time for l6_judge)
l6_digits:
   lda SCORE_10K
   and #$0F
   asl
   asl
   asl
   tax
   ldy #0
:  lda digits1_5,x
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
:  lda digits1_5,x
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
:  lda digits02_5,x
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
:  lda digits02_5,x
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
:  lda digits02_5,x
   and #$F0
   sta SCORE_PF0,y
   inx
   iny
   cpy #5
   bne :-
   ; timer: tens in the low nibble (left), ones in the high nibble
   lda L6_TIMER
   and #$F0
   lsr
   tax
   ldy #0
:  lda digits02_5,x
   and #$0F
   sta TIMER_PF2,y
   inx
   iny
   cpy #5
   bne :-
   lda L6_TIMER
   and #$0F
   asl
   asl
   asl
   tax
   ldy #0
:  lda digits02_5,x
   and #$F0
   ora TIMER_PF2,y
   sta TIMER_PF2,y
   inx
   iny
   cpy #5
   bne :-
   rts

; Same as calc_pos in bank 2 (RESPx on cycle 17 + 5 * coarse)
; A = x -> X = coarse (1-11), A = HMxx value
l6_calc_pos:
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
l6_vb_pos:
   jsr l6_calc_pos
   sta HMP0,y
   sta WSYNC
   DELAY 13
@loop:
   dex
   bne @loop
.assert >@loop = >*, error, "l6_vb_pos loop must not cross a page"
   sta RESP0,y
   rts

; >>> generated: music
; Twinkle, Twinkle, Little Bat (Lewis Carroll, to the tune of
; Twinkle, Twinkle, Little Star)
l6_music:
; Twinkle, twinkle, little bat! How I wonder what you're at!
.byte 11,12,MUSIC_VOLUME,22   ; A4
REST 2
.byte 11,12,MUSIC_VOLUME,24   ; A4
.byte 23,4,MUSIC_VOLUME,22   ; E5
REST 2
.byte 23,4,MUSIC_VOLUME,24   ; E5
.byte 6,12,MUSIC_VOLUME,22   ; F#5
REST 2
.byte 6,12,MUSIC_VOLUME,24   ; F#5
.byte 23,4,MUSIC_VOLUME,48   ; E5
.byte 8,12,MUSIC_VOLUME,22   ; D5
REST 2
.byte 8,12,MUSIC_VOLUME,24   ; D5
.byte 27,4,MUSIC_VOLUME,22   ; C#5
REST 2
.byte 27,4,MUSIC_VOLUME,24   ; C#5
.byte 31,4,MUSIC_VOLUME,22   ; B4
REST 2
.byte 31,4,MUSIC_VOLUME,24   ; B4
.byte 11,12,MUSIC_VOLUME,48   ; A4
; Up above the world you fly, like a tea-tray in the sky.
.byte 23,4,MUSIC_VOLUME,22   ; E5
REST 2
.byte 23,4,MUSIC_VOLUME,24   ; E5
.byte 8,12,MUSIC_VOLUME,22   ; D5
REST 2
.byte 8,12,MUSIC_VOLUME,24   ; D5
.byte 27,4,MUSIC_VOLUME,22   ; C#5
REST 2
.byte 27,4,MUSIC_VOLUME,24   ; C#5
.byte 31,4,MUSIC_VOLUME,48   ; B4
.byte 23,4,MUSIC_VOLUME,22   ; E5
REST 2
.byte 23,4,MUSIC_VOLUME,24   ; E5
.byte 8,12,MUSIC_VOLUME,22   ; D5
REST 2
.byte 8,12,MUSIC_VOLUME,24   ; D5
.byte 27,4,MUSIC_VOLUME,22   ; C#5
REST 2
.byte 27,4,MUSIC_VOLUME,24   ; C#5
.byte 31,4,MUSIC_VOLUME,48   ; B4
; Twinkle, twinkle, little bat! How I wonder what you're at!
.byte 11,12,MUSIC_VOLUME,22   ; A4
REST 2
.byte 11,12,MUSIC_VOLUME,24   ; A4
.byte 23,4,MUSIC_VOLUME,22   ; E5
REST 2
.byte 23,4,MUSIC_VOLUME,24   ; E5
.byte 6,12,MUSIC_VOLUME,22   ; F#5
REST 2
.byte 6,12,MUSIC_VOLUME,24   ; F#5
.byte 23,4,MUSIC_VOLUME,48   ; E5
.byte 8,12,MUSIC_VOLUME,22   ; D5
REST 2
.byte 8,12,MUSIC_VOLUME,24   ; D5
.byte 27,4,MUSIC_VOLUME,22   ; C#5
REST 2
.byte 27,4,MUSIC_VOLUME,24   ; C#5
.byte 31,4,MUSIC_VOLUME,22   ; B4
REST 2
.byte 31,4,MUSIC_VOLUME,24   ; B4
.byte 11,12,MUSIC_VOLUME,48   ; A4
REST 48
END_MUSIC l6_music
; <<< generated: music

; >>> generated: sprites
; The Dormouse (awake, asleep) and the March Hare (looking at Alice, at
; the Hatter), band B, bottom (line 76) first; the Hatter (arm at rest,
; raised, thrown; eyes open, shut), band A, bottom (line 47) first.
; Each frame's blank rows overlap the next one's.
dorm_gfx_0:
.byte $00,$00,$00,$00,$80,$D8,$7C,$7E
.byte $FE,$FE,$FF,$7E,$3C,$1E,$3F,$37
.byte $3E,$78,$78,$30,$00,$00,$00,$00
dorm_gfx_1:
.byte $00,$00,$00,$00,$80,$D8,$7C,$7E
.byte $FE,$FE,$7F,$3F,$60,$00,$00,$00
.byte $00,$00
hat_gfx_0:
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$FE,$FE,$FF,$FE,$6C,$38
.byte $6C,$7C,$54,$7C,$FE,$3C,$38,$38
.byte $38,$38,$7C
hat_gfx_1:
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$FE,$FE,$FF,$FE,$6C,$38
.byte $6C,$7C,$7C,$7C,$FE,$3C,$38,$38
.byte $38,$38,$7C
hat_gfx_2:
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$FE,$FE,$FE,$FE,$6D,$39
.byte $6D,$7E,$57,$7D,$FE,$3C,$38,$38
.byte $38,$38,$7C
hat_gfx_3:
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$FE,$FE,$FE,$FE,$6D,$39
.byte $6D,$7E,$7F,$7D,$FE,$3C,$38,$38
.byte $38,$38,$7C
hat_gfx_4:
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$FE,$FE,$FE,$FE,$6E,$3B
.byte $6C,$7C,$54,$7C,$FE,$3C,$38,$38
.byte $38,$38,$7C
hat_gfx_5:
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$FE,$FE,$FE,$FE,$6E,$3B
.byte $6C,$7C,$7C,$7C,$FE,$3C,$38,$38
.byte $38,$38,$7C
hare_gfx_0:
.byte $00,$00,$00,$3C,$7E,$7E,$7E,$7E
.byte $BD,$FF,$FF,$FF,$7E,$18,$3C,$24
.byte $3C,$7E,$5A,$7E,$3C,$24,$24,$24
.byte $24,$24,$24
hare_gfx_1:
.byte $00,$00,$00,$38,$7C,$7C,$7C,$7C
.byte $DC,$FC,$FC,$FC,$7C,$30,$38,$70
.byte $F8,$FC,$BC,$7C,$38,$28,$28,$28
.byte $28,$14,$14,$00
; The thrown things in 12-row slots, bottom row first: teapot,
; teacup, cake, watch; each small, medium, large
obj_gfx_0:
.byte $70,$F8,$70,$20,$00,$00,$00,$00
.byte $00,$00,$00,$00
obj_gfx_1:
.byte $1C,$3E,$3D,$7D,$BA,$00,$38,$10
.byte $00,$00,$00,$00
obj_gfx_2:
.byte $18,$3C,$3E,$7E,$FE,$BD,$38,$00
.byte $7C,$38,$10,$00
obj_gfx_3:
.byte $F0,$60,$F0,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00
obj_gfx_4:
.byte $FE,$38,$7A,$FA,$FC,$00,$00,$00
.byte $00,$00,$00,$00
obj_gfx_5:
.byte $7C,$FE,$00,$38,$78,$7A,$FD,$FD
.byte $FC,$FC,$00,$00
obj_gfx_6:
.byte $F0,$F0,$20,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00
obj_gfx_7:
.byte $FF,$00,$FF,$AB,$7E,$10,$10,$00
.byte $00,$00,$00,$00
obj_gfx_8:
.byte $FE,$FE,$00,$FE,$FE,$AA,$FE,$7C
.byte $38,$10,$10,$00
obj_gfx_9:
.byte $E0,$A0,$E0,$40,$00,$00,$00,$00
.byte $00,$00,$00,$00
obj_gfx_10:
.byte $38,$44,$9A,$92,$44,$38,$10,$00
.byte $00,$00,$00,$00
obj_gfx_11:
.byte $38,$7C,$C6,$82,$9A,$92,$D6,$7C
.byte $38,$10,$00,$00
; Alice: standing, stepping (twice); left halves (P1 shows them
; reflected for her right half), bottom row first. Line 131 reads their top
; rows on fixed cycles, so none of them may cross a page.
alice6_0:
.byte $00,$06,$02,$02,$02,$02,$02,$02
.byte $3F,$3F,$3F,$1F,$1F,$0F,$0F,$07
.byte $0E,$07,$1F,$37,$67,$6F,$6F,$61
.byte $07,$07,$07,$07,$07,$03
alice6_1:
.byte $00,$06,$06,$02,$02,$02,$02,$02
.byte $3F,$3F,$3F,$1F,$1F,$0F,$0F,$07
.byte $0E,$07,$1F,$37,$67,$6F,$6F,$61
.byte $07,$07,$07,$07,$07,$03
alice6_2:
.byte $00,$0C,$04,$04,$04,$02,$02,$02
.byte $3F,$3F,$3F,$1F,$1F,$0F,$0F,$07
.byte $0E,$07,$1F,$37,$67,$6F,$6F,$61
.byte $07,$07,$07,$07,$07,$03
.assert >alice6_0 = >(alice6_0 + 29), error, "alice6_0 must not cross a page"
.assert >alice6_1 = >(alice6_1 + 29), error, "alice6_1 must not cross a page"
.assert >alice6_2 = >(alice6_2 + 29), error, "alice6_2 must not cross a page"

obj_color: .byte $9E,$0E,$4C,$1E
size_half_x: .byte 2,4,8
size_half_y: .byte 2,3,6
size_nusiz: .byte 0,0,5
; <<< generated: sprites

; >>> generated: pages
; Read by line, at fixed addresses (generated)
mask6 = $BC00                 ; zeros first: Alice hidden
mask6_mid = mask6 + 100
mask6_none = mask6 + 112 - 46
pf6_pf1 = $BD00
pf6_pf0 = $BD1D
pf6_col = $BD3A
hat_col = $BD57
d6_pf1 = $BD00
pf6_pf2 = $BE00
hare_col = $BE3A
d6_pf2 = $BE00
d6_col = $BEBA
shr6 = $BCE0
obj_gfx_lo = $BCE8
obj_gfx_hi = $BCF4
hat_ptr_lo = $BD1E
hat_ptr_hi = $BD24
hare_ptr_lo = $BD2A
hare_ptr_hi = $BD2C
shl6 = $BDF5
alice6_l_lo = $BE1E
alice6_l_hi = $BE21
alice6_r_lo = $BE24
alice6_r_hi = $BE27
dorm_ptr_lo = $BE2A
dorm_ptr_hi = $BE2C
.res $BC00 - *, $FF
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$FF,$FF,$FF,$FF
.byte $FF,$FF,$FF,$FF,$FF,$FF,$FF,$FF
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $FF,$7F,$3F,$1F,$0F,$07,$03,$01
.byte <(obj_gfx_0),<(obj_gfx_1),<(obj_gfx_2),<(obj_gfx_3),<(obj_gfx_4),<(obj_gfx_5),<(obj_gfx_6),<(obj_gfx_7)
.byte <(obj_gfx_8),<(obj_gfx_9),<(obj_gfx_10),<(obj_gfx_11),>(obj_gfx_0),>(obj_gfx_1),>(obj_gfx_2),>(obj_gfx_3)
.byte >(obj_gfx_4),>(obj_gfx_5),>(obj_gfx_6),>(obj_gfx_7),>(obj_gfx_8),>(obj_gfx_9),>(obj_gfx_10),>(obj_gfx_11)
.byte $40,$40,$40,$40,$40,$40,$40,$40
.byte $40,$40,$7F,$7F,$7F,$7F,$7F,$7F
.byte $7F,$3F,$3F,$3F,$3F,$3F,$3F,$1F
.byte $1F,$1F,$1F,$1F,$1F,$0F,<(hat_gfx_0 - 129),<(hat_gfx_1 - 129)
.byte <(hat_gfx_2 - 129),<(hat_gfx_3 - 129),<(hat_gfx_4 - 129),<(hat_gfx_5 - 129),>(hat_gfx_0 - 129),>(hat_gfx_1 - 129),>(hat_gfx_2 - 129),>(hat_gfx_3 - 129)
.byte >(hat_gfx_4 - 129),>(hat_gfx_5 - 129),<(hare_gfx_0 - 100),<(hare_gfx_1 - 100),>(hare_gfx_0 - 100),>(hare_gfx_1 - 100)
.res 1, $FF
.byte $0F,$0F,$0F,$0F,$0F,$0F,$0F,$0F
.byte $0F,$0F,$07,$07,$07,$07,$07,$07
.byte $07,$07,$07,$07,$07,$07,$03,$03
.byte $03,$03,$03,$03,$03,$03,$03,$03
.byte $03,$03,$03,$01,$01,$01,$01,$01
.byte $01,$01,$01,$01,$01,$01,$01,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$21,$21,$21,$21
.byte $21,$21,$71,$FB,$FB,$FF,$FF,$FF
.byte $FF,$77,$07,$07,$03,$03,$01,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$20,$20,$20,$20,$20,$20,$20
.byte $70,$70,$F0,$F0,$F0,$F0,$F0,$70
.byte $70,$20,$00,$00,$82,$82,$82,$82
.byte $82,$82,$82,$82,$82,$82,$F0,$F0
.byte $F0,$F0,$F0,$F0,$C0,$C0,$C0,$C0
.byte $C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0
.byte $C0,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$44,$44,$44,$44,$1E
.byte $3C,$3C,$3C,$3C,$34,$66,$0E,$66
.byte $66,$66,$66,$66,$00,$00,$FF,$FE
.byte $FC,$F8,$F0,$E0,$C0,$80,$00
.res 2, $FF
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$FF,$FF,$FF,$FF,$FF,$FF
.byte $FF,$FF,$FF,$FF,$FF,$FF,$FF,$FF
.byte $FF,$FF,$FF,$FF,$FF,$FF,<(alice6_0),<(alice6_1)
.byte <(alice6_2),>(alice6_0),>(alice6_1),>(alice6_2),<(alice6_0),<(alice6_2),<(alice6_1),>(alice6_0)
.byte >(alice6_2),>(alice6_1),<(dorm_gfx_0 - 100),<(dorm_gfx_1 - 100),>(dorm_gfx_0 - 100),>(dorm_gfx_1 - 100)
.res 1, $FF
.byte $FF,$FF,$FF,$FF,$FF,$FF,$FF,$FF
.byte $FF,$FF,$FF,$FF,$FF,$FF,$FF,$FF
.byte $FF,$FF,$FF,$FF,$FF,$FF,$FF,$FF
.byte $FF,$FF,$FF,$FF,$FF,$FF,$FF,$FF
.byte $FF,$FF,$FF,$FF,$FF,$FF,$FF,$FF
.byte $FF,$FF,$FF,$FF,$FF,$FF,$FF,$FF
.byte $FF,$FF,$FF,$FF,$FF,$FF,$FF,$FF
.byte $FF,$FF,$FF,$FF,$FE,$FE,$FE,$FE
.byte $FE,$FE,$FE,$FE,$FE,$FE,$FE,$FE
.byte $FE,$FC,$FC,$FC,$FC,$FC,$FC,$FC
.byte $FC,$FC,$FC,$FC,$FC,$F8,$F8,$F8
.byte $F8,$F8,$F8,$F8,$10,$10,$10,$10
.byte $10,$10,$38,$39,$7D,$7F,$7F,$7F
.byte $7F,$3B,$3B,$03,$01,$01,$00,$00
.byte $00,$00,$94,$94,$94,$94,$94,$F6
.byte $94,$94,$94,$94,$1C,$0E,$F6,$F6
.byte $F6,$F6,$F6,$F6,$F6,$F6,$F6,$F6
.byte $F6,$F6,$00,$F8,$F8,$F8,$F8,$F8
.byte $F8,$F8,$F8,$F8,$F8,$80,$80,$80
.byte $80,$82,$82,$82,$82,$82,$82,$82
.byte $82,$82,$82,$82,$82,$82,$82,$82
.byte $82
.assert * = $BED8, error, "page tables misplaced"
; The Hatter's throws (60, then from 48 again):
; kind = type (0 teapot, 1 teacup, 2 cake) + 4 * speed (quarter steps
; a frame); aim from Alice's centre. The wait after each is worked out
; from its number.
throw_kind:
.byte $1A,$18,$19,$1A,$19,$1C,$19,$19
.byte $1A,$1E,$1D,$1D,$1E,$1E,$1E,$1C
.byte $1C,$1D,$1D,$1D,$1C,$1D,$1C,$21
.byte $1D,$20,$21,$21,$22,$20,$21,$22
.byte $22,$21,$21,$24,$22,$21,$25,$25
.byte $22,$24,$25,$25,$26,$24,$26,$26
.byte $26,$25,$25,$24,$25,$26,$25,$26
.byte $26,$26,$24,$26
throw_aim:
.byte $DB,$FC,$03,$1C,$FB,$FA,$FA,$00
.byte $E1,$DF,$03,$03,$E7,$DE,$DA,$F8
.byte $03,$FC,$FD,$06,$06,$FA,$FA,$06
.byte $FD,$FE,$08,$05,$25,$06,$04,$25
.byte $27,$F9,$03,$F9,$16,$08,$03,$FF
.byte $E7,$FA,$FD,$06,$E4,$06,$E1,$E8
.byte $25,$FF,$F9,$F9,$02,$DE,$07,$26
.byte $E5,$1D,$FC,$1D
; The large teapot, teacup, cake for the hit test: its centre's x less
; this is its right edge's distance from Alice's left edge; its width - 1
obj_b: .byte $F9,$F9,$FB
obj_wm1: .byte 15,15,13
; Flight: centre Y and progress (/256) for t = 0-63
fly_y:
.byte $93,$92,$92,$91,$90,$8F,$8E,$8E
.byte $8D,$8C,$8B,$8A,$89,$88,$87,$87
.byte $86,$85,$84,$83,$82,$81,$7F,$7E
.byte $7D,$7C,$7B,$7A,$79,$77,$76,$75
.byte $74,$72,$71,$70,$6E,$6D,$6B,$6A
.byte $68,$67,$65,$63,$62,$60,$5E,$5C
.byte $5B,$59,$57,$55,$53,$51,$4E,$4C
.byte $4A,$48,$45,$43,$40,$3D,$3B,$38
fly_p:
.byte $00,$02,$04,$06,$08,$0A,$0D,$0F
.byte $11,$13,$16,$18,$1A,$1D,$1F,$22
.byte $25,$27,$2A,$2D,$2F,$32,$35,$38
.byte $3B,$3E,$41,$44,$48,$4B,$4E,$52
.byte $55,$59,$5D,$60,$64,$68,$6C,$70
.byte $74,$79,$7D,$82,$86,$8B,$90,$95
.byte $9A,$9F,$A4,$AA,$AF,$B5,$BB,$C1
.byte $C7,$CE,$D4,$DB,$E2,$E9,$F0,$F8
alice6_col:
.byte $00,$00,$0E,$0E,$0E,$0E,$0E,$0E
.byte $0E,$96,$96,$96,$96,$96,$96,$96
.byte $0E,$0E,$96,$96,$96,$96,$96,$3C
.byte $1C,$1C,$1C,$1C,$00,$1C
.assert * <= $BFF4, error, "throw tables run into the bank switch addresses"
; <<< generated: pages

.org $BFFA
.segment "VECTORS5"
.word Reset5          ; NMI
.word Reset5          ; RESET
.word Reset5          ; IRQ
