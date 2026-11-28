.ifndef VSYNC
.include "atari2600.inc"
.endif
.include "bank.inc"
.include "ram.inc"
.include "sprites.inc"
.include "playfield.inc"

.org $9000
.segment "BANK4"
Reset4:
   bit BANK0
   nop
   nop
   nop
jump_b4_b1:
   bit BANK1
   nop
   nop
   nop
jump_b4_b2:
   bit BANK2
   nop
   nop
   nop
jump_b4_b3:
   bit BANK3
   nop
   nop
   nop
   nop
   nop
   nop
   ; Bank 4 entry:
   jmp start_bank4
jump_b4_b5:
   bit BANK5

   ; Graphics Data

digits1_4:
   DIGITS_1

digits02_4:
   DIGITS_02

; Level 5: the Cheshire Cat
;
; The Cat's head floats about a dark forest, grinning and blinking. Now
; and then he drifts low enough for Alice to jump up and touch him: each
; touch is worth 100 points, and turns him gray until he floats out of
; her reach again. Alice has 30 seconds to touch him 10 times; then he
; fades away into the woods during the fanfare. The music is "Pussy Cat,
; Pussy Cat, Where Have You Been?"
;
; Visible scanline map (Y = 176 - line in the band):
;   0-17    score (left) and timer (right): digits on lines 8-17
;  18       forest background starts; the band's first line is loaded
;  19-175   Alice (P0) and the Cat (P1, double width) over the forest
;           (PF1/PF2 by Y, repeated on the right half), Y 157-1
;  176-191  ground
;
; Both players are positioned in the vertical blank, so the band needs
; no HMOVE and has no comb.
;
; The regions between "; >>> generated: NAME" and "; <<< generated: NAME"
; come from tools/tables/gen_level5.py and gen_l5_music.py (see
; tools/README.md): change those scripts and splice their output back in.

L5_VBLANK_TIM   = 43
L5_OSCAN_TIM    = 35
L5_TOP_Y        = 157
L5_FOREST       = $C0       ; very dark green
L5_TREES        = $00       ; black
L5_GROUND       = $F2
L5_SCORE_COLOR  = $96
L5_ALICE_MAX_X  = 152
L5_ALICE_START_X = 76
L5_REACH_Y      = 54        ; the Cat re-arms (turns blue) at or above this
L5_GRAY_FRAMES  = 9         ; he stays gray at least 8 frames
L5_JUMP_LEN     = 40
L5_TOUCHES_TO_WIN = 10
L5_DEATH_FRAMES = 90
L5_WIN_FRAMES   = 60
; After the win the Cat stays gray 4 units, a third faded 2, two thirds
; faded 2, then is gone: 48 frames, as long as the fanfare. DEAD counts
; down from L5_WIN_FRAMES (it is L5_WIN_FRAMES - 1 on the first frame).
L5_FADE_UNIT    = 6
L5_FADE1_DEAD   = L5_WIN_FRAMES - 4 * L5_FADE_UNIT
L5_FADE2_DEAD   = L5_WIN_FRAMES - 6 * L5_FADE_UNIT
L5_GONE_DEAD    = L5_WIN_FRAMES - 8 * L5_FADE_UNIT
L5_TIME         = $30       ; seconds, BCD

; L5_STATE
L5_PLAYING      = 0
L5_DYING        = 1         ; out of time
L5_WINNING      = 2
L5_STARTING     = $FF

; >>> generated: constants
L5_CAT_START_X = 37
L5_CAT_START_Y = 85
L5_CAT_SEGS = 128
L5_FOREST_PF0 = $20
; <<< generated: constants

start_bank4:
   ; Everything else is set up in the first frame's vertical blank
   ; (l5_setup), so the transition frame keeps its exact length
   lda #L5_STARTING
   sta L5_STATE
   jmp level5

level5:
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
   lda #L5_VBLANK_TIM
   sta TIM64T

; 37 scanlines of vertical blank, timed by RIOT
   inc FRAME_CTR
   lda L5_STATE
   cmp #L5_STARTING
   bne :+
   jsr l5_setup
:  jsr l5_update
   jsr l5_prepare

   ; Position Alice (P0) and the Cat (P1)
   lda ALICE_X
   ldy #0
   jsr l5_vb_pos
   lda CAT_X
   ldy #1
   jsr l5_vb_pos
   sta WSYNC
   sta HMOVE
   lda ALICE_REFP
   sta REFP0

@vblank_wait:
   lda INTIM
   bne @vblank_wait
   sta HMCLR                     ; long after HMOVE, as required
   lda #0
   sta WSYNC
   sta VBLANK                    ; A = 0: start drawing

; 192 visible scanlines
   ; lines 0-7: black, above the digits
   sta COLUBK
   sta PF0
   sta PF1
   sta PF2
   lda #L5_SCORE_COLOR
   sta COLUPF
   ldx #8
@above_score:
   sta WSYNC
   dex
   bne @above_score

   ; lines 8-17: score (PF1, PF2 left, PF0 right) and timer (PF2 right),
   ; as in level 4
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

   ; line 18: the forest's background and constant trunk (PF0), and the
   ; first band line's sprites
   lda #L5_FOREST
   sta COLUBK
   lda #0
   sta PF1
   sta PF2
   lda #L5_TREES
   sta COLUPF
   lda #L5_FOREST_PF0
   sta PF0
   ldy #L5_TOP_Y
   lda (ALICE_CPTR),y
   sta L3_T0
   lda (CAT_CPTR),y
   sta L3_T1
   lda (ALICE_PTR),y
   tax
   lda (CAT_PTR),y

   ; ---- the band: lines 19-175 ----
   ; Pipeline: X = GRP0 (Alice), A = GRP1 (the Cat), L3_T0 / L3_T1 their
   ; colors, all read on the line before.
@band:
   sta WSYNC
   stx GRP0                      ; 3
   sta GRP1                      ; 6
   lda L3_T0
   sta COLUP0                    ; 12
   lda L3_T1
   sta COLUP1                    ; 18: before pixel 0 (cycle 22.7)
   lda forest_pf1,y
   sta PF1                       ; 25: before left PF1 (cycle 28)
   lda forest_pf2,y
   sta PF2                       ; 32: before left PF2 (cycle 38.7)
   dey
   lda (ALICE_CPTR),y
   sta L3_T0
   lda (CAT_CPTR),y
   sta L3_T1
   lda (ALICE_PTR),y
   tax
   lda (CAT_PTR),y
   cpy #0
   bne @band                     ; 67, 71 with every page crossing
.assert >@band = >*, error, "band loop must not cross a page"

   ; ---- ground: lines 176-191 ----
   sta WSYNC
   lda #0
   sta GRP0
   sta GRP1
   sta PF0
   sta PF1
   sta PF2
   lda #L5_GROUND
   sta COLUBK
   ldx #15
@ground:
   sta WSYNC
   dex
   bne @ground

; 30 lines overscan, timed by RIOT
   sta WSYNC
   lda #2
   sta VBLANK
   lda #L5_OSCAN_TIM
   sta TIM64T
   lda #0
   sta COLUBK

   ; Alice touching the Cat (player 0 / player 1) counts only while he is
   ; blue; then he stays gray until he floats out of her reach
   lda L5_STATE
   bne @touch_done               ; only while playing
   lda CAT_GRAY
   bne @touch_done
   bit CXPPMM
   bpl @touch_done
   ADD_SCORE 100
   lda #L5_GRAY_FRAMES
   sta CAT_GRAY
   START_SFX l5_touch_sfx
   inc L5_TOUCHES
   lda L5_TOUCHES
   cmp #L5_TOUCHES_TO_WIN
   bne @touch_done
   lda #L5_WINNING
   sta L5_STATE
   lda #L5_WIN_FRAMES
   sta DEAD
   lda #0
   sta AUDV0                     ; the music stops
   START_SFX l5_win_sfx
@touch_done:
   sta CXCLR
   PLAY_SFX

   ; Won and the pause is over: on to the next level
   lda L5_STATE
   cmp #L5_WINNING
   bne @oscan_wait
   lda DEAD
   bne @oscan_wait
   lda #0
   sta AUDV0
   sta AUDV1
   sta NUSIZ1
   sta REFP0
@exit_wait:
   lda INTIM
   bne @exit_wait
   jmp jump_b4_b5

@oscan_wait:
   lda INTIM
   bne @oscan_wait
   jmp level5

; First frame of level 5: clear what the previous level left behind
l5_setup:
   lda #0
   sta FRAME_CTR
   sta AUDV0
   sta AUDV1
   sta PF0
   sta PF1
   sta PF2
   sta GRP0
   sta GRP1
   sta ENAM0
   sta ENAM1
   sta ENABL
   sta VDELP0
   sta VDELP1
   sta VDELBL
   sta NUSIZ0
   sta REFP0
   sta REFP1
   sta COLUBK
   sta CTRLPF                    ; repeated playfield
   sta HMCLR
   lda #$05                      ; the Cat is double width
   sta NUSIZ1
   ; fall through

; Start (or restart) level 5
l5_start:
   lda #L5_TIME
   sta L5_TIMER
   lda #60
   sta TIMER_FRAMES
   lda #L5_ALICE_START_X
   sta ALICE_X
   lda #L5_CAT_START_X
   sta CAT_X
   lda #L5_CAT_START_Y
   sta CAT_Y
   lda #0
   sta CAT_XF
   sta CAT_YF
   sta CAT_SEG
   sta CAT_TICK
   sta CAT_GRAY
   sta L5_TOUCHES
   sta ALICE_JT
   sta ALICE_REFP
   sta ALICE_MOVING
   sta DEAD
   sta CXCLR
   lda #1
   sta RELEASED
   lda #L5_PLAYING
   sta L5_STATE
   START_SFX l5_stop_sfx
   INIT_MUSIC l5_music
   rts

; One frame of the game
l5_update:
   lda L5_STATE
   cmp #L5_WINNING
   beq :+                        ; won: he holds still while he fades
   jsr l5_cat_move               ; otherwise he floats on
:

   ; Gray after a touch: at least a few frames, then until out of reach
   lda CAT_GRAY
   beq @color_done
   cmp #1
   beq @check_reach
   dec CAT_GRAY
   bne @color_done
@check_reach:
   lda CAT_Y
   cmp #L5_REACH_Y
   bcc @color_done
   lda #0
   sta CAT_GRAY
@color_done:

   lda L5_STATE
   beq @play
   ; out of time or winning: Alice waits, landing first if she is in the air
   dec DEAD
   bne @wait
   lda L5_STATE
   cmp #L5_DYING
   bne @wait                     ; winning: the overscan code moves on
   lda #0                        ; dying costs Alice her whole score
   sta SCORE_1
   sta SCORE_100
   sta SCORE_10K
   jmp l5_start
@wait:
   jmp l5_jump_tick

@play:
   ; The clock
   dec TIMER_FRAMES
   bne @clock_done
   lda #60
   sta TIMER_FRAMES
   sed
   lda L5_TIMER
   sec
   sbc #1
   sta L5_TIMER
   cld
   bne @clock_done
   lda #0
   sta AUDV0                     ; the music stops
   lda #L5_DYING                 ; out of time
   sta L5_STATE
   lda #L5_DEATH_FRAMES
   sta DEAD
   START_SFX l5_timeout_sfx
   rts
@clock_done:
   PLAY_MUSIC                    ; 2 lines

   ; Joystick: walk right / left, stopping at the edges
   lda #0
   sta ALICE_MOVING
   lda SWCHA
   bmi @check_left               ; bit 7 clear = right
   lda #0
   sta ALICE_REFP
   inc ALICE_MOVING
   lda ALICE_X
   cmp #L5_ALICE_MAX_X
   bcs @walked
   inc ALICE_X
   bne @walked
@check_left:
   asl                           ; bit 6 clear = left
   bmi @walked
   lda #8
   sta ALICE_REFP
   inc ALICE_MOVING
   lda ALICE_X
   beq @walked
   dec ALICE_X
@walked:

   ; Fire jumps, once per press
   bit INPT4
   bpl @fire_down
   lda #1
   sta RELEASED
   bne l5_jump_tick
@fire_down:
   lda ALICE_JT
   bne l5_jump_tick
   lda RELEASED
   beq l5_jump_tick
   lda #0
   sta RELEASED
   lda #1
   sta ALICE_JT
   START_SFX l5_jump_sfx
   rts
; Alice's jump goes on (also while she waits)
l5_jump_tick:
   lda ALICE_JT
   beq @jump_done
   inc ALICE_JT
   lda ALICE_JT
   cmp #L5_JUMP_LEN
   bne @jump_done
   lda #0
   sta ALICE_JT
@jump_done:
   rts

; The Cat follows his path: 16 frames per segment, 8.8 velocities
l5_cat_move:
   ldx CAT_SEG
   clc
   lda CAT_XF
   adc cat_vx_lo,x
   sta CAT_XF
   lda CAT_X
   adc cat_vx_hi,x
   sta CAT_X
   clc
   lda CAT_YF
   adc cat_vy_lo,x
   sta CAT_YF
   lda CAT_Y
   adc cat_vy_hi,x
   sta CAT_Y
   inc CAT_TICK
   lda CAT_TICK
   and #$0F
   bne @done
   inx
   cpx #L5_CAT_SEGS
   bne :+
   ldx #0
:  stx CAT_SEG
@done:
   rts

; Pointers, colors and digits for this frame
l5_prepare:
   ; Alice: jumping, walking (alternating) or standing
   ldx #2
   lda ALICE_JT
   bne @alice_frame
   ldx #0
   lda ALICE_MOVING
   beq @alice_frame
   lda FRAME_CTR
   and #$08
   beq @alice_frame
   ldx #1
@alice_frame:
   ldy ALICE_JT
   lda l5_jump_arc,y
   sta L3_T0                     ; Y of her bottom (blank) row
   lda l5_alice_gfx_lo,x
   sec
   sbc L3_T0
   sta ALICE_PTR
   lda l5_alice_gfx_hi,x
   sbc #0
   sta ALICE_PTR+1
   lda l5_alice_col_lo,x
   sec
   sbc L3_T0
   sta ALICE_CPTR
   lda l5_alice_col_hi,x
   sbc #0
   sta ALICE_CPTR+1
   lda L5_STATE
   cmp #L5_DYING
   bne @alice_shown
   lda FRAME_CTR                 ; blink while time is up
   and #$04
   beq @alice_shown
   lda #<l5_alice_blank
   sta ALICE_PTR
   lda #>l5_alice_blank
   sta ALICE_PTR+1
@alice_shown:

   ; The Cat: he blinks every 128 frames, twice every other time
   ldx #0
   lda FRAME_CTR
   and #$7F
   cmp #6
   bcc @eyes_closed
   lda FRAME_CTR
   sec
   sbc #14
   cmp #6
   bcs @eyes_set
@eyes_closed:
   ldx #1
@eyes_set:
   lda cat_gfx_lo,x
   sec
   sbc CAT_Y
   sta CAT_PTR
   lda cat_gfx_hi,x
   sbc #0
   sta CAT_PTR+1
   ldx #0                        ; blue, or gray after a touch
   lda CAT_GRAY
   beq :+
   ldx #1
:  lda L5_STATE
   cmp #L5_WINNING
   bne @cat_colors
   ; Won: gray, then he fades into the woods in two steps and is gone
   ldx #1
   lda DEAD
   cmp #L5_FADE1_DEAD
   bcs @cat_colors
   ldx #2
   cmp #L5_FADE2_DEAD
   bcs @cat_colors
   ldx #3
   cmp #L5_GONE_DEAD
   bcs @cat_colors
   lda #<l5_alice_blank          ; all zeros: no Cat
   sta CAT_PTR
   lda #>l5_alice_blank
   sta CAT_PTR+1
@cat_colors:
   lda cat_col_lo,x
   sec
   sbc CAT_Y
   sta CAT_CPTR
   lda cat_col_hi,x
   sbc #0
   sta CAT_CPTR+1
   ; fall through

; Score and timer digits for the playfield
l5_digits:
   lda SCORE_10K
   and #$0F
   asl
   asl
   asl
   tax
   ldy #0
:  lda digits1_4,x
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
:  lda digits1_4,x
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
:  lda digits02_4,x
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
:  lda digits02_4,x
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
:  lda digits02_4,x
   and #$F0
   sta SCORE_PF0,y
   inx
   iny
   cpy #5
   bne :-
   ; timer: tens in the low nibble (left), ones in the high nibble
   lda L5_TIMER
   and #$F0
   lsr
   tax
   ldy #0
:  lda digits02_4,x
   and #$0F
   sta TIMER_PF2,y
   inx
   iny
   cpy #5
   bne :-
   lda L5_TIMER
   and #$0F
   asl
   asl
   asl
   tax
   ldy #0
:  lda digits02_4,x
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
l5_calc_pos:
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
l5_vb_pos:
   jsr l5_calc_pos
   sta HMP0,y
   sta WSYNC
   DELAY 13
@loop:
   dex
   bne @loop
.assert >@loop = >*, error, "l5_vb_pos loop must not cross a page"
   sta RESP0,y
   rts

; >>> generated: music
; The leading tone: C5 (541 Hz) is 36 cents flat for this key
.macro L5_LEADING duration
.byte 27,4,MUSIC_VOLUME,duration   ; 561 Hz
.endmacro

; Pussy Cat, Pussy Cat (J. W. Elliott, 1870)
l5_music:
; Pussy cat, pussy cat, where have you been?
F5 20
D_SHARP5 18
REST 2
D_SHARP5 38
REST 2
D_SHARP5 20
C_SHARP5 18
REST 2
C_SHARP5 38
REST 2
C_SHARP5 18
REST 2
C_SHARP5 20
A_SHARP4 20
C_SHARP5 60
REST 20
G_SHARP4 20
; I've been to London to visit the Queen.
A_SHARP4 40
C_SHARP5 40
L5_LEADING 20
G_SHARP4 40
REST 20
C_SHARP5 18
REST 2
C_SHARP5 20
A_SHARP4 20
C_SHARP5 60
REST 40
; Pussy cat, pussy cat, what did you there?
F5 20
D_SHARP5 18
REST 2
D_SHARP5 38
REST 2
D_SHARP5 20
C_SHARP5 18
REST 2
C_SHARP5 38
REST 2
C_SHARP5 18
REST 2
C_SHARP5 20
A_SHARP4 20
C_SHARP5 60
REST 20
G_SHARP4 20
; I frightened a little mouse under her chair.
A_SHARP4 18
REST 2
A_SHARP4 20
C_SHARP5 18
REST 2
C_SHARP5 20
L5_LEADING 20
G_SHARP4 40
REST 20
C_SHARP5 18
REST 2
C_SHARP5 20
A_SHARP4 20
C_SHARP5 60
REST 40
REST 80
END_MUSIC l5_music
; <<< generated: music

; Sound effects
l5_stop_sfx:
STOP_SFX

l5_jump_sfx:
.byte 14,4,9,5
.byte 13,4,9,3
.byte 12,4,9,4
END_SFX

l5_touch_sfx:
.byte 8,4,8,4
.byte 6,4,8,4
.byte 10,4,8,4
.byte 8,4,8,8
END_SFX

l5_win_sfx:
.byte 19,4,8,8
.byte 15,4,8,8
.byte 12,4,8,8
.byte 9,4,8,24
END_SFX

l5_timeout_sfx:
.byte 20,12,10,8
.byte 24,12,10,8
.byte 28,12,10,8
.byte 31,12,10,16
END_SFX

l5_jump_arc:
.byte $00,$03,$06,$09,$0C,$0F,$11,$14
.byte $16,$18,$1A,$1B,$1D,$1E,$1F,$20
.byte $21,$21,$22,$22,$22,$22,$22,$21
.byte $21,$20,$1F,$1E,$1D,$1B,$1A,$18
.byte $16,$14,$11,$0F,$0C,$09,$06,$03

l5_alice_gfx_lo: .byte <l5_alice_gfx_0, <l5_alice_gfx_1, <l5_alice_gfx_2
l5_alice_gfx_hi: .byte >l5_alice_gfx_0, >l5_alice_gfx_1, >l5_alice_gfx_2
l5_alice_col_lo: .byte <l5_alice_col_0, <l5_alice_col_1, <l5_alice_col_2
l5_alice_col_hi: .byte >l5_alice_col_0, >l5_alice_col_1, >l5_alice_col_2
cat_gfx_lo: .byte <cat_gfx_0, <cat_gfx_1
cat_gfx_hi: .byte >cat_gfx_0, >cat_gfx_1
cat_col_lo: .byte <cat_blue, <cat_gray, <cat_fade1, <cat_fade2
cat_col_hi: .byte >cat_blue, >cat_gray, >cat_fade1, >cat_fade2

; >>> generated: path
; The cat's flight: 128 segments of 16 frames, a closed loop
; (34.1 s). Each segment moves x and y by whole pixels, so the
; 8.8 velocities below add up exactly.
cat_vx_lo:
.byte $90,$30,$10,$30,$E0,$00,$70,$20
.byte $20,$20,$10,$40,$C0,$C0,$20,$D0
.byte $C0,$B0,$A0,$D0,$A0,$30,$C0,$90
.byte $70,$40,$E0,$60,$90,$30,$B0,$F0
.byte $90,$90,$C0,$D0,$E0,$C0,$A0,$80
.byte $00,$90,$E0,$A0,$D0,$D0,$D0,$B0
.byte $20,$40,$30,$40,$50,$90,$F0,$C0
.byte $20,$A0,$B0,$F0,$F0,$00,$40,$90
.byte $90,$70,$60,$40,$F0,$30,$D0,$00
.byte $50,$60,$60,$40,$00,$30,$A0,$90
.byte $30,$B0,$60,$10,$B0,$20,$60,$10
.byte $70,$50,$30,$10,$F0,$80,$C0,$20
.byte $60,$40,$40,$F0,$D0,$40,$70,$40
.byte $40,$40,$40,$80,$80,$B0,$10,$E0
.byte $20,$E0,$B0,$A0,$50,$20,$50,$D0
.byte $F0,$20,$90,$40,$30,$00,$C0,$60
cat_vx_hi:
.byte $00,$01,$01,$01,$00,$00,$FF,$FF
.byte $FF,$FF,$FF,$FF,$FF,$00,$01,$00
.byte $00,$00,$00,$00,$00,$00,$FF,$FF
.byte $FF,$FF,$FE,$FF,$00,$01,$00,$FF
.byte $FF,$FF,$FF,$FF,$FF,$FF,$FF,$FF
.byte $00,$00,$00,$00,$FF,$FE,$FE,$FF
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$FF,$FF,$FF,$FF,$00,$00,$00
.byte $00,$00,$00,$00,$FF,$FF,$FE,$FF
.byte $FF,$FF,$FF,$FF,$FF,$FF,$FF,$00
.byte $01,$00,$00,$00,$FF,$FF,$FF,$00
.byte $00,$00,$00,$00,$FF,$FF,$FE,$FF
.byte $00,$01,$01,$00,$00,$00,$FF,$FF
.byte $FF,$FF,$FF,$FF,$FF,$FF,$00,$00
.byte $01,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$FF,$FF,$FF,$FF,$FE,$FF
cat_vy_lo:
.byte $10,$50,$70,$F0,$60,$A0,$50,$10
.byte $D0,$40,$B0,$F0,$10,$40,$50,$F0
.byte $40,$F0,$C0,$C0,$F0,$20,$40,$F0
.byte $B0,$40,$80,$10,$C0,$B0,$20,$20
.byte $E0,$A0,$60,$E0,$F0,$90,$A0,$C0
.byte $20,$B0,$C0,$20,$D0,$C0,$D0,$80
.byte $E0,$70,$00,$A0,$20,$70,$A0,$80
.byte $60,$B0,$F0,$A0,$20,$90,$F0,$50
.byte $50,$E0,$70,$20,$10,$10,$10,$20
.byte $50,$00,$B0,$30,$90,$90,$40,$70
.byte $40,$40,$E0,$50,$20,$10,$A0,$70
.byte $F0,$F0,$50,$B0,$F0,$F0,$10,$60
.byte $50,$60,$60,$F0,$40,$20,$90,$10
.byte $60,$20,$20,$D0,$B0,$F0,$50,$E0
.byte $60,$00,$B0,$40,$F0,$90,$E0,$90
.byte $D0,$20,$60,$20,$B0,$50,$E0,$20
cat_vy_hi:
.byte $FF,$FE,$FF,$00,$01,$00,$00,$00
.byte $FF,$FF,$FE,$FE,$00,$02,$02,$FF
.byte $FE,$FD,$FE,$00,$01,$01,$00,$FF
.byte $FF,$FF,$FE,$FF,$00,$01,$01,$00
.byte $FF,$FF,$FF,$FE,$FE,$FF,$01,$02
.byte $01,$FE,$FD,$FE,$FF,$01,$01,$00
.byte $FF,$FF,$FF,$FE,$FF,$00,$02,$02
.byte $00,$FF,$FE,$FE,$FE,$FE,$FF,$02
.byte $02,$FF,$FE,$FE,$FF,$01,$02,$01
.byte $00,$00,$FF,$FF,$FE,$FE,$FF,$00
.byte $01,$01,$01,$01,$FF,$FD,$FD,$00
.byte $01,$00,$FF,$FE,$FE,$FF,$01,$01
.byte $01,$01,$00,$FD,$FD,$FF,$01,$02
.byte $01,$01,$00,$FE,$FD,$FD,$FF,$01
.byte $02,$00,$FD,$FE,$00,$02,$01,$00
.byte $FF,$FF,$FE,$FE,$FE,$00,$01,$01
; <<< generated: path

; >>> generated: sprites
; Alice (level 1 sprite: standing, running, jumping) and the Cheshire
; Cat (eyes open, blinking), bottom row first, zero padded so the band
; can read them at any Y
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00
l5_alice_gfx_0:
.byte $00,$0C,$08,$08,$3F,$3F,$3F,$1E
.byte $1E,$1E,$0C,$0C,$0C,$0C,$14,$1C
.byte $1C,$1E,$0C,$00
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
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00
l5_alice_gfx_1:
.byte $00,$13,$12,$0C,$3F,$3F,$3F,$1E
.byte $1E,$1E,$0C,$0C,$0C,$0C,$14,$1C
.byte $1C,$1E,$0C,$00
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
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00
l5_alice_gfx_2:
.byte $00,$00,$10,$18,$3F,$3F,$3F,$1E
.byte $1E,$1E,$0C,$0C,$1C,$2C,$14,$1C
.byte $1C,$1E,$0C,$00
l5_alice_blank:
; 158 zero bytes: Alice hidden; also the padding below the cat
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
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00
cat_gfx_0:
.byte $00,$3C,$7E,$7E,$5A,$DB,$FF,$C3
.byte $81,$FF,$FF,$99,$99,$99,$99,$FF
.byte $FF,$FF,$FF,$E7,$E7,$C3,$C3,$81
.byte $81,$00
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
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
cat_gfx_1:
.byte $00,$3C,$7E,$7E,$5A,$DB,$FF,$C3
.byte $81,$FF,$FF,$FF,$99,$FF,$FF,$FF
.byte $FF,$FF,$FF,$E7,$E7,$C3,$C3,$81
.byte $81,$00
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
.byte $00,$00,$00,$00,$00,$00

l5_alice_col_0:
.byte $12,$12,$0E,$0E,$96,$96,$96,$96
.byte $96,$96,$0E,$0E,$0E,$0E,$1C,$1C
.byte $1C,$1C,$1C,$1C
l5_alice_col_1:
.byte $12,$12,$0E,$0E,$96,$96,$96,$96
.byte $96,$96,$0E,$0E,$0E,$0E,$1C,$1C
.byte $1C,$1C,$1C,$1C
l5_alice_col_2:
.byte $00,$00,$12,$0E,$96,$96,$96,$96
.byte $96,$96,$0E,$0E,$0E,$0E,$1C,$1C
.byte $1C,$1C,$1C,$1C
cat_blue:
.byte $84,$84,$84,$84,$0E,$0E,$0E,$0E
.byte $0E,$84,$84,$88,$88,$88,$88,$88
.byte $88,$84,$84,$88,$88,$88,$88,$88
.byte $88,$88
cat_gray:
.byte $04,$04,$04,$04,$0E,$0E,$0E,$0E
.byte $0E,$04,$04,$08,$08,$08,$08,$08
.byte $08,$04,$04,$08,$08,$08,$08,$08
.byte $08,$08
cat_fade1:
.byte $C4,$C4,$C4,$C4,$CA,$CA,$CA,$CA
.byte $CA,$C4,$C4,$C6,$C6,$C6,$C6,$C6
.byte $C6,$C4,$C4,$C6,$C6,$C6,$C6,$C6
.byte $C6,$C6
cat_fade2:
.byte $C2,$C2,$C2,$C2,$C4,$C4,$C4,$C4
.byte $C4,$C2,$C2,$C2,$C2,$C2,$C2,$C2
.byte $C2,$C2,$C2,$C2,$C2,$C2,$C2,$C2
.byte $C2,$C2
; <<< generated: sprites

; The forest: PF1 and PF2 by Y. Each table sits on its own page so the
; band's indexed reads never cross a page.
.res $9E00 - *, $FF
; >>> generated: forest_pf1
; forest_pf1 / forest_pf2: PF1 and PF2 for Y 0-157 (0 unused)
forest_pf1:
.byte $00,$78,$78,$78,$30,$30,$30,$30
.byte $30,$30,$30,$30,$30,$30,$30,$30
.byte $30,$30,$30,$30,$30,$30,$30,$30
.byte $30,$30,$30,$30,$30,$30,$30,$30
.byte $30,$30,$30,$30,$30,$30,$30,$30
.byte $30,$30,$30,$30,$30,$30,$30,$30
.byte $30,$30,$30,$30,$30,$30,$30,$30
.byte $30,$30,$30,$30,$30,$30,$30,$30
.byte $30,$30,$30,$30,$30,$30,$30,$30
.byte $30,$30,$30,$30,$30,$30,$30,$30
.byte $30,$30,$30,$30,$30,$30,$30,$30
.byte $30,$30,$30,$30,$30,$30,$30,$30
.byte $30,$30,$30,$30,$30,$30,$30,$30
.byte $30,$30,$30,$30,$30,$30,$30,$30
.byte $30,$30,$30,$30,$30,$30,$30,$31
.byte $31,$31,$31,$30,$30,$30,$30,$30
.byte $70,$71,$71,$70,$B0,$B1,$B1,$B1
.byte $39,$79,$71,$31,$79,$7D,$7D,$78
.byte $FC,$F8,$FC,$F8,$7C,$78,$7C,$FC
.byte $F8,$78,$78,$38,$78,$30
; <<< generated: forest_pf1
.res $9F00 - *, $FF
; >>> generated: forest_pf2
forest_pf2:
.byte $00,$F7,$F7,$F7,$62,$62,$62,$62
.byte $62,$62,$62,$62,$62,$62,$62,$62
.byte $62,$62,$62,$62,$62,$62,$62,$62
.byte $62,$62,$62,$62,$62,$62,$62,$62
.byte $62,$62,$62,$62,$62,$62,$62,$62
.byte $62,$62,$62,$62,$62,$62,$62,$62
.byte $62,$62,$62,$62,$62,$62,$62,$62
.byte $62,$62,$62,$62,$62,$62,$62,$62
.byte $62,$62,$62,$62,$62,$62,$62,$62
.byte $62,$62,$62,$62,$62,$62,$62,$62
.byte $62,$62,$62,$62,$62,$62,$62,$62
.byte $62,$62,$62,$62,$62,$62,$62,$62
.byte $62,$62,$62,$62,$62,$62,$62,$62
.byte $62,$62,$62,$62,$62,$62,$62,$62
.byte $62,$62,$62,$62,$62,$63,$63,$63
.byte $63,$66,$66,$66,$66,$62,$63,$67
.byte $6F,$67,$67,$6F,$6F,$6F,$6F,$77
.byte $77,$77,$77,$67,$67,$FF,$F7,$F2
.byte $F3,$F2,$F2,$F2,$F2,$FA,$F2,$F2
.byte $FA,$FA,$F2,$F2,$FA,$F2
; <<< generated: forest_pf2

.org $9FFA
.segment "VECTORS4"
.word Reset4          ; NMI
.word Reset4          ; RESET
.word Reset4          ; IRQ
