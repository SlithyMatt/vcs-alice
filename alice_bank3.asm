.ifndef VSYNC
.include "atari2600.inc"
.endif
.include "bank.inc"
.include "ram.inc"
.include "sprites.inc"
.include "playfield.inc"

.org $7000
.segment "BANK3"
Reset3:
   bit BANK0
   nop
   nop
   nop
jump_b3_b1:
   bit BANK1
   nop
   nop
   nop
jump_b3_b2:
   bit BANK2
   nop
   nop
   nop
   nop
   nop
   nop
   ; Bank 3 entry:
   jmp start_bank3
jump_b3_b4:
   bit BANK4

   ; Graphics Data

digits1_3:
   DIGITS_1

digits02_3:
   DIGITS_02

; Level 4: Advice from a Caterpillar
;
; The Caterpillar sits on his mushroom (playfield) at the left and blows
; smoke shapes that drift over Alice's head. Letters and mushrooms are
; worth 100 points; ghosts and crocodile heads are deadly. Alice has 60
; seconds to collect 1000 points (10 shapes) without dying.
;
; Visible scanline map (Y = 176 - line in the sprite zones):
;   0-17    score (left) and timer (right): digits on lines 8-17
;  18-59    field; tree tops on 20-39
;  60-99    the Caterpillar (PF1, Y 116-77), with his mouth and hand (P0)
;           and the smoke shape (P1)
;  100-116  the mushroom cap (PF1 and PF2, Y 76-60) and the smoke shape
;  117      position Alice (RESP0)
;  118      her fine position; the stalk (ball) starts
;  119-175  Alice (P0) and the smoke shape (P1), Y 57-1
;  176-191  ground
;
; From line 19 down every line starts with an HMOVE, which blacks out its
; first 8 pixels: a clean black strip down the left edge, so the one that
; places Alice (line 118) leaves no notch. HMxx is 0 except for HMP0 from
; the mushroom cap to line 118 (P0 is blank there until Alice is placed).

L4_ZONE_TOP_Y   = 116
L4_ZONE_END_Y   = 59
L4_FIELD        = $C6
L4_GROUND       = $F4
L4_STALK        = $FE        ; cream
L4_TREE         = $C2        ; dark green
L4_SCORE_COLOR  = $96
L4_MOUTH_X      = 48
L4_STALK_X      = 36        ; ball, 8 wide, under the middle of the cap
L4_TRUNKS       = %00000110 ; PF2: the trees' trunks, x 52-59 (and 132-139)
L4_CAP_TOP_Y    = 76        ; Y of line 100, where the cap starts
L4_ALICE_MIN_X  = 48
L4_ALICE_MAX_X  = 151
L4_ALICE_START_X = 90
L4_SMOKE_START_X = 56
L4_SMOKE_END_X  = 152
L4_SMOKE_START_SY = 106     ; Y of the smoke's bottom (blank) row: by the mouth
L4_SMOKE_HIGH_SY = 39       ; flight heights; Alice's head is at Y 18 standing
L4_SMOKE_LOW_SY = 29
L4_SMOKE_FALL   = 3         ; lines per frame on the way down
L4_LAUNCH_FIRST = 60        ; frames before the first shape
L4_LAUNCH_INTERVAL = 105    ; frames between shapes (1.75 s)
L4_SEQ_LEN      = 36
L4_BLOW_FRAMES  = 24
L4_JUMP_LEN     = 40
L4_CATCHES_TO_WIN = 10
L4_DEATH_FRAMES = 90
L4_WIN_FRAMES   = 120
L4_TIME         = $60       ; seconds, BCD

; Fuzzy Little Caterpillar (to the tune of Up on the Housetop): eighth,
; quarter, half; a repeated note is cut short by FL_GAP so it is heard twice
FL_GAP          = 2
FL_E            = 12 - FL_GAP
FL_Q            = 24 - FL_GAP
FL_H            = 48 - FL_GAP

; L4_STATE
L4_PLAYING      = 0
L4_DYING        = 1
L4_WINNING      = 2
L4_STARTING     = $FF

start_bank3:
   ; Everything else is set up in the first frame's vertical blank
   ; (l4_setup), so the transition frame keeps its exact length
   lda #L4_STARTING
   sta L4_STATE
   jmp level4

level4:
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
   lda #L3_VBLANK_TIM
   sta TIM64T

; 37 scanlines of vertical blank, timed by RIOT
   inc FRAME_CTR
   lda L4_STATE
   cmp #L4_STARTING
   bne :+
   jsr l4_setup
:  jsr l4_update
   jsr l4_prepare

   ; Position the mouth/hand (P0), the smoke (P1) and the stalk (ball)
   lda #L4_MOUTH_X
   ldy #0
   jsr l4_vb_pos
   lda SMOKE_X
   ldy #1
   jsr l4_vb_pos
   lda #L4_STALK_X
   ldy #4
   jsr l4_vb_pos
   sta WSYNC
   sta HMOVE

@vblank_wait:
   lda INTIM
   bne @vblank_wait
   sta HMCLR                     ; long after HMOVE; no motion for the strip
   lda #0
   sta WSYNC
   sta VBLANK                    ; A = 0: start drawing

; 192 visible scanlines
   ; lines 0-7: black, above the digits
   sta COLUBK
   sta PF0
   sta PF1
   sta PF2
   sta REFP0
   lda #L4_SCORE_COLOR
   sta COLUPF
   ldx #8
@above_score:
   sta WSYNC
   dex
   bne @above_score

   ; lines 8-17: score (PF1, PF2 left, PF0 right) and timer (PF2 right),
   ; each digit row on two lines. Every line starts at cycle 5 (8 for the
   ; first); the cycle counts below are for 5.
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

   ; line 18
   lda #0
   sta PF1
   sta PF2
   sta WSYNC

   ; lines 19-59: field, and the tops of two trees. The trees are PF2,
   ; which the playfield repeats on the right half of the screen (pixels
   ; 52-59 and 132-139 for the trunks), so they need no mid-line writes;
   ; only COLUPF has to be switched to tree green after the Caterpillar.
   sta HMOVE                     ; 3
   lda #L4_FIELD
   sta COLUBK
   lda #L4_TREE
   sta COLUPF
   ldx #40
@field:
   sta WSYNC
   sta HMOVE                     ; 3
   lda tree_pf2,x
   sta PF2                       ; 10: line 60 - X
   dex
   bne @field

   ; ---- the Caterpillar: lines 60-99 ----
   ; Pipeline: X = GRP0 (mouth/hand) and L3_T1 = GRP1 (smoke) for the
   ; line are read on the line before. Then the playfield from the zone
   ; tables, left half only (PF1; blanked again for the right half). The
   ; tables read by Y never cross a page, so the writes keep their cycles.
   ldy #L4_ZONE_TOP_Y
   lda (MOUTH_PTR),y
   tax
   lda (SMOKE_PTR),y
   sta L3_T1
@zone:
   sta WSYNC
   sta HMOVE                     ; 3
   lda zone_col,y
   sta COLUPF                    ; 10
   lda zone_pf1,y
   sta PF1                       ; 17: before left PF1 (cycle 28)
   stx GRP0                      ; 20
   lda mouth_col,y
   sta COLUP0                    ; 27: before the mouth (x 48, cycle 38.7)
   lda L3_T1
   sta GRP1                      ; 33: before the smoke (x >= 56, cycle 41.3)
   lda #L4_TREE
   sta a:COLUPF                  ; 39: after the Caterpillar (cycle 38.7),
                                 ;     before the first trunk (cycle 40)
   lda #0
   sta PF1                       ; 44: right PF1 blank
   dey
   lda (MOUTH_PTR),y
   tax
   lda (SMOKE_PTR),y
   sta L3_T1
   cpy #L4_CAP_TOP_Y
   bne @zone                     ; 66, 68 with every page crossing
.assert >@zone = >*, error, "zone loop must not cross a page"

   ; ---- the mushroom cap: lines 100-116 ----
   ; PF1 and PF2 (the cap hides the left trunk); the right half's PF2 is
   ; put back to the trunks. HMP0 gets Alice's fine motion: P0 is blank
   ; from here until line 118 moves her.
@cap:
   sta WSYNC
   sta HMOVE                     ; 3
   lda zone_col,y
   sta COLUPF                    ; 10
   lda zone_pf1,y
   sta PF1                       ; 17
   lda zone_pf2,y
   sta PF2                       ; 24: before left PF2 (cycle 38.7)
   lda L3_T1
   sta GRP1                      ; 30: before the smoke (cycle 41.3)
   lda ALICE_FINE
   sta HMP0                      ; 36: 24 cycles after this line's HMOVE
   dey
   lda (SMOKE_PTR),y
   sta L3_T1                     ; 46-47
   lda #0
   sta PF1                       ; 51-52: right PF1 blank (38.7-54.7)
   lda #L4_TREE
   sta COLUPF                    ; 56-57: after the cap (43.7), before the
                                 ;        right trunk (66.7)
   lda #L4_TRUNKS
   sta PF2                       ; 61-62: right PF2 = trunks (49.3-65.3)
   cpy #L4_ZONE_END_Y
   bne @cap                      ; 66-67
.assert >@cap = >*, error, "cap loop must not cross a page"

   ; line 117: position Alice (12 cycles before "ldx", as in level 3).
   ; Its HMOVE moves P0 by her fine motion too, before RESP0 places it.
   sta WSYNC
   sta HMOVE                     ; 3
   lda L3_T1
   sta GRP1                      ; 9 (GRP0 is blank: the mouth ends above)
   DELAY 3                       ; 12
   ldx ALICE_COARSE              ; 15
@alice_pos:
   dex
   bne @alice_pos
.assert >@alice_pos = >*, error, "positioning loop must not cross a page"
   sta RESP0

   ; line 118
   sta WSYNC
   sta HMOVE                     ; 3: Alice's fine position
   dey
   lda (SMOKE_PTR),y
   sta GRP1                      ; 13-14
   lda #L4_STALK
   sta COLUPF                    ; 18-19
   lda #2
   sta ENABL                     ; 23-24: the stalk (ball) is at cycles 34.7-37.3
   lda ALICE_REFP
   sta REFP0                     ; 29-30
   lda #L4_TREE
   nop
   nop
   sta COLUPF                    ; 38-39: after the stalk, before the trunk (40)
   sta HMCLR                     ; 41-42: no motion from here on
   dey
   lda (ALICE_CPTR),y
   sta L3_T0
   lda (ALICE_PTR),y
   tax
   lda (SMOKE_PTR),y

   ; ---- Alice band: lines 119-175 ----
@band:
   sta WSYNC
   sta HMOVE                     ; 3
   stx GRP0                      ; 6
   sta GRP1                      ; 9
   lda L3_T0
   sta COLUP0                    ; 15
   lda #L4_STALK
   sta COLUPF                    ; 20: the stalk (ball) is at cycles 34.7-37.3
   dey
   lda (ALICE_CPTR),y
   sta L3_T0                     ; 30-31
   lda #L4_TREE
   nop
   sta a:COLUPF                  ; 38-39: after the stalk, before the trunk (40)
   lda (ALICE_PTR),y
   tax
   lda (SMOKE_PTR),y
   cpy #0
   bne @band

   ; ---- ground: lines 176-191 ----
   sta WSYNC
   sta HMOVE
   lda #0
   sta GRP0
   sta GRP1
   sta ENABL
   sta PF2                       ; the trees end at the ground
   lda #L4_GROUND
   sta COLUBK
   ldx #15
@ground:
   sta WSYNC
   sta HMOVE
   dex
   bne @ground

; 30 lines overscan, timed by RIOT
   sta WSYNC
   lda #2
   sta VBLANK
   lda #L3_OSCAN_TIM
   sta TIM64T
   lda #0
   sta COLUBK

   ; Alice touching the smoke (player 0 / player 1). The mouth/hand never
   ; overlaps the smoke, and Alice never reaches the Caterpillar zone.
   lda L4_STATE
   bne @collisions_done          ; only while playing
   lda SMOKE_X
   beq @collisions_done
   bit CXPPMM
   bpl @collisions_done
   ldx SMOKE_TYPE
   lda smoke_good,x
   beq @bad_smoke
   ADD_SCORE 100
   lda #0
   sta SMOKE_X                   ; caught: the shape is gone
   START_SFX l4_catch_sfx
   inc L4_CATCHES
   lda L4_CATCHES
   cmp #L4_CATCHES_TO_WIN
   bne @collisions_done
   lda #L4_WINNING
   sta L4_STATE
   lda #L4_WIN_FRAMES
   sta DEAD
   lda #0
   sta AUDV0                     ; the music stops
   START_SFX l4_win_sfx
   jmp @collisions_done
@bad_smoke:
   jsr l4_die
@collisions_done:
   sta CXCLR
   PLAY_SFX

   ; Won and the pause is over: on to the next level
   lda L4_STATE
   cmp #L4_WINNING
   bne @oscan_wait
   lda DEAD
   bne @oscan_wait
   lda #0
   sta ENABL
   sta AUDV0
   sta AUDV1
   sta CTRLPF
   sta REFP0
@exit_wait:
   lda INTIM
   bne @exit_wait
   jmp jump_b3_b4

@oscan_wait:
   lda INTIM
   bne @oscan_wait
   jmp level4

; First frame of level 4: clear what the previous level left behind
l4_setup:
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
   sta NUSIZ1
   sta REFP0
   sta REFP1
   sta COLUBK
   sta HMCLR
   lda #$30 ; 8-pixel ball (the mushroom stalk), unreflected playfield
   sta CTRLPF
   ; fall through

; Start (or restart) level 4
l4_start:
   lda #L4_TIME
   sta L4_TIMER
   lda #60
   sta TIMER_FRAMES
   lda #L4_ALICE_START_X
   sta ALICE_X
   lda #0
   sta L4_CATCHES
   sta SMOKE_IDX
   sta SMOKE_X
   sta MOUTH_TIMER
   sta ALICE_JT
   sta ALICE_REFP
   sta ALICE_MOVING
   sta DEAD
   sta CXCLR
   lda #L4_LAUNCH_FIRST
   sta SMOKE_TIMER
   lda #1
   sta RELEASED
   lda #L4_PLAYING
   sta L4_STATE
   START_SFX l4_stop_sfx
   INIT_MUSIC l4_music
   rts

l4_die:
   lda #0
   sta AUDV0                     ; the music stops
   lda #L4_DYING
   sta L4_STATE
   lda #L4_DEATH_FRAMES
   sta DEAD
   START_SFX l4_death_sfx
   rts

; One frame of the game
l4_update:
   lda L4_STATE
   beq @play
   ; dying or winning: everything waits
   dec DEAD
   bne @waiting
   lda L4_STATE
   cmp #L4_DYING
   bne @waiting                  ; winning: the overscan code moves on
   lda #0                        ; dying costs Alice her whole score
   sta SCORE_1
   sta SCORE_100
   sta SCORE_10K
   jsr l4_start
@waiting:
   rts

@play:
   ; The clock
   dec TIMER_FRAMES
   bne @clock_done
   lda #60
   sta TIMER_FRAMES
   sed
   lda L4_TIMER
   sec
   sbc #1
   sta L4_TIMER
   cld
   bne @clock_done
   jmp l4_die                    ; out of time
@clock_done:
   PLAY_MUSIC                    ; 2 lines

   ; Joystick: walk right / left between the mushroom and the edge
   lda #0
   sta ALICE_MOVING
   lda SWCHA
   bmi @check_left               ; bit 7 clear = right
   lda #0
   sta ALICE_REFP
   inc ALICE_MOVING
   lda ALICE_X
   cmp #L4_ALICE_MAX_X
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
   cmp #(L4_ALICE_MIN_X + 1)
   bcc @walked
   dec ALICE_X
@walked:

   ; Fire jumps, once per press
   bit INPT4
   bpl @fire_down
   lda #1
   sta RELEASED
   bne @jump_tick
@fire_down:
   lda ALICE_JT
   bne @jump_tick
   lda RELEASED
   beq @jump_tick
   lda #0
   sta RELEASED
   lda #1
   sta ALICE_JT
   START_SFX l4_jump_sfx
   jmp @jump_done
@jump_tick:
   lda ALICE_JT
   beq @jump_done
   inc ALICE_JT
   lda ALICE_JT
   cmp #L4_JUMP_LEN
   bne @jump_done
   lda #0
   sta ALICE_JT
@jump_done:

   ; The Caterpillar blows a new shape every L4_LAUNCH_INTERVAL frames
   lda MOUTH_TIMER
   beq :+
   dec MOUTH_TIMER
:  dec SMOKE_TIMER
   bne @no_launch
   lda #L4_LAUNCH_INTERVAL
   sta SMOKE_TIMER
   lda #L4_BLOW_FRAMES
   sta MOUTH_TIMER
   ldx SMOKE_IDX
   lda smoke_sequence,x
   and #$07
   sta SMOKE_TYPE
   lda #L4_SMOKE_LOW_SY
   ldy smoke_sequence,x
   bpl :+
   lda #L4_SMOKE_HIGH_SY
:  sta SMOKE_TARGET
   lda #L4_SMOKE_START_SY
   sta SMOKE_Y
   lda #L4_SMOKE_START_X
   sta SMOKE_X
   inx
   cpx #L4_SEQ_LEN
   bne :+
   ldx #0
:  stx SMOKE_IDX
   rts
@no_launch:

   ; The shape drifts right (1.5 px/frame) and down to its flight height
   lda SMOKE_X
   beq @smoke_done
   inc SMOKE_X
   lda FRAME_CTR
   lsr
   bcc :+
   inc SMOKE_X
:  lda SMOKE_X
   cmp #L4_SMOKE_END_X
   bcc :+
   lda #0                        ; drifted away
   sta SMOKE_X
   rts
:  lda SMOKE_Y
   sec
   sbc #L4_SMOKE_FALL
   cmp SMOKE_TARGET
   bcs :+
   lda SMOKE_TARGET
:  sta SMOKE_Y
@smoke_done:
   rts

; Pointers, colors, digits and Alice's position for this frame
l4_prepare:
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
   lda l4_jump_arc,y
   sta L3_T0                     ; Y of her bottom (blank) row
   lda l4_alice_gfx_lo,x
   sec
   sbc L3_T0
   sta ALICE_PTR
   lda l4_alice_gfx_hi,x
   sbc #0
   sta ALICE_PTR+1
   lda l4_alice_col_lo,x
   sec
   sbc L3_T0
   sta ALICE_CPTR
   lda l4_alice_col_hi,x
   sbc #0
   sta ALICE_CPTR+1
   lda L4_STATE
   cmp #L4_DYING
   bne @alice_shown
   lda FRAME_CTR                 ; blink while down
   and #$04
   beq @alice_shown
   lda #<l4_alice_blank
   sta ALICE_PTR
   lda #>l4_alice_blank
   sta ALICE_PTR+1
@alice_shown:
   lda ALICE_X
   jsr l4_calc_pos
   stx ALICE_COARSE
   sta ALICE_FINE

   ; Smoke: the shape, bobbing a little, or nothing
   lda #<smoke_blank
   sta SMOKE_PTR
   lda #>smoke_blank
   sta SMOKE_PTR+1
   lda SMOKE_X
   beq @smoke_set
   lda FRAME_CTR
   lsr
   lsr
   lsr
   and #$03
   tay
   lda smoke_bob,y
   clc
   adc SMOKE_Y
   sta L3_T0
   ldx SMOKE_TYPE
   lda smoke_colors,x
   sta COLUP1
   lda smoke_lo,x
   sec
   sbc L3_T0
   sta SMOKE_PTR
   lda smoke_hi,x
   sbc #0
   sta SMOKE_PTR+1
@smoke_set:

   ; Mouth: open while blowing
   ldx #0
   lda MOUTH_TIMER
   beq :+
   ldx #1
:  lda mouth_lo,x
   sta MOUTH_PTR
   lda mouth_hi,x
   sta MOUTH_PTR+1
   ; fall through

; Score and timer digits for the playfield
l4_digits:
   lda SCORE_10K
   and #$0F
   asl
   asl
   asl
   tax
   ldy #0
:  lda digits1_3,x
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
:  lda digits1_3,x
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
:  lda digits02_3,x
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
:  lda digits02_3,x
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
:  lda digits02_3,x
   and #$F0
   sta SCORE_PF0,y
   inx
   iny
   cpy #5
   bne :-
   ; timer: tens in the low nibble (left), ones in the high nibble
   lda L4_TIMER
   and #$F0
   lsr
   tax
   ldy #0
:  lda digits02_3,x
   and #$0F
   sta TIMER_PF2,y
   inx
   iny
   cpy #5
   bne :-
   lda L4_TIMER
   and #$0F
   asl
   asl
   asl
   tax
   ldy #0
:  lda digits02_3,x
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
l4_calc_pos:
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

; Same as vb_pos in bank 2: object Y (0 = P0, 1 = P1, 4 = BL) to x = A
l4_vb_pos:
   jsr l4_calc_pos
   sta HMP0,y
   sta WSYNC
   DELAY 13
@loop:
   dex
   bne @loop
.assert >@loop = >*, error, "l4_vb_pos loop must not cross a page"
   sta RESP0,y
   rts

; Fuzzy Little Caterpillar, in C
l4_music:
; Fuzzy little caterpillar,
G5 FL_Q
REST FL_GAP
G5 (FL_E + FL_GAP)
A5 (FL_E + FL_GAP)
G5 (FL_Q + FL_GAP)
E5 (FL_Q + FL_GAP)
C5 (FL_Q + FL_GAP)
E5 (FL_Q + FL_GAP)
G5 (FL_H + FL_GAP)
; crawling, crawling on the ground.
A5 FL_Q
REST FL_GAP
A5 (FL_Q + FL_GAP)
G5 (FL_Q + FL_GAP)
E5 (FL_Q + FL_GAP)
D5 (FL_Q + FL_GAP)
E5 (FL_Q + FL_GAP)
D5 (FL_H + FL_GAP)
; Fuzzy little caterpillar,
G5 FL_Q
REST FL_GAP
G5 (FL_E + FL_GAP)
A5 (FL_E + FL_GAP)
G5 (FL_Q + FL_GAP)
E5 (FL_Q + FL_GAP)
C5 (FL_Q + FL_GAP)
E5 (FL_Q + FL_GAP)
G5 (FL_H + FL_GAP)
; nowhere, nowhere to be found.
A5 FL_Q
REST FL_GAP
A5 (FL_Q + FL_GAP)
G5 (FL_Q + FL_GAP)
E5 (FL_Q + FL_GAP)
D5 (FL_Q + FL_GAP)
E5 (FL_Q + FL_GAP)
C5 (FL_H + FL_GAP)
REST (FL_H + FL_GAP)
END_MUSIC l4_music

; Sound effects
l4_stop_sfx:
STOP_SFX

l4_jump_sfx:
.byte 14,4,9,5
.byte 13,4,9,3
.byte 12,4,9,4
END_SFX

l4_catch_sfx:
.byte 12,4,8,4
.byte 9,4,8,4
.byte 6,4,8,8
END_SFX

l4_win_sfx:
.byte 19,4,8,8
.byte 15,4,8,8
.byte 12,4,8,8
.byte 9,4,8,24
END_SFX

l4_death_sfx:
.byte 20,12,10,8
.byte 24,12,10,8
.byte 28,12,10,8
.byte 31,12,10,16
END_SFX

smoke_bob:
.byte 0,1,2,1

; PF2 for the field lines, indexed by X = 60 - line (40-1; 0 unused).
; Read left to right, PF2 is bit 0 first: each tree spreads a few
; branches over lines 20-39 and is a trunk (bits 1-2, L4_TRUNKS) below.
tree_pf2:
.byte 0
.repeat 20                       ; X 1-20: lines 59-40, trunk
.byte L4_TRUNKS
.endrepeat
.byte %00000110,%00000110,%00000110,%00000110 ; lines 39-36
.byte %00001110,%00001110,%00001110,%00001110 ; lines 35-32
.byte %00001011,%00001011,%00001011,%00001011 ; lines 31-28
.byte %00010001,%00010001,%00010001,%00010001 ; lines 27-24
.byte %00100001,%00100001,%00100001,%00100001 ; lines 23-20

l4_alice_gfx_lo: .byte <l4_alice_gfx_0, <l4_alice_gfx_1, <l4_alice_gfx_2
l4_alice_gfx_hi: .byte >l4_alice_gfx_0, >l4_alice_gfx_1, >l4_alice_gfx_2
l4_alice_col_lo: .byte <l4_alice_col_0, <l4_alice_col_1, <l4_alice_col_2
l4_alice_col_hi: .byte >l4_alice_col_0, >l4_alice_col_1, >l4_alice_col_2
mouth_lo: .byte <(mouth_gfx_0 - 60), <(mouth_gfx_1 - 60)
mouth_hi: .byte >(mouth_gfx_0 - 60), >(mouth_gfx_1 - 60)

; Alice (level 1 sprite: standing, running, jumping), bottom row first
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00
l4_alice_gfx_0:
.byte $00,$0C,$08,$08,$3F,$3F,$3F,$1E
.byte $1E,$1E,$0C,$0C,$0C,$0C,$14,$1C
.byte $1C,$1E,$0C,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00
l4_alice_gfx_1:
.byte $00,$13,$12,$0C,$3F,$3F,$3F,$1E
.byte $1E,$1E,$0C,$0C,$0C,$0C,$14,$1C
.byte $1C,$1E,$0C,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00
l4_alice_gfx_2:
.byte $00,$00,$10,$18,$3F,$3F,$3F,$1E
.byte $1E,$1E,$0C,$0C,$1C,$2C,$14,$1C
.byte $1C,$1E,$0C,$00
; l4_alice_blank: this padding runs into the smoke padding below
l4_alice_blank:
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00

; Smoke shapes, bottom row first; smoke_blank is all zeros for any Y
smoke_blank:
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
.byte $00,$00,$00,$00,$00
smoke_gfx_0:  ; O
.byte $00,$3C,$66,$C3,$C3,$C3,$C3,$66
.byte $3C,$00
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
smoke_gfx_1:  ; R
.byte $00,$C6,$CC,$D8,$F0,$F8,$CC,$CC
.byte $F8,$00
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
smoke_gfx_2:  ; U
.byte $00,$3C,$66,$C3,$C3,$C3,$C3,$C3
.byte $C3,$00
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
smoke_gfx_3:  ; mushroom
.byte $00,$00,$3C,$18,$18,$FF,$DB,$7E
.byte $3C,$00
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
smoke_gfx_4:  ; ghost
.byte $00,$A5,$FF,$FF,$FF,$DB,$DB,$7E
.byte $3C,$00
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
smoke_gfx_5:  ; crocodile
.byte $00,$00,$FF,$AA,$A8,$D7,$FF,$07
.byte $03,$00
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
smoke_gfx_6:  ; W
.byte $00,$66,$66,$FF,$DB,$DB,$C3,$C3
.byte $C3,$00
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
smoke_gfx_7:  ; H
.byte $00,$C3,$C3,$C3,$FF,$FF,$C3,$C3
.byte $C3,$00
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

l4_alice_col_0:
.byte $12,$12,$0E,$0E,$96,$96,$96,$96
.byte $96,$96,$0E,$0E,$0E,$0E,$1C,$1C
.byte $1C,$1C,$1C,$1C
l4_alice_col_1:
.byte $12,$12,$0E,$0E,$96,$96,$96,$96
.byte $96,$96,$0E,$0E,$0E,$0E,$1C,$1C
.byte $1C,$1C,$1C,$1C
l4_alice_col_2:
.byte $00,$00,$12,$0E,$96,$96,$96,$96
.byte $96,$96,$0E,$0E,$0E,$0E,$1C,$1C
.byte $1C,$1C,$1C,$1C
smoke_colors:
.byte $0C,$0C,$0C,$0A,$0E,$08,$0C,$0C
smoke_good:
.byte $01,$01,$01,$01,$00,$00,$01,$01
smoke_lo:
.byte <smoke_gfx_0,<smoke_gfx_1,<smoke_gfx_2,<smoke_gfx_3,<smoke_gfx_4,<smoke_gfx_5,<smoke_gfx_6,<smoke_gfx_7
smoke_hi:
.byte >smoke_gfx_0,>smoke_gfx_1,>smoke_gfx_2,>smoke_gfx_3,>smoke_gfx_4,>smoke_gfx_5,>smoke_gfx_6,>smoke_gfx_7

; Launch sequence: bits 0-2 shape, bit 7 = fly high
smoke_sequence:
.byte $84,$06,$05,$87,$04,$84,$80,$05
.byte $83,$05,$04,$81,$85,$04,$82,$05
.byte $06,$84,$04,$87,$85,$05,$83,$04
.byte $05,$84,$80,$05,$84,$01,$84,$02
.byte $05,$86,$05,$84

l4_jump_arc:
.byte $00,$03,$06,$09,$0C,$0F,$11,$14
.byte $16,$18,$1A,$1B,$1D,$1E,$1F,$20
.byte $21,$21,$22,$22,$22,$22,$22,$21
.byte $21,$20,$1F,$1E,$1D,$1B,$1A,$18
.byte $16,$14,$11,$0F,$0C,$09,$06,$03


; Mouth and hand frames for the zone (Y 60-116), with a blank row before
; each so line 117 reads zero
.byte 0
mouth_gfx_0:
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$20,$20,$20
.byte $E0,$F0,$E0,$20,$20,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $E0,$E0,$00,$00,$00,$00,$00,$00
.byte $00
mouth_gfx_1:
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$20,$20,$20
.byte $E0,$F0,$E0,$20,$20,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$60
.byte $90,$90,$90,$60,$00,$00,$00,$00
.byte $00

; Zone tables, indexed by Y (60-116) from a base 60 bytes before each
; table. Each table starts at least 60 bytes into a page and ends on the
; same page, so base + Y never crosses a page and the zone loop's
; playfield writes stay on their cycles.
.res $7E3C - *, $FF
mouth_col_data:
.byte $86,$86,$86,$86,$86,$86,$86,$86
.byte $86,$86,$86,$86,$86,$86,$86,$86
.byte $86,$86,$86,$86,$86,$86,$86,$86
.byte $86,$86,$86,$86,$86,$22,$22,$22
.byte $86,$86,$86,$22,$22,$86,$86,$86
.byte $86,$86,$86,$86,$86,$86,$86,$46
.byte $46,$46,$46,$46,$86,$86,$86,$86
.byte $86
.res $7F3C - *, $FF
zone_col_data:
.byte $2C,$2C,$2C,$44,$44,$44,$44,$44
.byte $44,$44,$44,$44,$44,$44,$44,$44
.byte $44,$86,$86,$86,$86,$84,$84,$84
.byte $84,$86,$86,$86,$86,$84,$84,$84
.byte $84,$86,$86,$86,$86,$84,$84,$84
.byte $84,$86,$86,$86,$86,$84,$84,$86
.byte $86,$86,$86,$86,$86,$86,$86,$86
.byte $86
zone_pf2_data:
.byte $07,$07,$07,$0F,$0F,$0F,$0F,$0F
.byte $0F,$0F,$0F,$0F,$0F,$0F,$0F,$07
.byte $07,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00
zone_pf1_data:
.byte $7F,$7F,$7F,$FF,$FF,$FF,$FF,$FF
.byte $FF,$FF,$FF,$FF,$FF,$FF,$FF,$7F
.byte $7F,$FF,$FF,$FF,$FF,$FF,$FF,$FF
.byte $FF,$EF,$EF,$CF,$CF,$1E,$1E,$1E
.byte $1E,$1F,$1F,$1E,$1E,$0E,$0E,$0E
.byte $0E,$0E,$0E,$0E,$0E,$06,$06,$0F
.byte $0F,$0F,$0F,$0F,$0F,$0F,$0F,$06
.byte $06
zone_col  = zone_col_data - 60
zone_pf2  = zone_pf2_data - 60
zone_pf1  = zone_pf1_data - 60
mouth_col = mouth_col_data - 60
.assert >zone_col = >(zone_col_data + 56), error, "zone_col must not cross a page"
.assert >zone_pf2 = >(zone_pf2_data + 56), error, "zone_pf2 must not cross a page"
.assert >zone_pf1 = >(zone_pf1_data + 56), error, "zone_pf1 must not cross a page"
.assert >mouth_col = >(mouth_col_data + 56), error, "mouth_col must not cross a page"

.org $7FFA
.segment "VECTORS3"
.word Reset3          ; NMI
.word Reset3          ; RESET
.word Reset3          ; IRQ
