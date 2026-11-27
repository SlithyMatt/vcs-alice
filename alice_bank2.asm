.ifndef VSYNC
.include "atari2600.inc"
.endif
.include "bank.inc"
.include "ram.inc"
.include "sprites.inc"
.include "playfield.inc"

; Burn an exact number of CPU cycles (>= 2) without touching registers/flags
.macro DELAY cycles
.if (cycles .mod 2) = 1
   jmp :+               ; 3 cycles
:
.repeat (cycles - 3) / 2
   nop
.endrepeat
.else
.repeat cycles / 2
   nop
.endrepeat
.endif
.endmacro

; One asymmetric playfield line, starting at cycle 0 (right after WSYNC).
; Left half written by cycle 15, right half written at cycles 44/49/54,
; so each write lands inside the window where that register is not being
; drawn. An optional color register write can be done at cycle 20, before
; the playfield starts drawing at cycle 22.
; The DELAY block (cycles 15-39) is free time reserved for sprite updates;
; anything put there must take a fixed number of cycles and shorten the
; delay by the same amount.
.macro ISLAND_LINE l0, l1, l2, r0, r1, r2, colreg, color
   lda #l0
   sta PF0
   lda #l1
   sta PF1
   lda #l2
   sta PF2
.ifnblank colreg
   lda #color
   sta colreg
   DELAY 19
.else
   DELAY 24
.endif
   lda #r0
   sta PF0
   lda #r1
   sta PF1
   lda #r2
   sta PF2
.endmacro

; Left half of an asymmetric playfield line: 15 cycles.
; Must finish PF0 by cycle 22, PF1 by 28 and PF2 by 38.
.macro PF_LEFT l0, l1, l2
   lda #l0
   sta PF0
   lda #l1
   sta PF1
   lda #l2
   sta PF2
.endmacro

; Right half of an asymmetric playfield line: 15 cycles.
; Start at cycle 39 so the writes land at 44/49/54, inside the windows
; PF0 28-49, PF1 39-54 and PF2 50-65.
.macro PF_RIGHT r0, r1, r2
   lda #r0
   sta PF0
   lda #r1
   sta PF1
   lda #r2
   sta PF2
.endmacro

; Draw one row of the Dodo (P0) or the Mouse (P1): 15 cycles, Y = row.
; Do this at the very start of the line, before the beam reaches the sprite.
.macro DRAW_DODO
   lda (DODO_PTR),y
   sta GRP0
   lda dodo_colors,y
   sta COLUP0
.endmacro

.macro DRAW_MOUSE
   lda (MOUSE_PTR),y
   sta GRP1
   lda mouse_colors,y
   sta COLUP1
.endmacro

; Level 3 timing
L3_VBLANK_TIM  = 43     ; 37 lines * 76 cycles / 64
L3_OSCAN_TIM   = 35     ; 30 lines * 76 cycles / 64
L3_SCORE_LINES = 19     ; visible lines used by the SCORE macro in this bank

; Level 3 characters
DODO_HEIGHT    = 32
DODO_X         = 72     ; 16 pixels wide (double width), so centered
MOUSE_HEIGHT   = 10
MOUSE_MIN_X    = 40     ; the Mouse's first row is drawn late (cycle 35)
MOUSE_MAX_X    = 136

; Level 3 race. Y counts scanlines down the race band: Y = 181 - line.
RACE_TOP_Y     = 64     ; line 117, first line of the seagull band
GULL_BAND_END_Y = 9     ; line 172, crab repositioning line
ALICE_REST_Y   = 1      ; Alice's bottom (blank) row on the ground: line 180
GULL_REST_Y    = 10     ; seagulls' bottom (blank) row: line 171
JUMP_LEN       = 32     ; frames per jump (Alice and seagulls)
GULL_JUMP_MIN  = 10     ; seagulls hop when a crab is this many pixels
GULL_JUMP_MAX  = 16     ;   ahead of them (up to, not including, MAX)
ALICE_START_X  = 44
GULL_START_X   = 16
CRAB_START_X   = 106
L3_DEATH_FRAMES = 90
CRAB_CLEAR_D   = 152    ; crab - Alice (mod 160) once a crab is fully behind her
CRABS_TO_WIN   = 10     ; crabs to jump in a row to win the race
THIMBLE_TOP_Y  = 31     ; the thimble spans Y 31-25 (lines 150-156),
THIMBLE_BOTTOM_Y = 25   ;   just above Alice's head when she stands
THIMBLE_COLOR  = $0A    ; silver
BEACH_COLOR    = $18
L3_EXIT_FRAMES = 60     ; pause after taking the thimble
; WON states
WON_LANDING    = 1      ; race won, Alice finishing her last jump
WON_THIMBLE    = 2      ; thimble waiting above Alice
WON_TAKEN      = 3      ; thimble taken, on to the next level
L3_STARTING    = $FF    ; level 3 set up still to do

; Here We Go Round the Mulberry Bush (6/8): eighth, quarter, dotted
; quarter; a repeated note is cut short by MB_GAP so it is heard twice
MB_GAP = 2
MB_E   = 10 - MB_GAP
MB_Q   = 20 - MB_GAP
MB_DQ  = 30 - MB_GAP

.org $5000
.segment "BANK2"
Reset2:
   bit BANK0
   nop
   nop
   nop
jump_b2_b1:
   bit BANK1
   nop
   nop
   nop
   nop
   nop
   nop
   ; Bank 2 entry:
   jmp start_bank2
jump_b2_b3:
   bit BANK3

   ; Graphics Data

digits1_2:
   DIGITS_1

digits02_2:
   DIGITS_02

; Pre-level 1 init

start_bank2:
   lda #0
   sta FRAME_CTR
   sta AUDV0
   sta AUDV1
   sta PF0
   sta PF1
   sta PF2
   sta GRP0
   sta GRP1
   sta COLUBK
   ; Reset any object state left over from the previous level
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
   sta CTRLPF ; non-reflected playfield, required by the asymmetric island
   sta HMCLR
.ifdef START_LEVEL3
   jmp start_level3              ; debug build: skip the flood transition
.endif
   ; Start the flood with one line of blue. Starting at 192 would leave
   ; zero blue lines, which the counting loop treats as 256.
   lda #191
   sta OFFSET

flooding:

; Start of vertical blank processing
   lda #0
   sta VBLANK

   lda #2
   sta VSYNC
; 3 scanlines of VSYNCH signal...
   sta WSYNC
   sta WSYNC
   sta WSYNC
   lda #0
   sta VSYNC

; 37 scanlines of vertical blank...

   ldx #37
@vblank_loop:
   sta WSYNC
   dex
   bne @vblank_loop

; 192 scanlines of picture...

; black
   ldx OFFSET
@black_loop:
   sta WSYNC
   dex
   bne @black_loop

   lda #$94 ; sea blue
   sta COLUBK
   lda #192
   sec
   sbc OFFSET
   tax
@blue_loop:
   sta WSYNC
   dex
   bne @blue_loop

; 30 lines overscan
   lda #0 ; black
   sta COLUBK

   ldx #29
@oscan_loop:
   sta WSYNC
   dex
   bne @oscan_loop

@finish_oscan:
   sta WSYNC
   dec OFFSET
   beq start_receding
   jmp flooding

start_receding:
   ; OFFSET must be at least 1 here, otherwise the line counter in the
   ; receding kernel never matches it and the frame runs ~450 lines long.
   inc OFFSET

receding:
; Start of vertical blank processing
   lda #0
   sta VBLANK

   lda #2
   sta VSYNC
; 3 scanlines of VSYNCH signal...
   sta WSYNC
   sta WSYNC
   sta WSYNC
   lda #0
   sta VSYNC

; 37 scanlines of vertical blank...

   ldx #37
@vblank_loop:
   sta WSYNC
   dex
   bne @vblank_loop

; 192 scanlines of picture...
   ldx #0
   lda #$9C ; sky blue
   sta COLUBK
   lda #$1C ; yellow
   sta COLUPF
@sky_above_sun:
   sta WSYNC
   inx
   cpx OFFSET
   bne :+
   jmp @start_flood
:  cpx #28
   bne @sky_above_sun
@sun_top:
   lda #0
   sta PF2
   ldy #5
:  dey
   bne :-
   lda #$20
   sta PF2
   sta WSYNC
   inx
   cpx OFFSET
   bne :+
   jmp @start_flood
:  cpx #33
   bne @sun_top
@sun_middle:
   lda #0
   sta PF2
   ldy #6
:  dey
   bne :-
   lda #$70
   sta PF2
   sta WSYNC
   inx
   cpx OFFSET
   bne :+
   jmp @start_flood
:  cpx #43
   bne @sun_middle
@sun_bottom:
   lda #0
   sta PF2
   ldy #6
:  dey
   bne :-
   lda #$20
   sta PF2
   sta WSYNC
   inx
   cpx OFFSET
   bne :+
   jmp @start_flood
:  cpx #48
   bne @sun_bottom
   lda #0
   sta PF2
@below_sun:
   sta WSYNC
   inx
   cpx OFFSET
   bne :+
   jmp @start_flood
:  cpx #78
   bne @below_sun
   lda #$94 ; sea blue
   sta COLUBK
@flat_sea:
   sta WSYNC
   inx
   cpx OFFSET
   bne :+
   jmp @start_flood
:  cpx #97
   bne @flat_sea
   lda #$9E ; foam blue
   sta COLUPF
   lda #$30
   sta PF0
   sta PF2
   lda #$0C
   sta PF1
   ldy #2
:  dey
   bne :-
   lda #$03
   sta PF0
   sta PF2
   lda #$C0
   sta PF1
   sta WSYNC
   inx
   cpx OFFSET
   bne :+
   jmp @start_flood
:  lda #$CC
   sta PF0
   sta PF2
   lda #$33
   sta PF1
   sta WSYNC
   inx
   cpx OFFSET
   bne :+
   jmp @start_flood
:  lda #0
   sta PF0
   sta PF1
   sta PF2
@below_waves:
   sta WSYNC
   inx
   cpx OFFSET
   bne :+
   jmp @start_flood
:  cpx #105
   bne @below_waves
   lda #$18 ; light brown
   sta COLUPF
   lda #$81
   sta PF0
   sta PF1
   sta PF2
   ldy #3
:  dey
   bne :-
   lda #$18
   sta PF0
   sta PF1
   nop
   sta PF2
   sta WSYNC
   inx
   cpx OFFSET
   bne :+
   jmp @start_flood
:  lda #$E7
   sta PF0
   sta PF1
   sta PF2
   ldy #3
:  dey
   bne :-
   lda #$7E
   sta PF0
   sta PF1
   nop
   nop
   sta PF2
   sta WSYNC
   inx
   cpx OFFSET
   bne :+
   jmp @start_flood
:  lda #$18 ; light brown
   sta COLUBK
   lda #0
   sta PF0
   sta PF1
   sta PF2
@above_dunes:
   sta WSYNC
   inx
   cpx OFFSET
   bne :+
   jmp @start_flood
:  cpx #113
   bne @above_dunes
   lda #$12 ; brown
   sta COLUPF
   lda #$60
   sta PF1
   lda #$06
   sta PF2
   ldy #2
   :  dey
   bne :-
   sta PF1
   lda #$60
   sta PF0
   sta PF2
   sta WSYNC
   inx
   cpx OFFSET
   beq @start_flood
   lda #$99
   sta PF0
   sta PF1
   sta PF2
   sta WSYNC
   inx
   cpx OFFSET
   beq @start_flood
   lda #0
   sta PF0
   sta PF1
   sta PF2
@between_dunes:
   sta WSYNC
   inx
   cpx OFFSET
   beq @start_flood
   cpx #182
   bne @between_dunes
   lda #$06
   sta PF1
   lda #$60
   sta PF0
   sta PF2
   ldy #2
:  dey
   bne :-
   lda #$06
   sta PF0
   sta PF2
   lda #$60
   sta PF1
   sta WSYNC
   inx
   cpx OFFSET
   beq @start_flood
   lda #$99
   sta PF0
   sta PF1
   sta PF2
   sta WSYNC
   inx
   cpx OFFSET
   beq @start_flood
   lda #0
   sta PF0
   sta PF1
   sta PF2
@below_dunes:
   sta WSYNC
   inx
   cpx OFFSET
   beq @start_flood
   bne @below_dunes

@start_flood:
   lda #$94 ; sea blue
   sta COLUBK
   lda #0
   sta PF0
   sta PF1
   sta PF2
   lda #192
   sec
   sbc OFFSET
   tax
@flood_loop:
   sta WSYNC
   dex
   bne @flood_loop

; 30 lines overscan
   lda #0 ; black
   sta COLUBK

   ldx #29
@oscan_loop:
   sta WSYNC
   dex
   bne @oscan_loop

@finish_oscan:
   inc OFFSET
   lda OFFSET
   cmp #192
   beq start_level3
   sta WSYNC
   jmp receding

; Level 3: The Caucus Race
;
; Visible scanline map (same art and positions as the receding reveal):
;   0-18    score (black)
;  19-27    sky
;  28-47    sun
;  48-77    sky
;  78-96    sea
;  97-98    wave foam
;  99-104   sea
; 105-106   shoreline
; 107-112   beach
; 113-114   upper dunes
; 115-181   beach: race track, 67 plain lines with all cycles free
; 182-183   lower dunes
; 184-191   beach
;
; Sprites:
;  81-112   Dodo (P0, double width), feet on the beach, head over the sea
; 117-180   Alice (P0); seagulls (P1, 117-171) and crabs (P1, 174-180)
; 182-191   Mouse (P1), tail tip over the lower dunes
;
; Every band below starts each line with WSYNC, so after a band is done
; the beam is partway through that band's last line, and the next band's
; first WSYNC ends it. In the sprite zones, the sprite is written first
; (cycles 0-15), so every playfield write after it is placed to still land
; in time; the cycle counts in the comments are after each instruction.

start_level3:
   ; The rest of the setup runs in the first frame's vertical blank
   ; (l3_start), so the transition frame keeps its exact length
   lda #L3_STARTING
   sta WON
   jmp level3

level3:
   sta WSYNC
level3_vsync:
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

; 37 scanlines of vertical blank, timed by RIOT so game logic can go here
   inc FRAME_CTR
   lda WON
   cmp #L3_STARTING
   bne :+
   jsr l3_start
:

   ; Dodo: flap the wings every 8 frames
   lda FRAME_CTR
   and #$08
   beq :+
   lda #DODO_HEIGHT
:  clc
   adc #<dodo_gfx
   sta DODO_PTR
   ; Dodo: turn around every 128 frames to watch the race; once Alice
   ; has won, face her
   lda WON
   beq @dodo_watching
   lda ALICE_X
   clc
   adc #4                        ; Alice's middle
   sec
   sbc #(DODO_X + 8)             ; the Dodo's middle
   cmp #80                       ; within half a screen to the right?
   lda #0
   bcc @dodo_turned              ; yes: face right (unreflected)
   lda #8
   bne @dodo_turned
@dodo_watching:
   lda FRAME_CTR
   and #$80
   lsr
   lsr
   lsr
   lsr
@dodo_turned:
   sta REFP0

   ; Mouse: wave the tail every 16 frames
   lda FRAME_CTR
   and #$10
   beq :+
   lda #MOUSE_HEIGHT
:  clc
   adc #<mouse_gfx
   sta MOUSE_PTR
   ; Mouse: pace back and forth, one pixel every other frame, and stand
   ; still once Alice has won
   lda WON
   bne @mouse_moved
   lda FRAME_CTR
   lsr
   bcs @mouse_moved
   lda MOUSE_DIR
   bne @mouse_left
   inc MOUSE_X
   lda MOUSE_X
   cmp #MOUSE_MAX_X
   bne @mouse_moved
   lda #8
   sta MOUSE_DIR
   bne @mouse_moved
@mouse_left:
   dec MOUSE_X
   lda MOUSE_X
   cmp #MOUSE_MIN_X
   bne @mouse_moved
   lda #0
   sta MOUSE_DIR
@mouse_moved:

   ; The race: frozen while Alice is down, then the level restarts;
   ; frozen for good once she has won (except to finish her jump)
   lda WON
   beq @racing
   jsr l3_won_update
   jmp @race_updated
@racing:
   lda DEAD
   beq @alive
   dec DEAD
   bne @race_updated
   lda #0                        ; dying costs Alice her whole score
   sta SCORE_1
   sta SCORE_100
   sta SCORE_10K
   jsr l3_reset
@alive:
   jsr l3_update
   PLAY_MUSIC                    ; 2 lines; only while racing
@race_updated:
   jsr l3_prepare

   ; Position the Dodo and the seagulls; everything else is placed
   ; mid-frame from the values l3_prepare worked out
   lda #$05 ; double width player 0 (Dodo)
   sta NUSIZ0
   lda #$04 ; two copies, 64 pixels apart (seagulls, then crabs)
   sta NUSIZ1
   lda #0
   sta REFP1
   lda #DODO_X
   ldy #0
   jsr vb_pos
   lda GULL_X
   ldy #1
   jsr vb_pos
   lda ALICE_X                   ; the thimble (ball) floats over Alice
   clc
   adc #2
   jsr wrap_x
   ldy #4
   jsr vb_pos
   sta WSYNC
   sta HMOVE

@vblank_wait:
   lda INTIM
   bne @vblank_wait
   sta HMCLR                     ; long after HMOVE, as required
   lda ALICE_FINE                ; for the HMOVE on line 116
   sta HMP0
   lda #0
   sta WSYNC
   sta VBLANK                    ; A = 0: start drawing

; 192 visible scanlines
   SCORE digits1_2, digits02_2   ; ends at start of line L3_SCORE_LINES

   ; sky
   lda #$9C ; sky blue
   sta COLUBK
   lda #$1C ; yellow
   sta COLUPF
   ldx #(27 - L3_SCORE_LINES)
@sky_above_sun:
   sta WSYNC
   dex
   bne @sky_above_sun

   ; sun
   ldx #5
@sun_top:
   sta WSYNC
   ISLAND_LINE 0,0,0, 0,0,$20
   dex
   bne @sun_top
   ldx #10
@sun_middle:
   sta WSYNC
   ISLAND_LINE 0,0,0, 0,0,$70
   dex
   bne @sun_middle
   ldx #5
@sun_bottom:
   sta WSYNC
   ISLAND_LINE 0,0,0, 0,0,$20
   dex
   bne @sun_bottom

   ; sky below the sun
   sta WSYNC
   lda #0
   sta PF2
   ldx #29
@below_sun:
   sta WSYNC
   dex
   bne @below_sun

   ; flat sea, above the Dodo (lines 78-80)
   sta WSYNC
   lda #$94 ; sea blue
   sta COLUBK
   ldx #2
@flat_sea:
   sta WSYNC
   dex
   bne @flat_sea
   lda #$9E ; foam blue, for the waves (playfield is empty until then)
   sta COLUPF
   ldy #(DODO_HEIGHT - 1)

   ; ---- Dodo zone: lines 81-112, Y = Dodo row ----

   ; flat sea (81-96)
   ldx #16
@dodo_sea:
   sta WSYNC
   DRAW_DODO                     ; 15
   dey
   dex
   bne @dodo_sea

   ; wave foam (97-98)
   sta WSYNC
   DRAW_DODO                     ; 15
   PF_LEFT $30,$0C,$30           ; 30
   DELAY 9                       ; 39
   PF_RIGHT $03,$C0,$03          ; 54
   dey
   sta WSYNC
   DRAW_DODO                     ; 15
   PF_LEFT $CC,$33,$CC           ; 30
   dey

   ; sea below the waves (99-104)
   sta WSYNC
   DRAW_DODO                     ; 15
   lda #0
   sta PF0                       ; 20
   sta PF1                       ; 23
   sta PF2                       ; 26
   dey
   ldx #5
@dodo_below_waves:
   sta WSYNC
   DRAW_DODO
   dey
   dex
   bne @dodo_below_waves
   lda #$18 ; light brown, for the shoreline
   sta COLUPF

   ; shoreline (105-106)
   sta WSYNC
   DRAW_DODO                     ; 15
   PF_LEFT $81,$81,$81           ; 30
   DELAY 9                       ; 39
   PF_RIGHT $18,$18,$18          ; 54
   dey
   sta WSYNC
   DRAW_DODO                     ; 15
   PF_LEFT $E7,$E7,$E7           ; 30
   DELAY 9                       ; 39
   PF_RIGHT $7E,$7E,$7E          ; 54
   ; clear PF0 and PF1 now that their right-half copies have been drawn,
   ; so the next line only has to clear PF2
   lda #0                        ; 56
   sta PF0                       ; 59 (right PF0 done at 55)
   DELAY 6                       ; 65
   sta PF1                       ; 68 (right PF1 done at 66)
   dey                           ; 70

   ; beach above the dunes (107-112)
   sta WSYNC
   DRAW_DODO                     ; 15
   lda #$18 ; light brown
   sta COLUBK                    ; 20
   lda #0
   sta PF2                       ; 25
   dey
   ldx #5
@dodo_beach:
   sta WSYNC
   DRAW_DODO
   dey
   dex
   bne @dodo_beach
   lda #$12 ; brown, for the dunes
   sta COLUPF

   ; ---- end of Dodo zone ----

   ; upper dunes (113-114)
   sta WSYNC
   lda #0
   sta GRP0                      ; 5
   sta PF0                       ; 8
   lda #$60
   sta PF1                       ; 13
   lda #$06
   sta PF2                       ; 18
   lda #0
   sta NUSIZ0                    ; 23 player 0 is Alice from here on
   lda ALICE_REFP
   sta REFP0                     ; 29
   DELAY 10                      ; 39
   PF_RIGHT $60,$06,$60          ; 54
   sta WSYNC
   lda #$99
   sta PF0
   sta PF1
   sta PF2

   ; ---- Race track (115-181) ----
   ;
   ; 115      position Alice (RESP0)
   ; 116      HMOVE
   ; 117-171  seagull band: Alice (P0) and seagulls (P1, two copies)
   ; 172      position the crabs (RESP1)
   ; 173      HMOVE
   ; 174-180  crab band: Alice (P0) and crabs (P1, two copies)
   ; 181      position the Mouse (RESP1), HMOVE on line 182
   ;
   ; The bands run a pipeline: each line writes the values worked out on
   ; the line before (X = GRP0, A = GRP1, L3_T0/L3_T1 = colors), all within
   ; horizontal blank, then reads the next line's values with (ptr),Y.
   ;
   ; The positioning lines spend exactly 12 cycles before "ldx coarse", so
   ; RESPx lands on cycle 17 + 5 * coarse, the same as vb_pos in vblank.

   sta WSYNC
   lda #0
   sta PF0                       ; 5
   sta PF1                       ; 8
   sta a:PF2                     ; 12
   ldx ALICE_COARSE              ; 15
@alice_pos:
   dex
   bne @alice_pos
.assert >@alice_pos = >*, error, "positioning loop must not cross a page"
   sta RESP0

   sta WSYNC
   sta HMOVE                     ; 3
   ldy #RACE_TOP_Y
   lda (ALICE_CPTR),y
   sta L3_T0
   lda (GULL_CPTR),y
   sta L3_T1
   lda (ALICE_PTR),y
   tax
   sta HMCLR                     ; at least 24 cycles after HMOVE
   lda CRAB_FINE
   sta HMP1
   lda L3_BALL_COLOR             ; thimble, or beach colored when hidden
   sta COLUPF
   lda (GULL_PTR),y

@gull_band:
   sta WSYNC
   stx GRP0                      ; 3
   sta GRP1                      ; 6
   lda L3_T0
   sta COLUP0                    ; 12
   lda L3_T1
   sta COLUP1                    ; 18
   lda thimble_enable,y
   sta ENABL                     ; 25
   dey
   lda (ALICE_CPTR),y
   sta L3_T0
   lda (GULL_CPTR),y
   sta L3_T1
   lda (ALICE_PTR),y
   tax
   lda (GULL_PTR),y
   cpy #GULL_BAND_END_Y
   bne @gull_band

   ; line 172: position the crabs
   sta WSYNC
   stx GRP0                      ; 3
   sta GRP1                      ; 6 (blank: the seagulls end above here)
   lda L3_T0
   sta COLUP0                    ; 12
   ldx CRAB_COARSE               ; 15
@crab_pos:
   dex
   bne @crab_pos
.assert >@crab_pos = >*, error, "positioning loop must not cross a page"
   sta RESP1

   ; line 173
   sta WSYNC
   sta HMOVE                     ; 3
   dey
   lda (ALICE_PTR),y
   sta GRP0
   lda (ALICE_CPTR),y
   sta COLUP0
   dey
   lda (ALICE_CPTR),y
   sta L3_T0
   lda MOUSE_FINE                ; HMP0 is still clear from line 116
   sta HMP1
   lda (CRAB_CPTR),y
   sta L3_T1
   lda (ALICE_PTR),y
   tax
   lda (CRAB_PTR),y

@crab_band:
   sta WSYNC
   stx GRP0                      ; 3
   sta GRP1                      ; 6
   lda L3_T0
   sta COLUP0                    ; 12
   lda L3_T1
   sta COLUP1                    ; 18
   lda #$12 ; brown, for the lower dunes (no playfield or ball here)
   sta COLUPF
   dey
   lda (ALICE_CPTR),y
   sta L3_T0
   lda (CRAB_CPTR),y
   sta L3_T1
   lda (ALICE_PTR),y
   tax
   lda (CRAB_PTR),y
   cpy #0
   bne @crab_band

   ; line 181: position the Mouse (GRP0/GRP1 are already blank)
   sta WSYNC
   lda #0
   sta NUSIZ1                    ; 5
   lda MOUSE_DIR
   sta a:REFP1                   ; 12
   ldx MOUSE_COARSE              ; 15
@mouse_pos:
   dex
   bne @mouse_pos
.assert >@mouse_pos = >*, error, "positioning loop must not cross a page"
   sta RESP1

   ; ---- Mouse zone: lines 182-191, Y = Mouse row ----

   ; lower dunes (182-183), behind the tip of the Mouse's tail
   sta WSYNC
   sta HMOVE                     ; 3
   lda #$60
   sta PF0                       ; 8
   lda #$06
   sta PF1                       ; 13
   lda #$60
   sta PF2                       ; 18
   lda mouse_colors + MOUSE_HEIGHT - 1
   sta COLUP1                    ; 25
   ldy #(MOUSE_HEIGHT - 1)
   lda (MOUSE_PTR),y
   sta GRP1                      ; 35
   DELAY 4                       ; 39
   PF_RIGHT $06,$60,$06          ; 54
   dey
   sta WSYNC
   DRAW_MOUSE                    ; 15
   PF_LEFT $99,$99,$99           ; 30
   dey

   ; beach below the dunes (184-191)
   sta WSYNC
   DRAW_MOUSE                    ; 15
   lda #0
   sta PF0                       ; 20
   sta PF1                       ; 23
   sta PF2                       ; 26
   dey
@mouse_zone:
   sta WSYNC
   DRAW_MOUSE
   dey
   bpl @mouse_zone

; 30 lines overscan, timed by RIOT
   sta WSYNC
   lda #2
   sta VBLANK
   lda #L3_OSCAN_TIM
   sta TIM64T
   lda #0
   sta GRP0
   sta GRP1
   sta COLUBK
   sta PF0
   sta PF1
   sta PF2

   ; Alice touching a seagull or a crab (player 0 / player 1) is fatal.
   ; The Dodo and the Mouse never share scanlines with player 1 / Alice.
   lda DEAD
   ora WON
   bne @collisions_done
   bit CXPPMM
   bpl @collisions_done
   lda #L3_DEATH_FRAMES
   sta DEAD
   lda #0
   sta AUDV0                     ; the music stops
   START_SFX l3_death_sfx
@collisions_done:
   ; Alice touching the thimble (player 0 / ball) takes it
   lda WON
   cmp #WON_THIMBLE
   bne @thimble_done
   bit CXP0FB
   bvc @thimble_done
   lda #WON_TAKEN
   sta WON
   lda #L3_EXIT_FRAMES
   sta L3_EXIT
   ADD_SCORE 100
   START_SFX l3_thimble_sfx
@thimble_done:
   sta CXCLR
   PLAY_SFX

   ; After the thimble, Alice has landed and the pause is over: next level
   lda WON
   cmp #WON_TAKEN
   bne @oscan_wait
   lda ALICE_JT
   ora L3_EXIT
   bne @oscan_wait
   lda #0
   sta ENABL
   sta AUDV0
   sta AUDV1
   sta CTRLPF
   sta REFP0
   sta REFP1
@exit_wait:
   lda INTIM
   bne @exit_wait
   jmp jump_b2_b3

@oscan_wait:
   lda INTIM
   bne @oscan_wait
   jmp level3

; Set up level 3 (first frame)
l3_start:
   lda #MOUSE_MIN_X
   sta MOUSE_X
   lda #0
   sta MOUSE_DIR
   sta GRP0
   sta GRP1
   lda #$05 ; double width player 0 (Dodo)
   sta NUSIZ0
   lda #0   ; normal width player 1 (Mouse)
   sta NUSIZ1
   lda #>dodo_gfx
   sta DODO_PTR+1
   lda #>mouse_gfx
   sta MOUSE_PTR+1
   lda #0
   sta WON
   sta RACE_CTR
   lda #$20 ; 4-pixel ball (the thimble), unreflected playfield
   sta CTRLPF
   lda #1
   sta RELEASED
   START_SFX l3_stop_sfx
   jsr l3_reset
   rts

; Start (or restart) the race
l3_reset:
   lda #ALICE_START_X
   sta ALICE_X
   lda #GULL_START_X
   sta GULL_X
   lda #CRAB_START_X
   sta CRAB_X
   lda #0
   sta ALICE_JT
   sta GULL_JT
   sta ALICE_REFP
   sta ALICE_MOVING
   sta DEAD
   sta CRABS_JUMPED              ; the streak starts over
   sta CRAB_LAST_D
   sta CRAB_LAST_D+1
   sta CXCLR
   INIT_MUSIC l3_music
   rts

; One frame of the race: input, movement and the seagulls' hops
l3_update:
   inc RACE_CTR
   ; Joystick: right / left sets the direction Alice runs and faces
   lda #0
   sta ALICE_MOVING
   lda SWCHA
   bmi @check_left               ; bit 7 clear = right
   lda #0
   sta ALICE_REFP
   lda #1
   sta ALICE_MOVING
   bne @joy_done
@check_left:
   asl                           ; bit 6 clear = left
   bmi @joy_done
   lda #8
   sta ALICE_REFP
   lda #$FF
   sta ALICE_MOVING
@joy_done:
   ; She runs on 3 of every 4 frames (0.75 px/frame), faster than the
   ; seagulls (0.5 px/frame), so the player has to keep adjusting
   lda RACE_CTR
   and #3
   beq @alice_moved
   lda ALICE_X
   clc
   adc ALICE_MOVING
   jsr wrap_x
   sta ALICE_X
@alice_moved:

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
   START_SFX l3_jump_sfx
   jmp @jump_done
@jump_tick:
   lda ALICE_JT
   beq @jump_done
   inc ALICE_JT
   lda ALICE_JT
   cmp #JUMP_LEN
   bne @jump_done
   lda #0
   sta ALICE_JT
@jump_done:

   ; Seagulls fly right on odd frames, crabs scuttle left on even frames
   lda RACE_CTR
   lsr
   bcc @crabs
   lda GULL_X
   clc
   adc #1
   jsr wrap_x
   sta GULL_X
   jmp @moved
@crabs:
   lda CRAB_X
   clc
   adc #$FF
   jsr wrap_x
   sta CRAB_X
@moved:

   ; Seagulls hop when a crab is just ahead of either of them. Both crabs
   ; and both seagulls are 64 pixels apart, so the distances to check are
   ; d, d + 64 and d + 96 (= d - 64), with d = crab - seagull (mod 160).
   lda GULL_JT
   beq @gull_check
   inc GULL_JT
   lda GULL_JT
   cmp #JUMP_LEN
   bne @gulls_done
   lda #0
   sta GULL_JT
   beq @gulls_done
@gull_check:
   lda CRAB_X
   sec
   sbc GULL_X
   bcs :+
   adc #160
:  jsr gull_try
   clc
   adc #64
   jsr wrap_x
   jsr gull_try
   clc
   adc #32
   jsr wrap_x
   jsr gull_try
@gulls_done:

   ; A crab has been jumped once it is fully behind Alice: its distance
   ; ahead of her, (crab - Alice) mod 160, drops from 153 or more to 152 or
   ; less. Crabs only get there by passing under her (on the ground she
   ; would have collided), and only when moving left relative to her.
   ldx #0
   lda CRAB_X
@crab_score:
   sec
   sbc ALICE_X
   bcs :+
   adc #160
:  ldy CRAB_LAST_D,x
   sta CRAB_LAST_D,x
   cpy #CRAB_CLEAR_D + 1
   bcc @next_crab
   cmp #CRAB_CLEAR_D + 1
   bcs @next_crab
   cmp #(CRAB_CLEAR_D - 12)      ; ignore jumps in distance from wrapping
   bcc @next_crab
   ADD_SCORE 50
   inc CRABS_JUMPED
   lda CRABS_JUMPED
   cmp #CRABS_TO_WIN
   bne @next_crab
   lda #WON_LANDING
   sta WON
   lda #0
   sta AUDV0                     ; the music stops
   START_SFX l3_win_sfx
@next_crab:
   inx
   cpx #2
   beq @scored
   lda CRAB_X                    ; second crab, 64 pixels to the right
   clc
   adc #64
   jsr wrap_x
   jmp @crab_score
@scored:
   rts

; After the win, the racers stay put. Alice finishes any jump, then the
; thimble appears and fire makes her jump for it; once she has it and has landed, a short
; pause counts down (the overscan code then moves on to the next level).
l3_won_update:
   lda #0
   sta ALICE_MOVING
   lda ALICE_JT
   beq @on_ground
   inc ALICE_JT
   lda ALICE_JT
   cmp #JUMP_LEN
   bne @done
   lda #0
   sta ALICE_JT
   rts
@on_ground:
   lda WON
   cmp #WON_TAKEN
   beq @taken
   lda #WON_THIMBLE              ; landed: the Dodo's thimble appears
   sta WON
   bit INPT4
   bpl @fire_down
   lda #1
   sta RELEASED
   rts
@fire_down:
   lda RELEASED
   beq @done
   lda #0
   sta RELEASED
   lda #1
   sta ALICE_JT
   START_SFX l3_jump_sfx
   rts
@taken:
   lda L3_EXIT
   beq @done
   dec L3_EXIT
@done:
   rts

; Start a seagull hop if A (distance to a crab) is in range; keeps A
gull_try:
   cmp #GULL_JUMP_MIN
   bcc @no
   cmp #GULL_JUMP_MAX
   bcs @no
   ldx #1
   stx GULL_JT
@no:
   rts

; Wrap A (x + small step) into 0-159
wrap_x:
   cmp #160
   bcc @ok
   cmp #$F0
   bcs @negative
   sec
   sbc #160
   rts
@negative:
   clc
   adc #160
@ok:
   rts

; Work out the race pointers and the mid-frame positions
l3_prepare:
   ; Alice's frame: jumping, running (alternating) or standing
   ldx #2
   lda ALICE_JT
   bne @alice_frame
   ldx #0
   lda ALICE_MOVING
   beq @alice_frame
   lda RACE_CTR
   and #$08
   beq @alice_frame
   ldx #1
@alice_frame:
   ldy ALICE_JT
   lda jump_arc,y
   clc
   adc #ALICE_REST_Y
   sta L3_T0                     ; Y of her bottom row
   lda alice_gfx_lo,x
   sec
   sbc L3_T0
   sta ALICE_PTR
   lda alice_gfx_hi,x
   sbc #0
   sta ALICE_PTR+1
   lda alice_col_lo,x
   sec
   sbc L3_T0
   sta ALICE_CPTR
   lda alice_col_hi,x
   sbc #0
   sta ALICE_CPTR+1
   ; While she's down, Alice blinks
   lda DEAD
   beq @alice_shown
   lda FRAME_CTR
   and #$04
   beq @alice_shown
   lda #<alice_blank
   sta ALICE_PTR
   lda #>alice_blank
   sta ALICE_PTR+1
@alice_shown:

   ; Seagulls: flap every 8 frames, hop along gull_arc
   lda RACE_CTR
   lsr
   lsr
   lsr
   and #1
   tax
   ldy GULL_JT
   lda gull_arc,y
   clc
   adc #GULL_REST_Y
   sta L3_T0
   lda gull_gfx_lo,x
   sec
   sbc L3_T0
   sta GULL_PTR
   lda gull_gfx_hi,x
   sbc #0
   sta GULL_PTR+1
   lda gull_col_lo,x
   sec
   sbc L3_T0
   sta GULL_CPTR
   lda gull_col_hi,x
   sbc #0
   sta GULL_CPTR+1

   ; Crabs: legs scuttle every 4 frames; table row = Y - 1
   lda RACE_CTR
   lsr
   lsr
   and #1
   tax
   lda crab_gfx_lo,x
   sec
   sbc #1
   sta CRAB_PTR
   lda crab_gfx_hi,x
   sbc #0
   sta CRAB_PTR+1
   lda #<(crab_col - 1)
   sta CRAB_CPTR
   lda #>(crab_col - 1)
   sta CRAB_CPTR+1

   ; The thimble shows only while it is waiting for Alice
   lda #BEACH_COLOR
   ldx WON
   cpx #WON_THIMBLE
   bne :+
   lda #THIMBLE_COLOR
:  sta L3_BALL_COLOR

   ; Mid-frame positions
   lda ALICE_X
   jsr calc_pos
   stx ALICE_COARSE
   sta ALICE_FINE
   lda CRAB_X
   jsr calc_pos
   stx CRAB_COARSE
   sta CRAB_FINE
   lda MOUSE_X
   jsr calc_pos
   stx MOUSE_COARSE
   sta MOUSE_FINE
   rts

; Split x (0-159) into a coarse delay count and fine motion, for a RESPx
; strobe on cycle 17 + 5 * coarse of a line (see vb_pos and the race
; kernel). Coarse 1 lands in horizontal blank (pixel 3); coarse n > 1 lands
; on pixel 15n - 12. HMOVE then moves up to 7 left or 7 right, and x 156-159
; wrap around from pixel 3.
; A = x -> X = coarse (1-11), A = HMxx value
calc_pos:
   cmp #156
   bcc @near
   sbc #141                      ; C = 1: (x - 160) + 19
   bcs @divide
@near:
   adc #19                       ; C = 0: x + 19
@divide:
   ldx #0
   sec
@loop:
   inx
   sbc #15
   bcs @loop
   dex                           ; X = floor((x + 19) / 15)
   eor #$FF                      ; A was remainder - 15
   sec
   sbc #7                        ; 7 - remainder
   asl
   asl
   asl
   asl
   rts

; Sound effects
l3_stop_sfx:
STOP_SFX

l3_jump_sfx:
.byte 14,4,9,5
.byte 13,4,9,3
.byte 12,4,9,4
END_SFX

l3_win_sfx:
.byte 19,4,8,8
.byte 15,4,8,8
.byte 12,4,8,8
.byte 9,4,8,24
END_SFX

l3_thimble_sfx:
.byte 12,4,8,4
.byte 9,4,8,4
.byte 6,4,8,4
.byte 9,4,8,4
.byte 6,4,8,12
END_SFX

l3_death_sfx:
.byte 20,12,10,8
.byte 24,12,10,8
.byte 28,12,10,8
.byte 31,12,10,16
END_SFX

; Here We Go Round the Mulberry Bush, in C
l3_music:
; Here we go round the mul-ber-ry bush,
C5 MB_Q
REST MB_GAP
C5 MB_E
REST MB_GAP
C5 MB_Q
REST MB_GAP
C5 (MB_E + MB_GAP)
E5 (MB_Q + MB_GAP)
G5 MB_E
REST MB_GAP
G5 (MB_Q + MB_GAP)
E5 (MB_E + MB_GAP)
C5 (MB_DQ + MB_GAP)
; the mul-ber-ry bush,
D5 MB_Q
REST MB_GAP
D5 (MB_E + MB_GAP)
B4 (MB_Q + MB_GAP)
G4 MB_E
REST MB_GAP
G4 (MB_DQ + MB_GAP)
; the mul-ber-ry bush.
C5 MB_Q
REST MB_GAP
C5 (MB_E + MB_GAP)
E5 (MB_Q + MB_GAP)
C5 MB_E
REST MB_GAP
C5 MB_DQ
REST MB_GAP
; Here we go round the mul-ber-ry bush,
C5 MB_Q
REST MB_GAP
C5 MB_E
REST MB_GAP
C5 MB_Q
REST MB_GAP
C5 (MB_E + MB_GAP)
E5 (MB_Q + MB_GAP)
G5 MB_E
REST MB_GAP
G5 (MB_Q + MB_GAP)
E5 (MB_E + MB_GAP)
C5 (MB_DQ + MB_GAP)
; so ear-ly in the mor-ning.
D5 MB_Q
REST MB_GAP
D5 (MB_E + MB_GAP)
G4 MB_Q
REST MB_GAP
G4 (MB_E + MB_GAP)
B4 (MB_Q + MB_GAP)
D5 (MB_E + MB_GAP)
C5 (MB_DQ + MB_GAP)
REST (MB_DQ + MB_GAP)
END_MUSIC l3_music

; Race graphics (generated; see the comments in each table)
alice_gfx_lo: .byte <alice_gfx_0, <alice_gfx_1, <alice_gfx_2
alice_gfx_hi: .byte >alice_gfx_0, >alice_gfx_1, >alice_gfx_2
alice_col_lo: .byte <alice_col_0, <alice_col_1, <alice_col_2
alice_col_hi: .byte >alice_col_0, >alice_col_1, >alice_col_2
gull_gfx_lo:  .byte <gull_gfx_0, <gull_gfx_1
gull_gfx_hi:  .byte >gull_gfx_0, >gull_gfx_1
gull_col_lo:  .byte <gull_col_0, <gull_col_1
gull_col_hi:  .byte >gull_col_0, >gull_col_1
crab_gfx_lo:  .byte <crab_gfx_0, <crab_gfx_1
crab_gfx_hi:  .byte >crab_gfx_0, >crab_gfx_1

; Alice (level 1 sprite: standing, running, jumping)
; each frame: zero row, 18 rows bottom first, zero row; zero padded
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00
alice_gfx_0:
.byte $00,$0C,$08,$08,$3F,$3F,$3F,$1E
.byte $1E,$1E,$0C,$0C,$0C,$0C,$14,$1C
.byte $1C,$1E,$0C,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00
alice_gfx_1:
.byte $00,$13,$12,$0C,$3F,$3F,$3F,$1E
.byte $1E,$1E,$0C,$0C,$0C,$0C,$14,$1C
.byte $1C,$1E,$0C,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00
alice_gfx_2:
.byte $00,$00,$10,$18,$3F,$3F,$3F,$1E
.byte $1E,$1E,$0C,$0C,$1C,$2C,$14,$1C
.byte $1C,$1E,$0C,$00
; alice_blank: the padding here and below the seagulls is
; 65 zero bytes, so pointing here hides Alice for the whole band
alice_blank:
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00

; Seagull (flying right, wings up / wings down)
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00
gull_gfx_0:
.byte $00,$00,$00,$0A,$0A,$1C,$3E,$3F
.byte $7F,$FF,$CF,$0B,$06,$0E,$0E,$1E
.byte $1E,$3C,$38,$70,$60,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00
gull_gfx_1:
.byte $00,$0A,$0A,$18,$1C,$3C,$3E,$3F
.byte $7F,$FF,$CF,$0B,$06,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00,$00,$00,$00,$00,$00,$00,$00
.byte $00

alice_col_0:
.byte $12,$12,$0E,$0E,$96,$96,$96,$96
.byte $96,$96,$0E,$0E,$0E,$0E,$1C,$1C
.byte $1C,$1C,$1C,$1C
alice_col_1:
.byte $12,$12,$0E,$0E,$96,$96,$96,$96
.byte $96,$96,$0E,$0E,$0E,$0E,$1C,$1C
.byte $1C,$1C,$1C,$1C
alice_col_2:
.byte $00,$00,$12,$0E,$96,$96,$96,$96
.byte $96,$96,$0E,$0E,$0E,$0E,$1C,$1C
.byte $1C,$1C,$1C,$1C
gull_col_0:
.byte $2A,$2A,$2A,$2A,$2A,$0C,$0E,$0E
.byte $0E,$0E,$0E,$1C,$0E,$08,$08,$08
.byte $08,$08,$08,$08,$08,$08
gull_col_1:
.byte $2A,$2A,$2A,$08,$08,$08,$08,$08
.byte $0E,$0E,$0E,$1C,$0E,$08,$08,$08
.byte $08,$08,$08,$08,$08,$08

; Crab (two leg frames); indexed directly by Y - 1, Y = 7..0
.byte $00
crab_gfx_0:
.byte $00,$A5,$7E,$FF,$7E,$C3,$81,$00
.byte $00
crab_gfx_1:
.byte $00,$5A,$7E,$FF,$7E,$C3,$81,$00
.byte $44
crab_col:
.byte $44,$44,$44,$44,$44,$44,$44,$44

; Jump arc: height in scanlines for each frame of a jump (32 frames)
jump_arc:
.byte $00,$03,$05,$07,$0A,$0C,$0D,$0F
.byte $10,$12,$13,$14,$15,$15,$16,$16
.byte $16,$16,$16,$15,$15,$14,$13,$12
.byte $10,$0F,$0D,$0C,$0A,$07,$05,$03
gull_arc:
.byte $00,$02,$04,$06,$08,$09,$0B,$0C
.byte $0E,$0F,$0F,$10,$11,$11,$12,$12
.byte $12,$12,$12,$11,$11,$10,$0F,$0F
.byte $0E,$0C,$0B,$09,$08,$06,$04,$02


; More graphics

.res $5F00 - *, $FF              ; keep vb_pos and the sprite tables
                                 ; on one page so their timing is exact

; Position player Y (0 or 1) at x = A during vertical blank, with the
; same timing as the mid-frame positioning lines. Takes one scanline;
; HMOVE must be strobed afterwards.
vb_pos:
   jsr calc_pos
   sta HMP0,y
   sta WSYNC
   DELAY 13
@loop:
   dex
   bne @loop
.assert >@loop = >*, error, "vb_pos loop must not cross a page"
   sta RESP0,y                   ; absolute,Y: RESPx on cycle 17 + 5 * X
   rts

; Ball enable (ENABL) for each Y of the seagull band: the thimble
thimble_enable:
.repeat RACE_TOP_Y + 1, i
.if i >= THIMBLE_BOTTOM_Y && i <= THIMBLE_TOP_Y
.byte 2
.else
.byte 0
.endif
.endrepeat


; Dodo, facing right (32 rows)
; Dodo graphics
; stored bottom row first (indexed by a down-counting Y)
dodo_gfx:
; wings down
.byte %00110110
.byte %00010100
.byte %00010100
.byte %00010100
.byte %00010100
.byte %00111100
.byte %01111110
.byte %11111111
.byte %11111111
.byte %11101111
.byte %11011111
.byte %11011111
.byte %10111111
.byte %10111111
.byte %11111111
.byte %11111111
.byte %01111110
.byte %01111100
.byte %00111100
.byte %00011100
.byte %00001100
.byte %00000100
.byte %00000100
.byte %00000101
.byte %00000111
.byte %00001111
.byte %00001111
.byte %00001011
.byte %00001011
.byte %00001111
.byte %00001111
.byte %00000110
; wings up
.byte %00110110
.byte %00010100
.byte %00010100
.byte %00010100
.byte %00010100
.byte %00111100
.byte %01111110
.byte %11111111
.byte %11111111
.byte %11111111
.byte %11111111
.byte %11111111
.byte %11111111
.byte %11111111
.byte %11111111
.byte %11111111
.byte %01111110
.byte %01111100
.byte %00111100
.byte %01101100
.byte %11001100
.byte %11000100
.byte %10000100
.byte %00000101
.byte %00000111
.byte %00001111
.byte %00001111
.byte %00001011
.byte %00001011
.byte %00001111
.byte %00001111
.byte %00000110

dodo_colors:
.byte $2A
.byte $2A
.byte $2A
.byte $2A
.byte $2A
.byte $06
.byte $06
.byte $06
.byte $06
.byte $06
.byte $06
.byte $06
.byte $06
.byte $06
.byte $08
.byte $08
.byte $08
.byte $08
.byte $08
.byte $0A
.byte $0A
.byte $0A
.byte $0A
.byte $1A
.byte $1A
.byte $1A
.byte $9A
.byte $9A
.byte $9A
.byte $9A
.byte $0C
.byte $0C

; Mouse, facing right (10 rows)
; Mouse graphics
; stored bottom row first (indexed by a down-counting Y)
mouse_gfx:
; tail up
.byte %00100100
.byte %00111110
.byte %00111111
.byte %01011111
.byte %10001101
.byte %10000111
.byte %01000010
.byte %00100000
.byte %01000000
.byte %10000000
; tail down
.byte %00010010
.byte %00111110
.byte %00111111
.byte %01011111
.byte %00101101
.byte %00100111
.byte %01000010
.byte %10000000
.byte %01000000
.byte %00100000

mouse_colors:
.byte $04
.byte $06
.byte $06
.byte $06
.byte $06
.byte $08
.byte $08
.byte $06
.byte $06
.byte $06


.assert >dodo_gfx = >(mouse_colors + MOUSE_HEIGHT - 1), error, "level 3 sprites must not cross a page"

.org $5FFA
.segment "VECTORS2"
.word Reset2          ; NMI
.word Reset2          ; RESET
.word Reset2          ; IRQ
