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
DODO_X         = 66     ; 16 pixels wide (double width); pos_object puts
                        ; x at about pixel x+6, so this centers him
MOUSE_HEIGHT   = 10
MOUSE_MIN_X    = 16
MOUSE_MAX_X    = 136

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
; 115-181   free for Alice and the other racers
; 182-191   Mouse (P1), tail tip over the lower dunes
;
; Every band below starts each line with WSYNC, so after a band is done
; the beam is partway through that band's last line, and the next band's
; first WSYNC ends it. In the sprite zones, the sprite is written first
; (cycles 0-15), so every playfield write after it is placed to still land
; in time; the cycle counts in the comments are after each instruction.

start_level3:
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

level3:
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

; 37 scanlines of vertical blank, timed by RIOT so game logic can go here
   inc FRAME_CTR

   ; Dodo: flap the wings every 8 frames
   lda FRAME_CTR
   and #$08
   beq :+
   lda #DODO_HEIGHT
:  clc
   adc #<dodo_gfx
   sta DODO_PTR
   ; Dodo: turn around every 128 frames to watch the race
   lda FRAME_CTR
   and #$80
   lsr
   lsr
   lsr
   lsr
   sta REFP0

   ; Mouse: wave the tail every 16 frames
   lda FRAME_CTR
   and #$10
   beq :+
   lda #MOUSE_HEIGHT
:  clc
   adc #<mouse_gfx
   sta MOUSE_PTR
   ; Mouse: pace back and forth, one pixel every other frame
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
   lda MOUSE_DIR
   sta REFP1

   ; Position the Dodo and the Mouse
   lda #DODO_X
   ldx #0
   jsr pos_object
   lda MOUSE_X
   ldx #1
   jsr pos_object
   sta WSYNC
   sta HMOVE

   ; TODO: level 3 game logic (input, Alice and the racers, etc.)

@vblank_wait:
   lda INTIM
   bne @vblank_wait
   sta HMCLR                     ; long after HMOVE, as required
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
   DELAY 21                      ; 39
   PF_RIGHT $60,$06,$60          ; 54
   sta WSYNC
   lda #$99
   sta PF0
   sta PF1
   sta PF2

   ; race track between the dunes (115-181)
   sta WSYNC
   lda #0
   sta PF0
   sta PF1
   sta PF2
   ldx #66
@race_track:
   sta WSYNC
   ; TODO: draw Alice and the other racers here
   dex
   bne @race_track

   ldy #(MOUSE_HEIGHT - 1)

   ; ---- Mouse zone: lines 182-191, Y = Mouse row ----

   ; lower dunes (182-183), behind the tip of the Mouse's tail
   sta WSYNC
   DRAW_MOUSE                    ; 15
   PF_LEFT $60,$06,$60           ; 30
   DELAY 9                       ; 39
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

   ; TODO: level 3 collision checks, sound, etc.

@oscan_wait:
   lda INTIM
   bne @oscan_wait
   jmp level3

; More graphics

.res $5F00 - *, $FF              ; keep pos_object and the sprite tables
                                 ; on one page so their timing is exact

; Set the horizontal position of an object with RESxx and its fine motion
; with HMxx. Takes one scanline; HMOVE must be strobed afterwards.
; A = x position (0-159), X = object (0 = P0, 1 = P1, 2 = M0, 3 = M1, 4 = BL)
pos_object:
   sta WSYNC
   sec
@divide_by_15:
   sbc #15
   bcs @divide_by_15
.assert >@divide_by_15 = >*, error, "pos_object loop must not cross a page (5 cycles per 15 pixels)"
   eor #7
   asl
   asl
   asl
   asl
   sta a:HMP0,x                  ; absolute,X for the extra cycle
   sta RESP0,x
   rts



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
