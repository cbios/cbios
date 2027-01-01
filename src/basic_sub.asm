; The BASIC statements in the sub-ROM of MSX2 and up: COLOR, SCREEN, WIDTH, VDP, BASE, VPOKE, SET, GET DATE, GET TIME,
; PUT SPRITE, PUT KANJI and COPY, and the function VPEEK
;
; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
;
; CLEAN-ROOM: own code. What the statements accept and change, and how they are entered, was measured on three machines
; (evidence/scrstmt2_probe.out, evidence/vdpstmt2_probe.out, evidence/setstmt2_probe.out,
; evidence/sprstmt2_probe.out, evidence/copystmt2_probe.out, evidence/copydisk2_probe.out, evidence/subentry_probe.out); the entries' addresses and the work area are published.
;
; Included by sub.asm. The BASIC in the main ROM enters a statement with EXTROM:
;   in   HL = the text, on the first character behind the statement's word; A and F as CHRGTR left them: A = that character,
;        Z = the statement ends there
;   out  HL = the text behind what was used. BASIC refuses anything but the statement's end there.
; PUT SPRITE gets HL on the word SPRITE. The functions VDP() and BASE() get HL on the function's own word, and leave the value in DAC and VALTYP.
; Arguments are worked out by the main ROM's BASIC, at MS-BASIC's own addresses, so this ROM fits any BASIC that has them.
; A refusal is raised there as well and does not come back.

BAS_CHRGTR:     equ     $0010           ; HL to the next character: A, and Z at the statement's end. Not $4666, which takes HL out of the text at a number
BAS_ERROR:      equ     $406F           ; raises error E
BAS_INTEGER:    equ     $520F           ; the expression at HL: DE = -32768 to 32767; A and F as CHRGTR's behind it
BAS_GETBYT:     equ     $521C           ; the expression at HL: A = E = a byte; F as CHRGTR's behind it
BAS_ADDRESS:    equ     $542F           ; the expression at HL: DE = -32768 to 65535
BAS_DAC_ADDR:   equ     $5439           ; the value in DAC, of type VALTYP: HL = -32768 to 65535

BAS_COORD:      equ     $579C           ; "[STEP](x,y)" at HL, or the last point at a "-": GXPOS and GYPOS; HL behind it
BAS_COORD_TO:   equ     $57AB           ; the same without the last point: "[STEP](x,y)"
BAS_FRMEVL:     equ     $4C64           ; the expression at HL: DAC and VALTYP
BAS_FRESTR:     equ     $67D0           ; the string in DAC, or a Type mismatch: HL = its length and address; a temporary one is free
BAS_PTRGET:     equ     $5EA4           ; the variable at HL: DE = its value's address, and VALTYP. With SUBFLG = 1 the array of
                                        ; that name: BC = its number of dimensions, a word for each and the values follow,
                                        ; DE = how many bytes there are from BC on
BAS_STRINI:     equ     $6627           ; room for a string of A bytes: its length and address in DSCTMP

BAS_PSET:       equ     $C2             ; tokens; PRESET is the next one
BAS_TO:         equ     $D9
BAS_MINUS:      equ     $F2
BAS_AND:        equ     $F6             ; OR and XOR are the next ones
BAS_FUNCTION:   equ     $FF             ; in front of a function's token
BAS_TAN:        equ     $8D
BAS_EQUAL:      equ     $EF
BAS_OR:         equ     $F7
BAS_BEEP:       equ     $C0
BAS_SCREEN:     equ     $C5
BAS_SPRITE:     equ     $C7
BAS_TIME:       equ     $CB
BAS_NEW:        equ     $94
BAS_RESTORE:    equ     $8C

; Calls IX in the main ROM with the main ROM in page 0 too, through the work area's clprim (slot.asm).
; Registers: AF' ; the rest is the routine's
bas_next:
                ld      ix,BAS_CHRGTR
                jr      bas_main
bas_integer:
                ld      ix,BAS_INTEGER
                jr      bas_main
bas_byte:
                ld      ix,BAS_GETBYT
bas_main:
                ex      af,af'
        IF TURBO_R = NO
                ld      a,(EXBRSA)
                and     3
                jr      z,bas_main_slot0
        ENDIF
                in      a,(PSL_STAT)
                push    af                      ; clprim puts this back
                and     $FC                     ; page 0: slot 0
                jp      clprim
        IF TURBO_R = NO
bas_main_slot0:                                 ; this ROM is in slot 0 itself: its subslot has to change
                push    iy                      ; the routine can be in page 1, which is the main ROM's already
                push    ix
                pop     iy
                ld      ix,MAIN_JP_IY
                exx
                di
                ld      a,(EXPTBL)
                ld      d,a
                ld      h,0
                call    calslt_slot
                pop     iy
                ei
                ret
        ENDIF

bas_comma:                                      ; a comma has to be at HL
                ld      a,(hl)
                cp      ','
                ret     z
bas_syntax:
                ld      e,2
                db      $01                     ; LD BC,nn: skips the next LD E
bas_illegal:
                ld      e,5
                db      $01
bas_missing:
                ld      e,24
bas_error:
                push    de
                ld      a,(EXPTBL)
                ld      h,$40
                call    enaslt                  ; BASIC in page 1, where X-BASIC can be
                pop     de
                ld      ix,BAS_ERROR
                jr      bas_main

; "(number)": DE = the number, HL behind it, A and F as CHRGTR's. bas_index_word: HL is on the word in front of it.
; The number has to be good before the ")" is looked for, so most check it between bas_index_open and bas_index_close.
bas_index_word:
                call    bas_next
                call    bas_index_open
bas_index_close:                                ; DE is kept
                ld      a,(hl)
                cp      ')'
                jr      nz,bas_syntax
                push    de
                call    bas_next
                pop     de
                ret
bas_index_open:
                cp      '('
                jr      nz,bas_syntax
                call    bas_next
                jr      bas_integer

; "=" at HL, and something behind it: HL there
bas_equals:
                ld      a,(hl)
                cp      BAS_EQUAL
                jr      nz,bas_syntax
                call    bas_next
                ret     nz
                jr      bas_missing

;-------------------------------------
; $0155 COLOR
; COLOR [text][,[background][,border]]: the colours change together, when all are good; without a comma or the end behind
; one, nothing changes. COLOR SPRITE is below. COLOR alone, COLOR=NEW: the standard palette. COLOR=RESTORE: the palette from its copy in VRAM.
; COLOR=(colour[,[red][,[green][,blue]]]): what is left out stays.
bas_color:
                jp      z,bas_color_new
                cp      BAS_SPRITE
                jp      z,bas_color_sprite
                cp      BAS_EQUAL
                jp      z,bas_palette
                ld      de,(FORCLR)
                push    de                      ; [the background, the text colour]
                cp      ','
                jr      z,bas_color_back
                call    bas_colour
                pop     bc
                ld      c,e
                push    bc
                jr      z,bas_color_set
                call    bas_comma
bas_color_back:
                call    bas_next
                jr      z,bas_missing
                cp      ','
                jr      z,bas_color_border
                call    bas_colour
                pop     bc
                ld      b,e
                push    bc
                jr      z,bas_color_set
                call    bas_comma
bas_color_border:
                call    bas_next
                jr      z,bas_missing
                call    bas_border
                ld      a,e
                ld      (BDRCLR),a
bas_color_set:
                pop     de
                ld      (FORCLR),de
                ld      a,e
                ld      (ATRBYT),a
                push    hl
                call    chgclr
                pop     hl
                ret

; A colour: E, and F as it came from bas_byte. SCREEN 8 takes 0-255. SCREEN 6 takes 0-31 and has four colours; two dots
; next to each other have a colour each, so the number is there twice. The others take 0-15, SCREEN 10 too.
bas_colour:
                call    bas_byte
bas_colour_value:
                push    af
                ld      a,(SCRMOD)
                cp      8
                jr      z,bas_colour_sc8
                cp      6
                ld      a,e
                jr      z,bas_colour_sc6
bas_colour_16:
                cp      16
                jp      nc,bas_illegal
bas_colour_good:
                pop     af
                ret
bas_colour_sc8:
        IF VDP = V9958
                call    yae_check
                ld      a,e
                jr      z,bas_colour_16         ; SCREEN 10
        ENDIF
                jr      bas_colour_good
bas_colour_sc6:
                cp      32
                jp      nc,bas_illegal
                and     3
                ld      e,a
                add     a,a
                add     a,a
                add     a,e
                ld      e,a
                jr      bas_colour_good

; The border: as a colour, but in SCREEN 6 16-31 are the two dots' own colours.
bas_border:
                call    bas_byte
                sub     16
                cp      16
                jr      nc,bas_colour_value
                ld      d,a
                ld      a,(SCRMOD)
                cp      6
                jr      nz,bas_colour_value
                ld      e,d
                ret

bas_palette:
        IF VDP = V9958
                call    kanji_on
                jp      nz,bas_illegal
        ENDIF
                call    bas_next
                cp      '('
                jr      z,bas_palette_one
                cp      BAS_NEW
                jr      z,bas_palette_new
                cp      BAS_RESTORE
                jp      nz,bas_syntax
                call    bas_next
                jp      rstplt
bas_palette_new:
                call    bas_next
bas_color_new:
        IF VDP = V9958
                call    kanji_on
                jp      nz,bas_illegal
        ENDIF
                jp      iniplt
bas_palette_one:
                call    bas_next
                call    bas_byte
                cp      16
                jp      nc,bas_illegal
                push    af                      ; [the colour]
                call    getplt                  ; B = red and blue, C = green, as they are
                push    bc
                call    bas_comma
                call    bas_next
                cp      ','
                jr      z,bas_palette_green
                call    bas_rgb
                rlca
                rlca
                rlca
                rlca
                pop     bc
                xor     b
                and     $F0
                xor     b
                ld      b,a
                push    bc
                ld      a,(hl)
                cp      ')'
                jr      z,bas_palette_set
                call    bas_comma
bas_palette_green:
                call    bas_next
                cp      ','
                jr      z,bas_palette_blue
                call    bas_rgb
                pop     bc
                ld      c,e
                push    bc
                ld      a,(hl)
                cp      ')'
                jr      z,bas_palette_set
                call    bas_comma
bas_palette_blue:
                call    bas_next
                call    bas_rgb
                pop     bc
                xor     b
                and     $0F
                xor     b
                ld      b,a
                push    bc
                ld      a,(hl)
                cp      ')'
                jp      nz,bas_syntax
bas_palette_set:
                call    bas_next
                pop     bc
                pop     de                      ; D = the colour
                ld      e,c
                call    wait_retrace            ; the colour changes between two pictures: before the interrupt,
                ld      a,d                     ; which can take long with music
                out     (VDP_ADDR),a
                ld      a,$80 + 16
                out     (VDP_ADDR),a
                ld      a,b
                out     (VDP_PALT),a
                ld      a,e
                out     (VDP_PALT),a
                ld      a,b
                jp      setplt                  ; and its copy in VRAM
bas_rgb:                                        ; A = E = 0-7
                call    bas_byte
                cp      8
                ret     c
bas_illegal_far:
                jp      bas_illegal

;-------------------------------------
; COLOR SPRITE(plane)=colour, for the 16 lines of the sprite; COLOR SPRITE$(plane)=text: a byte for each line, as far as
; the text goes. SCREEN 4 and up.
bas_color_sprite:
                ld      a,(SCRMOD)
                cp      4
                jp      c,bas_illegal
                call    bas_next
                cp      '$'
                jr      z,bas_color_sprites
                call    bas_plane_index
                push    de                      ; [the plane]
                call    bas_equals
                ld      b,0                     ; nothing stays
                call    bas_sprite_colour
                pop     de
                ret
bas_color_sprites:
                call    bas_next
                call    bas_plane_index
                push    de                      ; [the plane]
                call    bas_equals
                call    bas_string              ; DE = its bytes, B = how many
                ex      (sp),hl                 ; [the text]
                push    de
                ex      de,hl
                call    bas_plane_colours
                call    nsetwr
                pop     de
                pop     hl
                ld      a,b
                cp      17
                jr      c,bas_color_sprites_in
                ld      b,16
bas_color_sprites_in:
                inc     b
                jr      bas_color_sprites_next
bas_color_sprites_lp:
                ld      a,(de)
                inc     de
                out     (VDP_DATA),a
bas_color_sprites_next:
                djnz    bas_color_sprites_lp
                ret

; "(plane)" at HL: E = 0-31, HL behind it
bas_plane_index:
                call    bas_index_open
                ld      a,d
                or      a
                jr      nz,bas_plane_illegal
                call    bas_plane_check
                jp      bas_index_close
bas_plane_check:
                ld      a,e
                cp      32
                ret     c
bas_plane_illegal:
                jp      bas_illegal

; The colour at HL, 0-127, to the lines of a sprite: B = the bits that stay; on the stack under the return address, the
; plane. F as CHRGTR's behind the colour, HL there.
bas_sprite_colour:
                push    bc
                call    bas_byte
                ld      a,e
                pop     bc
                cp      128
                jr      nc,bas_plane_illegal
                ld      c,a
                pop     af                      ; the return address
                pop     de
                push    de
                push    af
                call    bas_sprite_lines
                dec     hl
                jp      bas_next

; The 16 colour bytes of the sprite on plane E: each AND B OR C
; Changes: AF, BC, LINWRK
bas_sprite_lines:
                push    hl
                push    de
                call    bas_plane_colours
                push    bc
                ld      de,LINWRK
                ld      bc,16
                call    ldirmv_new              ; keeps HL
                pop     bc
                push    hl
                ld      hl,LINWRK
                ld      e,16
bas_sprite_line:
                ld      a,(hl)
                and     b
                or      c
                ld      (hl),a
                inc     hl
                dec     e
                jr      nz,bas_sprite_line
                pop     hl
                ld      de,LINWRK
                ld      bc,16
                call    ldirvm_new
                pop     de
                pop     hl
                ret

; HL = the place of the 16 colour bytes of the sprite on plane E: 512 in front of the attributes
; Changes: AF, DE
bas_plane_colours:
                ld      a,e
                add     a,a
                add     a,a                     ; 4 planes on, 16 bytes
                call    calatr
                dec     h
                dec     h
                ret

;-------------------------------------
; $0151 PUTSPRT
; PUT SPRITE plane[,[place][,[colour][,pattern]]], in SCREEN 4 and up; HL is on the word SPRITE. The colours are changed
; as soon as the place or the colour is known; the pattern and the place come last, so an error before them leaves both.
; A place left of the screen is 32 to the right, with bit 7 of the 16 colours; another place clears that bit.
; Evidence: probes/basic/answers/spritegroup.msx2.out.
bas_put_sprite:
                call    bas_next
                jp      z,bas_missing
                call    bas_byte
                call    bas_plane_check
                push    de                      ; [D = a place is given, 0: no; E = the plane]
                call    bas_comma
                call    bas_next
                cp      ','
                jr      z,bas_put_colour
                ld      ix,BAS_COORD
                call    bas_main
                pop     de
                ld      a,(GXPOS + 1)
                and     $80
                ld      c,a
                ld      b,$7F
                call    bas_sprite_lines
                ld      d,1
                push    de
                dec     hl
                call    bas_next
                jr      z,bas_put_place
                call    bas_comma
bas_put_colour:
                call    bas_next
                jp      z,bas_missing
                cp      ','
                jr      z,bas_put_pattern
                ld      b,$80                   ; the left place stays
                call    bas_sprite_colour
                jr      z,bas_put_place
                call    bas_comma
bas_put_pattern:
                call    bas_next
                jp      z,bas_missing
                call    bas_byte
                call    gspsiz
                ld      a,e
                jr      nc,bas_put_pattern_set
                cp      64
                jp      nc,bas_plane_illegal
                add     a,a                     ; 16x16: four patterns each
                add     a,a
bas_put_pattern_set:
                pop     de
                push    de
                push    hl
                ld      c,a
                ld      a,e
                push    de
                call    calatr
                pop     de
                dec     d                       ; without a place the pattern goes where the y belongs, as on real machines
                jr      nz,bas_put_pattern_at
                inc     hl
                inc     hl
bas_put_pattern_at:
                ld      a,c
                call    nwrvrm
                pop     hl
bas_put_place:
                pop     de
                push    hl
                ld      a,e
                push    de
                call    calatr
                pop     de
                dec     d
                jr      nz,bas_put_group
                ld      a,(GYPOS)
                call    nwrvrm
                inc     hl
                ld      a,(GXPOS + 1)
                rlca
                ld      a,(GXPOS)
                jr      nc,bas_put_x
                add     a,32
bas_put_x:
                call    nwrvrm
                dec     hl
; The planes behind this one that are combined with it go to the same place: each next plane with bit 6 in one of its 16
; colours, up to the first without. HL = the attributes of the sprite on plane E; on the stack, the text pointer.
bas_put_group:
                call    nrdvrm
                ld      b,a
                inc     hl
                call    nrdvrm
                ld      c,a
                push    bc                      ; [y, x]
bas_put_group_next:
                inc     e
                bit     5,e
                jr      nz,bas_put_group_end
                push    de
                call    bas_plane_colours
                ld      de,LINWRK
                ld      bc,16
                call    ldirmv_new
                ld      hl,LINWRK
                ld      b,16
                xor     a
bas_put_group_or:
                or      (hl)
                inc     hl
                djnz    bas_put_group_or
                pop     de
                and     $40
                jr      z,bas_put_group_end
                pop     bc
                push    bc
                push    de
                ld      a,e
                call    calatr
                pop     de
                ld      a,b
                call    nwrvrm
                inc     hl
                ld      a,c
                call    nwrvrm
                jr      bas_put_group_next
bas_put_group_end:
                pop     bc
                pop     hl
                ret

;-------------------------------------
; $0159 SCREEN
; SCREEN [mode][,[sprite size][,[key click][,[tape speed][,[printer][,interlace]]]]]: each is done before the next is read.
; The V9958 adds the modes 10, 11 and 12: SCREEN 8 with YJK colours, see bas_screen_yjk.
bas_screen:
                jp      z,bas_missing
                cp      ','
                jp      z,bas_screen_sprite
                call    bas_byte
                cp      9
        IF VDP = V9958
                jp      z,bas_illegal_far
                cp      13
                jp      nc,bas_illegal_far
                push    hl
                cp      10
                jp      nc,bas_screen_yjk
        ELSE
                jp      nc,bas_illegal_far
                push    hl
        ENDIF
                call    chgmdp
bas_screen_width:
                ei
                ld      a,(LINLEN)
                ld      b,a
                call    set_clmlst
                pop     hl
                call    bas_more_or_end
bas_screen_sprite:
                call    bas_argument
                jr      z,bas_screen_click
                cp      4
                jp      nc,bas_illegal_far
                ld      bc,(RG1SAV - 1)
                xor     b
                and     3
                xor     b
                ld      (RG1SAV),a
                push    hl
                call    clrspr                  ; writes the register as well
                pop     hl
                call    bas_more_or_end
bas_screen_click:
                call    bas_argument
                jr      z,bas_screen_tape
                ld      (CLIKSW),a
                call    bas_more_or_end
bas_screen_tape:
                call    bas_argument
                jr      z,bas_screen_printer
                dec     a
                cp      2
                jp      nc,bas_illegal_far
                push    hl
                ld      hl,CS120
                or      a
                jr      z,bas_screen_speed
                ld      hl,CS240
bas_screen_speed:
                ld      de,LOW_
                ld      bc,5
                ldir
                pop     hl
                call    bas_more_or_end
bas_screen_printer:
                call    bas_argument
                jr      z,bas_screen_interlace
                ld      (NTMSXP),a
                call    bas_more_or_end
bas_screen_interlace:
                call    bas_argument
                jp      z,bas_syntax
                cp      4
                jp      nc,bas_illegal_far
                ld      b,0
                rrca
                jr      nc,bas_screen_pages
                set     3,b                     ; interlace
bas_screen_pages:
                rrca
                jr      nc,bas_screen_r9
                set     2,b                     ; the even and odd page in turn
bas_screen_r9:
                ld      a,(RG8SAV + 9 - 8)
                and     $F3
                or      b
                ld      b,a
                ld      c,9
                jp      wrtvdp

        IF VDP = V9958
; SCREEN 10, 11 and 12 are SCREEN 8 with YJK on, and in 10 and 11 YAE: then a byte with bit 3 set is a palette colour. Bit 5 of
; MODE is 0 in SCREEN 10, where BASIC draws in the palette's colours, and 1 in SCREEN 11; SCREEN 12 leaves it.
; From one of the three to another only this changes, and the picture stays. SCREEN 12's bytes with bit 3 set would become palette
; colours, so that bit is cleared in the page that is drawn in.
bas_screen_yjk:
                push    af
                ld      a,(SCRMOD)
                cp      8
                jr      nz,bas_screen_new
                ld      a,(RG25SAV)
                and     $18
                jr      z,bas_screen_new
                cp      $08
                jr      nz,bas_screen_r25       ; from 10 or 11
                pop     af
                push    af
                cp      12
                jr      z,bas_screen_r25
                ld      a,$F7
                ld      (ATRBYT),a
                ld      hl,255
                ld      (GXPOS),hl
                ld      l,211
                ld      (GYPOS),hl
                ld      a,1                     ; AND
                ld      (LOGOPR),a
                ld      bc,0
                ld      d,b
                ld      e,b
                call    nvbxfl
                jr      bas_screen_r25          ; LOGOPR stays: the next DRAW uses it, as on the originals
bas_screen_new:
                ld      a,(RG25SAV)             ; CHGMDP clears it: SET SCROLL's mask and two pages come back below
                push    af
                ld      a,8
                call    chgmdp
                pop     af
                ld      (RG25SAV),a
bas_screen_r25:
                pop     af
                ld      hl,MODE
                cp      11
                ld      a,$08                   ; YJK
                jr      z,bas_screen_11
                jr      nc,bas_screen_12
                res     5,(hl)
                db      $11                     ; LD DE,nn: skips the SET
bas_screen_11:
                set     5,(hl)
                ld      a,$18                   ; YAE and YJK
bas_screen_12:
                ld      b,a
                ld      a,(RG25SAV)
                and     $E7
                or      b
                ld      b,a
                ld      c,25
                call    wrtvdp
                jp      bas_screen_width
        ENDIF

; Behind an argument: back to BASIC unless there is a comma. Some statements look at their own end: the error is then in the
; statement and not behind it, and RESUME runs all of it again.
bas_more_or_end:
                call    bas_comma_end
bas_more:
                ld      a,(hl)
                cp      ','
                ret     z
                pop     de
                ret

; Behind the comma at HL: Z = another comma, the argument is left out. Else A = the argument, NZ.
bas_argument:
                call    bas_next
                jp      z,bas_missing
                cp      ','
                ret     z
                call    bas_byte
                inc     e
                dec     e
                ret     nz
                inc     e                       ; NZ for 0 too
                ret

;-------------------------------------
; $015D WIDTHS
; Input    : A = E - the width
; Remark   : Nothing happens when it is the width already. Up to 40 a drawing stays; above, the screen becomes SCREEN 0.
;            From 40 to 80 columns or back the mode is set again and the palette becomes the standard one, else the text is cleared.
bas_width:
        IF VDP = V9958
                call    kanji_mode
                jr      z,bas_width_normal
                call    kanji_on                ; on a graphics screen the kanji mode has no WIDTH
                jp      z,bas_illegal
                push    hl
                ld      ix,$4016
                call    kanji_call
                jp      c,bas_illegal
                xor     a
                ld      (TTYPOS),a
                jr      bas_width_done
bas_width_normal:
        ENDIF
                ld      e,a
                ld      a,(SCRMOD)
                ld      d,a
                ld      a,(OLDSCR)              ; the text mode there is, or the last one on a graphics screen
                dec     a
                ld      bc,LINL40
                ld      a,80
                jr      nz,bas_width_max
                inc     bc                      ; LINL32
                ld      a,32
bas_width_max:
                cp      e
                jp      c,bas_illegal
                ld      a,e
                or      a
                jp      z,bas_illegal
                ld      a,(LINLEN)
                cp      e
                ret     z
                push    hl                      ; [the text]
                call    bas_width_clear         ; as on the references: cleared at the old width and at the new one, and once more by a
                ld      a,(bc)                  ; switch between 40 and 80 columns
                sub     41
                ld      l,a                     ; bit 7: up to 40 columns until now, by the mode's own width
                ld      a,e
                ld      (LINLEN),a
                ld      (bc),a
                sub     41
                xor     l
                ld      l,a                     ; bit 7: 40 to 80 columns or back
                ld      a,d
                cp      2
                jr      c,bas_width_text
                bit     7,l
                jr      z,bas_width_done
                ld      d,0                     ; the switch ends a graphics screen
bas_width_text:
                call    bas_width_clear
                bit     7,l
                jr      z,bas_width_done
                ld      a,d
                call    chgmod
                ei
                call    iniplt                  ; the palette's copy in VRAM is at another place
bas_width_done:
                pop     hl
                ld      a,(LINLEN)
                ld      b,a
                jp      set_clmlst

bas_width_clear:                                ; prints a CLS, which sets POS(0) to 0; a graphics screen ignores it. Keeps BC, DE and HL
                ld      a,12
                jp      outdo_main

;-------------------------------------
; $0161 VDP
; VDP(number)=byte: 0-7 are the registers R#0-R#7, 9 and up R#8 and up. There is no 8, that is the status when read.
bas_vdp:
                call    bas_index_open
                ld      a,d
                or      a
                jp      nz,bas_illegal
                ld      a,e
                cp      48
                jr      nc,bas_vdp_illegal
                call    bas_index_close                 ; the numbers below 48 that are no register are refused behind it
                ld      a,e
                cp      8
                jr      c,bas_vdp_register
                jr      z,bas_vdp_illegal
                dec     a
                cp      24
                jr      c,bas_vdp_register
        IF VDP = V9958
                jr      z,bas_vdp_illegal
                cp      28
                jr      c,bas_vdp_register
        ENDIF
                cp      32                      ; R#32-R#46: the VDP's commands
                jr      c,bas_vdp_illegal
bas_vdp_register:
                push    af                      ; [the register]
                call    bas_equals
                call    bas_byte
                pop     bc
                ld      c,b
                ld      b,e
                jp      wrtvdp
bas_vdp_illegal:
                jp      bas_illegal

;-------------------------------------
; $0165 VDPF
; VDP(number): 0-7 and 9 up are the registers' copies, 8 is the status at the last interrupt, -1 to -9 are the status
; registers S#1-S#9 themselves.
bas_vdpf:
                call    bas_index_word
                push    hl
                ld      a,d
                inc     a
                jr      z,bas_vdpf_status
                dec     a
                jr      nz,bas_vdp_illegal
                ld      a,e
                ld      hl,RG0SAV               ; STATFL is behind RG7SAV
                cp      9
                jr      c,bas_vdpf_copy
                ld      hl,RG8SAV - 9
                cp      25
                jr      c,bas_vdpf_copy
        IF VDP = V9958
                jr      z,bas_vdp_illegal
                ld      hl,RG25SAV - 26
                cp      29
                jr      c,bas_vdpf_copy
        ENDIF
                jr      bas_vdp_illegal
bas_vdpf_status:
                sub     e
                dec     a
                cp      9
                jr      nc,bas_vdp_illegal
                inc     a
                call    vdpsta
                jr      bas_value_byte
bas_vdpf_copy:
                add     hl,de
                ld      a,(hl)
bas_value_byte:                                 ; the function's value is the byte A; HL is on the stack
                ld      l,a
                ld      h,0
                ld      (DAC + 2),hl
                ld      a,2                     ; an integer
                ld      (VALTYP),a
                pop     hl
                ret

;-------------------------------------
; $0169 BASE
; BASE(number)=address: the table of addresses of SCREEN 0-3, five a mode: names, colours, patterns, sprite attributes,
; sprite patterns. The address has to be one the table can be at. If the mode is on the screen, it uses it at once.
bas_base:
                call    bas_index_open
                ld      a,d
                or      a
                jr      nz,bas_base_illegal
                ld      a,e
                cp      4*5
                jr      nc,bas_base_illegal
                push    de                      ; [the number]
                call    bas_index_close
                call    bas_equals
                call    bas_integer
                pop     bc
                push    hl                      ; [the text]
                ld      a,d
                and     $C0
                jr      nz,bas_base_illegal
                ld      a,c
                ld      b,-1
bas_base_mode:
                inc     b
                sub     5
                jr      nc,bas_base_mode
                add     a,5                     ; A = the table, B = the mode
                ld      hl,bas_base_steps
                push    bc
                bit     1,b
                jr      z,bas_base_step
                bit     0,b
                jr      nz,bas_base_step
                ld      l,bas_base_steps_sc2 & $FF
                ld      h,bas_base_steps_sc2 / 256
bas_base_step:
                add     a,a
                ld      c,a
                ld      b,0
                add     hl,bc
                pop     bc
                ld      a,(hl)
                and     e
                inc     hl
                ld      l,(hl)
                ld      h,a
                ld      a,l
                and     d
                or      h
                jr      nz,bas_base_illegal
                ld      a,b                     ; the mode
                ld      hl,TXTNAM
                ld      b,0
                add     hl,bc
                add     hl,bc
                ld      (hl),e
                inc     hl
                ld      (hl),d
                ld      hl,SCRMOD
                cp      (hl)
                jr      nz,bas_base_done
                call    setmode_dppage
bas_base_done:
                pop     hl
                ret
bas_base_illegal:
                jp      bas_illegal
; the steps in the address, less 1: of SCREEN 0, 1 and 3, and of SCREEN 2
bas_base_steps:
                dw      $0400-1,$0040-1,$0800-1,$0080-1,$0800-1
bas_base_steps_sc2:
                dw      $0400-1,$2000-1,$2000-1,$0080-1,$0800-1

;-------------------------------------
; $016D BASEF
; BASE(number): of SCREEN 0-3 from the table, SCREEN 4 has SCREEN 2's; of SCREEN 5 and up they are fixed.
bas_basef:
                call    bas_next
                call    bas_index_open
                ld      a,d
                or      a
                jr      nz,bas_base_illegal
                ld      a,e
        IF VDP = V9958
                cp      13*5                    ; SCREEN 10-12 have SCREEN 8's
        ELSE
                cp      9*5
        ENDIF
                jr      nc,bas_base_illegal
                call    bas_index_close
                push    hl
                ld      a,e
        IF VDP = V9958
                cp      10*5
                jr      c,bas_basef_mode
bas_basef_sc8:
                sub     5
                cp      9*5
                jr      nc,bas_basef_sc8
bas_basef_mode:
        ENDIF
                cp      9*5
                jr      nc,bas_base_illegal
                sub     5*5
                jr      nc,bas_basef_bitmap
                add     a,5*5
                cp      4*5
                jr      c,bas_basef_table
                ld      h,$1E                   ; SCREEN 4's sprite attributes are at a place of their own
                cp      4*5 + 3
                jr      z,bas_basef_high
                sub     2*5
bas_basef_table:
                cp      2
                jr      nz,bas_basef_word
                ld      a,(LINLEN)              ; the patterns of 80 columns do not move
                cp      41
                ld      hl,$1000
                jr      nc,bas_value_word
                ld      a,2
bas_basef_word:
                add     a,a
                add     a,TXTNAM & $FF
                ld      l,a
                ld      h,TXTNAM / 256
                ld      a,(hl)
                inc     hl
                ld      h,(hl)
                ld      l,a
                jr      bas_value_word
bas_basef_bitmap:
                ld      hl,$7678                ; H, L: the high bytes of the sprite attributes' and patterns' address
                cp      2*5
                jr      c,bas_basef_kind
                ld      hl,$FAF0                ; SCREEN 7 and 8
bas_basef_kind:
                sub     5
                jr      nc,bas_basef_kind
                add     a,5 - 3
                jr      z,bas_basef_high        ; the sprite attributes
                ld      h,l
                jr      c,bas_basef_high        ; the sprite patterns
                ld      h,0
bas_basef_high:
                ld      l,0
bas_value_word:                                 ; the function's value is 0-65535 in HL; the text's HL is on the stack
                xor     a
                ld      c,a
                ld      d,a
                ld      e,a
                ld      b,16
bas_value_digits:                               ; CDE = the six decimal digits
                add     hl,hl
                ld      a,e
                adc     a,a
                daa
                ld      e,a
                ld      a,d
                adc     a,a
                daa
                ld      d,a
                ld      a,c
                adc     a,a
                daa
                ld      c,a
                djnz    bas_value_digits
                or      d
                or      e
                jr      z,bas_value_single      ; 0 has B = 0
                ld      b,$46                   ; six digits before the point
bas_value_shift:
                ld      a,c
                and     $F0
                jr      nz,bas_value_single
                dec     b
                ex      de,hl
                ld      a,c
                add     hl,hl
                adc     a,a
                add     hl,hl
                adc     a,a
                add     hl,hl
                adc     a,a
                add     hl,hl
                adc     a,a
                ld      c,a
                ex      de,hl
                jr      bas_value_shift
bas_value_single:
                ld      hl,DAC
                ld      (hl),b
                inc     hl
                ld      (hl),c
                inc     hl
                ld      (hl),d
                inc     hl
                ld      (hl),e
                ld      a,4                     ; a single
                ld      (VALTYP),a
                pop     hl
                ret

;-------------------------------------
; $0171 VPOKE
; VPOKE address,byte: the address counts from the start of the active page.
bas_vpoke:
                jp      z,bas_missing
                ld      ix,BAS_ADDRESS
                call    bas_main
                push    de                      ; [the address]
                dec     hl
                call    bas_next
                call    bas_comma
                call    bas_next
                jp      z,bas_missing
                call    bas_byte
                pop     de
                ex      de,hl
                call    nwrvrm
                ex      de,hl
bas_bank_0:                                     ; the first 16K of the active page again, as the VDP's other users expect
                push    hl
                ld      hl,0
                call    nsetrd
                pop     hl
                ret

;-------------------------------------
; $0175 VPEEK
; Input    : DAC, VALTYP - the address
bas_vpeek:
                ld      ix,BAS_DAC_ADDR
                call    bas_main
                call    nrdvrm
                push    hl                      ; not used
                push    af
                call    bas_bank_0
                pop     af
                jp      bas_value_byte

;-------------------------------------
; The slot routines, at the same address as in the main ROM: with both ROMs in subslots of one slot, a call between them
; changes from one copy to the other (calslt in slot.asm).
                ds      SLOT_PLACE - $
                include "slot.asm"
slot0_access:                                   ; the main ROM's reads and writes other subslots of slot 0 in page 0
                ld      d,a
                ret

;-------------------------------------
; $0179 SETS
; SET and a word behind it
bas_set:
                ld      de,bas_set_words
; Jumps to the routine of the word at HL; DE = the words, each with a 0 and its routine behind it. The last one is empty and
; fits everything. Out: as at a statement's entry, behind the word.
bas_word:
                push    hl
bas_word_letter:
                ld      a,(de)
                inc     de
                or      a
                jr      z,bas_word_found
                cp      (hl)
                inc     hl
                jr      z,bas_word_letter
bas_word_skip:
                ld      a,(de)
                inc     de
                or      a
                jr      nz,bas_word_skip
                inc     de
                inc     de
                pop     hl
                jr      bas_word
bas_word_found:
                pop     bc                      ; not used
                ex      de,hl
                ld      c,(hl)
                inc     hl
                ld      b,(hl)
                ex      de,hl
                push    bc
                dec     hl
                jp      bas_next                ; comes back in the routine

bas_set_words:
                db      "ADJUST",0
                dw      bas_set_adjust
                db      BAS_BEEP,0
                dw      bas_set_beep
                db      "DATE",0
                dw      bas_set_date
                db      BAS_TIME,0
                dw      bas_set_time
                db      "PAGE",0
                dw      bas_set_page
                db      BAS_SCREEN,0
                dw      bas_set_screen
                db      "TITLE",0
                dw      bas_set_title
                db      "PROMPT",0
                dw      bas_set_prompt
                db      "PASSW",BAS_OR,"D",0
                dw      bas_set_password
                db      "VIDEO",0
                dw      bas_set_video
        IF VDP = V9958
                db      "SCROLL",0
                dw      bas_set_scroll
        ENDIF
                db      0
                dw      bas_syntax

; $266E PAINT for SCREEN 5 and up, not a BIOS call: X-BASIC comes here through EXTROM, with itself in page 1.
; Input    : BC = X, DE = Y, ATRBYT = the colour, BRDATR = the border's: 0 to 255 in every mode. HL is kept
; Evidence: evidence/msx2calls_probe.out
                ds      $266E - $,$C9
bas_paint_at:
                ld      (GXPOS),bc
                ld      (GYPOS),de
                ld      a,(BRDATR)
                jp      bas_paint_from

        IF VDP = V9958
; SET SCROLL [x][,[y][,[mask][,two pages]]]: x 0-511, y 0-255, the others 0 or 1. What is left out stays. The registers are
; written when all is read; an error leaves the copies of what came before it changed.
bas_set_scroll:
                jp      z,bas_missing
                ld      de,bas_scroll_set       ; bas_more ends there
                push    de
                cp      ','
                jr      z,bas_scroll_y
                call    bas_integer
                ld      a,d
                cp      2
                jr      nc,bas_scroll_illegal
                push    hl
                ld      hl,7
                add     hl,de
                add     hl,hl
                add     hl,hl
                add     hl,hl
                add     hl,hl
                add     hl,hl
                ld      a,h                     ; R#26: x in eights, rounded up
                and     63
                ld      l,a
                xor     a
                sub     e
                and     7
                ld      h,a                     ; R#27: back by the dots that is too far
                ld      (RG25SAV + 1),hl
                pop     hl
                call    bas_more
bas_scroll_y:
                call    bas_argument
                jr      z,bas_scroll_mask
                ld      (RG8SAV + 23 - 8),a
                call    bas_more
bas_scroll_mask:
                call    bas_argument
                jr      z,bas_scroll_pages
                ld      bc,2 * 256 + $FD        ; R#25's MSK
                call    bas_scroll_bit
                call    bas_more
bas_scroll_pages:
                call    bas_argument
                jp      z,bas_syntax
                ld      bc,1 * 256 + $FE        ; R#25's SP2
bas_scroll_bit:                                 ; the bit B of R#25's copy becomes A, 0 or 1; C = the others
                or      a
                jr      z,bas_scroll_put
                dec     a
                jr      nz,bas_scroll_illegal
                ld      a,b
bas_scroll_put:
                ld      b,a
                ld      a,(RG25SAV)
                and     c
                or      b
                ld      (RG25SAV),a
                ret
bas_scroll_illegal:
                jp      bas_illegal
bas_scroll_set:
                push    hl
                ld      hl,RG8SAV + 23 - 8
                ld      b,(hl)
                ld      c,23
                call    wrtvdp
                di
                call    write_r25
                ei
                pop     hl
                ret
        ENDIF

; SET ADJUST(x,y): -7 to 8, moves the picture and is kept in the clock chip
bas_set_adjust:
                cp      '('
                jp      nz,bas_syntax
                call    bas_adjust
                push    af
                call    bas_comma
                call    bas_adjust
                push    af
                ld      a,(hl)
                cp      ')'
                jp      nz,bas_syntax
                call    bas_next
                pop     de                      ; D = down
                pop     af                      ; A = across
                ld      e,a
                ld      c,$21
                call    wrtclk
                inc     c
                ld      a,d
                call    wrtclk
                ld      a,d
                rlca
                rlca
                rlca
                rlca
                or      e
                ld      b,a
                ld      c,18
                jp      wrtvdp
; The number behind the character at HL: A = what the VDP and the clock chip have for it, 0-15
bas_adjust:
                call    bas_next
                call    bas_integer
                push    hl
                ld      hl,7
                add     hl,de
                ld      a,h
                or      a
                jr      nz,bas_set_illegal
                ld      a,l
                cp      16
                jr      nc,bas_set_illegal
                ld      a,7
                sub     l
                and     15
                pop     hl
                ret

; SET BEEP [tone][,volume]: 1 to 4 each
bas_set_beep:
                jp      z,bas_missing
                ld      c,$2A
                call    redclk
                ld      d,a
                rrca
                rrca
                and     3
                ld      e,a
                ld      a,d
                and     3
                ld      d,a
                ld      bc,4*256 + 1
                call    bas_pair
                ld      a,e
                add     a,a
                add     a,a
                or      d
                ld      c,$2A
                jp      wrtclk

; SET PAGE [shown][,drawn in]: from SCREEN 5 on
bas_set_page:
                jp      z,bas_missing
                ld      bc,0                    ; a text mode has no pages: the first number there is wrong
                ld      a,(SCRMOD)
                sub     5
                jr      c,bas_set_page_get
                ld      b,4
                sub     2
                jr      c,bas_set_page_get
                ld      b,2
bas_set_page_get:
                ld      de,(DPPAGE)
                call    bas_pair
                ld      (DPPAGE),de
                jp      setpag
bas_set_illegal:
                jp      bas_illegal

; "[first][,second]" at HL. In: E and D = what they are when left out, less C; C = the lowest number, B = how many. Out: E, D.
bas_pair:
                ld      a,(hl)
                cp      ','
                jr      z,bas_pair_second
                push    de
                call    bas_pair_number
                ex      (sp),hl
                ld      d,h
                pop     hl
                ret     z
                call    bas_comma
bas_pair_second:
                push    de
                call    bas_next
                jp      z,bas_missing
                call    bas_pair_number
                ld      d,e
                ex      (sp),hl
                ld      e,l
                pop     hl
                ret
bas_pair_number:                                ; E = the number at HL less C, below B; F as CHRGTR's behind it
                push    bc
                call    bas_byte
                pop     bc
                push    af
                ld      a,e
                sub     c
                cp      b
                jr      nc,bas_set_illegal
                ld      e,a
                pop     af
                ret

; SET SCREEN: SCREEN 0 or 1, its width, the colours and SCREEN's other settings are kept in the clock chip
bas_set_screen:
                push    hl
                ld      a,(LINLEN)
                ld      e,a
                ld      a,(OLDSCR)
                and     1
                ld      d,a
                ld      a,(RG8SAV + 9 - 8)
                and     8                       ; interlace
                rrca
                rrca
                or      d
                ld      c,$23
                call    wrtclk
                inc     c
                ld      a,e
                call    bas_clock_byte
                ld      hl,FORCLR               ; then BAKCLR and BDRCLR
                ld      b,3
bas_set_screen_colour:
                ld      a,(hl)
                inc     hl
                call    wrtclk
                inc     c
                djnz    bas_set_screen_colour
                ld      a,(LOW_)
                cp      $40                     ; CF: 2400 baud
                rl      e
                ld      a,(NTMSXP)
                add     a,$FF                   ; CF: not 0
                rl      e
                ld      a,(CLIKSW)
                add     a,$FF
                rl      e
                ld      a,(CNSDFG)
                add     a,$FF
                rl      e
                ld      a,e
                pop     hl
                jp      wrtclk

; The start-up header SETSCR prints; the main ROM prints the free memory under it. The text is our own (basic/title.asm
; has the MSX1's).
setscr_text:
                db      "C-BIOS BASIC version "
        IF VDP = V9938
                db      "2"
        ELSE
        IF TURBO_R = YES
                db      "4"
        ELSE
                db      "3"
        ENDIF
        ENDIF
                db      ".0",13,10
                db      "Free software, BSD licence",13,10,0

; SET TITLE [text][,colour]: six characters; the colour is 1 to 4
bas_set_title:
                cp      ','
                jr      z,bas_set_title_colour
                xor     a
                call    bas_clock_text          ; to its end: a comma at most
                ret     nc
bas_set_title_colour:
                call    bas_next
                jp      z,bas_missing
                call    bas_byte
                ret     nz                      ; more text: nothing is done, and BASIC meets that text next
                ld      a,e
                dec     a
                cp      4
                jp      nc,bas_illegal
                ld      c,$2B
                jp      wrtclk

; SET PROMPT text: six characters
bas_set_prompt:
                ld      a,2
; The string at HL goes to the clock chip, 6 characters, with the number A in front of it to tell what it is
bas_clock_text:
                push    af
                call    bas_string
                pop     af
                ld      c,$30
                call    wrtclk
                inc     c
                push    hl
                ld      h,6
bas_clock_text_next:
                ld      a,b
                or      a
                jr      z,bas_clock_text_put
                dec     b
                ld      a,(de)
                inc     de
bas_clock_text_put:
                call    bas_clock_byte
                dec     h
                jr      nz,bas_clock_text_next
                pop     hl
                jp      bas_comma_end

; The byte A goes to the clock chip at C and C + 1, the low half first. C := C + 2. Changes AF.
bas_clock_byte:
                push    af
                inc     c
                xor     a                       ; the tens are 0 meanwhile: the old ones could make an hour like 25, which openMSX's
                call    wrtclk                  ; chip changes at once
                dec     c
                pop     af
                push    af
                call    wrtclk
                inc     c
                pop     af
                rrca
                rrca
                rrca
                rrca
                call    wrtclk
                inc     c
                ret

; The string in DAC: HL = its length and address. That of a string never set is in page 0 of the main ROM, not to be read
; from here
bas_frestr:
                ld      ix,BAS_FRESTR
                call    bas_main
                bit     7,h
                ret     nz
                ld      hl,bas_no_string
                ret
bas_no_string:  db      0,0,0

; The string expression at HL: B = its length, DE = its characters, HL behind it
bas_string:
                ld      ix,BAS_FRMEVL
                call    bas_main
                push    hl
                call    bas_frestr
                ld      b,(hl)
                inc     hl
                ld      e,(hl)
                inc     hl
                ld      d,(hl)
                pop     hl
                ret

; SET PASSWORD text: the CRC-16 of the whole text (polynomial $8005, from 0, the high bit first) is kept, not the text
bas_set_password:
                call    bas_string
                push    hl
                ld      hl,0
                inc     b
                jr      bas_password_next
bas_password_byte:
                ld      a,(de)
                inc     de
                xor     h
                ld      h,a
                ld      c,8
bas_password_bit:
                add     hl,hl
                jr      nc,bas_password_shifted
                ld      a,h
                xor     $80
                ld      h,a
                ld      a,l
                xor     $05
                ld      l,a
bas_password_shifted:
                dec     c
                jr      nz,bas_password_bit
bas_password_next:
                djnz    bas_password_byte
                ld      c,$30
                ld      a,$11                   ; 1: a password; then 1, 2, 3
                call    bas_clock_byte
                ld      a,$32
                call    bas_clock_byte
                ld      a,l
                call    bas_clock_byte
                ld      a,h
                pop     hl
                call    bas_clock_byte
                jp      bas_comma_end

; SET VIDEO [mode][,[Ym][,[CB][,[sync][,[voice][,[video in][,AV control]]]]]]: a number works at once, 0 to 3 for the first, 0 or 1
; for the others
bas_set_video:
                jp      z,bas_missing
                ld      c,0                     ; which one
                cp      ','
                jr      z,bas_video_more
bas_video_number:
                push    bc
                call    bas_byte
                pop     bc
                push    af
                push    bc
                push    hl
                call    bas_video
                pop     hl
                pop     bc
                pop     af
                ret     z
                ld      a,c
                cp      6                       ; behind the last one the statement ends by itself
                ret     z
                call    bas_comma_end
                ret     nc
bas_video_more:
                inc     c
                ld      a,c
                cp      7
                ret     z
                call    bas_next
                jp      z,bas_missing
                cp      ','
                jr      z,bas_video_more
                jr      bas_video_number

; Number C of SET VIDEO is E.
bas_video:
                ld      hl,bas_video_bits
                ld      b,0
                ld      a,c
                or      a
                jr      z,bas_video_mode
                add     hl,bc
                ld      a,e
                cp      2
                jr      nc,bas_video_illegal
                ld      a,c
                cp      4
                ld      a,e
                jr      nz,bas_video_bit
                xor     1                       ; this one is on at 0
bas_video_bit:
                neg
                and     (hl)
                ld      b,a                     ; B = the new bit in its place
                ld      a,(hl)
                cpl
                ld      e,a                     ; E = the bits that stay
                ld      a,c
                cp      2
                jr      z,bas_video_r8
bas_video_av:
                ld      a,(AVCSAV)
                xor     b
                and     e
                xor     b
                ld      (AVCSAV),a
                out     ($F7),a
                ret
bas_video_r8:
                ld      a,(RG8SAV)
                xor     b
                and     e
                xor     b
                ld      b,a
                ld      c,8
                jp      wrtvdp
bas_video_illegal:
                jp      bas_illegal
bas_video_mode:
                ld      a,e
                cp      4
                jr      nc,bas_video_illegal
                add     a,7
                ld      c,a
                add     hl,bc
                ld      b,(hl)
                ld      e,$3F
                call    bas_video_av
                push    bc
                ld      a,(RG8SAV + 9 - 8)
                xor     b
                and     $CF
                xor     b
                ld      b,a
                ld      c,9
                call    wrtvdp
                pop     bc
                ld      a,b
                rlca
                rlca
                and     $20
                ld      b,a
                ld      e,$DF
                jr      bas_video_r8
; the bit of each number: of the AV control port, but R#8's for number 2; then for each mode: bits 7-6 the port's, 5-4 R#9's,
; 3 R#8's bit 5
bas_video_bits:
                db      0,$20,$10,$08,$01,$04,$10
                db      $C0,$98,$90,$60

; SET DATE text[,A] and SET TIME text[,A]. With A it is the alarm, which has only the day, the hour and the minute.
bas_set_date:
                call    bas_date_order
                jr      bas_set_clock
bas_set_time:
                ld      de,bas_time_order
bas_set_clock:
                push    de
                call    bas_string
                ex      (sp),hl                 ; HL = the three parts; [the text]
                ld      a,b
                cp      8
                jr      nz,bas_clock_syntax
bas_set_clock_part:
                call    bas_clock_digit
                add     a,a
                add     a,a
                add     a,a
                add     a,a
                ld      c,a
                call    bas_clock_digit
                or      c
                ld      c,a
                ld      a,(hl)
                cp      c
                jr      c,bas_clock_illegal
                inc     hl
                ld      b,(hl)
                inc     hl
                push    bc                      ; [B = its place in the clock chip, C = its two digits]
                ld      a,(hl)
                inc     hl
                or      a
                jr      z,bas_set_clock_read
                ld      b,a
                ld      a,(de)
                inc     de
                cp      b
                jr      z,bas_set_clock_part
bas_clock_syntax:
                jp      bas_syntax
bas_clock_illegal:
                jp      bas_illegal
bas_set_clock_read:
                ld      hl,3*2
                add     hl,sp
                ld      a,(hl)
                inc     hl
                ld      h,(hl)
                ld      l,a
                call    bas_alarm
                ld      e,3
bas_set_clock_store:
                pop     bc
                call    bas_clock_place
                jr      c,bas_set_clock_stored
                ld      a,b
                cp      11
                ld      a,c
                jr      nz,bas_set_clock_put
                rrca                            ; the year: the chip counts the leap years, 0 is one, and its year 0 is 80
                rrca
                rrca
                and     2
                add     a,c
                push    bc
                ld      c,$1B
                and     3
                call    wrtclk
                pop     bc
                ld      a,c
                add     a,$20
                daa
bas_set_clock_put:
                ld      c,b
                call    bas_clock_byte
bas_set_clock_stored:
                dec     e
                jr      nz,bas_set_clock_store
                pop     bc                      ; the text in front of the A
                ld      a,d
                or      a
                ld      a,8                     ; the clock counts
                jr      z,bas_clock_mode
                ld      a,4                     ; the alarm is on
; Switches on the bits A of the clock chip's mode. Changes AF and C.
bas_clock_mode:
                ld      c,a
                ld      a,13
                out     (RTC_ADDR),a
                in      a,(RTC_DATA)
                or      c
                out     (RTC_DATA),a
                ret

; B = a part's place in the clock, D = $10 for the alarm: B = the place in the chip; CF: the alarm does not have it. Changes AF.
bas_clock_place:
                ld      a,d
                or      a
                ret     z
                ld      a,b
                cp      1                       ; the seconds
                ret     c
                cp      8                       ; the month and the year
                ccf
                ret     c
                or      d
                ld      b,a
                ret

bas_clock_digit:
                ld      a,(de)
                inc     de
                sub     '0'
                cp      10
                ret     c
                jr      bas_clock_illegal

; The end or ",A" is at HL: D = 0 or $10, HL behind it. bas_alarm: HL may be on a space.
bas_alarm:
                dec     hl
                call    bas_next
                ld      d,0
                ret     z
                call    bas_comma
                call    bas_next
                cp      'A'
                jr      nz,bas_clock_syntax
                call    bas_next
                ld      d,$10
                ret

; DE = the parts of a date in the order of the main ROM ($002B, bits 6-4)
bas_date_order:
                push    hl
                ld      hl,$002B
                ld      a,(EXPTBL)
                call    rdslt
                ei
                and     $70
                rrca                            ; 9 bytes each: * 8 / 16 and * 1 / 16
                ld      e,a
                rrca
                rrca
                rrca
                add     a,e
                ld      e,a
                ld      d,0
                ld      hl,bas_date_orders
                add     hl,de
                ex      de,hl
                pop     hl
                ret
; each part: the highest, its place in the clock chip, what is behind it
bas_date_orders:
                db      $99,11,"/",$12,9,"/",$31,7,0
                db      $12,9,"/",$31,7,"/",$99,11,0
                db      $31,7,"/",$12,9,"/",$99,11,0
bas_time_order:
                db      $23,4,":",$59,2,":",$59,0,0

;-------------------------------------
; $01B1 GETPUT
; GET DATE variable$[,A], GET TIME variable$[,A] and PUT KANJI; A = 6 for PUT. CF: it is not one of them, and HL is as it was.
bas_get:
                ld      de,bas_put_words
                cp      6
                jr      z,bas_get_word
                ld      de,bas_get_words
bas_get_word:
                jp      bas_word
; PUT KANJI [[STEP](x,y)],code[,[colour][,[operation][,form]]], in SCREEN 5 and up. Without a place it goes on where the last one
; ended. Each part is stored as it is read, so a later error leaves the place and the colour changed, as on real machines.
bas_put_kanji:
                call    bas_copy_mode
                ld      a,(hl)
                cp      ','
                ld      ix,BAS_COORD
                call    nz,bas_main
                call    bas_comma
                call    bas_next
                call    bas_integer
                push    de                      ; [the code]
                ld      a,(FORCLR)
                call    bas_draw_colour
                call    bas_comma_end
                ld      a,0
                jr      nc,bas_put_operation
                call    bas_next
                jp      z,bas_missing
                cp      ','
                ld      a,0
                jr      z,bas_put_operation
                ld      a,(hl)
                call    bas_operation
bas_put_operation:
                ld      (LOGOPR),a
                call    bas_comma_end
                ld      a,0
                jr      nc,bas_put_form
                call    bas_next
                jp      z,bas_missing
                call    bas_byte
                cp      3
                jp      nc,bas_illegal
bas_put_form:
                pop     bc
                call    knjprt
                or      a                       ; NC: the statement is done
                ret
bas_put_words:
                db      "KANJI",0
                dw      bas_put_kanji
                db      "DATE",0
                dw      bas_illegal
                db      BAS_TIME,0
                dw      bas_illegal
                db      0
                dw      bas_get_other
bas_get_words:
                db      "DATE",0
                dw      bas_get_date
                db      BAS_TIME,0
                dw      bas_get_time
                db      "KANJI",0
                dw      bas_syntax
                db      0
                dw      bas_get_other
bas_get_other:
                scf
                ret
bas_get_date:
                call    bas_date_order
                jr      bas_get_clock
bas_get_time:
                ld      de,bas_time_order
bas_get_clock:
                push    de                      ; [the parts]
                ld      ix,BAS_PTRGET
                call    bas_main
                ld      a,(VALTYP)
                cp      3
                ld      b,d
                ld      c,e
                ld      e,13                    ; Type mismatch
                jp      nz,bas_error
                push    bc
                call    bas_alarm
                pop     bc                      ; BC = the variable
                ex      (sp),hl                 ; HL = the parts, [the text]
                push    bc                      ; [the variable]
                push    hl
                push    de
                ld      a,8
                ld      ix,BAS_STRINI
                call    bas_main
                pop     bc
                ld      a,b                     ; 0, or $10 for the alarm
                pop     hl
                ld      de,(DSCTMP + 1)         ; where the characters go
                push    af
                ld      a,13
                out     (RTC_ADDR),a
                in      a,(RTC_DATA)
                and     7                       ; the clock waits
                out     (RTC_DATA),a
bas_get_clock_part:
                inc     hl
                ld      b,(hl)
                inc     hl
                pop     af
                push    af
                push    de
                ld      d,a
                call    bas_clock_place
                ld      a,0
                jr      c,bas_get_clock_put
                ld      c,b
                call    redclk_byte
                bit     4,b
                jr      nz,bas_get_clock_put
                ld      d,a
                ld      a,b
                cp      11
                ld      a,d
                jr      nz,bas_get_clock_put
                add     a,$80
                daa
bas_get_clock_put:
                pop     de
                push    af
                rrca
                rrca
                rrca
                rrca
                call    bas_get_clock_digit
                pop     af
                call    bas_get_clock_digit
                ld      a,(hl)
                inc     hl
                or      a
                jr      z,bas_get_clock_done
                ld      (de),a
                inc     de
                jr      bas_get_clock_part
bas_get_clock_done:
                pop     af
                ld      a,8
                call    bas_clock_mode
                pop     de
                ld      hl,DSCTMP
                ld      bc,3
                ldir
                pop     hl
                or      a                       ; NC: done
                ret
bas_get_clock_digit:
                and     15
                add     a,'0'
                ld      (de),a
                inc     de
                ret

; COPY SCREEN [mode][,mask]: the picture of a video digitiser goes into the screen. Mode 0: during one frame; mode 1: during
; two, from the second field on. The mask (255) is in register 7 meanwhile. Evidence: evidence/copyscreen_probe.py.
bas_copy_screen:
                call    bas_next
                ld      de,255                  ; D = the mode, E = the mask
                jr      z,bas_digitise
                cp      ','
                jr      z,bas_copy_mask
                call    bas_byte
                cp      2
                jr      nc,bas_mode_illegal
                ld      d,e
                ld      e,255
                call    bas_comma_end
                jr      nc,bas_digitise
bas_copy_mask:
                push    de
                call    bas_next
                jp      z,bas_missing
                call    bas_byte
                call    bas_comma_end
                jp      c,bas_syntax
                pop     bc
                ld      d,b
bas_digitise:
                di                              ; to the end: the timer interrupt comes when the picture is in
                ld      a,e
                ld      b,$87
                call    bas_register
                ld      a,2                     ; status register 2: bit 6 = blanking, bit 1 = the field
                ld      b,$8F
                call    bas_register
bas_digitise_start:
                call    bas_frame
                ld      a,d                     ; mode 1 begins at a field with bit 1 set
                or      a
                jr      z,bas_digitise_on
                bit     1,c
                jr      z,bas_digitise_start
bas_digitise_on:
                ld      a,(RG0SAV)
                or      $40
                ld      b,$80
                call    bas_register
                inc     d
bas_digitise_frames:
                call    bas_frame
                dec     d
                jr      nz,bas_digitise_frames
                xor     a
                ld      b,$8F
                call    bas_register
                ei
                nop                             ; the interrupt that waits is served here
                di
                ld      a,(RG0SAV)
                ld      b,$80
                call    bas_register
                ld      a,(RG7SAV)
                ld      b,$87
                call    bas_register
                ei
                or      a                       ; NC: done
                ret
bas_mode_illegal:
                jp      bas_illegal
bas_register:                                   ; A to VDP register B - $80, interrupts off
                out     (VDP_ADDR),a
                ld      a,b
                out     (VDP_ADDR),a
                ret
bas_frame:                                      ; to the end of the next blanking; C = status register 2
                in      a,(VDP_STAT)
                and     $40
                jr      z,bas_frame
bas_frame_blank:
                in      a,(VDP_STAT)
                ld      c,a
                and     $40
                jr      nz,bas_frame_blank
                ret

;-------------------------------------
; $018D COPY
; COPY (x,y)-(x,y)[,page] TO, COPY array[,direction] TO or COPY name[,direction] TO, with behind TO (x,y)[,[page][,operation]], an
; array or a file's name; not from an array to an array, and a direction only to the screen.
; Output   : C-flag set: a name to a name, or nothing behind a name: HL = the text as it was, for the disk ROM
; Remark   : Back before the VDP is done with a copy from screen to screen.
bas_copy:
                jp      z,bas_missing
                cp      BAS_SCREEN
                jp      z,bas_copy_screen
                push    hl                      ; [the text]
                cp      '('
                jp      nz,bas_copy_named
                ld      ix,BAS_COORD
                call    bas_point_at
                ld      (SX),bc
                ld      (SY),de
                ld      a,(hl)
                cp      BAS_MINUS
                jp      nz,bas_syntax
                call    bas_next
                call    bas_point
                push    hl
                ld      hl,(SX)
                call    bas_span
                ld      (NX),hl
                sbc     a,a
                and     4                       ; DIX
                push    af
                ld      b,d
                ld      c,e
                ld      hl,(SY)
                call    bas_span
                ld      (NY),hl
                sbc     a,a
                and     8                       ; DIY
                pop     bc
                or      b
                ld      (ARG_),a
                pop     hl
                ld      a,(hl)
                cp      ','
                ld      a,(ACPAGE)
                jr      nz,bas_copy_page
                call    bas_next
                call    bas_byte
                call    bas_page
bas_copy_page:
                ld      (SY + 1),a
                ld      a,(hl)
                cp      BAS_TO
                jp      nz,bas_syntax
                call    bas_copy_mode
                call    bas_next
                cp      '('
                jr      nz,bas_copy_from_screen
                call    bas_copy_to_screen
                push    hl
                call    bltvv
bas_copy_done:
                pop     hl
                pop     de
                jp      c,bas_illegal
                ret                             ; NC: done
bas_copy_from_screen:
                call    bas_copy_operand
                jr      c,bas_copy_to_array
                ld      (DX),bc
                push    hl
                call    blt_free
                call    bltdv_buffer
                jr      bas_copy_done

; The dots need less room than the array has: it takes a picture only with a byte to spare.
bas_copy_to_array:
                ld      (DX),bc
                push    hl
                push    de
                ld      de,(NX)
                ld      a,(NY)
                ld      b,a
                ld      hl,-1
                ld      a,h
bas_copy_dots:
                add     hl,de
                adc     a,0
                djnz    bas_copy_dots           ; AHL = the dots less 1
                ld      b,a
                ld      a,(SCRMOD)
                cp      8
                jr      z,bas_copy_bytes        ; a byte is 1 dot
                srl     b
                rr      h
                rr      l                       ; 2 dots
                cp      6
                jr      nz,bas_copy_bytes
                srl     b
                rr      h
                rr      l                       ; 4 dots
bas_copy_bytes:
                ex      de,hl                   ; DE = the bytes less 1
                pop     hl
                or      a
                sbc     hl,de
                jr      c,bas_copy_illegal
                ld      de,4 + 1 + 1            ; the width and height, the one less, the one to spare
                sbc     hl,de
                jr      c,bas_copy_illegal
                call    bltmv
                jr      bas_copy_done
bas_copy_illegal:
                jp      bas_illegal

; From an array or a file: SX = its first byte and SY = its last, or SX = the name
bas_copy_named:
                call    bas_copy_operand
                push    af                      ; [C = an array, NC = a name]
                ld      (SX),bc
                ex      de,hl
                add     hl,bc
                dec     hl
                ld      (SY),hl
                ex      de,hl
                ld      a,(hl)
                cp      ','
                ld      a,0
                jr      nz,bas_copy_direction
                call    bas_next
                call    bas_byte
                cp      4
                jr      nc,bas_copy_illegal
                add     a,a
                add     a,a
                ld      (ARG_),a                ; DIX and DIY
                ld      a,(hl)
                cp      BAS_TO
                call    z,bas_next
                cp      '('
                jp      nz,bas_syntax
                jr      bas_copy_named_screen
bas_copy_direction:
                ld      (ARG_),a
                ld      a,(hl)
                cp      BAS_TO
                jr      nz,bas_copy_no_to
                call    bas_next
                cp      '('
                jr      nz,bas_copy_named_named
bas_copy_named_screen:
                call    bas_copy_to_screen
                pop     af
                push    hl
                jr      c,bas_copy_array_screen
                call    blt_free
                call    bltvd_buffer
                jr      bas_copy_done_far
bas_copy_array_screen:
                call    bltvm
bas_copy_done_far:
                jp      bas_copy_done
bas_copy_named_named:
                call    bas_copy_operand
                jr      c,bas_copy_name_array
                pop     af
                jr      nc,bas_copy_files
                ld      (DX),bc                 ; an array to a file
                push    hl
                ld      hl,SX
                call    bltdm
                jr      bas_copy_done_far
bas_copy_name_array:
                pop     af
                jp      c,bas_syntax
                ld      (DX),bc                 ; a file to an array
                ex      de,hl
                add     hl,bc
                dec     hl
                ld      (DY),hl
                ex      de,hl
                push    hl
                ld      hl,SX
                call    bltmd
                jr      bas_copy_done_far
bas_copy_no_to:
                pop     af
                jp      c,bas_syntax
                ld      a,(hl)                  ; a name alone: the statement has to end here
                or      a
                jr      z,bas_copy_files
                cp      ':'
                jp      nz,bas_syntax
bas_copy_files:
                pop     hl
                scf
                ret

; "(x,y)[,[page][,operation]]" at HL: DX, DY, L_OP, and LOGOPR as the original machines
bas_copy_to_screen:
                call    bas_point
                ld      (DX),bc
                ld      a,(ACPAGE)
                ld      d,a
                ld      (DY),de
                xor     a
                call    bas_copy_set
                call    bas_copy_more
                call    bas_argument
                jr      z,bas_copy_operation
                call    bas_page
                ld      (DY + 1),a
                call    bas_copy_more
bas_copy_operation:
                call    bas_copy_mode
                call    bas_next_operation
bas_copy_set:
                ld      (L_OP),a
                ld      (LOGOPR),a
                ret

; Back only for a comma at HL: at the statement's end the caller is done, and anything else is refused before the copy begins.
; A screen mode with no pictures to copy is refused here, once the place has been read.
bas_copy_more:
                call    bas_comma_end
                ret     c
                pop     de
bas_copy_mode:
                ld      a,(SCRMOD)
                cp      5
                ret     nc
                jp      bas_illegal

; An array or a string at HL: C-flag set: BC = the array's first byte, DE = how many; NC: BC = the string between quotes, and a 0
bas_copy_operand:
                push    hl
                ld      ix,BAS_FRMEVL
                call    bas_main
                ld      a,(VALTYP)
                cp      3
                jr      z,bas_copy_string
                pop     hl
                ld      a,1
                ld      (SUBFLG),a
                ld      ix,BAS_PTRGET
                call    bas_main
                xor     a
                ld      (SUBFLG),a
                push    hl
                ld      a,(bc)
                inc     bc
                ld      l,a
                ld      h,0
                add     hl,hl                   ; the dimensions' bytes
                push    hl
                add     hl,bc
                ld      b,h
                ld      c,l
                pop     hl
                inc     hl
                ex      de,hl
                or      a
                sbc     hl,de
                ex      de,hl
                pop     hl
                dec     hl                      ; past blanks behind the name: COPY A% TO
                call    bas_next
                scf
                ret
bas_copy_string:
                ex      (sp),hl
                call    bas_frestr
                ld      a,(hl)
                inc     hl
                ld      e,(hl)
                inc     hl
                ld      d,(hl)
                ex      de,hl
                ld      de,BLT_BUF
                push    de
                push    af
                ld      a,'"'
                ld      (de),a
                inc     de
                pop     af
                cp      64                      ; longer than any name
                jr      c,bas_copy_string_length
                ld      a,64
bas_copy_string_length:
                or      a
                jr      z,bas_copy_string_end
                ld      b,a
bas_copy_string_letter:
                ld      a,(hl)
                cp      '"'
                jr      nz,bas_copy_string_store
                ld      a,';'                   ; it would end the string; this is refused in the same way
bas_copy_string_store:
                ld      (de),a
                inc     hl
                inc     de
                djnz    bas_copy_string_letter
bas_copy_string_end:
                xor     a
                ld      (de),a
                pop     bc
                pop     hl
                ret

; A coordinate at HL: BC and DE, inside the screen
bas_point:
                ld      ix,BAS_COORD_TO
bas_point_at:
                call    bas_main
                jp      scalxy

; From HL to BC: HL = how many, C-flag set when that is down
bas_span:
                ld      a,c
                sub     l
                ld      l,a
                ld      a,b
                sbc     a,h
                ld      h,a
                inc     hl
                ret     nc
                ld      a,2
                sub     l
                ld      l,a
                sbc     a,a
                sub     h
                ld      h,a
                scf
                ret

; A = a page's number, 0-3 or, from SCREEN 7 up, 0-1. Registers: F, E
bas_page:
                ld      e,a
                ld      a,(SCRMOD)
                cp      7
                ld      a,e
                jr      nc,bas_page_two
                cp      4
                ret     c
bas_page_two:
                cp      2
                ret     c
                jp      bas_illegal

; C-flag set for a comma at HL, clear at the statement's end; anything else is refused
bas_comma_end:
                ld      a,(hl)
                cp      ','
                scf
                ret     z
                or      a
                ret     z
                cp      ':'
                ret     z
                jp      bas_syntax

; An operation behind the comma at HL, see bas_operation
bas_next_operation:
                call    bas_next
                jp      z,bas_missing
                cp      ','
                jr      nz,bas_operation
                xor     a                       ; an empty place is PSET; the comma is the caller's
                ret
; "[T]PSET", PRESET, AND, OR or XOR at HL, A = the first character: A = the VDP's number for it; HL behind it
; In the text TOR is the word TO and an R, and TAND the function TAN and a D.
bas_operation:
                ld      bc,'R'*256 + 8 + 2
                cp      BAS_TO
                jr      z,bas_operation_letter
                ld      bc,'D'*256 + 8 + 1
                cp      BAS_FUNCTION
                jr      z,bas_operation_tan
                ld      c,0
                cp      'T'
                jr      nz,bas_operation_word
                push    bc
                call    bas_next
                pop     bc
                ld      c,8                     ; dots of colour 0 are left out
bas_operation_word:
                sub     BAS_PSET
                jr      z,bas_operation_found
                dec     a
                ld      b,4
                jr      z,bas_operation_add
                sub     BAS_AND - BAS_PSET - 1
                cp      3
                jp      nc,bas_syntax
                inc     a
                ld      b,a
bas_operation_add:
                ld      a,b
bas_operation_found:
                or      c
bas_operation_end:
                push    af
                call    bas_next
                pop     af
                ret
bas_operation_tan:
                push    bc
                call    bas_next
                pop     bc
                cp      BAS_TAN
                jr      nz,bas_operation_syntax
bas_operation_letter:
                push    bc
                call    bas_next
                pop     bc
                cp      b
                ld      a,c
                jr      z,bas_operation_end
bas_operation_syntax:
                jp      bas_syntax

;-------------------------------------
; Drawing in SCREEN 5 and up
;-------------------------------------
; $006D PSET
; PSET and PRESET [STEP](x,y)[,[colour][,operation]]
; Input    : A = the colour when none is given
bas_pset:
                push    af
                call    bas_point
                pop     af
                call    bas_draw_colour
                call    bas_draw_operation
                push    hl
                call    scalxy_gpos
                jr      nc,bas_pset_done        ; outside the screen
                call    mapxyc
                call    setc
bas_pset_done:
                pop     hl
                ret

;-------------------------------------
; $0075 LINE
; LINE [[STEP](x,y)]-[STEP](x,y)[,[colour][,[B|BF][,operation]]]
bas_line:
                ld      ix,BAS_COORD
                call    bas_main
                push    bc
                push    de                      ; [the first point]
                ld      a,(hl)
                cp      BAS_MINUS
                jp      nz,bas_syntax
                call    bas_next
                call    bas_point
                ld      a,(FORCLR)
                call    bas_draw_colour
                call    bas_comma_end
                ld      de,dogrph
                jr      nc,bas_line_shape
                call    bas_next
                ld      de,dogrph
                cp      ','
                jr      z,bas_line_shape
                cp      'B'
                jp      nz,bas_syntax
                call    bas_next
                ld      de,nvbxln
                cp      'F'
                jr      nz,bas_line_shape
                call    bas_next
                ld      de,nvbxfl
bas_line_shape:
                push    de
                call    bas_draw_operation
                pop     ix
                pop     de
                pop     bc
                push    hl
                ld      hl,(GXPOS)
                push    hl
                ld      hl,(GYPOS)
                push    hl
                call    bas_jump
                pop     hl
                ld      (GYPOS),hl
                pop     hl
                ld      (GXPOS),hl
                pop     hl
                ret

;-------------------------------------
; $0069 PAINT
; PAINT [STEP](x,y)[,[colour][,border]]: up to the border colour, or to the colour itself when no border is given
; Evidence: probes/basic/answers/paintborder.msx2.out.
bas_paint:
                ld      ix,BAS_COORD
                call    bas_main
                ld      a,(FORCLR)
                call    bas_draw_colour
                call    bas_comma_end
                ld      a,(ATRBYT)
                jr      nc,bas_paint_from
                call    bas_next
                jp      z,bas_missing
                call    bas_byte
                ld      a,e                     ; the byte as it is given: only its low bits are compared
                ld      (BRDATR),a
                cp      16
                jr      c,bas_paint_from
                ld      a,(SCRMOD)
                cp      8
                jp      c,bas_illegal
                ld      a,e
bas_paint_from:
                ld      (BRDATR),a
                push    hl
                call    scalxy_gpos
                jp      nc,bas_illegal
                call    mapxyc
                ld      a,(CMASK)
                ld      h,a
                ld      l,1
                push    hl
                pop     ix
                ld      de,1
                call    bas_paint_run
                jr      nc,bas_paint_done
                ld      de,0
                push    de                      ; behind the last stretch: one of no pixels
                call    bas_paint_ahead
                call    c,bas_paint_push        ; down, after everything above
                call    bas_paint_behind
                call    c,bas_paint_push
                jr      bas_paint_next
bas_paint_done:
                pop     hl
                ret

; A stretch to look at waits on the stack: how many pixels, from which X, and in which row (high byte), found going
; which way (low byte: 1 down, -1 up). A row is painted wholly before the next: each run in it is a stretch for the
; row behind it. Then the row it came from, where the run sticks out: first left, then right.
; The published cells: CSAVEA, the end of the run painted last; SKPCNT, MOVCNT and RTPROG, what SCANR gave (DE, HL, C),
; and LFPROG, SCANL (C); LOHADR, LOHMSK (the row) and LOHCNT, the last part that stuck out to the left, LOHDIR not 0 while it waits.
; Evidence: evidence/paintorder2_probe.py@75c35e018.
bas_paint_next:
                ld      hl,(STREND)
                inc     h                       ; 256 bytes stay free
                or      a
                sbc     hl,sp
                ld      e,7                     ; Out of memory
                jp      nc,bas_error
                pop     de
                pop     hl
                ld      a,d
                or      e
                ret     z                       ; HL = the text
                ld      (CLOC),hl
                pop     af
                push    af
                pop     ix
                ld      (CMASK),a
                call    bas_paint_run
                jr      nc,bas_paint_next
                push    af
                ld      a,b
                or      c
                jr      z,bas_paint_first
                ld      (LOHCNT),bc
                ld      bc,(CLOC)
                ld      (LOHADR),bc
                ld      (LOHDIR),a
                ld      a,(CMASK)
                ld      (LOHMSK),a
bas_paint_first:
                pop     af
bas_paint_keep:
                or      a                       ; 0: the run had the colour already, not beyond it
                jr      z,bas_paint_kept
                push    hl
                push    de
                call    bas_paint_ahead
                pop     de
                pop     hl
                call    c,bas_paint_push
bas_paint_kept:
                ld      (CLOC),hl
                bit     7,d
                jr      nz,bas_paint_wide
                ld      a,d
                or      e
                jr      z,bas_paint_left
                call    bas_paint_scan
                jr      z,bas_paint_left
                ld      a,c
                jr      bas_paint_keep
bas_paint_wide:
                inc     de                      ; the pixel next to the end is behind the border's corner; at the
                ld      a,d                     ; screen's edge, where HL is the last pixel, that leaves out the
                or      e                       ; wrong one, as on the original machines
                jr      z,bas_paint_left
                add     hl,de
                ld      (CLOC),hl
                ld      hl,0
                or      a
                sbc     hl,de
                push    hl
                pop     iy
                call    bas_paint_behind
                call    c,bas_paint_push
bas_paint_left:
                ld      a,(LOHDIR)
                or      a
                jr      z,bas_paint_next
                xor     a
                ld      (LOHDIR),a
                ld      iy,(LOHCNT)
                ld      hl,(LOHADR)
                ld      (CLOC),hl
                call    bas_paint_behind
                call    c,bas_paint_push
                jp      bas_paint_next

; The run at CLOC, of the DE pixels to look at, and what is left of it. C-flag clear: none. Else CLOC = the first pixel,
; IY = the length, A = 0: it had the colour already, DE, HL = as BAS_PAINT_SCAN, and BC = the pixels to the left of the run,
; or 0: not to go back from them, as they had the colour already or are a single one
bas_paint_run:
                call    bas_paint_scan
                ret     z
                push    de
                push    hl
                push    bc
                call    scanl_sub
                ex      de,hl
                add     iy,de
                ld      a,c
                ld      (LFPROG),a
                or      a
                jr      z,bas_paint_old
                ld      a,e
                dec     a
                or      d
                jr      nz,bas_paint_count      ; a single one is behind the border's corner
bas_paint_old:
                ld      de,0
bas_paint_count:
                ld      a,c
                pop     bc
                or      c
                ld      b,d
                ld      c,e
                pop     hl
                pop     de
                scf
                ret

; SCANR. Z: no run. Else CLOC = its first pixel, IY = the length, C = 0: it had the colour already, DE = the pixels left
; to look at, below 0 when the run is longer, and HL = where they are
bas_paint_scan:
                call    scanr_sub
                ld      (SKPCNT),de
                ld      (MOVCNT),hl
                ld      a,c
                ld      (RTPROG),a
                ld      a,h
                or      l
                ret     z
                push    hl
                pop     iy
                ex      de,hl
                or      a
                sbc     hl,de
                ex      de,hl
                ld      hl,(CSAVEA)
                push    hl
                ld      hl,(CLOC)
                ex      (sp),hl
                ld      (CLOC),hl
                pop     hl
                ld      (CSAVEA),hl
                or      1
                ret

; BC = the row ahead, or the one it came from, and the way there. C-flag clear: not on the screen
bas_paint_ahead:
                push    ix
                pop     bc
                jr      bas_paint_way
bas_paint_behind:
                push    ix
                pop     bc
                xor     a
                sub     c
                ld      c,a
bas_paint_way:
                ld      a,b
                add     a,c
                ld      b,a
                cp      212
                ret

; The stretch CLOC, IY in row BC goes on the stack. HL and DE are kept; BC and the other HL are lost.
bas_paint_push:
                exx
                pop     hl
                exx
                push    bc
                ld      bc,(CLOC)
                push    bc
                push    iy
                exx
                push    hl
                exx
                ret

; [,[colour]] at HL: ATRBYT, from A when none is given; HL behind it
bas_draw_colour:
                push    af
                call    bas_comma_end
                jr      nc,bas_draw_colour_none
                call    bas_next
                jp      z,bas_missing
                cp      ','
                jr      z,bas_draw_colour_none
                pop     de
                call    bas_byte
                jr      bas_draw_colour_value
bas_draw_colour_none:
                pop     af
bas_draw_colour_value:
                call    setatr
                ret     nc
                jp      bas_illegal

; [,operation] at the statement's end: LOGOPR
bas_draw_operation:
                call    bas_comma_end
                ld      a,0
                call    c,bas_next_operation
                ld      (LOGOPR),a
                ret

bas_jump:
                jp      (ix)

                include "basic_ramdisk.asm"
