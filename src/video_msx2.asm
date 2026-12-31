; C-BIOS video routines
;
; Copyright (c) 2002-2005 BouKiCHi.  All rights reserved.
; Copyright (c) 2003 Reikan.  All rights reserved.
; Copyright (c) 2004-2006 Maarten ter Huurne.  All rights reserved.
; Copyright (c) 2004-2005 Albert Beevendorp.  All rights reserved.
; Copyright (c) 2004 Manuel Bilderbeek.  All rights reserved.
; Copyright (c) 2004 Joost Yervante Damad.  All rights reserved.
; Copyright (c) 2004-2005 Jussi Pitkänen.  All rights reserved.
;
; Redistribution and use in source and binary forms, with or without
; modification, are permitted provided that the following conditions
; are met:
; 1. Redistributions of source code must retain the above copyright
;    notice, this list of conditions and the following disclaimer.
; 2. Redistributions in binary form must reproduce the above copyright
;    notice, this list of conditions and the following disclaimer in the
;    documentation and/or other materials provided with the distribution.
;
; THIS SOFTWARE IS PROVIDED BY THE AUTHOR ``AS IS'' AND ANY EXPRESS OR
; IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE IMPLIED WARRANTIES
; OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE ARE DISCLAIMED.
; IN NO EVENT SHALL THE AUTHOR BE LIABLE FOR ANY DIRECT, INDIRECT,
; INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING, BUT
; NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES; LOSS OF USE,
; DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND ON ANY
; THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT
; (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE OF
; THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
;

; The video routines that only the main ROM of an MSX2, MSX2+ or MSX turbo R
; has. The rest: video_main.asm and video_shared.asm.

;----------------------------------
; $005F CHGMOD  Changes screen mode
; Function : Switches to given screenmode
; Input    : A  - screen mode
; Registers: All
; CHGMOD, the INI calls, the SET calls and CLRSPR: the sub-ROM's. Each db $01
; (LD BC,nn) skips the next LD L.
chgmod:
                ld      l,$D1
                db      $01
initxt:
                ld      l,$D5
                db      $01
init32:
                ld      l,$D9
                db      $01
inigrp:
                ld      l,$DD
                db      $01
inimlt:
                ld      l,$E1
                db      $01
settxt:
                ld      l,$E5
                db      $01
sett32:
                ld      l,$E9
                db      $01
setgrp:
                ld      l,$ED
                db      $01
setmlt:
                ld      l,$F1
                db      $01
clrspr:
                ld      l,$F5
                ld      h,0
sub_hl:                                 ; the sub-ROM's entry HL
                push    ix
                push    hl
                pop     ix
                jp      subrom

;------------------------------
; $008D GRPPRT
; Function : Draws a character on a graphics screen at GRPACX, GRPACY in
;            FORCLR, and moves GRPACX on; CR moves to the next text line
; Input    : A - the character
; Registers: none
; Remark   : A 1 announces a graphic character: $40-$5F after it are
;            glyphs $00-$1F.
;            A glyph pixel is drawn as SETC sets one, moving with RIGHTC,
;            and down with TDOWNC after each line; it is a pixel where
;            MAPXYC takes pixels (SCREEN 2 and 4; on MSX2 also 0 and 1),
;            else a 4x4 block, and GRPACX then moves on by 32 instead of 8.
;            Pixels past the right edge are not drawn, and drawing stops
;            where TDOWNC stops. A start outside the screen draws nothing.
;            CLOC and CMASK end at the glyph's left column, where the last
;            TDOWNC left it. ATRBYT becomes FORCLR; interrupts are on.
;            A control code leaves interrupts as they are. SCREEN 5-8: the
;            sub-ROM's GRPPRT.
grpprt:
                call    chknew
                jr      nc,grpprt_sc5
                push    af
                push    hl
                push    de
                push    bc
                call    cnvchr
                jr      nc,grpprt_end   ; the 1 before a graphic character
                jr      nz,grpprt_char  ; a graphic character
                cp      $20
                jr      nc,grpprt_char
                cp      $0D
                jr      nz,grpprt_end   ; other control codes do nothing
                ld      hl,GRPACX
; CR, and a character past the right edge: a line feed to X 0, on the low
; bytes of GRPACX and GRPACY only: Y goes on by the step, to 0 past 191.
grpprt_cr:
                ld      (hl),0
                inc     hl
                inc     hl              ; HL = GRPACY
                call    grpprt_step
                add     a,(hl)
                ld      (hl),a
                cp      192
                jr      c,grpprt_end
                ld      (hl),0
grpprt_end:
                pop     bc
                pop     de
                pop     hl
                pop     af
                ret

grpprt_char:
                call    getpat          ; PATWRK = the glyph; RDSLT leaves
                ei                      ; interrupts off
                ld      a,(FORCLR)
                ld      (ATRBYT),a
                ld      bc,(GRPACX)
                ld      de,(GRPACY)
                call    scalxy
                jr      nc,grpprt_end   ; outside the screen
                call    mapxy           ; CLOC, CMASK = the glyph's top left
                ld      de,PATWRK
                ld      c,8             ; lines
grpprt_line:
                call    fetchc
                push    af              ; HL, CMASK = the line's left end
                ld      a,(de)
                ld      b,a
grpprt_pixel:
                sla     b
                call    c,setc
                inc     b
                dec     b
                jr      z,grpprt_line_end ; no more pixels to set
                call    rightc          ; CLOC + 8 for each next byte, so it
                ld      a,(CLOC)        ; drops below the line's left end L
                cp      l               ; only when it wraps past the right
                jr      nc,grpprt_pixel ; edge
grpprt_line_end:
                pop     af
                call    storec
                call    tdownc
                jr      c,grpprt_move   ; the bottom
                inc     de
                dec     c
                jr      nz,grpprt_line
grpprt_move:
                call    grpprt_step
                ld      hl,GRPACX
                add     a,(hl)
                ld      (hl),a
                jr      c,grpprt_cr     ; past X 255
                jr      grpprt_end

grpprt_sc5:
                push    ix
                ld      ix,$0089
                jp      subrom

; Output   : A - the step of GRPPRT: 8 in SCREEN 2 and 4-8, 32 in SCREEN 0, 1
;                and 3, where a glyph pixel is a 4x4 block
; Registers: AF
grpprt_step:
                ld      a,(SCRMOD)
                xor     2
                dec     a               ; SCREEN 0, 1, 3: 1, 2, 0
                cp      3
                ld      a,8
                ret     nc
                ld      a,32
                ret

;--------------------
;Initializes VDP routine
;--------------------

init_vdp:
                in      a,(VDP_STAT)    ; reset latch
                ld      hl,$053B        ; the colour burst: R#21 = $3B, R#22 = 5 (R#20 = 0)
                ld      (RG8SAV + 21 - 8),hl
                jp      init32          ; writes R#0 to R#23 from their copies

;--------------------------------
; $00C3 CLS
; Clears the screen.
; Input:   BAKCLR,
;          Z set: the main ROM's CLS does nothing with Z clear; the sub
;          ROM's CLS ignores the Z flag.
; Changes: AF, DE
; The sub-ROM's CLS draws the function key line again when it is on.
cls_z:
                ret     nz
                or      a               ; NC: the call, not BASIC's statement
cls:
                push    hl
                push    bc
                ld      hl,$0115        ; CLS in the sub-ROM, with the function key line
                call    sub_hl
                pop     bc
                pop     hl
                ret

        IF VDP = V9958
; SCREEN 10 is SCREEN 8 with YJK and YAE set in R#25 and bit 5 of MODE clear. A
; pixel with bit 3 set has a palette colour in its high four bits, else it is a
; YJK pixel. The low three bits of both are part of the YJK colour of the four
; pixels they are in, so drawing keeps them.
; Output   : Z in SCREEN 10
; Registers: AF
yae_check:
                ld      a,(SCRMOD)
                cp      8
                ret     nz
                ld      a,(RG25SAV)
                cpl
                and     $18
                ret     nz
                ld      a,(MODE)
                and     $20
                ret
        ENDIF

;--------------------------------
; The graphics cursor: RIGHTC, LEFTC, UPC, DOWNC, TUPC and TDOWNC, here in
; SCREEN 2 and 4 only: gc_sub passes the other modes on to the sub-ROM.
;
; CLOC = the pattern byte, CMASK = the pixel's bit (see MAPXYC). In the
; pattern table, the 8 rows of a cell are 8 bytes in a row; the next cell to
; the right is 8 bytes on, the next cell row is $100 bytes on. So one pixel
; up or down is CLOC -/+ 1 within a cell, -/+ $F9 across a cell's top or
; bottom row.
;
; All six save HL and DE and end in one shared tail:
;   gc_rot:  A -> CMASK; on C continue at gc_move, else at gc_done
;   gc_move: CLOC += DE
;   gc_done: flags as after "and a" on A, restore DE and HL
; RIGHTC/LEFTC enter at gc_rot with A = the new mask, C = moving to the
; next/previous byte, DE = +/-8. UPC/DOWNC enter at gc_move with A = the
; row (0-7, so "and a" gives the flags of "and 7"), DE = the step.
; TUPC falls into UPC and TDOWNC into gc_edge: keep this order.

; In SCREEN 2 and 4: returns, and the caller goes on. In any other mode the
; caller is left, and the sub-ROM's entry is called: its low byte is the
; operand of the LD A,n that follows the call.
; Changes: AF
gc_sub:
                call    gc_mode
                ret     z
                ex      (sp),hl
                inc     hl
                ld      a,(hl)
                pop     hl              ; as it was; the caller's address is gone
gc_sub_a:                               ; the sub-ROM's entry $00nn, nn = A
                push    ix
                ld      ix,0
                ld      ixl,a
                jp      subrom

; Output   : Z set in SCREEN 2 and 4
; Changes: AF
gc_mode:
                ld      a,(SCRMOD)
                xor     2
                ret     z
                cp      6               ; SCREEN 4
                ret

;--------------------------------
; $00FC RIGHTC
; Function : Moves the graphics cursor one pixel to the right
; Output   : A - CMASK
; Registers: AF
rightc:
                call    gc_sub
                ld      a,$A5
                push    hl
                push    de
                ld      de,8
                ld      a,(CMASK)
                rrca                    ; C set: on to the next byte
gc_rot:
                ld      (CMASK),a
                jr      nc,gc_done
gc_move:
                ld      hl,(CLOC)
                add     hl,de
                ld      (CLOC),hl
gc_done:
                and     a
                pop     de
                pop     hl
                ret

;--------------------------------
; $00FF LEFTC
; Function : Moves the graphics cursor one pixel to the left
; Output   : A - CMASK
; Registers: AF
leftc:
                call    gc_sub
                ld      a,$AD
                push    hl
                push    de
                ld      de,-8
                ld      a,(CMASK)
                rlca                    ; C set: back to the previous byte
                jr      gc_rot

;--------------------------------
; $0105 TUPC
; Function : Moves the graphics cursor one pixel up, unless it is on the top
;            row; SCREEN 5-8: decrements Y (CMASK)
; Output   : C set on the top row; the cursor stays, A = 0
;            Else as UPC; SCREEN 5-8: A = Y
; Registers: AF
tupc:
                call    gc_sub
                ld      a,$B9
                ld      a,(CLOC)
                and     7
                jr      nz,upc          ; not the cell's top row
                call    gc_row
                jr      z,gc_edge       ; the top cell row
                                        ; else on into UPC

;--------------------------------
; $0102 UPC
; Function : Moves the graphics cursor one pixel up
; Output   : A - the row in the cell (0-7) before the move
; Registers: AF
upc:
                call    gc_sub
                ld      a,$BD
                push    hl
                push    de
                ld      de,-1
                ld      a,(CLOC)
                and     7
                jr      nz,gc_move      ; within the cell: CLOC - 1
                ld      e,7             ; DE = $FF07 = -$F9: row 7 of the
                jr      gc_move         ; cell above; A = 0

;--------------------------------
; $0108 DOWNC
; Function : Moves the graphics cursor one pixel down
; Output   : A - the row in the cell (0-7) after the move
; Registers: AF
downc:
                call    gc_sub
                ld      a,$B5
                push    hl
                push    de
                ld      de,1
                ld      a,(CLOC)
                inc     a
                and     7
                jr      nz,gc_move      ; within the cell: CLOC + 1
                ld      e,$F9           ; DE = $F9: row 0 of the cell below;
                jr      gc_move         ; A = 0

;--------------------------------
; $010B TDOWNC
; Function : Moves the graphics cursor one pixel down, unless it is on the
;            bottom row; SCREEN 5-8: increments Y (CMASK) up to 211
; Output   : C set on the bottom row; the cursor stays, A = 0 (SCREEN 5-8:
;            A = Y)
;            Else as DOWNC; SCREEN 5-8: A = Y
; Registers: AF
tdownc:
                call    gc_sub
                ld      a,$B1
                ld      a,(CLOC)
                inc     a
                and     7
                jr      nz,downc        ; not the cell's bottom row
                call    gc_row
                jr      nc,downc        ; not the bottom cell row
gc_edge:                                ; TUPC and TDOWNC at the screen's edge
                xor     a
                scf
                ret

; Output : C set if the graphics cursor is on or beyond the last cell row of
;          the pattern table, 24 rows from GRPCGP. Z set if it is on the
;          first one or above the table; both unsigned, so $FF00 is neither
; Changes: AF
gc_row:
                push    hl
                push    de
                ld      de,(GRPCGP)
                ld      a,$16           ; the last cell row - 1
                and     a               ; clears C for the sbc
                ld      hl,(CLOC)
                sbc     hl,de           ; H = the cursor's cell row
                jr      c,gc_row_above
                cp      h               ; C if H > the last cell row - 1
                inc     h
                dec     h               ; Z if H is 0
                db      $3E             ; ld a,n: skips the xor
gc_row_above:
                xor     a               ; above the table: Z, never the bottom
                pop     de
                pop     hl
                ret

;--------------------------------
; $0111 MAPXYC
; Function : Places the graphics cursor at a coordinate
; Input    : BC - X, DE - Y; in SCREEN 3 in blocks of 4x4 pixels, as SCALXY
;            leaves them
; Output   : CLOC, HL - SCREEN 2-4: the address of the pattern byte
;                       SCREEN 5-8: X
;            CMASK    - SCREEN 2, 4: the pixel's bit
;                       SCREEN 3: $F0 for an even X, $0F for an odd X
;                       SCREEN 5-8: Y
;            A        - SCREEN 2, 4: L; D = X
;                       SCREEN 3: H, without the pattern table's base
;                       SCREEN 5-8: Y
; Registers: AF, D, HL
mapxy:
                ld      a,(SCRMOD)
                cp      5
                jr      nc,mapxy_bitmap
                cp      3
                ld      a,$91
                jp      z,gc_sub_a      ; SCREEN 3: the sub-ROM's MAPXYC
                ld      a,c
                and     7
                inc     a
                ld      d,a
                ld      a,1
mapxy_bit:
                rrca
                dec     d
                jr      nz,mapxy_bit
                ld      (CMASK),a       ; $80 >> (X AND 7)
                ld      a,e
                rrca
                rrca
                rrca
                and     $1F
                ld      h,a             ; (Y AND $F8) * 32
                ld      d,c
                ld      a,c
                xor     e
                and     $F8
                xor     e
                ld      l,a             ; + (X AND $F8) + (Y AND 7)
                push    de
                ld      de,(GRPCGP)
                add     hl,de
                pop     de
                ld      (CLOC),hl
                ret

mapxy_bitmap:
                ld      h,b
                ld      l,c             ; CLOC = X
                ld      a,e             ; CMASK = Y

;--------------------------------
; $0117 STOREC
; Function : Sets the graphics cursor
; Input    : HL - CLOC, A - CMASK
storec:
                ld      (CLOC),hl
                ld      (CMASK),a
                ret

;--------------------------------
; $011A SETATR
; Function : Sets the colour for SETC and NSETCX (ATRBYT)
; Input    : A  - the colour, 0-15
;                 SCREEN 8: 0-255, in SCREEN 10 too, unlike the sub-ROM's
;                 SCREEN 6: 0-31; 0-15 become their 2-bit colour in both
;                 halves of the nibble, (A AND 3) * 5, 16-31 become A AND 15
; Output   : C set if the colour is out of range; ATRBYT then stays
; Registers: AF
setatr:
                push    af
                ld      a,(SCRMOD)
                cp      6
                jr      z,setatr_sc6
                cp      8
                jr      z,setatr_sc8
                pop     af
                cp      16
                ccf
                ret     c
setatr_set:
                ld      (ATRBYT),a
                ret
setatr_sc8:
                pop     af
                and     a
                jr      setatr_set
setatr_sc6:
                pop     af
                cp      32
                ccf
                ret     c
                cp      16
                jr      c,setatr_sc6_low
                and     15
                jr      setatr_set
setatr_sc6_low:
                push    hl
                and     3
                ld      l,a
                add     a,a
                add     a,a
                add     a,l
                pop     hl
                jr      setatr_set

;--------------------------------
; $011D READC
; Function : Reads the colour of the pixel at the graphics cursor
; Output   : A  - the colour
; Registers: AF
; Remark   : SCREEN 2 and 4 here; other modes: the sub-ROM's READC
readc:
                call    gc_sub
                ld      a,$95
                push    hl
                push    bc
                call    fetchc
                push    af
                call    gc_cell
                pop     af
                and     b
                ld      a,c
                jr      z,readc_bg      ; the bit is clear: the background
                rrca
                rrca
                rrca
                rrca
readc_bg:
                and     $0F
                jr      setc_pop

;--------------------------------
; $0120 SETC
; Function : Sets the pixel at the graphics cursor to the colour ATRBYT
; Output   : A  - the pattern byte written, or the colour byte if that changed
;                 SCREEN 3: the pattern byte; SCREEN 5-8: $50;
;                 SCREEN 10: 0
; Registers: AF; SCREEN 5-8: HL = CLOC
; Remark   : SCREEN 3 and 10: the sub-ROM's SETC. SCREEN 5-8 here, with the
;            VDP's PSET. LOGOPR is not used; SCREEN 10 sets it to 0.
;            SCREEN 2 and 4 hold two colours per 8 pixels: the bit of a pixel
;            in the pattern byte picks the colour byte's foreground (set) or
;            background (clear). SETC clears the bit if ATRBYT is the
;            background and sets it if it is the foreground. Else ATRBYT
;            becomes the foreground, and the bit is set; unless that would
;            set all 8 bits: then it becomes the background, and the bit is
;            cleared, which leaves the other 7 pixels as they were.
;            F: S, Z and P/V follow A. Measured on a VG-8020 and an NMS
;            8250, flag bits 3 and 5 are 0 when A is the pattern byte; here
;            they follow A.
setc:
                ld      a,(SCRMOD)
                cp      3
                jr      z,setc_multi
                cp      5
                jr      nc,setc_bitmap
                push    hl
                call    fetchc          ; HL = CLOC, A = CMASK
                jr      setc_cell

; Sets the pixels of mask A in the pattern byte at HL, as SETC sets one.
; SCREEN 2 and 4 only. Registers: AF
setc_hl:
                push    hl
setc_cell:
                push    bc
                push    de
                push    hl              ; the pattern byte's address
                ld      d,a             ; D = the mask
                call    gc_cell
                ld      a,(ATRBYT)
                ld      e,a
                ld      a,b
                or      d
                ld      b,a             ; B = the pattern byte with the bit set
                xor     d
                ld      d,a             ; D = the pattern byte with the bit cleared
                ld      a,c
                and     $0F
                xor     e
                jr      z,setc_clear    ; ATRBYT, the whole byte, is the background
                ld      a,e
                rlca
                rlca
                rlca
                rlca
                xor     c
                and     $F0             ; A = the change for foreground := ATRBYT
                jr      z,setc_set      ; ATRBYT's low nibble is the foreground
                inc     b
                jr      z,setc_full     ; all 8 bits would be set
                dec     b
                or      a               ; NZ: the colour byte changes
                jr      setc_set
setc_full:
                ld      a,c
                and     $F0
                or      e               ; the new colour byte: ATRBYT ORed in whole
                xor     c               ; A = the change to it
setc_clear:
                ld      b,d             ; the bit cleared instead
setc_set:
                ld      e,a             ; E = the change to the colour byte, 0: none
                ld      a,b
                ex      (sp),hl         ; HL = the pattern byte's address
                call    wrtvrm          ; the pattern byte; F is kept
                pop     hl              ; the colour byte's address
                jr      z,setc_done
                ld      a,e
                xor     c
                call    wrtvrm          ; the colour byte
setc_done:
                or      a
                pop     de
setc_pop:
                pop     bc
                pop     hl
                ret
setc_multi:
                ld      a,$9D
                jp      gc_sub_a

; X = CLOC, Y = CMASK on page ACPAGE, colour ATRBYT.
setc_bitmap:
        IF VDP = V9958
                call    yae_check       ; SCREEN 10: the sub-ROM's
                jr      nz,setc_pset
                xor     a
                ld      (LOGOPR),a      ; and stays 0, as on the FS-A1WSX
                call    setc_multi
                xor     a
                ret
setc_pset:
        ENDIF
                call    wait_ce
                di
                ld      a,36
                call    setc_reg        ; R#36 and up
                ld      hl,(CLOC)
                ld      a,l
                out     (VDP_REGS),a    ; DX
                ld      a,h
                out     (VDP_REGS),a
                ld      a,(CMASK)
                out     (VDP_REGS),a    ; DY
                ld      a,(ACPAGE)
                out     (VDP_REGS),a
                ld      a,44
                call    setc_reg
                ld      a,(ATRBYT)
                out     (VDP_REGS),a    ; the colour
                xor     a
                out     (VDP_REGS),a    ; the argument
                ld      a,$50
                out     (VDP_REGS),a    ; PSET
                ei
                ret
; Selects VDP register A for writes to VDP_REGS, which counts up.
setc_reg:
                out     (VDP_ADDR),a
                ld      a,$80 + 17
                out     (VDP_ADDR),a
                ret

; Input  : HL = the address of a pattern byte
; Output : B = the pattern byte, C = the colour byte for it, HL = its address
; Changes: AF
gc_cell:
                call    rdvrm
                ld      b,a
                ld      a,h
                xor     $20             ; the colour byte is $2000 away
                ld      h,a
                call    rdvrm           ; C reset
                ld      c,a
                ret

;--------------------------------
; $0123 NSETCX
; Function : Sets a row of pixels from the graphics cursor rightward to the
;            colour ATRBYT
; Input    : HL - the number of pixels; other modes than SCREEN 2 and 4
;                 only use L, with 0 as 256
; Registers: All
; Remark   : SCREEN 2 and 4: a byte at a time, and the cursor stays. A byte
;            with only some of its pixels in the row is set as SETC sets one
;            pixel, with all those pixels at once; also the first byte when
;            HL is 0 (none of its pixels), unless the row starts at the
;            byte's left edge. Every byte with all 8 pixels in the row gets
;            pattern $00 and colour byte ATRBYT. The registers it leaves
;            differ from those a VG-8020 or NMS 8250 leaves.
;            Other modes: SETC and RIGHTC for each pixel; the cursor ends
;            after the row. In SCREEN 5-8 that is of little use, as RIGHTC
;            there moves the cursor as in SCREEN 3.
nsetcx:
                call    gc_mode
                jr      nz,nsetcx_px
                ex      de,hl           ; DE = the count
                call    fetchc          ; HL = the byte's address
                add     a,a
                dec     a               ; the cursor's bit and all right of it
                cp      $FF
                jr      z,nsetcx_whole
                ; A byte with only some of its pixels in the row. C = its
                ; pixels from the row's start rightward, B = the same shifted
                ; right once per pixel counted off DE; then C - B are the
                ; pixels in the row (B = 0: all of C).
nsetcx_part:
                ld      c,a
                ld      b,a
nsetcx_count:
                ld      a,d
                or      e
                jr      z,nsetcx_mask   ; no pixels left
                dec     de
                srl     b
                jr      nz,nsetcx_count ; the byte has more pixels
nsetcx_mask:
                ld      a,c
                sub     b               ; A = the byte's pixels in the row
                inc     b
                ret     z               ; none left at a byte's left edge: done
                call    setc_hl
nsetcx_next:
                ld      bc,8
                add     hl,bc           ; the next byte
nsetcx_whole:
                ld      a,e
                sub     8
                ld      c,a
                ld      a,d
                sbc     a,0
                jr      c,nsetcx_last   ; less than 8 left
                ld      d,a
                ld      e,c
                ; All 8: ATRBYT the colour byte, so the background, and the
                ; pattern byte 0.
                push    hl
                ld      a,h
                xor     $20
                ld      h,a
                ld      a,(ATRBYT)
                call    wrtvrm
                pop     hl
                xor     a
                call    wrtvrm
                jr      nsetcx_next
nsetcx_last:
                ld      a,$FF
                jr      nsetcx_part

; Other modes: a pixel at a time; only L counts, 0 as 256.
nsetcx_px:
                push    hl
                call    setc
                call    rightc
                pop     hl
                dec     l
                jr      nz,nsetcx_px
                ret

;--------------------------------
; $0129 PNTINI
; Function : Sets the colour PAINT stops at, BRDATR
; Input    : A - the colour; not used in SCREEN 2 (and 4), where PAINT
;                stops at the paint colour itself, ATRBYT
; Output   : SCREEN 2, 4: A = ATRBYT, F as AND A
;            otherwise:   A kept, C set for a colour of 16 or more
; Registers: AF
pntini:
                push    af
                call    gc_mode
                jr      z,pntini_atrbyt
                pop     af
                ld      (BRDATR),a
                cp      $10
                ccf
                ret
pntini_atrbyt:
                pop     af
                ld      a,(ATRBYT)
                ld      (BRDATR),a
                and     a
                ret

;--------------------------------
; $012C SCANR
; Function : PAINT's scan to the right along the graphics cursor's pixel row:
;            skips border pixels (BRDATR), then counts the run of other pixels
;            up to the next border pixel or the row's end, and paints it in
;            ATRBYT
; Input    : B  - paint the run when not 0
;            DE - the most border pixels to skip
; Output   : HL - the run's length; 0 when DE ran out in the skip, or the
;                 skip reached the row's end (DE is then 0)
;            DE - counted down once for each border pixel skipped
;            CLOC, CMASK - the pixel it stopped on: the border pixel after
;                 the run, or the row's last pixel
;            CSAVEA, CSAVEM - the run's first pixel
;            FILNAM+1 - the run's length, for SCANL
;            C  - not 0 when a pixel of the run did not have the colour ATRBYT
; Registers: AF, BC, DE, HL
; Remark   : The run is painted as NSETCX sets pixels. Nothing is painted or
;            saved when the skip ends the call. Interrupts are on afterwards.
;            SCREEN 2 and 4 here; other modes: the sub-ROM's SCANR
scanr:
                call    gc_sub
                ld      a,$C1
                ld      hl,0
                ld      c,l
scanr_skip:
                call    scan_border
                jr      nz,scanr_run
                dec     de
                ld      a,d
                or      e
                jr      z,scanr_end     ; DE ran out
                call    scan_last
                call    nc,rightc       ; RIGHTC returns NC
                jr      nc,scanr_skip
                ld      d,h
                ld      e,l             ; the row's end: DE = 0
                jr      scanr_end
scanr_run:
                push    hl              ; 0
                call    fetchc
                ld      (CSAVEA),hl
                ld      (CSAVEM),a
                pop     hl
scanr_count:
                inc     hl
                call    scan_last
                jr      c,scanr_paint   ; counted the row's last pixel
                call    rightc
                call    scan_border
                jr      nz,scanr_count
scanr_paint:
                ld      (FILNAM+1),hl
                inc     b
                dec     b
                jr      z,scanr_end
                ex      de,hl           ; DE = the run's length
                push    bc
                push    hl
                push    de
                call    fetchc
                push    hl
                push    af              ; the pixel it stopped on
                ld      hl,(CSAVEA)
                ld      a,(CSAVEM)
                call    storec          ; from the run's first pixel
                ex      de,hl
                call    nsetcx
                pop     af
                pop     hl
                call    storec
                pop     hl
                pop     de
                pop     bc
scanr_end:
                ei
                ret

; Output   : Z if the pixel at the graphics cursor has the border colour;
;            C not 0 if it has neither that one nor ATRBYT, else as it was
; Registers: AF, C
scan_border:
                push    hl
                call    readc
                ld      hl,BRDATR
                cp      (hl)
                jr      z,scan_pop
                ld      hl,ATRBYT
                sub     (hl)
                or      c
                ld      c,a
                or      h               ; NZ
scan_pop:
                pop     hl
                ret

; Output   : C if the graphics cursor is on its row's last pixel (X 255), as
;            the pattern table starts at a multiple of 256
; Registers: AF
scan_last:
                ld      a,(CLOC)
                add     a,8             ; the last column: $F8 and up
                ret     nc
                ld      a,(CMASK)
                rra                     ; the last pixel: $01
                ret

;--------------------------------
; $012F SCANL
; Function : PAINT's scan to the left along the graphics cursor's pixel row:
;            counts the pixels left of the cursor up to the next border pixel
;            (BRDATR) or the row's start, and paints them in ATRBYT
; Output   : HL - the number of pixels counted
;            CLOC, CMASK - the leftmost pixel counted, or the start
;            C  - not 0 when a pixel counted did not have the colour ATRBYT
; Registers: AF, BC, DE, HL
; Remark   : Paints HL + K pixels, as NSETCX sets them, with K the run length
;            of the last SCANR (FILNAM+1), so that one painted run reaches from
;            the left border to the right one. Interrupts are on afterwards.
;            SCREEN 2 and 4 here; other modes: the sub-ROM's SCANL
scanl:
                call    gc_sub
                ld      a,$C5
                ld      de,0
                ld      c,e
scanl_count:
                call    leftc
                call    scan_last       ; stepped off the row's start onto
                jr      c,scanl_back    ; the last pixel of the row above
                call    scan_border
                jr      z,scanl_back
                inc     de
                jr      scanl_count
scanl_back:
                call    rightc
                push    bc
                push    de
                ld      hl,(FILNAM+1)
                add     hl,de           ; HL + K pixels
                call    nsetcx          ; the cursor stays
                pop     hl
                pop     bc
                ei
                ret

; vim:ts=8:expandtab:filetype=z8a:syntax=z8a:
