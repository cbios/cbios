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

; The video routines that only the sub-ROM has. The rest: video_shared.asm.

;--------------------------------
; $0062 CHGCLR
; Function : Changes the screencolors
; Input    : Foregroundcolor in FORCLR
;            Backgroundcolor in BAKCLR
;            Bordercolor in BDRCLR
; Registers: All
; Remark   : The sub-ROM's CHGCLR first cuts FORCLR and BAKCLR to 4 bits,
;            except in SCREEN 8.
chgclr:
                ld      hl,FORCLR               ; FORCLR, BAKCLR, BDRCLR
                ld      a,(SCRMOD)
                ld      d,a
                cp      8
                jr      z,chgclr_cut
                xor     a
                rrd                             ; A := the low nibble
                ld      (hl),a
                inc     hl
                rrd
                ld      (hl),a
                dec     hl
chgclr_cut:
                ld      a,(hl)
                add     a,a
                add     a,a
                add     a,a
                add     a,a
                inc     hl
                or      (hl)
                ld      e,a                     ; E := FORCLR*16 + BAKCLR
                ld      b,a
                ; R#7 is the text colours in SCREEN0, the border colour
                ; in all other screens. In the main ROM an invalid SCRMOD
                ; from $81 to $FF gets the text colours too.
                ld      a,d
                cp      1                       ; Cy: SCRMOD 0
                jr      c,chgclr_r7
                inc     hl
                ld      b,(hl)                  ; B := BDRCLR
chgclr_r7:
                ld      c,7
                call    wrtvdp                  ; preserves DE
                dec     d
                ret     nz

                ; SCREEN1: fill the colour table
                ld      a,e
                ld      hl,(T32COL)
                ld      bc,$0020
                jp      filvrm

;------------------------------
; $008D GRPPRT
; Function : Draws a character on a graphics screen at GRPACX, GRPACY in
;            FORCLR, and moves GRPACX on; CR moves to the next text line
; Input    : A - the character
; Registers: none
; Remark   : A glyph pixel is drawn as SETC sets one, moving with RIGHTC,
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
                push    af
                push    hl
                push    de
                push    bc
                cp      $20
                jr      nc,grpprt_char
                cp      $0D
                jr      nz,grpprt_end   ; other control codes do nothing
                ld      hl,GRPACX
; CR, and a character past the right edge: a line feed to X 0, on the low
; bytes of GRPACX and GRPACY only: Y goes on by the step, to 0 past 191 (not
; in SCREEN 5-8).
grpprt_cr:
                ld      (hl),0
                inc     hl
                inc     hl              ; HL = GRPACY
                call    grpprt_step
                add     a,(hl)
                ld      (hl),a
                cp      192
                jr      c,grpprt_end
                call    chknew
                jr      nc,grpprt_end
                ld      (hl),0
grpprt_end:
                pop     bc
                pop     de
                pop     hl
                pop     af
                ret

grpprt_char:
                call    chknew
                jr      nc,grpprt_sc5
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
                pop     bc
                pop     de
                pop     hl
                pop     af
                ret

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

;-------------------------------------
; $0131(sub) VDPSTA
; Read VDP status register.
; Input:   A = number of status register
; Output:  A = value read
; Changes: F
vdpsta:
                di
                ; Select desired status register.
                out     (VDP_ADDR),a
                ld      a,$80 + 15
                out     (VDP_ADDR),a
                ; Read status register.
                in      a,(VDP_STAT)
                push    af
                ; Restore status register 0.
                xor     a
                out     (VDP_ADDR),a
                ld      a,$80 + 15
                out     (VDP_ADDR),a
                ei
                pop     af
                ret

;--------------------
;Initializes VDP routine
;--------------------

init_vdp:
                in      a,(VDP_STAT)    ; reset latch

                ld      bc,$0000        ; R#0
                call    wrtvdp
                ld      bc,$E001        ; R#1
                call    wrtvdp
                ld      bc,$0002        ; R#2
                call    wrtvdp
                ld      bc,$8003        ; R#3
                call    wrtvdp
                ld      bc,$0104        ; R#4
                call    wrtvdp
                ld      bc,$0808        ; R#8
                call    wrtvdp

                ld      a,1
                ld      (CSRY),a
                ld      (CSRX),a
                call    cls_screen1

                ld      a ,$00
                ld      hl,$0800
                ld      bc,$0800
                call    filvrm

                ; for screen 1 color table
                ld      a ,$F5
                ld      hl,$2000
                ld      bc,$0020
                call    filvrm

; PatGenTbl
;        76543210 76543210
;        00000100 00000000
;             04h      00h

                ld      bc,$F507        ; R#7
                call    wrtvdp

                ld      hl,$1BBF
                ld      de,$0800
                ld      bc,$0800
                ld      iy,(EXPTBL-1)
                ld      ix,$005C
                call    calslt
                ei

                ; Write colour burst settings.
                ld      bc,$0014        ; B = $00, C = 20
                call    wrtvdp          ; VDP R#20
                ld      bc,$3B15        ; B = $3B, C = 21
                call    wrtvdp          ; VDP R#21
                ld      bc,$0516        ; B = $05, C = 22
                call    wrtvdp          ; VDP R#22

                ret

;------------------------------
; Initialise font.
; Uploads the font at CGPNT to the VRAM address in CGPBAS: in one block from
; page 0 of the main ROM, where C-BIOS's own font is, else byte by byte.
init_font:
                ld      hl,CGPNT
                ld      a,(EXPTBL)
                cp      (hl)
                ld      hl,(CGPNT+1)
                ld      de,(CGPBAS)
                ld      bc,$0800
                jr      nz,init_font_lp
                ld      a,h
                cp      $38
                jr      c,init_font_rom
init_font_lp:
                call    font_byte
                ex      de,hl
                call    wrtvrm
                ex      de,hl
                inc     de
                cpi                     ; INC HL, DEC BC; P/V: BC is not 0
                jp      pe,init_font_lp
                ret
init_font_rom:
                ld      iy,(EXPTBL-1)
                ld      ix,$005C
                call    calslt
                ei
                ret

;--------------------------------
; $00C3 CLS
; Clears the screen.
; Input:   BAKCLR,
;          Z set: the main ROM's CLS does nothing with Z clear; the sub
;          ROM's CLS ignores the Z flag.
; Changes: AF, BC, DE
; In SCREEN 0 and 1 the main ROM's CLS draws the function key line again
; when it is on.
cls_z:
                ret     nz
cls:
                ld      a,(SCRMOD)
                cp      9
                jr      c,cls_mode
                ld      a,5                     ; above SCREEN 8: as SCREEN 5
cls_mode:
                push    hl
                ld      hl,cls_table
                call    jump_table
                pop     hl
                ret
cls_table:
                dw      cls_screen0
                dw      cls_screen1
                dw      cls_screen2
                dw      cls_screen3
                dw      cls_screen2             ; SCREEN 4 = SCREEN 2
                dw      cls_screen5
                dw      cls_screen6
                dw      cls_screen7
                dw      cls_screen8

cls_fill:       equ     bigfil          ; in the active page

cls_screen0:
                ld      bc,40*24
                ld      a,(LINLEN)      ; 80 columns above LINLEN 40
                cp      41
                jr      c,cls_text
                ld      bc,80*24
                jr      cls_text

cls_screen1:
                ld      bc,32*24

cls_text:
                ld      hl,(NAMBAS)
                ld      a,$20
                call    cls_fill
                ld      hl,$0101
                ld      (CSRY),hl
                ld      hl,LINTTB       ; 24, 23, ..., 1 down the rows
                ld      b,24
cls_linttb:     ld      (hl),b
                inc     hl
                djnz    cls_linttb
                ret

cls_screen2:
                ld      a,(BAKCLR)      ; the colours, then the patterns
                ld      bc,$1800
                ld      hl,(GRPCOL)
                push    bc
                call    cls_fill
                pop     bc

                xor     a
                ld      hl,(GRPCGP)
                jp      cls_fill

cls_screen3:
                ld      a,(BAKCLR)      ; BAKCLR * 16 OR BAKCLR, all 8 bits
                ld      b,a
                add     a,a
                add     a,a
                add     a,a
                add     a,a
                or      b
                ld      bc,$600         ; 64 x 48 blocks, two per byte
                ld      hl,(MLTCGP)
                jp      cls_fill

; A = BAKCLR OR BAKCLR with its nibbles exchanged, all 8 bits
; Registers: AF, B
cls_double:
                ld      a,(BAKCLR)
                ld      b,a
                rrca
                rrca
                rrca
                rrca
                or      b
                ret

cls_screen6:
                call    cls_double
                ld      b,a             ; that OR itself turned by one pixel
                rlca
                rlca
                or      b
                jr      cls_512
cls_screen7:
                call    cls_double
cls_512:
                ld      hl,512
                jr      cls_bitmap

cls_screen5:
                call    cls_double
                jr      cls_256
cls_screen8:
        IF VDP = V9958
                call    yae_check
        ENDIF
                ld      a,(BAKCLR)
        IF VDP = V9958
                jr      nz,cls_256
                rlca                    ; SCREEN 10: a palette colour
                rlca
                rlca
                rlca
                or      $0F
                xor     $07
        ENDIF
cls_256:
                ld      hl,256

cls_bitmap:
                push    af
                call    wait_ce
                pop     af

                ld      c,44
                call    cls_wrtvdp
                ld      c,40
                call    cls_wrtvdp_hl
                ld      hl,212
                ld      c,42
                call    cls_wrtvdp_hl
                ld      hl,0
                ld      c,36
                call    cls_wrtvdp_hl
                ld      a,(ACPAGE)
                ld      h,a
                ld      l,0
                ld      c,38
                call    cls_wrtvdp_hl
                ld      a,0
                ld      c,45
                call    cls_wrtvdp
                ld      a,$C0
                ld      c,46
                call    cls_wrtvdp

                ; Although it's not good performance wise to wait here,
                ; it seems programs depend on it.
                ; For example, Lucasarts logo in Koronis Rift.
                call    wait_ce

                ret

cls_wrtvdp_hl:
                ld      a,l
                call    cls_wrtvdp
                inc     c
                ld      a,h
cls_wrtvdp:     di
                out     (VDP_ADDR),a
                ld      a,c
                or      $80
                out     (VDP_ADDR),a
                ei
                ret

wait_ce:
                ld      a,2
                call    vdpsta
                rra
                jr      c,wait_ce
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
                jr      z,mapxy_sc3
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
                jr      mapxy_base

; Also the sub-ROM's MAPXYC in SCREEN 2-4.
mapxy_sc3:
                ld      a,c
                rrca
                sbc     a,a
                xor     $F0
                ld      (CMASK),a       ; $F0 for an even X, $0F for an odd X
                ld      a,c
                add     a,a
                add     a,a
                xor     e
                and     $F8
                xor     e
                ld      l,a             ; (X * 4 AND $F8) + (Y AND 7)
                ld      a,e
                rrca
                rrca
                rrca
                and     7
                ld      h,a             ; + (Y AND $38) * 32
                push    de
                ld      de,(MLTCGP)
mapxy_base:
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
;                 SCREEN 8: 0-255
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
setatr_16:
                pop     af
                cp      16
                ccf
                ret     c
setatr_set:
                ld      (ATRBYT),a
                ret
setatr_sc8:
        IF VDP = V9958
                call    yae_check
                jr      z,setatr_16     ; SCREEN 10 has 16 colours
        ENDIF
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

; vim:ts=8:expandtab:filetype=z8a:syntax=z8a:
