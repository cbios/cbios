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

; The video routines in the sub-ROM. The main ROMs have video_msx1.asm and
; video_msx2.asm.

;--------------------------------
; $0041 DISSCR
; Function : inhibits the screen display
; Registers: AF, BC
disscr:
                ld      a,(RG1SAV)
                and     $BF
                jr      wrtvdp_r1

;--------------------------------
; $0044 ENASCR
; Function : displays the screen
; Registers: AF, BC
enascr:
                ld      a,(RG1SAV)
                or      $40
wrtvdp_r1:                              ; VDP R#1 := A
                ld      b,a
                ld      c,1
                jp      wrtvdp

;--------------------------------
; 0047$ WRTVDP
; Function : write data in the VDP-register
; Input    : B  - data to write
;            C  - number of the register
; Output   : RG0SAV(F3DF)-RG7SAV(F3E6), RG8SAV(FFE7)-RG23SAV(FFF6) and, with
;            a V9958, RG25SAV(FFFA)-RG27SAV(FFFC)
; Registers: AF, BC
; C is kept. The VDP sees only the low bits of C, so a register number with
; bit 7 set (High Way Star writes $80-$87) still writes registers 0-7, but
; leaves RG0SAV-RG7SAV alone: on MSX1 B is stored at RG0SAV + C, past them;
; on MSX2 only registers below $80 have a copy in RAM.
wrtvdp:
                ld      a,c
                or      a
                call    z,wrtvdp_extvid
                di
                ld      a,b
                out     (VDP_ADDR),a
                ld      a,c
                or      $80
                out     (VDP_ADDR),a
                ei

                push    hl
                ld      hl,RG0SAV
                ld      a,c
                cp      8
                jr      c,wrtvdp_sav
        IF VDP = V9938
                cp      24
                jr      nc,wrtvdp_nosav
                ld      hl,RG8SAV - 8
        ENDIF
        IF VDP = V9958
                ld      hl,RG8SAV - 8
                cp      24
                jr      c,wrtvdp_sav
                jr      z,wrtvdp_nosav
                cp      28
                jr      nc,wrtvdp_nosav
                ld      hl,RG25SAV - 25
        ENDIF
wrtvdp_sav:
                ld      a,b
                ld      b,0
                add     hl,bc
                ld      (hl),a
wrtvdp_nosav:
                pop     hl
                ret

; When bit 0 of R#0 (external video) becomes bit 0 of B and that is a change,
; R#9 goes along (bit 4 the same, bit 5 clear), and so does the AV control
; port (bit 7 set, bit 6 the inverse).
; Registers: AF
wrtvdp_extvid:
                ld      a,(RG0SAV)
                xor     b
                rrca
                ret     nc
                push    bc
                ld      a,(AVCSAV)
                or      $C0
                bit     0,b
                jr      z,wrtvdp_extvid_av
                and     $BF
wrtvdp_extvid_av:
                ld      (AVCSAV),a
                out     ($F7),a
                ld      a,(RG8SAV + 9 - 8)
                and     $CF
                bit     0,b
                jr      z,wrtvdp_extvid_r9
                or      $10
wrtvdp_extvid_r9:
                ld      b,a
                ld      c,9
                call    wrtvdp
                pop     bc
                ret

;--------------------------------
; $004A RDVRM
; Function : Reads the content of VRAM
; Input    : HL - address read
; Output   : A  - value which was read
; Registers: AF
rdvrm:
                call    setrd
                in      a,(VDP_DATA)
                ret

;--------------------------------
; $004D WRTVRM
; Function : Writes data in VRAM
; Input    : HL - address write
;            A  - value write
; Registers: AF
wrtvrm:
                push    af
                call    setwrt
                pop     af
                out     (VDP_DATA),a
                ret

;--------------------------------
; $0050 SETRD
; Function : Enable VDP to read
; Input    : HL - for VRAM-address
; Registers: AF
setrd:
                di
                xor     a
                out     (VDP_ADDR),a
                ld      a,128+14
                out     (VDP_ADDR),a

                ld      a,l
                out     (VDP_ADDR),a
                ld      a,h
                and     $3F
                out     (VDP_ADDR),a
ei_ret:                                 ; also CALSLT's conditional EI
                ei
                ret

;--------------------------------
; $0053 SETWRT
; Function : Enable VDP to write
; Input    : HL - Address
; Registers: AF
setwrt:
                di
                xor     a
                out     (VDP_ADDR),a
                ld      a,128+14
                out     (VDP_ADDR),a

                ld      a,l
                out     (VDP_ADDR),a
                ld      a,h
                and     $3F
                or      $40
                out     (VDP_ADDR),a
                ei
                ret

;--------------------------------
; $0056 FILVRM
; Function : fill VRAM with value
; Input    : A  - data byte
;            BC - length of the area to be written
;            HL - start address:
;                 * SCREEN 0..4 -> 14-bit address
;                 * SCREEN 5+ -> 17-bit address (uses ACPAGE)
;                 Using 14-bit address for SCREEN4 doesn't really make sense,
;                 but that's what we have to follow to be compatible.
; Registers: AF, BC
filvrm:
                push    af
                ld      a,(SCRMOD)
                cp      5
                jr      nc,filvrm_new
                call    setwrt
                jr      filvrm_cont
filvrm_new:
                call    nsetwr
filvrm_cont:
                dec     bc
                inc     c
                ld      a,b
                ld      b,c
                ld      c,a
                inc     c
                pop     af
                ; Note: Interrupts should be enabled here.
                ;       Penguin Adventure can hang on boot if the interrupt
                ;       comes just after our RET, which is certain if the
                ;       memory block written is large enough.
                scf                     ; MSX2 returns F = $43: Z, N and C
filvrm_lp:
                out     (VDP_DATA),a
                djnz    filvrm_lp
                dec     c
                jr      nz,filvrm_lp
                ret

;--------------------------------
; $0059 LDIRMV
; Function : Block transfer from VRAM to memory
; Input    : BC - blocklength
;            DE - Start address of memory
;            HL - Start address of VRAM
; Output   : DE - end address of memory + 1
;            BC - 0 in SCREEN 0-3, $0098 in SCREEN 4-8 (as on MSX)
;            F  - SCREEN 0-3: Z and P/V set, the rest clear (A is 0)
;                 SCREEN 4-8: Z and N set, the rest clear
; Registers: AF BC DE
; Note     : the function doesn't destroy HL
; Note     : the routine doesn't change IM
ldirmv:
                ld      a,(SCRMOD)
                cp      4
                jr      nc,ldirmv_new
                call    setrd
                call    ldirmv_cont
                jr      ldir_sc03
ldirmv_new:
                call    nsetrd
ldirmv_cont:
                ex      de,hl
                dec     bc
                inc     c
                ld      a,b
                ld      b,c
                inc     a
                ld      c,VDP_DATA
ldirmv_lp:
                inir
                dec     a
                jr      nz,ldirmv_lp
                ex      de,hl           ; HL := VRAM start, DE := memory end
                ret

;--------------------------------
; $005C LDIRVM
; Function : Block transfer from memory to VRAM
; Input    : BC - blocklength
;            DE - Start address of VRAM
;            HL - Start address of memory
; Output   : DE - end address of memory + 1
;            HL - start address of VRAM
;            BC - 0 in SCREEN 0-3, $0098 in SCREEN 4-8 (as on MSX)
;            F  - SCREEN 0-3: Z and P/V set, the rest clear (A is 0)
;                 SCREEN 4-8: Z and N set, the rest clear
; Note     : the routine doesn't change IM
; Registers: All
ldirvm:
                ex      de,hl
                ld      a,(SCRMOD)
                cp      4
                jr      nc,ldirvm_new
                call    setwrt
                call    ldirvm_cont
ldir_sc03:      ld      c,b             ; SCREEN 0-3: BC := 0, as on MSX
                or      a               ; F: Z and P/V (A is 0 here)
                ret
ldirvm_new:
                call    nsetwr
ldirvm_cont:
                ex      de,hl
                dec     bc
                inc     c
                ld      a,b
                ld      b,c
                inc     a
                ld      c,VDP_DATA
ldirvm_lp:
                otir
                dec     a
                jr      nz,ldirvm_lp
                ; Note: Without this, Quinpl shows glitches.
                ; TODO: Investigate why.
                ex      de,hl
                ret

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
; $0084 CALPAT
; Returns the address of a sprite pattern in the sprite pattern table.
; Input:     A  = pattern number
; Output:    HL = address
;            DE = offset of the pattern in the table
;            A  = the pattern size in bytes (8 or 32)
;            Z-flag set for 8x8 sprites
; Changes:   AF, DE, HL
calpat:
                ld      h,0
                ld      l,a
                add     hl,hl
                add     hl,hl
                add     hl,hl
                call    gspsiz
                jr      nc,calpat_8
                add     hl,hl
                add     hl,hl
calpat_8:       ex      de,hl
                ld      hl,(PATBAS)
                cp      8               ; Z: 8x8 sprites (A = 8 or 32); S, P/V clear
                add     hl,de           ; H, C and bits 3 and 5 from the add
                ret

;------------------------------
; $0087 CALATR
; Returns the address of a sprite in the sprite attribute table.
; Input:     A  = sprite number
; Output:    HL = address
;            DE = offset of the sprite in the table
; Changes:   F, DE, HL
calatr:
                ld      l,a
                ld      h,0
                add     hl,hl
                add     hl,hl
                ex      de,hl
                ld      hl,(ATRBAS)
                add     hl,de
                ret

;------------------------------
; $008A GSPSIZ
; Returns the current sprite-size in bytes.
; Output:    A  = sprite-size in bytes
;            CF = set when size is 16x16, otherwise reset
; Changes:   AF
gspsiz:
                ld      a,(RG1SAV)
                rrca
                rrca
                ld      a,8
                ret     nc
                ld      a,32
                ret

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

;--------------------------------
; 0165h CHKNEW
; Is the current screen mode a bitmap mode?
; Output:  Carry flag clear if current screen mode is SCREEN 5 or higher.
; Changes: F
chknew:
                push    hl
                ld      h,a
                ld      a,(SCRMOD)
                cp      5
                ld      a,h
                pop     hl
                ret

;--------------------------------
; 016Bh BIGFIL
; Fills VRAM with a fixed value.
; Like FILVRM, but supports 128K of VRAM.
; Input:   HL = VRAM start address
;    (ACPAGE) = active VRAM page
;          BC = number of bytes to fill
;          A  = value to fill VRAM with
; Changes: AF, BC
bigfil:
                push    af
                call    nsetwr
                dec     bc
                inc     c
                ld      a,b
                ld      b,c
                ld      c,a
                inc     c
                pop     af
                di
bigfil_lp:
                out     (VDP_DATA),a
                djnz    bigfil_lp
                dec     c
                jr      nz,bigfil_lp
                ei
                ret

;--------------------------------
; 016Eh NSETRD, 0171h NSETWR
; Set the VRAM address to read / to write, as SETRD and SETWRT do for 14 bits
; Input:   HL = VRAM address
;    (ACPAGE) = active VRAM page, in every mode
; Changes: AF
; Note: The address wraps within 64K.
nsetrd:
                call    nset_addr
                jr      nset_high
nsetwr:
                call    nset_addr
                or      $40
nset_high:
                out     (VDP_ADDR),a    ; A13..A8
                ei
                ret

; Output : A = A13..A8, not sent yet; interrupts disabled
nset_addr:
                push    hl
                ld      a,(ACPAGE)
                or      a
                jr      z,nset_send
                push    de
                ex      de,hl
                ld      h,a
                ld      l,0             ; 64K a page
                ld      a,(SCRMOD)
                cp      7
                jr      nc,nset_add
                srl     h
                rr      l               ; 32K
                cp      5
                jr      nc,nset_add
                srl     h
                rr      l               ; 16K
                or      a
                jr      nz,nset_add
                srl     h
                rr      l               ; 8K: 80 columns
                ld      a,(LINLEN)
                cp      41
                jr      nc,nset_add
                srl     h
                rr      l               ; 4K
nset_add:                               ; HL = the page's address / 256
                ld      a,l
                add     a,d
                ld      d,a
                rr      h               ; CF = A16
                ex      de,hl
                pop     de
nset_send:                              ; CF, HL = the address
                ld      a,h
                rla
                rla
                rla
                and     7               ; A16 A15 A14
                di
                out     (VDP_ADDR),a
                ld      a,$8E
                out     (VDP_ADDR),a    ; R#14
                ld      a,l
                out     (VDP_ADDR),a    ; A7..A0
                ld      a,h
                and     $3F
                pop     hl
                ret

;--------------------------------
; 0174h NRDVRM
; Read a byte from VRAM.
; Leaves the VRAM in read mode at the byte after the one read.
; Like RDVRM, but supports 128K of VRAM.
; Input:   HL = VRAM address
;    (ACPAGE) = active VRAM page
; Output:   A = the byte read
nrdvrm:
                call    nsetrd
                in      a,(VDP_DATA)
                ret

;--------------------------------
; 0177h NWRVRM
; Write a byte to VRAM.
; Leaves the VRAM in write mode at the byte after the one written.
; Like WRTVRM, but supports 128K of VRAM.
; Input:   HL = VRAM address
;    (ACPAGE) = active VRAM page
;           A = the byte to write
nwrvrm:
                push    af
                call    nsetwr
                pop     af
                out     (VDP_DATA),a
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

; $0105 GETPAT
; Function : Returns current pattern of a character
; Input    : A  - ASCII code of character
; Output   : Pattern in PATWRK starting from address #FC40
; Registers: All
; Remark   : Same as routine in MSX1-BIOS, but there it doesn't exist as
;            a BIOS-call
getpat:
                ld      bc,(CGPNT+1)
                ld      l,a
                ld      h,0
                add     hl,hl
                add     hl,hl
                add     hl,hl
                add     hl,bc
                ld      b,8
                ld      de,PATWRK
getpat_loop:
                call    font_byte
                ld      (de),a
                inc     de
                inc     hl
                djnz    getpat_loop
                ret

; Input    : HL - an address in the slot in CGPNT
; Output   : A - the byte there; interrupts are off
; Registers: F
font_byte:
                push    bc
                push    de
                ld      a,(CGPNT)
                call    rdslt
                pop     de
                pop     bc
                ret

;--------------------------------
; $010E SCALXY
; Function : Clips a coordinate to the screen
; Input    : BC - X, DE - Y
; Output   : BC, DE - the coordinate; a negative one becomes 0, one beyond
;                     the last pixel becomes that pixel: X 255 (SCREEN 6, 7:
;                     511), Y 191 (SCREEN 5-8: 211); in SCREEN 3 both are
;                     then divided by 4, into blocks of 4x4 pixels
;            A      - $80 if nothing was clipped, else 0; C set likewise
; Registers: AF, BC, DE
scalxy:
                push    hl
                ld      h,1             ; nothing clipped yet
                ld      a,(SCRMOD)
                cp      5
                ld      a,191
                jr      c,scalxy_y
                ld      a,211
scalxy_y:
                inc     d
                dec     d
                jr      nz,scalxy_yclip ; negative, or beyond 255
                cp      e
                jr      nc,scalxy_x     ; up to the last row
scalxy_yclip:
                bit     7,d
                ld      d,0
                ld      h,d             ; clipped
                ld      e,a
                jr      z,scalxy_x
                ld      e,d             ; negative: 0
scalxy_x:
                ld      a,(SCRMOD)
                sub     6
                cp      2
                sbc     a,a
                neg                     ; A = 1 in SCREEN 6 and 7, else 0
                cp      b
                jr      nc,scalxy_scale ; B up to the last X's high byte
                bit     7,b
                ld      b,a
                ld      c,$FF           ; the last X
                ld      h,0             ; clipped
                jr      z,scalxy_scale
                ld      b,h
                ld      c,h             ; negative: 0
scalxy_scale:
                ; F is part of the result: S, Z and P/V from here
                ld      a,(SCRMOD)
                cp      3
                jr      nz,scalxy_done
                srl     c
                srl     c
                srl     e
                srl     e
scalxy_done:
                ld      a,h
                pop     hl
                rrca                    ; $80 and C: nothing clipped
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
; $0114 FETCHC
; Function : Gets current cursor addresses mask pattern
; Output   : HL - Cursor address
;            A  - Mask pattern
fetchc:
                ld      a,(CMASK)
                ld      hl,(CLOC)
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
