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

; The video routines that are the same in the main ROM and the sub-ROM. The
; rest: video_msx1.asm, video_msx2.asm and video_main.asm in the main ROM,
; video_sub.asm in the sub-ROM.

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
; $004D WRTVRM
; Function : Writes data in VRAM
; Input    : HL - address write
;            A  - value write
; Registers: AF
wrtvrm:
                push    af
        IF VDP = TMS99X8
                di                      ; SETWRT in line: every dot writes a byte or two
                ld      a,l
                out     (VDP_ADDR),a
                ld      a,h
                and     $3F
                or      $40
                out     (VDP_ADDR),a
                ei
                nop                     ; 29 t-states between VRAM accesses
        ELSE
                call    setwrt
        ENDIF
                pop     af
                out     (VDP_DATA),a
                ret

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
        IF MODEL_MSX = MODEL_SUBROM
                ; A font in another subslot of the sub-ROM's own slot, in the RAM for
                ; instance: selecting it here would take the sub-ROM out of page 0, so
                ; the main ROM reads it.
                ld      a,(CGPNT)
                ld      e,a
                ld      a,(EXBRSA)
                xor     e
                and     3               ; the primary slot; the main ROM's may be written without bit 7
                ld      a,e
                jr      nz,font_byte_here
                push    ix
                push    iy
                push    hl
                ld      ix,$000C        ; RDSLT
                ld      iy,(EXPTBL-1)
                call    calslt
                pop     hl
                pop     iy
                pop     ix
                jr      font_byte_done
font_byte_here:
        ELSE
                ld      a,(CGPNT)
        ENDIF
                call    rdslt
font_byte_done:
                pop     de
                pop     bc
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

        IF VDP != TMS99X8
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
        IF MODEL_MSX != MODEL_SUBROM
; $0056 FILVRM for callers outside the BIOS. In SCREEN 0-4 with ACPAGE not 0 it
; fills from ACPAGE * $100 + the fill byte, as on the MSX2 machines (see nset_addr).
filvrm_entry:
                push    de
                ld      e,a
                ld      a,(ACPAGE)
                or      a
                ld      a,e
                jr      z,filvrm_page0
                call    bigfil
                pop     de
                ret
filvrm_page0:
                pop     de              ; and on into filvrm
        ENDIF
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
filvrm_low:                             ; the first 16K, AF pushed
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
bigfil_lp:                              ; with interrupts on: a long fill takes many frames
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
;    (ACPAGE) = active VRAM page, in every mode; the main ROM's differ in
;               SCREEN 0-4, see nset_addr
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
        IF MODEL_MSX != MODEL_SUBROM
; ACPAGE is not checked: bits above the page number are added to H.
;   SCREEN 0-4       : HL, but if ACPAGE is not 0, ACPAGE * $100 + E
;   SCREEN 5, 6      : bit 0 is A15, bit 1 is A16, bits 7-2 add to H
;   SCREEN 7 and up  : bit 0 is A16, bits 7-1 add to H
; SCRMOD 10 goes with SCREEN 5 and 6.
nset_addr:
                push    hl
                ld      a,(SCRMOD)
                cp      5
                jr      nc,nset_bitmap
                ld      a,(ACPAGE)
                or      a               ; C-flag clear: A16
                jr      z,nset_send
                ld      h,a
                ld      l,e
                jr      nset_send
nset_bitmap:
                cp      10
                jr      z,nset_32k
                cp      7
                ld      a,(ACPAGE)
                jr      nc,nset_64k
nset_32k:
                ld      a,(ACPAGE)
                rrca
                and     $80
                add     a,h
                ld      h,a
                ld      a,(ACPAGE)
                srl     a
nset_64k:
                srl     a               ; C-flag: A16
                push    af
                add     a,h
                ld      h,a
                pop     af
        ELSE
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
        ENDIF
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

; Waits until the VDP has finished its command.
; Output   : A = S#2, shifted right
wait_ce:
                ld      a,2
                call    vdpsta
                rra
                jr      c,wait_ce
                ret
        ENDIF

; vim:ts=8:expandtab:filetype=z8a:syntax=z8a:
