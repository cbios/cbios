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
        IF VDP != TMS99X8
                ld      a,c
                or      a
                call    z,wrtvdp_extvid
        ENDIF
                di
                ld      a,b
                out     (VDP_ADDR),a
                ld      a,c
                or      $80
                out     (VDP_ADDR),a
                ei

                push    hl
                ld      hl,RG0SAV
        IF VDP != TMS99X8
                ld      a,c
                cp      8
                jr      c,wrtvdp_sav
        ENDIF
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

        IF VDP != TMS99X8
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
        ENDIF

;--------------------------------
; $004A RDVRM
; Function : Reads the content of VRAM
; Input    : HL - address read
; Output   : A  - value which was read
; Registers: AF
rdvrm:
                call    setrd
        IF VDP = TMS99X8
                ; wait (at least) 29 t-states between VRAM accesses;
                ; an AND, as it leaves F with H set
                and     $FF
        ENDIF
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
        IF VDP != TMS99X8
                xor     a
                out     (VDP_ADDR),a
                ld      a,128+14
                out     (VDP_ADDR),a
        ENDIF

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
        IF VDP != TMS99X8
                xor     a
                out     (VDP_ADDR),a
                ld      a,128+14
                out     (VDP_ADDR),a
        ENDIF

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
        IF VDP = TMS99X8
                call    setwrt
        ELSE
                ld      a,(SCRMOD)
                cp      5
                jr      nc,filvrm_new
                call    setwrt
                jr      filvrm_cont
filvrm_new:
                call    nsetwr
filvrm_cont:
        ENDIF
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
        IF VDP = TMS99X8
                push    af              ; MSX1 returns F as it came
        ELSE
                scf                     ; MSX2 returns F = $43: Z, N and C
        ENDIF
filvrm_lp:
                out     (VDP_DATA),a
        IF VDP = TMS99X8
                ; wait (at least) 29 t-states between VRAM accesses
                dec b
                jr      nz,filvrm_lp
        ELSE
                djnz    filvrm_lp
        ENDIF
                dec     c
                jr      nz,filvrm_lp
        IF VDP = TMS99X8
                pop     af
        ENDIF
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
        IF VDP = TMS99X8
                call    setrd
        ELSE
                ld      a,(SCRMOD)
                cp      4
                jr      nc,ldirmv_new
                call    setrd
                call    ldirmv_cont
                jr      ldir_sc03
ldirmv_new:
                call    nsetrd
ldirmv_cont:
        ENDIF
                ex      de,hl
                dec     bc
                inc     c
                ld      a,b
                ld      b,c
                inc     a
                ld      c,VDP_DATA
ldirmv_lp:
        IF VDP = TMS99X8
                ; wait (at least) 29 t-states between VRAM accesses
                ini
                jp nz, ldirmv_lp
        ELSE
                inir
        ENDIF
                dec     a
                jr      nz,ldirmv_lp
        IF VDP = TMS99X8
                jr      ldir_tail       ; BC := 0, F, HL := VRAM start
        ELSE
                ex      de,hl           ; HL := VRAM start, DE := memory end
                ret
        ENDIF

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
        IF VDP = TMS99X8
                call    setwrt
        ELSE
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
        ENDIF
                ex      de,hl
                dec     bc
                inc     c
                ld      a,b
                ld      b,c
                inc     a
                ld      c,VDP_DATA
ldirvm_lp:
        IF VDP = TMS99X8
                ; wait (at least) 29 t-states between VRAM accesses
                outi
                jp nz, ldirvm_lp
        ELSE
                otir
        ENDIF
                dec     a
                jr      nz,ldirvm_lp
        IF VDP = TMS99X8
ldir_tail:      ld      c,b             ; BC := 0
                or      a               ; F: Z and P/V (A is 0 here)
        ENDIF
                ; Note: Without this, Quinpl shows glitches.
                ; TODO: Investigate why.
                ex      de,hl
                ret

;----------------------------------
; $005F CHGMOD  Changes screen mode
; Function : Switches to given screenmode
; Input    : A  - screen mode
; Registers: All
chgmod:
        IF CALL_SUB = YES
                cp      9
                ret     nc              ; no such screen mode: nothing
                push    ix
                ld      ix,$00d1
                jp      init_text_sub
        ELSE

        IF VDP = TMS99X8
                ; 4..$80 is SCREEN 3, $81..$FF SCREEN 0.
                cp      4
                jr      c,chgmod_mode
                sub     $81
                sbc     a,a
                and     3
chgmod_mode:
        ELSE
                ; Ignore a non-existing screen mode.
                cp      9
                ret     nc
        ENDIF
                ; Redirect to initialisation routine.
                ld      hl,chgmod_tbl
                jp      jump_table
chgmod_tbl:
                dw      initxt          ; SCREEN0
                dw      init32          ; SCREEN1
                dw      inigrp          ; SCREEN2
                dw      inimlt          ; SCREEN3
        IF VDP != TMS99X8
                dw      init_sc4        ; SCREEN4
                dw      init_sc5        ; SCREEN5
                dw      init_sc6        ; SCREEN6
                dw      init_sc7        ; SCREEN7
                dw      init_sc8        ; SCREEN8
        ENDIF

; TODO: Now that we rewrite most regs at the end of CHGMOD,
;       the ini* routines can just update RG?SAV instead of calling wrtvdp.
chgmod_finish:
                ; Generic state resets.
        IF VDP != TMS99X8
                ; The aspect ratio: ASPCT1, ASPCT2 = $100, $100; in
                ; SCREEN 6 and 7 (512 pixels wide) $200, $80.
                ld      a,(SCRMOD)
                ld      hl,$0100
                ld      d,h
                ld      e,l
                sub     6
                cp      2
                jr      nc,chgmod_finish_aspect
                add     hl,hl
                ld      e,$80
                dec     d
chgmod_finish_aspect:
                ld      (ASPCT1),hl
                ld      (ASPCT2),de

                ld      hl,RG1SAV
                res     7,(hl)          ; bit 7 has no use on MSX2
                set     5,(hl)          ; VDP interrupt on

                ld      hl,RG8SAV+9-8
                ld      a,(SCRMOD)
                cp      5
                jr      nc,chgmod_finish_lines_212
                res     7,(hl)          ; 192 lines mode
                jr      chgmod_finish_lines_end
chgmod_finish_lines_212:
                set     7,(hl)          ; 212 lines mode
chgmod_finish_lines_end:
                ; Turn off page blinking.
                xor     a
                ld      (RG8SAV+13-8),a
                ; Reset vertical scrolling.
                xor     a
                ld      (RG8SAV+23-8),a
        ENDIF

                ; Write new values from system RAM to the VDP.
                di
                ; Write R#0 - R#7.
                ld      hl,RG0SAV
                ld      bc,8 * $100 + VDP_ADDR
                ld      d,$80
chgmod_finish_lp:
                outi
                ld      a,b
                out     (c),d
                inc     d
                or      a
                jr      nz,chgmod_finish_lp

        IF VDP != TMS99X8
                ; Setup indirect access to R#8, auto-increment.
                ld      a,8
                out     (VDP_ADDR),a
                ld      a,$80 + 17
                out     (VDP_ADDR),a
                ; Write R#8 - R#14.
                ld      hl,RG8SAV
                ld      bc,7 * $100 + VDP_REGS
                otir
                ; Skip these registers:
                inc     hl              ; R#15: status register selection
                inc     hl              ; R#16: palette index register
                inc     hl              ; R#17: indirect register access
                ; Setup indirect access to R#18, auto-increment.
                ld      a,18
                out     (VDP_ADDR),a
                ld      a,$80 + 17
                out     (VDP_ADDR),a
                ; Write R#18 - R#23.
                ld      bc,6 * $100 + VDP_REGS
                otir
        ENDIF
                ei
                jp      enascr
        ENDIF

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
        IF MODEL_MSX = MODEL_SUBROM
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
        ENDIF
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
        IF MODEL_MSX = MODEL_SUBROM
                ld      a,d
                cp      1                       ; Cy: SCRMOD 0
        ELSE
                ld      a,(SCRMOD)
                ld      d,a
                dec     a
                rla                             ; Cy: SCRMOD 0 or $81-$FF
        ENDIF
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

;--------------------------------
; $0069 CLRSPR
; Function : Initialises all sprites
; Input    : SCRMOD
; Registers: All
clrspr:
                ld      a,(RG1SAV)      ; R#1 as RG1SAV says
                call    wrtvdp_r1

; Clear sprite pattern generator table first: where it overlaps the
; attribute table, the attributes stay.
                ld      hl,(PATBAS)
                ld      bc,256 * 8
                xor     a
        IF VDP = TMS99X8
                call    filvrm
        ELSE
                call    bigfil
        ENDIF

; Clear sprite attribute table, also in SCREEN 0.
        IF VDP = TMS99X8
                jp      clrspr_attr_spritemode1 ; MSX1: mode 1 for any SCRMOD
        ELSE
                call    clrspr_attr

; Clear sprite colour table.
                ld      a,(SCRMOD)
                cp      4               ; sprite mode 2?
                ret     c
        IF CALL_SUB = NO
                jr      clrspr_col

;--------------------------------
; Set up the sprites of SCREEN 4-8: attributes, then colours.
clrspr_spritemode2:
                call    clrspr_attr_spritemode2
        ENDIF

; Fill the sprite colour table, $200 bytes before ATRBAS, with FORCLR.
clrspr_col:
                ld      hl,(ATRBAS)
                dec     h
                dec     h               ; HL = (ATRBAS) - $200
                ld      bc,32 * 16
                ld      a,(FORCLR)
                and     $0F
                jp      bigfil
        ENDIF

;--------------------------------
; Clear sprite attribute table.
        IF VDP != TMS99X8
clrspr_attr:
                ld      a,(SCRMOD)
                cp      4
                jr      c,clrspr_attr_spritemode1

; Note: This label is called directly by external routines.
clrspr_attr_spritemode2:
                ld      l,217           ; Y coordinate
                jr      clrspr_attr_spritemode_start
        ENDIF

; Note: This label is called directly by external routines.
; Out: E = FORCLR, D kept, HL = ATRBAS + $80, BC = $0020 or $0080.
clrspr_attr_spritemode1:
                ld      l,209           ; Y coordinate

clrspr_attr_spritemode_start:
                ld      a,(FORCLR)
                ld      e,a
                push    de
                ld      d,l             ; D = Y coordinate
                ld      hl,(ATRBAS)
        IF VDP = TMS99X8
                call    setwrt
        ELSE
                call    nsetwr
        ENDIF
                ld      bc,$2000        ; B = 32 = counter, C = pattern index
                di
clrspr_attr_lp:
                ld      a,d
                out     (VDP_DATA),a    ; Y coordinate
                inc     hl              ; wait between VRAM accesses: at least
                inc     hl              ; 29 t-states on MSX1, less on MSX2
        IF VDP = TMS99X8
                nop
                nop
        ENDIF
                in      a,(VDP_DATA)    ; skip the X coordinate: it is kept
                ld      a,c
                inc     hl              ; wait (at least) 29 t-states between VRAM
                inc     hl              ; accesses; on MSX2 the read needs it too
                nop                     ; (SCREEN 0 has the fewest access slots)
                out     (VDP_DATA),a    ; pattern number
                inc     c
                call    gspsiz
                jr      nc,clrspr_attr_8
                inc     c
                inc     c
                inc     c
clrspr_attr_8:
                ld      a,e
                out     (VDP_DATA),a    ; color
                djnz    clrspr_attr_lp
                pop     de
                ei
                ret

;--------------------------------
; $006C INITXT
; Function : Switch to SCREEN 0
; Input    : TXTNAM, TXTCGP
; Output   : NAMBAS, CGPBAS, LINLEN, SCRMOD, OLDSCR
; Registers: All
initxt:
        IF CALL_SUB = YES
                push    ix
                ld      ix,$00d5 ; INIT
                jr      init_text_sub
        ELSE
                ; Disable video output.
                call    disscr

                ; New screen mode.
                ld      a,$00
                ld      (SCRMOD),a
                ld      (OLDSCR),a

        IF VDP != TMS99X8
                ; No VRAM pages.
                xor     a
                ld      (DPPAGE),a
                ld      (ACPAGE),a
        ENDIF

                ; Line length.
                ld      a,(LINL40)
                ld      (LINLEN),a

                ; Cursor position: top-left.
                ld      a,1
                ld      (CSRY),a
                ld      (CSRX),a

                ; Table base addresses.
                ld      hl,(TXTNAM)     ; name table
                ld      (NAMBAS),hl
                ld      hl,(TXTCGP)     ; pattern table
        IF VDP != TMS99X8
                ld      a,(LINLEN)
                cp      41
                jr      c,initxt_width40
                ld      hl,$1000
initxt_width40:
        ENDIF
                ld      (CGPBAS),hl     ; ATRBAS and PATBAS stay as they were

                ; Update VDP regs and VRAM.
                call    chgclr
                call    settxt
        IF COMPILE_FONT != NO
                call    init_font
        ENDIF
                call    cls_screen0
        IF MODEL_MSX = MODEL_SUBROM
                jp      chgmod_finish
        ELSE
; INITXT and INIT32 on MSX1: after the mode is set up, the function key line
; is drawn when it is on.
init_text_finish:
                call    chgmod_finish
                jp      fnksb
        ENDIF
        ENDIF

;--------------------------------
; $006F INIT32
; Function : Switches to SCREEN 1 (text screen with 32*24 characters)
; Input    : T32NAM, T32CGP, T32COL, T32ATR, T32PAT
; Output   : NAMBAS, CGPBAS, LINLEN, SCRMOD, OLDSCR
; Registers: All
init32:
        IF CALL_SUB = YES
                push    ix
                ld      ix,$00d9
; INITXT, INIT32 and CHGMOD on MSX2: the sub-ROM sets the mode up; then, in
; SCREEN 0 and 1, the function key line is drawn when it is on.
init_text_sub:
                call    extrom
                pop     ix
                ld      a,(SCRMOD)
                cp      2
                ret     nc
                jp      fnksb
        ELSE
                ; Disable video output.
                call    disscr

                ld      a,$01           ; SCREEN1
                ld      (SCRMOD),a
                ld      (OLDSCR),a

                ld      a,1
                ld      (CSRY),a
                ld      (CSRX),a

                call    chgclr

                ld      hl,(T32NAM)
                ld      (NAMBAS),hl
                ld      hl,(T32CGP)
                ld      (CGPBAS),hl
                ld      hl,(T32PAT)
                ld      (PATBAS),hl
                ld      hl,(T32ATR)
                ld      (ATRBAS),hl

        IF COMPILE_FONT != NO
                call    init_font
        ENDIF

                ld      a,(LINL32)
                ld      (LINLEN),a

        IF VDP != TMS99X8
                xor     a
                ld      (DPPAGE),a
                ld      (ACPAGE),a
        ENDIF
                call    sett32
        IF VDP = TMS99X8
                call    cls_screen1     ; MSX1: the names, then the sprites
                call    clrspr_attr_spritemode1
        ELSE
                call    clrspr_attr_spritemode1 ; MSX2: the other way round
                call    cls_screen1
        ENDIF
        IF MODEL_MSX = MODEL_SUBROM
                jp      chgmod_finish
        ELSE
                jp      init_text_finish
        ENDIF
        ENDIF

;--------------------------------
; $0072 INIGRP
; Function : Switches to SCREEN 2 (high resolution screen with 256*192 pixels)
; Input    : GRPNAM, GRPCGP, GRPCOL, GRPATR, GRPPAT
; Output   : PATBAS, ATRBAS, SCRMOD; on MSX2 also NAMBAS, CGPBAS
; Registers: All
inigrp:
        IF CALL_SUB = YES
                push    ix
                ld      ix,$00dd
                jp      subrom
        ELSE
                ; Disable video output.
                call    disscr

                ld      a,$02
                ld      (SCRMOD),a

                call    chgclr

                ld      hl,(GRPNAM)
        IF VDP != TMS99X8
                ld      (NAMBAS),hl     ; MSX1 leaves NAMBAS and CGPBAS alone
        ENDIF
                call    setwrt
                ld      b,3
                xor     a
                di
inigrp_lp:
                out     (VDP_DATA),a
                inc     a
                jr      nz,inigrp_lp
                djnz    inigrp_lp
                ei

        IF VDP != TMS99X8
                ld      hl,(GRPCGP)
                ld      (CGPBAS),hl
        ENDIF

                ld      hl,(GRPATR)
                ld      (ATRBAS),hl

                ld      hl,(GRPPAT)
                ld      (PATBAS),hl

        IF VDP != TMS99X8
                xor     a
                ld      (DPPAGE),a
                ld      (ACPAGE),a
        ENDIF
                call    setgrp
                call    cls_screen2     ; the tables, then the sprites
                call    clrspr_attr_spritemode1
                jp      chgmod_finish
        ENDIF

;------------------------------
; $0075 INIMLT
; Function : Switches to SCREEN 3 (multi-color screen 64*48 pixels)
; Input    : MLTNAM, MLTCGP, MLTCOL, MLTATR, MLTPAT
; Output   : PATBAS, ATRBAS, SCRMOD; on MSX2 also NAMBAS, CGPBAS
; Registers: All
inimlt:
        IF CALL_SUB = YES
                push    ix
                ld      ix,$00e1
                jp      subrom
        ELSE
                ; Disable video output.
                call    disscr

                ld      a,$03
                ld      (SCRMOD),a

                call    chgclr

                ld      hl,(MLTNAM)
        IF VDP != TMS99X8
                ld      (NAMBAS),hl     ; MSX1 leaves NAMBAS and CGPBAS alone
        ENDIF
                call    setwrt
                xor     a
                ld      c,6
                di
inimlt_loop1:
                push    af
                ld      e,4
inimlt_loop2:
                push    af
                ld      b,32
inimlt_loop3:
                out     (VDP_DATA),a
                inc     a
                djnz    inimlt_loop3
                pop     af
                dec     e
                jr      nz,inimlt_loop2
                pop     af
                add     a,32
                dec     c
                jr      nz,inimlt_loop1
                ei

        IF VDP != TMS99X8
                ld      hl,(MLTCGP)
                ld      (CGPBAS),hl
        ENDIF
                ld      hl,(MLTATR)
                ld      (ATRBAS),hl
                ld      hl,(MLTPAT)
                ld      (PATBAS),hl

        IF VDP != TMS99X8
                xor     a
                ld      (DPPAGE),a
                ld      (ACPAGE),a
        ENDIF

                call    setmlt
                call    cls_screen3     ; the patterns, then the sprites
                call    clrspr_attr_spritemode1
                jp      chgmod_finish
        ENDIF


; The bits of RG0SAV the SET calls keep: an MSX1 keeps only bit 0 (external
; video), an MSX2 everything but the mode bits M3-M5.
        IF VDP = TMS99X8
R0_KEEP:        equ     $01
        ELSE
R0_KEEP:        equ     $F1
        ENDIF

;------------------------------
; $0078 SETTXT
; Function : Switches to VDP in SCREEN 0 mode
; Input    : TXTNAM, TXTCGP
; Registers: All
settxt:
        IF VDP != TMS99X8
                ld      a,(LINLEN)
                cp      41
                jr      nc,settxt80
        ENDIF

                ld      a,(RG0SAV)
                and     R0_KEEP         ; MSX1: bit 0 only; MSX2: all but M3-M5
                ld      b,a
                ld      c,0
                call    wrtvdp          ; write VDP R#0

                ld      a,(RG1SAV)
                and     $E7             ; MASK 11100111
                or      $10
                ld      b,a
                inc     c
                call    wrtvdp          ; write VDP R#1

                ; Set the VDP base address registers.
                ld      de,TXTNAM
        IF VDP = TMS99X8
                ; MSX1 sets all five, MSX2 only the name and pattern
                ; generator tables.
                jr      set_base_5
        ELSE
                ld      c,2

                xor     a
                call    set_base_address
                inc     de              ; Skip TXTCOL.
                inc     de
                inc     c
                xor     a
                call    set_base_address

                ret
        ENDIF

; Switches VDP to TEXT2 mode (SCREEN 0, WIDTH 80).
        IF VDP != TMS99X8
settxt80:
                ld      a,(RG0SAV)
                and     $F1             ; MASK 11110001
                or      $04
                ld      b,a
                ld      c,0
                call    wrtvdp          ; write VDP R#0

                ld      a,(RG1SAV)
                and     $E7             ; MASK 11100111
                or      $10
                ld      b,a
                inc     c
                call    wrtvdp          ; write VDP R#1

                ; TODO: Use TXT??? or ???BAS for base addresses.
                ; Set the VDP base address registers.
                ld      de,NAMBAS
                ld      c,2

                ld      a,$03
                call    set_base_address
                inc     c
                xor     a
                call    set_base_address

                ret
        ENDIF

;------------------------------
; $007B SETT32
; Function : Switches VDP to SCREEN 1 mode
; Input    : T32NAM, T32COL, T32CGP, T32ATR, T32PAT
; Registers: All
sett32:
                ld      a,(RG0SAV)
                and     R0_KEEP         ; MSX1: bit 0 only; MSX2: all but M3-M5
                ld      b,a
                ld      c,0
                call    wrtvdp          ; write VDP R#0

                ld      a,(RG1SAV)
                and     $E7             ; MASK 11100111
                ld      b,a
                inc     c
                call    wrtvdp          ; write VDP R#1

                ; Set the base address registers.
                ld      de,T32NAM
                jr      set_base_5

;------------------------------
; $007E SETGRP
; Function : Switches VDP to SCREEN 2 mode
; Input:     GRPNAM, GRPCOL, GRPCGP, GRPATR, GRPPAT
; Registers: All
setgrp:
                ld      a,(RG0SAV)
        IF VDP != TMS99X8
                and     $F1             ; MSX2: clear M3-M5; MSX1 keeps every bit
        ENDIF
                or      $02             ; M3 = 1
                ld      b,a
                ld      c,0
                call    wrtvdp          ; write VDP R#0

                ld      a,(RG1SAV)
                and     $E7             ; MASK 11100111
                ld      b,a
                inc     c
                call    wrtvdp          ; write VDP R#1

                ; Set the base address registers. This works because GRPNAM,
                ; GRPCOL, GRPCGP, GRPATR and GRPPAT are in same order as the
                ; VDP base address registers.
                ld      de,GRPNAM
                ld      c,2

                xor     a
                call    set_base_address
                ld      a,$7F
                call    set_base_address
                ld      a,$03
                call    set_base_address
                xor     a
                call    set_base_address
                xor     a
                call    set_base_address

                ret

;------------------------------
; $0081 SETMLT
; Function : Switches VDP to SCREEN 3 mode
; Input    : MLTNAM, MLTCGP, MLTCOL, MLTATR, MLTPAT
; Registers: All
setmlt:
                ld      a,(RG0SAV)
                and     R0_KEEP         ; MSX1: bit 0 only; MSX2: all but M3-M5
                ld      b,a
                ld      c,0
                call    wrtvdp

                ld      a,(RG1SAV)
                and     $E7
                or      $08             ; M2 = 1
                ld      b,a
                inc     c
                call    wrtvdp

                ; Set the base address registers.
                ; TODO: Should we ignore MLTCOL?
                ld      de,MLTNAM
                ; fall through

;------------------------------
; Set the VDP base address registers R#2 to R#6 from a table of five
; addresses, in the order of the registers: name, colour, pattern
; generator, sprite attribute and sprite pattern generator table.
; Input:     DE = pointer to the table (xxxNAM)
; Changes:   AF, BC, DE, HL
set_base_5:
                ld      c,2
set_base_5_lp:
                xor     a
                call    set_base_address
                ld      a,c
                cp      7
                jr      nz,set_base_5_lp
                ret

;------------------------------
; Get an address from a base address table, convert it into a register value,
; and set the corresponding VDP base address register.
; Input:     DE = pointer to a base address table
;             C = VDP base address register
;             A = OR-mask over the converted address
; Output:    DE = DE + 2
;             C =  C + 1
; Changes:   AF, B, HL
set_base_address:
                push    de
                push    af

                ; Get the shift value.
                ld      hl,set_base_address_table
                ld      b,0
                add     hl,bc
                ld      b,(hl)

                ; Get the address from (HL) to HL.
                ex      de,hl
                ld      a,(hl)
                inc     hl
                ld      h,(hl)
                ld      l,a

                ; Shift it to left in register A. After this A contains the
                ; converted address.
                xor     a
set_base_address_loop:
                add     hl,hl
                adc     a,a
                djnz    set_base_address_loop
                ld      b,a

                ; Set the base address register.
                pop     af
                or      b
                ld      b,a
                call    wrtvdp

                ; Increase pointer and register number.
                pop     de
                inc     de
                inc     de
                inc     c

                ret

set_base_address_table:
                db      $00,$00,$06,$0A,$05,$09,$05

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
        IF VDP != TMS99X8
                call    chknew
                jr      nc,grpprt_end
        ENDIF
                ld      (hl),0
grpprt_end:
                pop     bc
                pop     de
                pop     hl
                pop     af
                ret

grpprt_char:
        IF VDP != TMS99X8
                ld      c,a
                call    chknew
                jr      nc,grpprt_sc5
                ld      a,c
        ENDIF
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

        IF VDP != TMS99X8
grpprt_sc5:
                pop     bc
                pop     de
                pop     hl
                pop     af
          IF CALL_SUB = YES
                push    ix
                ld      ix,$0089
                jp      subrom
          ELSE
                ret
          ENDIF
        ENDIF

; Output   : A - the step of GRPPRT: 8 in SCREEN 2 and 4-8, 32 in SCREEN 0, 1
;                and 3, where a glyph pixel is a 4x4 block
; Registers: AF
grpprt_step:
                ld      a,(SCRMOD)
        IF VDP != TMS99X8
                xor     2
                dec     a               ; SCREEN 0, 1, 3: 1, 2, 0
                cp      3
                ld      a,8
                ret     nc
        ELSE
                cp      2               ; MSX1: SCREEN 0-3 only
                ld      a,8
                ret     z
        ENDIF
                ld      a,32
                ret

;--------------------------------
; 0165h CHKNEW
; Is the current screen mode a bitmap mode?
; Output:  Carry flag set if current screen mode is SCREEN 5 or higher.
; Changes: AF
chknew:
                ld      a,(SCRMOD)
                cp      5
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

        IF MODEL_MSX = MODEL_SUBROM
; The sub-ROM's NSETRD and NSETWR: set the VRAM address to read or write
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
                push    de
                ex      de,hl
                ld      hl,(ACPAGE)     ; L = the page
                ld      a,(SCRMOD)
                cp      7
                jr      nc,nset_64k
                cp      5
                jr      nc,nset_32k
                or      a
                jr      nz,nset_16k
                ld      a,(LINLEN)
                cp      41
                jr      c,nset_4k
                jr      nset_8k
nset_64k:
                add     hl,hl
nset_32k:
                add     hl,hl
nset_16k:
                add     hl,hl
nset_8k:
                add     hl,hl
nset_4k:
                add     hl,hl
                add     hl,hl
                add     hl,hl
                add     hl,hl           ; HL = the page's address / 256
                ld      a,l
                add     a,d
                ld      d,a
                rr      h               ; CF = A16
                rla
                rla
                rla
                and     7               ; A16 A15 A14
                di
                out     (VDP_ADDR),a
                ld      a,$8E
                out     (VDP_ADDR),a    ; R#14
                ld      a,e
                out     (VDP_ADDR),a    ; A7..A0
                ld      a,d
                and     $3F
                pop     de
                pop     hl
                ret

        ELSE
;--------------------------------
; 016Eh NSETRD
; Set VRAM address and read mode.
; Like SETRD, but supports 128K of VRAM.
; Input:   HL = VRAM address
;    (ACPAGE) = active VRAM page
; Changes: AF
; Note: If an odd-numbered 32K page is active and HL >= $8000,
;       16-bit wrap around occurs.
nsetrd:
                call    nset_addr
                ld      a,h
                and     $3F
                out     (VDP_ADDR),a    ; A13..A8
                ei
                ret

;--------------------------------
; 0171h NSETWR
; Set VRAM address and write mode.
; Like SETWRT, but supports 128K of VRAM.
; Input:   HL = VRAM address
;    (ACPAGE) = active VRAM page
; Changes: AF
; Note: If an odd-numbered 32K page is active and HL >= $8000,
;       16-bit wrap around occurs.
nsetwr:
                call    nset_addr
                ld      a,h
                and     $3F
                or      $40
                out     (VDP_ADDR),a    ; A13..A8
                ei
                ret

nset_addr:
                ld      a,(ACPAGE)
                or      a
                jr      z,nset_32k

                ld      a,(SCRMOD)
                cp      5
                jp      c,setwrt
                cp      7
                ld      a,(ACPAGE)
                jr      c,nset_32k      ; SCREEN5/6 -> 32K pages
                add     a,a             ; SCREEN7/8 -> 64K pages
nset_32k:       push    hl
                and     $03             ; A  =  0   0   0   0   0   0   P1  P0
                rrca
                ld      l,a             ; L  =  P0  0   0   0   0   0   0   P1
                and     $80             ; A  =  P0  0   0   0   0   0   0   0
                xor     h               ; A  = A15 A14 A13 A12 A11 A10  A9  A8
                rla                     ; CF = A15
                rl      l               ; L  =  0   0   0   0   0   0   P1 A15
                rla                     ; CF = A14
                ld      a,l
                rla                     ; A  =  0   0   0   0   0   P1 A15 A14
                di
                out     (VDP_ADDR),a    ; A16..A14
                ld      a,$8E
                out     (VDP_ADDR),a    ; R#14
                pop     hl
                ld      a,l
                out     (VDP_ADDR),a    ; A7..A0
                ret
        ENDIF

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


; VDP routines which only exist in sub rom, but are useful for C-BIOS internal
; use as well:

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

        IF COMPILE_FONT != NO
        IF MODEL_MSX != MODEL_SUBROM
                ld      hl,B_Font
                ld      de,$0800
                ld      bc,$0800
                call    ldirvm
        ELSE
                ld      hl,$1BBF
                ld      de,$0800
                ld      bc,$0800
                ld      iy,(EXPTBL-1)
                ld      ix,$005C
                call    calslt
                ei
        ENDIF
        ENDIF
                ret

; TODO: Is it safe to enable this on MSX1 machines?
;       Or can we autodetect the VDP?
        IF VDP != TMS99X8
                ; Write colour burst settings.
                ld      bc,$0014        ; B = $00, C = 20
                call    wrtvdp          ; VDP R#20
                ld      bc,$3B15        ; B = $3B, C = 21
                call    wrtvdp          ; VDP R#21
                ld      bc,$0516        ; B = $05, C = 22
                call    wrtvdp          ; VDP R#22
        ENDIF

                ret

        IF COMPILE_FONT != NO
;------------------------------
; Initialise font.
; Uploads font to VRAM address specified by CGPBAS.
init_font:
        IF MODEL_MSX != MODEL_SUBROM
                ld      hl,B_Font
                ld      de,(CGPBAS)
                ld      bc,$0800
                jp      ldirvm
        ELSE
                ld      hl,$1BBF  ; == B_Font
                ld      de,(CGPBAS)
                ld      bc,$0800
                ld      iy,(EXPTBL-1)
                ld      ix,$005C
                call    calslt
                ei
                ret
        ENDIF
        ENDIF

        IF CALL_SUB = NO
        IF VDP != TMS99X8
;------------------------------
; Initialise SCREEN4 (graphic 3).
init_sc4:
; TODO: Try to reduce code duplication from inigrp.
                ; Disable video output.
                call    disscr

                ld      a,$04
                ld      (SCRMOD),a
                ld      hl,0
                ld      (DPPAGE),hl     ; and ACPAGE

                call    chgclr

                ld      hl,(GRPNAM)
                ld      (NAMBAS),hl
                call    setwrt
                ld      b,3
                xor     a
                di
init_sc4_lp:
                out     (VDP_DATA),a
                inc     a
                jr      nz,init_sc4_lp
                djnz    init_sc4_lp
                ei

                ld      hl,(GRPCGP)
                ld      (CGPBAS),hl

                ld      hl,$1E00        ; past SCREEN 4's sprite colours
                ld      (ATRBAS),hl

                ld      hl,(GRPPAT)
                ld      (PATBAS),hl

                ld      a,(RG0SAV)
                and     $F1             ; MASK 11110001
                or      $04             ; M4 = 1
                ld      b,a
                ld      c,0
                call    wrtvdp          ; write VDP R#0

                ld      a,(RG1SAV)
                and     $E7             ; MASK 11100111
                ld      b,a
                inc     c
                call    wrtvdp          ; write VDP R#1

                ; TODO: This should be done for SCREEN2 as well,
                ;       but on MSX1 this reg doesn't exist.
                ld      bc,$000E        ; B = $00, C = 14
                call    wrtvdp          ; VDP R#14

                ; Set the VDP base address registers.
                ld      de,GRPNAM
                ld      c,2

                xor     a
                call    set_base_address
                ld      a,$7F
                call    set_base_address
                ld      a,$03
                call    set_base_address
                ld      de,ATRBAS
                ld      a,$03
                call    set_base_address
                ld      de,GRPPAT
                xor     a
                call    set_base_address

                ; TODO: This should be done for SCREEN2 as well,
                ;       but on MSX1 these regs don't exist.
                ld      hl,RG8SAV+10-8
                ld      (hl),0          ; VDP R#10
                inc     hl
                ld      (hl),0          ; VDP R#11

                ld      bc,$000E        ; B = $00, C = 14
                call    wrtvdp          ; VDP R#14

                call    cls_screen2     ; the tables, then the sprites
                call    clrspr_spritemode2
                jp      chgmod_finish


;------------------------------
;Initializes SCREEN 5
init_sc5:
                ; Disable video output.
                call    disscr

                ld      a,$05
                ld      (SCRMOD),a

                call    chgclr

                ld      a,(RG0SAV)
                and     $F1             ; MASK 11110001
                or      $06             ; M4,M3 = 1
                ld      b,a             ; B = R#0 data
                ld      c,0
                call    wrtvdp          ; VDP R#0

                ld      a,(RG1SAV)
                and     $E7             ; MASK 11100111
                or      $20             ; doesn't stop interrupt
                ld      b,a
                inc     c
                call    wrtvdp          ; VDP R#1

                ld      hl,$0000
                ld      (NAMBAS),hl
                ld      hl,$7800
                ld      (PATBAS),hl
                ld      hl,$7600
                ld      (ATRBAS),hl

                xor     a
                ld      (DPPAGE),a
                ld      (ACPAGE),a
                ld      bc,$1F02        ; B = $1F, C = 2
                call    wrtvdp          ; VDP R#2

                ; Set sprite attribute table base.
                ld      bc,$EF05        ; B = $EF, C = 5
                call    wrtvdp          ; VDP R#5
                ld      bc,$000B        ; B = $00, C = 11
                call    wrtvdp          ; VDP R#11

                ; Set sprite pattern table base.
                ld      bc,$0F06        ; B = $0F, C = 6
                call    wrtvdp          ; VDP R#6

                call    clrspr_spritemode2
                call    cls_screen5
                jp      chgmod_finish

;------------------------------
; Initialise SCREEN6 (graphic 5).
init_sc6:
                ; Disable video output.
                call    disscr

                ld      a,$06
                ld      (SCRMOD),a

                call    chgclr

                ld      a,(RG0SAV)
                and     $F1             ; MASK 11110001
                or      $08             ; M5 = 1
                ld      b,a             ; B = R#0 data
                ld      c,0
                call    wrtvdp          ; VDP R#0

                ld      a,(RG1SAV)
                and     $E7             ; MASK 11100111
                ld      b,a
                inc     c
                call    wrtvdp          ; VDP R#1

                ld      hl,$0000
                ld      (NAMBAS),hl
                ld      hl,$7800
                ld      (PATBAS),hl
                ld      hl,$7600
                ld      (ATRBAS),hl

                xor     a
                ld      (DPPAGE),a
                ld      (ACPAGE),a
                ld      bc,$1F02        ; B = $1F, C = 2
                call    wrtvdp          ; VDP R#2

                ; Set sprite attribute table base.
                ld      bc,$EF05        ; B = $EF, C = 5
                call    wrtvdp          ; VDP R#5
                ld      bc,$000B        ; B = $00, C = 11
                call    wrtvdp          ; VDP R#11

                ; Set sprite pattern table base.
                ld      bc,$0F06        ; B = $0F, C = 6
                call    wrtvdp          ; VDP R#6

                call    clrspr_spritemode2
                call    cls_screen6
                jp      chgmod_finish

;------------------------------
; Initialise SCREEN7 (graphic 6).
init_sc7:
                ; Disable video output.
                call    disscr

                ld      a,$07
                ld      (SCRMOD),a

                call    chgclr

                ld      a,(RG0SAV)
                and     $F1             ; MASK 11110001
                or      $0A             ; M5,M3 = 1
                ld      b,a             ; B = R#0 data
                ld      c,0
                call    wrtvdp          ; VDP R#0

                ld      a,(RG1SAV)
                and     $E7             ; MASK 11100111
                ld      b,a             ; B = R#1 data
                inc     c
                call    wrtvdp          ; VDP R#1

                ld      hl,$0000
                ld      (NAMBAS),hl
                ld      hl,$F000
                ld      (PATBAS),hl
                ld      hl,$FA00
                ld      (ATRBAS),hl

                xor     a
                ld      (DPPAGE),a
                ld      (ACPAGE),a
                ld      bc,$1F02        ; B = $1F, C = 2
                call    wrtvdp          ; write VDP R#2

                ; Set sprite attribute table base.
                ld      bc,$F705        ; B = $F7, C = 5
                call    wrtvdp          ; write VDP R#5
                ld      bc,$010B        ; B = $01, C = 11
                call    wrtvdp          ; write VDP R#11

                ; Set sprite pattern table base.
                ld      bc,$1E06        ; B = $1E, C = 6
                call    wrtvdp          ; write VDP R#6

                call    clrspr_spritemode2
                call    cls_screen7
                jp      chgmod_finish

;------------------------------
; Initialise SCREEN8 (graphic 7).
init_sc8:
                ; Disable video output.
                call    disscr

                ld      a,$08
                ld      (SCRMOD),a

                call    chgclr

                ld      a,(RG0SAV)
                or      $0E             ; M5,M4,M3 = 1
                ld      b,a             ; B = R#0 data
                ld      c,0
                call    wrtvdp          ; VDP R#0

                ld      a,(RG1SAV)
                and     $E7             ; MASK 11100111
                ld      b,a             ; B = R#1 data
                inc     c
                call    wrtvdp          ; VDP R#1

                ld      hl,$0000
                ld      (NAMBAS),hl
                ld      hl,$F000
                ld      (PATBAS),hl
                ld      hl,$FA00
                ld      (ATRBAS),hl

                xor     a
                ld      (DPPAGE),a
                ld      (ACPAGE),a
                ld      bc,$1F02        ; B = $1F, C = 2
                call    wrtvdp          ; write VDP R#2

                ; Set sprite attribute table base.
                ld      bc,$F705        ; B = $F7, C = 5
                call    wrtvdp          ; write VDP R#5
                ld      bc,$010B        ; B = $01, C = 11
                call    wrtvdp          ; write VDP R#11

                ; Set sprite pattern table base.
                ld      bc,$1E06        ; B = $1E, C = 6
                call    wrtvdp          ; write VDP R#6

                call    clrspr_spritemode2
                call    cls_screen8
                jp      chgmod_finish
        ENDIF
        ENDIF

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
        IF VDP = TMS99X8
                cp      4
                ret     nc                      ; Out of range?
        ELSE
                cp      9
                jr      c,cls_mode
                ld      a,5                     ; above SCREEN 8: as SCREEN 5
cls_mode:
        ENDIF
                push    hl
                ld      hl,cls_table
                call    jump_table
        IF MODEL_MSX != MODEL_SUBROM
                ld      a,(SCRMOD)
                cp      2
                call    c,fnksb         ; SCREEN 0, 1: the function key line
        ENDIF
                pop     hl
                ret
cls_table:
                dw      cls_screen0
                dw      cls_screen1
                dw      cls_screen2
                dw      cls_screen3
        IF VDP != TMS99X8
                dw      cls_screen2             ; SCREEN 4 = SCREEN 2
                dw      cls_screen5
                dw      cls_screen6
                dw      cls_screen7
                dw      cls_screen8
        ENDIF

cls_screen0:
                ld      bc,40*24
        IF VDP != TMS99X8
                ld      a,(LINLEN)      ; 80 columns above LINLEN 40
                cp      41
                jr      c,cls_text
                ld      bc,80*24
        ENDIF
                jr      cls_text

cls_screen1:
                ld      bc,32*24

cls_text:
                ld      hl,(NAMBAS)
                ld      a,$20
                call    filvrm

        IF MODEL_MSX = MODEL_SUBROM
                ld      hl,$0101
                ld      (CSRY),hl
        ENDIF
                ld      hl,LINTTB       ; 24, 23, ..., 1 down the rows
                ld      b,24
cls_linttb:     ld      (hl),b
                inc     hl
                djnz    cls_linttb
        IF MODEL_MSX = MODEL_SUBROM
                ret
        ELSE
                jp      chput_ctrl_home
        ENDIF

cls_screen2:
                ld      a,(BAKCLR)      ; the colours, then the patterns
                ld      bc,$1800
                ld      hl,(GRPCOL)
                push    bc
                call    filvrm
                pop     bc

                xor     a
                ld      hl,(GRPCGP)
                jp      filvrm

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
                jp      filvrm

        IF VDP != TMS99X8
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
                ld      a,(BAKCLR)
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
getpat_loop:    push    bc
                push    de
                push    hl
                ld      a,(CGPNT)
                call    rdslt
                pop     hl
                pop     de
                pop     bc
                ld      (de),a
                inc     de
                inc     hl
                djnz    getpat_loop
                ret

;--------------------------------
; The graphics cursor: RIGHTC, LEFTC, UPC, DOWNC, TUPC and TDOWNC
;
; CLOC and CMASK hold the cursor (see MAPXYC):
;   SCREEN 2, 4: CLOC = the pattern byte, CMASK = the pixel's bit
;   SCREEN 3:    CLOC = the pattern byte, CMASK = $F0 (left block) or $0F
;   SCREEN 5-8:  CLOC = X, CMASK = Y
; In a pattern table, the 8 rows of a cell are 8 bytes in a row; the next
; cell to the right is 8 bytes on, the next cell row is $100 bytes on.
; So one pixel up or down is CLOC -/+ 1 within a cell, -/+ $F9 across a
; cell's top or bottom row. RIGHTC, LEFTC, UPC and DOWNC do just that in
; every mode, also in SCREEN 5-8; only TUPC and TDOWNC know about the
; bitmap modes, where they step Y.
;
; All six save HL and DE and end in one shared tail:
;   gc_rot:  A -> CMASK; on C continue at gc_move, else at gc_done
;   gc_move: CLOC += DE
;   gc_done: flags as after "and a" on A, restore DE and HL
; RIGHTC/LEFTC enter at gc_rot with A = the new mask, C = moving to the
; next/previous byte, DE = +/-8. UPC/DOWNC enter at gc_move with A = the
; row (0-7, so "and a" gives the flags of "and 7"), DE = the step.
; TUPC falls into UPC and TDOWNC into gc_edge: keep this order.

;--------------------------------
; $00FC RIGHTC
; Function : Moves the graphics cursor one pixel to the right
; Output   : A - CMASK
; Registers: AF
; Remark   : SCREEN 3 and 5-8 use SCREEN 3's masks: $F0 and $0F
rightc:
                push    hl
                push    de
                ld      de,8
                call    gc_nibble
                rrca                    ; C set: on to the next byte
                                        ; ($E1 -> $F0 with C, $1E -> $0F)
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
; Remark   : SCREEN 3 and 5-8 use SCREEN 3's masks: $F0 and $0F
leftc:
                push    hl
                push    de
                ld      de,-8
                call    gc_nibble
                jr      c,leftc_bit
                xor     $99             ; $87 for the left half, else $78
leftc_bit:
                rlca                    ; C set: back to the previous byte
                jr      gc_rot          ; ($87 -> $0F with C, $78 -> $F0)

; Output : A = CMASK, C set in SCREEN 0-2 and 4
;          SCREEN 3 and 5-8: A = $1E for the left half, else $E1
; Changes: AF
; Remark : $1E and $E1 make one rotation produce the other half's mask, and
;          the carry tells whether the cursor leaves the byte. Only bit 7 of
;          CMASK counts, also in SCREEN 5-8, where CMASK holds Y.
gc_nibble:
                ld      a,(SCRMOD)
        IF VDP != TMS99X8
                cp      3
                jr      z,gc_nibble_mask
                cp      5
gc_nibble_mask:
                ld      a,(CMASK)
                ret     c
        ELSE
                cp      2               ; MSX1: blocks in every mode but
                ld      a,(CMASK)       ; SCREEN 2, as MAPXYC
                scf
                ret     z
        ENDIF
                rla
                sbc     a,a             ; $FF for the left half
                xor     $E1
                ret

        IF VDP != TMS99X8
; TUPC and TDOWNC in SCREEN 5-8: step Y (CMASK) between 0 and 211.
tupc_bitmap:
                ld      a,(CMASK)
                or      a
                scf
                ret     z               ; Y = 0: the top
                dec     a
                ld      (CMASK),a
                or      a
                ret
tdownc_bitmap:
                ld      a,(CMASK)
                cp      211
                ccf
                ret     c               ; Y >= 211: the bottom
                push    hl
                push    de
                inc     a
                jr      gc_rot          ; C is clear: Y + 1 is stored, nothing moves
        ENDIF

;--------------------------------
; $0105 TUPC
; Function : Moves the graphics cursor one pixel up, unless it is on the top
;            row; SCREEN 5-8: decrements Y (CMASK)
; Output   : C set on the top row; the cursor stays, A = 0
;            Else as UPC; SCREEN 5-8: A = Y
; Registers: AF
tupc:
        IF VDP != TMS99X8
                ld      a,(SCRMOD)
                cp      5
                jr      nc,tupc_bitmap
        ENDIF
                ld      a,(CLOC)
                and     7
                jr      nz,upc          ; not the cell's top row
                call    gc_row
                jp      z,gc_edge       ; the top cell row
                                        ; else on into UPC

;--------------------------------
; $0102 UPC
; Function : Moves the graphics cursor one pixel up
; Output   : A - the row in the cell (0-7) before the move
; Registers: AF
upc:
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
        IF VDP != TMS99X8
                ld      a,(SCRMOD)
                cp      5
                jr      nc,tdownc_bitmap
        ENDIF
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
;          the pattern table (GRPCGP, SCREEN 3: MLTCGP), Z set if it is on the
;          first one or above the table; both unsigned, so $FF00 is neither
; Changes: AF
; Remark : MSX2 counts the SCREEN 3 rows from MLTCGP, MSX1 from 0.
gc_row:
                push    hl
                push    de
                ld      a,(SCRMOD)
        IF VDP != TMS99X8
                xor     3               ; also clears C for the sbc
                ld      hl,(GRPCGP)
                ld      a,$16           ; the last cell row - 1
                jr      nz,gc_row_base
                ld      hl,(MLTCGP)
                ld      a,4
        ELSE
                xor     2               ; MSX1: blocks in every mode but
                ld      hl,0            ; SCREEN 2; also clears C for the sbc
                ld      a,4
                jr      nz,gc_row_base
                ld      hl,(GRPCGP)
                ld      a,$16           ; the last cell row - 1
        ENDIF
gc_row_base:
                ex      de,hl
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
        IF VDP != TMS99X8
                ld      a,(SCRMOD)
                cp      5
                ld      a,191
                jr      c,scalxy_y
                ld      a,211
scalxy_y:
        ELSE
                ld      a,191
        ENDIF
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
        IF VDP != TMS99X8
                ld      a,(SCRMOD)
                sub     6
                cp      2
                sbc     a,a
                neg                     ; A = 1 in SCREEN 6 and 7, else 0
        ELSE
                xor     a
        ENDIF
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
        IF VDP = TMS99X8
                cp      2
                jr      z,scalxy_done
        ELSE
                cp      3
                jr      nz,scalxy_done
        ENDIF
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
        IF VDP != TMS99X8
                cp      5
                jr      nc,mapxy_bitmap
                cp      3
                jr      z,mapxy_sc3
        ELSE
                cp      2               ; MSX1: blocks in any mode but SCREEN 2
                jr      nz,mapxy_sc3
        ENDIF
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

        IF VDP != TMS99X8
mapxy_bitmap:
                ld      h,b
                ld      l,c             ; CLOC = X
                ld      a,e             ; CMASK = Y
        ENDIF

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
        IF VDP != TMS99X8
                push    af
                ld      a,(SCRMOD)
                cp      6
                jr      z,setatr_sc6
                cp      8
                jr      z,setatr_sc8
                pop     af
        ENDIF
                cp      16
                ccf
                ret     c
setatr_set:
                ld      (ATRBYT),a
                ret
        IF VDP != TMS99X8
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
        ENDIF

        IF CALL_SUB = YES
readc_bitmap:
                ld      ix,$0095        ; READC in the sub-ROM
                jr      gc_extrom
setc_bitmap:
                ld      ix,$009D        ; SETC in the sub-ROM
gc_extrom:
                jp      extrom
        ENDIF
        IF MODEL_MSX = MODEL_SUBROM
; READC and SETC in SCREEN 5-8, with the VDP's POINT and PSET commands at
; X = CLOC, Y = CMASK on the active page.
readc_bitmap:
                push    hl
                ld      a,32
                call    gc_vdp_xy       ; SX, SY
                ld      a,45
                call    gc_vdp_reg
                xor     a
                out     (VDP_REGS),a    ; ARG
                ld      a,$40
                out     (VDP_REGS),a    ; POINT
                call    gc_vdp_wait
                ld      a,7
                call    vdpsta          ; S#7: the colour
                pop     hl
                ret
setc_bitmap:
                ld      a,36
                call    gc_vdp_xy       ; DX, DY; HL = X
                ld      a,44
                call    gc_vdp_reg
                ld      a,(ATRBYT)
                out     (VDP_REGS),a    ; CLR
                xor     a
                out     (VDP_REGS),a    ; ARG
                ld      a,$50
                out     (VDP_REGS),a    ; PSET
                ei
                ret

; Input  : A = the VDP register for X, followed by Y
; Output : HL = CLOC; interrupts disabled
; Changes: AF
gc_vdp_xy:
                call    gc_vdp_wait
                call    gc_vdp_reg
                ld      hl,(CLOC)
                ld      a,l
                out     (VDP_REGS),a
                ld      a,h
                out     (VDP_REGS),a
                ld      a,(CMASK)
                out     (VDP_REGS),a
                ld      a,(ACPAGE)
                out     (VDP_REGS),a
                ret

; Select VDP register A for writes through port VDP_REGS, which count up.
; Changes: A; interrupts disabled
gc_vdp_reg:
                di
                out     (VDP_ADDR),a
                ld      a,$80 + 17
                out     (VDP_ADDR),a
                ret

; Wait until the VDP has finished its command. Changes: F
gc_vdp_wait:
                push    af
gc_vdp_wait_lp:
                ld      a,2
                call    vdpsta
                rra
                jr      c,gc_vdp_wait_lp
                pop     af
                ret
        ENDIF

;--------------------------------
; $011D READC
; Function : Reads the colour of the pixel at the graphics cursor
; Output   : A  - the colour
; Registers: AF
; Remark   : SCREEN 5-8: through the sub-ROM's READC; F is undefined then
readc:
        IF VDP != TMS99X8
                ld      a,(SCRMOD)
                cp      5
                jr      nc,readc_bitmap
        ENDIF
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
;                 SCREEN 3: the pattern byte; SCREEN 5-8: $50
; Registers: AF
; Remark   : SCREEN 2 and 4 hold two colours per 8 pixels: the bit of a pixel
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
        IF VDP != TMS99X8
                ld      a,(SCRMOD)
                cp      5
                jr      nc,setc_bitmap
        ENDIF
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
                jr      c,setc_sc3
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
setc_colour:
                xor     c
setc_write:
                call    wrtvrm          ; the colour byte
setc_done:
                or      a
                pop     de
setc_pop:
                pop     bc
                pop     hl
                ret
setc_sc3:
                bit     7,d             ; SCREEN 3: CMASK's bit 7 picks the upper
                jr      z,setc_sc3_lo   ; nibble for ATRBYT, shifted
                add     a,a
                add     a,a
                add     a,a
                add     a,a
setc_sc3_lo:
                ld      b,a
                ld      a,d
                cpl
                and     c
                or      b               ; the byte AND NOT CMASK, OR ATRBYT whole
                pop     hl              ; the pattern byte's address, as HL
                jr      setc_write

; Input  : HL = the address of a pattern byte
; Output : B = the pattern byte, C = the colour byte for it, HL = its
;          address; SCREEN 3: C set, HL unchanged, B = $80, C = the pattern
;          byte, which holds two colours
; Changes: AF
gc_cell:
                call    rdvrm
                ld      c,a
                ld      b,$80
                ld      a,(SCRMOD)
        IF VDP != TMS99X8
                cp      3
                scf
                ret     z
        ELSE
                cp      2               ; MSX1: blocks in every mode but
                scf                     ; SCREEN 2
                ret     nz
        ENDIF
                ld      b,c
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
                ld      a,(SCRMOD)
        IF VDP != TMS99X8
                cp      3
                jr      z,nsetcx_px
                cp      5
                jr      nc,nsetcx_px
        ELSE
                cp      2               ; MSX1: blocks in every mode but
                jr      nz,nsetcx_px    ; SCREEN 2
        ENDIF
                ; Per byte: C = its pixels from the row's start rightward, B =
                ; the same shifted right once per pixel counted off DE; then
                ; C - B are the pixels in the row (B = 0: all of C).
                ex      de,hl           ; DE = the count
                call    fetchc          ; HL = the byte's address
                add     a,a
                dec     a               ; the cursor's bit and all right of it
nsetcx_byte:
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
                inc     a
                jr      nz,nsetcx_setc  ; not all 8
                ; All 8: make the colour byte ATRBYT; then ATRBYT is its
                ; background, and SETC with mask $FF clears the pattern byte.
                push    hl
                ld      a,h
                xor     $20
                ld      h,a
                ld      a,(ATRBYT)
                call    wrtvrm
                pop     hl
                xor     a
nsetcx_setc:
                dec     a
                call    setc_hl
                ld      bc,8
                add     hl,bc           ; the next byte
                ld      a,$FF
                jr      nsetcx_byte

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
; $0126 GTASPC
; Function : Gets the screen's aspect ratio, for CIRCLE
; Output   : DE - ASPCT1, HL - ASPCT2
; Registers: DE, HL
gtaspc:
                ld      de,(ASPCT1)
                ld      hl,(ASPCT2)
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
                ld      a,(SCRMOD)
                cp      2
                jr      z,pntini_atrbyt
        IF VDP != TMS99X8
                cp      4
                jr      z,pntini_atrbyt
        ENDIF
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
; Function : PAINT's scan to the right along the graphics cursor's pixel row
;            (SCREEN 3: block row): skips border pixels (BRDATR), then
;            counts the run of other pixels up to the next border pixel or
;            the row's end, and paints it in ATRBYT
; Input    : B  - SCREEN 2 and 4: paint the run when not 0
;            DE - the most border pixels to skip
; Output   : HL - the run's length; 0 when DE ran out in the skip, or the
;                 skip reached the row's end (DE is then 0)
;            DE - counted down once for each border pixel skipped
;            CLOC, CMASK - the pixel it stopped on: the border pixel after
;                 the run, or the row's last pixel
;            CSAVEA, CSAVEM - the run's first pixel
;            FILNAM+1 - SCREEN 2 and 4: the run's length, for SCANL
; Registers: AF, BC, DE, HL
; Remark   : The run is painted as NSETCX sets pixels; in SCREEN 3 always.
;            Nothing is painted or saved when the skip ends the call.
;            Interrupts are on afterwards. SCREEN 5-8: not implemented.
scanr:
        IF VDP != TMS99X8
                call    chknew
                jr      nc,scanr_stub
        ENDIF
                ld      hl,0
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
                ld      a,(SCRMOD)
                cp      3
                jr      z,scanr_fill    ; SCREEN 3: always
                ld      (FILNAM+1),hl
                inc     b
                dec     b
                jr      z,scanr_end
scanr_fill:
                ex      de,hl           ; DE = the run's length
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
scanr_end:
                ei
                ret

; Output   : Z if the pixel at the graphics cursor has the border colour
; Registers: AF, C
scan_border:
                call    readc
                ld      c,a
                ld      a,(BRDATR)
                cp      c
                ret

; Output   : C if the graphics cursor is on its row's last pixel (X 255,
;            SCREEN 3: block 63), as the pattern table starts at a multiple
;            of 256
; Registers: AF
scan_last:
                ld      a,(CLOC)
                add     a,8             ; the last column: $F8 and up
                ret     nc
                ld      a,(CMASK)
                rra                     ; SCREEN 2: $01, SCREEN 3: $0F
                ret

        IF VDP != TMS99X8
scanr_stub:
                push    hl
                push    af
                ld      hl,scanr_text
                call    print_debug
                pop     af
                pop     hl
                ret
scanr_text:     db      "SCANR",0
        ENDIF

;--------------------------------
; $012F SCANL
; Function : PAINT's scan to the left along the graphics cursor's pixel row
;            (SCREEN 3: block row): counts the pixels left of the cursor up
;            to the next border pixel (BRDATR) or the row's start, and
;            paints them in ATRBYT
; Output   : HL - the number of pixels counted
;            CLOC, CMASK - the leftmost pixel counted, or the start
; Registers: AF, BC, DE, HL
; Remark   : SCREEN 2 and 4: paints HL + K pixels, as NSETCX sets them, with
;            K the run length of the last SCANR (FILNAM+1), so that one
;            painted run reaches from the left border to the right one.
;            SCREEN 3: paints the HL blocks. Interrupts are on afterwards.
;            SCREEN 5-8: not implemented.
scanl:
        IF VDP != TMS99X8
                call    chknew
                jr      nc,scanl_stub
        ENDIF
                ld      de,0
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
                call    fetchc
                push    hl
                push    af              ; the leftmost pixel counted
                push    de
                ld      a,(SCRMOD)
                cp      3
                jr      z,scanl_sc3
                ld      hl,(FILNAM+1)
                add     hl,de           ; HL + K pixels
                jr      scanl_paint
scanl_sc3:
                ld      a,e
                and     a
                jr      z,scanl_end     ; no blocks
                ex      de,hl
scanl_paint:
                call    nsetcx
scanl_end:
                pop     de
                pop     af
                pop     hl
                call    storec          ; SCREEN 3: NSETCX moved the cursor
                ex      de,hl
                ei
                ret

        IF VDP != TMS99X8
scanl_stub:
                push    hl
                push    af
                ld      hl,scanl_text
                call    print_debug
                pop     af
                pop     hl
                ret
scanl_text:     db      "SCANL",0
        ENDIF

; vim:ts=8:expandtab:filetype=z8a:syntax=z8a:
