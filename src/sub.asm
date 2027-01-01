; C-BIOS subrom file...
;
; Copyright (c) 2002-2005 BouKiCHi.  All rights reserved.
; Copyright (c) 2004-2005 Maarten ter Huurne.  All rights reserved.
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

COMPILE_FONT:   equ     YES
MODEL_MSX:      equ     MODEL_SUBROM

                include "systemvars.asm"
                include "hooks.asm"

                org     $0000
                db      "CD"
                dw      0               ; Initialisation routine.
                dw      mem_call        ; Statement handler.
                dw      mem_device      ; Device handler.
; $0008
                ds      $0008 - $,$C9

; $0010 CHRGTR
                ds      $0010 - $,0
                ; Simple implementation
                ld      a,(hl)
                or      a
                ret
; $0014 WRSLT
                ds      $0014 - $,0
                ret

; $0018
                ds      $0018 - $,0
                ret

; $001C CALSLT
                ds      $001C - $,0
                ret

; $0020 DCOMPR
                ds      $0020 - $,0
                ld      a,h
                sub     d
                ret     nz
                ld      a,l
                sub     e
                ret

; $0028
                ds      $0028 - $,0
                ret

; $0030 CALLF
                ds      $0030 - $,0
                ret

; $0038 Handler for maskable interrupt.
; The main ROM's handler saves every register, and CALSLT keeps AF, BC, DE and HL
; both ways: only what CALSLT itself uses is saved here. A program's stack may be
; small: a game with 120 bytes keeps a routine right below it.
                ds      $0038 - $,$C9
                ex      af,af'
                exx
                push    af
                push    bc
                push    de
                push    hl
                ex      af,af'
                exx
                push    ix
                push    iy
                ld      ix,$38
                ld      iy,($fcc0)
                call    calslt
                pop     iy
                pop     ix
                ex      af,af'
                exx
                pop     hl
                pop     de
                pop     bc
                pop     af
                ex      af,af'
                exx
                reti

; $0066 Handler for non-maskable interrupt (not used on MSX).
                ds      $0066 - $,$C9
                jp      nmi_sub

; $0069 PAINT, with a BASIC
                ei
                jp      bas_paint

; $006D PSET, with a BASIC
                ds      $006D - $,$C9
                ei
                jp      bas_pset

; $0071 ATRSCN  (BASIC)
; $0075 GLINE, with a BASIC
                ds      $0075 - $,$C9
                ei
                jp      bas_line
; $0079 DOBOXF  (BASIC)
; $0081 BOXLIN  (BASIC)

; $0085 DOGRPH  Draws a line
                ds      $0085 - $,$C9
                ei
                jp      dogrph

; $0089 GRPPRT
                ds      $0089 - $,$C9
                ei
                jp      grpprt_sub

; $008D SCALXY
                ds      $008D - $,$C9
                ei
                jp      scalxy_sub

; $0091 MAPXYC
                ds      $0091 - $,$C9
                ei
                jp      mapxyc

; $0095 READC
                ds      $0095 - $,$C9
                ei
                jp      readc

; $0099 SETATR
                ds      $0099 - $,$C9
                ei
                jp      setatr

; $009D SETC
                ds      $009D - $,$C9
                ei
                jp      setc

; $00A1 TRIGHT
                ds      $00A1 - $,$C9
                ei
                jp      tright

; $00A5 RIGHTC
                ds      $00A5 - $,$C9
                ei
                jp      rightc

; $00A9 TLEFTC
                ds      $00A9 - $,$C9
                ei
                jp      tleftc

; $00AD LEFTC
                ds      $00AD - $,$C9
                ei
                jp      leftc

; $00B1 TDOWNC
                ds      $00B1 - $,$C9
                ei
                jp      tdownc

; $00B5 DOWNC
                ds      $00B5 - $,$C9
                ei
                jp      downc

; $00B9 TUPC
                ds      $00B9 - $,$C9
                ei
                jp      tupc

; $00BD UPC
                ds      $00BD - $,$C9
                ei
                jp      upc

; $00C1 SCANR
                ds      $00C1 - $,$C9
                ei
                jp      scanr_sub

; $00C5 SCANL
                ds      $00C5 - $,$C9
                ei
                jp      scanl_sub

; $00C9 NVBXLN
                ds      $00C9 - $,$C9
                ei
                jp      nvbxln

; $00CD NVBXFL
                ds      $00CD - $,$C9
                ei
                jp      nvbxfl

; $00D1 CHGMOD Set screen mode.
                ds      $00D1 - $,$C9
                jp      chgmod

; $00D5 INITXT Set VDP for 40x24 text mode (SCREEN0).
                ds      $00D5 - $,$C9
                jp      initxt

; $00D9 INIT32 Set VDP for 32x24 text mode (SCREEN1).
                ds      $00D9 - $,$C9
                jp      init32

; $00DD INIGRP Set VDP for graphics mode (SCREEN2).
                ds      $00DD - $,$C9
                jp      inigrp

; $00E1 INIMLT Set VDP for multicolour mode (SCREEN3).
                ds      $00E1 - $,$C9
                jp      inimlt

; $00E5 SETTXT Set VDP for 40x24 text mode (SCREEN0).
                ds      $00E5 - $,$C9
                ei
                jp      settxt

; $00E9 SETT32 Set VDP for 32x24 text mode (SCREEN1).
                ds      $00E9 - $,$C9
                ei
                jp      sett32

; $00ED SETGRP Set VDP for graphics mode (SCREEN2).
                ds      $00ED - $,$C9
                ei
                jp      setgrp

; $00F1 SETMLT Set VDP for multicolour mode (SCREEN3).
                ds      $00F1 - $,$C9
                ei
                jp      setmlt

; $00F5 CLRSPR Clear sprites.
                ds      $00F5 - $,$C9
                ei
                jp      clrspr

; $00F9 CALPAT Returns address of sprite pattern-table.
                ds      $00F9 - $,$C9
                ei
                jp      calpat

; $00FD CALATR Returns address of sprite attribute-table.
                ds      $00FD - $,$C9
                ei
                jp      calatr

; $0101 GSPSIZ Returns current sprite-size.
                ds      $0101 - $,$C9
                ei
                jp      gspsiz

; $0105 GETPAT
                ds      $0105 - $,$C9
                jp      getpat_sub

; $0109 WRTVRM
                ds      $0109 - $,$C9
                ei
                jp      nwrvrm                  ; call 16 bit version

; $010D RDVRM
                ds      $010D - $,$C9
                ei
                jp      nrdvrm                  ; call 16 bit version

; $0111 CHGCLR Change colours.
                ds      $0111 - $,$C9
                ei
                jp      chgclr

; $0115 CLS
                ds      $0115 - $,$C9
                jp      cls_sub

; $0119 CLRTXT
                ds      $0119 - $,$C9
                jp      clrtxt

; $011D DSPFNK
                ds      $011D - $,$C9
                ei
                jp      dspfnk

; $0121 DELLNO
                ds      $0121 - $,$C9
                jp      dellno

; $0125 INSLNO
                ds      $0125 - $,$C9
                jp      inslno_sub

; $0129 PUTVRM
                ds      $0129 - $,$C9
                jp      putvrm

; $012D WRTVDP Write to VDP register.
                ds      $012D - $,$C9
                ei
                jp      wrtvdp_sub

; $0131 VDPSTA Read VDP status register.
                ds      $0131 - $,$C9
                ei
                jp      vdpsta_sub

; $0135 KYKLOK
                ds      $0135 - $,$C9
                jp      kyklok

; $0139 PUTCHR
                ds      $0139 - $,$C9
                jp      putchr

; $013D SETPAG Switches display page.
                ds      $013D - $,$C9
                ei
                jp      setpag

; $0141 INIPLT
                ds      $0141 - $,$C9
                ei
                jp      iniplt

; $0145 RSTPLT
                ds      $0145 - $,$C9
                ei
                jp      rstplt

; $0149 GETPLT
                ds      $0149 - $,$C9
                ei
                jp      getplt

; $014D SETPLT
                ds      $014D - $,$C9
                ei
                jp      setplt

; $0151 PUTSPRT (BASIC)
                ds      $0151 - $,$C9
                ei
                jp      bas_put_sprite
; $0155 COLOR   (BASIC)
                ds      $0155 - $,$C9
                ei
                jp      bas_color
; $0159 SCREEN  (BASIC)
                ds      $0159 - $,$C9
                ei
                jp      bas_screen
; $015D WIDTHS  (BASIC)
                ds      $015D - $,$C9
                ei
                jp      bas_width
; $0161 VDP     (BASIC)
                ds      $0161 - $,$C9
                ei
                jp      bas_vdp
; $0165 VDPF    (BASIC)
                ds      $0165 - $,$C9
                ei
                jp      bas_vdpf
; $0169 BASE    (BASIC)
                ds      $0169 - $,$C9
                ei
                jp      bas_base
; $016D BASEF   (BASIC)
                ds      $016D - $,$C9
                ei
                jp      bas_basef
; $0171 VPOKE   (BASIC)
                ds      $0171 - $,$C9
                ei
                jp      bas_vpoke
; $0175 VPEEK   (BASIC)
                ds      $0175 - $,$C9
                ei
                jp      bas_vpeek
; $0179 SETS    (BASIC)
                ds      $0179 - $,$C9
                ei
                jp      bas_set

; $017D BEEP
                ds      $017D - $,$C9
                ei
                jp      beep

; $0181 PROMPT
                ds      $0181 - $,$C9
                ei
                jp      prompt

; $0185 SDFSCR Restore screen parameters from RTC
                ds      $0185 - $,$C9
                ei
                jp      sdfscr

; $0189 SETSCR Restore screen parameters from RTC and print welcome message
                ds      $0189 - $,$C9
                ei
                jp      setscr

; $018D SCOPY   (BASIC)
                ds      $018D - $,$C9
                ei
                jp      bas_copy

; $0191 BLTVV Copy from VRAM to VRAM
                ds      $0191 - $,$C9
                ei
                jp      bltvv

; $0195 BLTVM Copy from Memory to VRAM
                ds      $0195 - $,$C9
                ei
                jp      bltvm

; $0199 BLTMV Copy from VRAM to Memory
                ds      $0199 - $,$C9
                ei
                jp      bltmv

; $019D BLTVD Copy from Diskfile to VRAM
                ds      $019D - $,$C9
                ei
                jp      bltvd

; $01A1 BLTDV Copy from VRAM to Diskfile
                ds      $01A1 - $,$C9
                ei
                jp      bltdv

; $01A5 BLTMD Copy from Diskfile to Memory
                ds      $01A5 - $,$C9
                ei
                jp      bltmd

; $01A9 BLTDM Copy from Memory to Diskfile
                ds      $01A9 - $,$C9
                ei
                jp      bltdm

; $01AD NEWPAD
                ds      $01AD - $,$C9
                ei
                jp      newpad

; $01B1 GETPUT  (BASIC)
                ds      $01B1 - $,$C9
                ei
                jp      bas_get

; $01B5 CHGMDP Set screen mode, initialise palette.
                ds      $01B5 - $,$C9
                ei
                jp      chgmdp

; $01BD KNJPRT
                ds      $01BD - $,$C9
                ei
                jp      knjprt

; $01F5 REDCLK
                ds      $01F5 - $,$C9
                ei
                jp      redclk

; $01F9 WRTCLK
                ds      $01F9 - $,$C9
                ei
                jp      wrtclk

; End of entry points, catch non-implemented calls.
                ds      $0200 - $,$C9

                include "util.asm"
                include "video_sub.asm"
                include "video_shared.asm"
                include "cnvchr.asm"

; The rest of $0066.
nmi_sub:
                call    H_NMI
                retn

;-------------------------------------
; $0085 DOGRPH
; Function : Draws a line from (BC,DE) to (GXPOS,GYPOS)
; Input    : BC, DE       - X and Y of one end
;            GXPOS, GYPOS - X and Y of the other end
;            ATRBYT       - colour
;            LOGOPR       - logical operation (the low four bits)
; Output   : A - the command byte
; Registers: AF, AF'
; Remark   : Both ends are first clipped by SCALXY. The line runs down; with
;            equal Ys it starts at (GXPOS,GYPOS). Returns while the VDP draws.
dogrph:
                ld      a,$70           ; LINE
; Runs command A: LINE, or LMMV to fill the box between the two ends.
dogrph_cmd:
                ex      af,af'
                push    hl
                push    de
                push    bc
                call    scalxy_sub
                push    bc              ; X of the one end
                push    de              ; its Y
                call    scalxy_gpos     ; BC, E = the other end
                pop     hl
                ld      a,l
                pop     hl              ; HL, A = the one end
                cp      e
                jr      c,dogrph_start
                ld      d,a             ; not above the other: swap them
                ld      a,e
                ld      e,d
                push    hl
                ld      h,b
                ld      l,c
                pop     bc
dogrph_start:                           ; from (HL,A) down to (BC,E)
                ld      d,a
                ld      a,e
                sub     d
                ld      e,a             ; E = the Y distance
                push    hl
                and     a
                sbc     hl,bc
                ld      a,0             ; ARG: to the right
                jr      z,dogrph_major
                ld      a,4             ; ARG: DIX, to the left
                jr      nc,dogrph_major
                xor     a               ; to the right: HL := -HL
                sub     l
                ld      l,a
                sbc     a,a
                sub     h
                ld      h,a
                xor     a
dogrph_major:                           ; HL = the X distance
                ld      b,a
                ex      af,af'
                ld      c,a
                ex      af,af'
                inc     hl
                inc     e
                bit     7,c
                jr      nz,dogrph_draw  ; LMMV: HL = the width, E = the height
                dec     hl
                dec     e
                inc     h
                dec     h
                jr      nz,dogrph_draw
                ld      a,e
                cp      l
                jr      c,dogrph_draw
                ld      e,l             ; Y is the longer, or as long
                ld      l,a
                inc     b               ; ARG: MAJ
; Gives a drawing command in colour ATRBYT with LOGOPR.
; Input    : HL - NX, E - NY, D - DY, B - ARG, A' - the command;
;            on the stack DX, BC, DE and HL for the caller
dogrph_draw:
        IF VDP = V9958
                call    yae_check
                jr      z,yae_draw
dogrph_send:
        ENDIF
                call    scan_cmd
                ld      a,36
                call    scan_r17
                ex      (sp),hl
                out     (c),l           ; DX
                out     (c),h
                out     (c),d           ; DY
                ld      a,(ACPAGE)
                out     (c),a
                pop     hl
                out     (c),l           ; NX
                out     (c),h
                out     (c),e           ; NY
                xor     a
                out     (c),a
                ld      a,(ATRBYT)
                out     (c),a           ; CLR
                out     (c),b           ; ARG
                ld      a,(LOGOPR)
                and     $0F
                ld      e,a
                ex      af,af'
                or      e
                out     (c),a
                ei
                pop     bc
                pop     de
                pop     hl
                ret

        IF VDP = V9958
; DOGRPH_DRAW for SCREEN 10: a colour goes to the high four bits of a pixel. With
; operation 0 bit 3 is set too, and the low three bits are kept: AND 7, then OR.
yae_draw:
                ex      (sp),ix         ; DX
                ld      a,(ATRBYT)
                ld      c,a
                push    bc
                ld      a,(LOGOPR)
                push    af
                or      a
                jr      nz,yae_draw_last
                ex      af,af'
                push    af
                cp      $B0             ; LMMC: LMMV will do for the AND
                jr      nz,yae_draw_and
                ld      a,$80
yae_draw_and:
                ex      af,af'
                ld      a,7
                ld      (ATRBYT),a
                ld      a,1             ; AND
                ld      (LOGOPR),a
                call    yae_draw_pass
                pop     af
                ex      af,af'
                ld      a,2             ; OR
                ld      (LOGOPR),a
                scf
yae_draw_last:
                call    yae_colour
                ld      (ATRBYT),a
                call    yae_draw_pass
                pop     af
                ld      (LOGOPR),a
                pop     bc
                ld      hl,ATRBYT
                ld      (hl),c
                and     a
                pop     ix
                pop     bc
                pop     de
                pop     hl
                ret
yae_draw_pass:
                push    hl
                push    de
                push    bc
                push    ix
                jr      dogrph_send

; Output   : A - colour C as a pixel of SCREEN 10, bit 3 is the C-flag
; Registers: F
yae_colour:
                ld      a,c
                rla
                rla
                rla
                rla
                ret
        ENDIF

; Draws HL pixels from X = DE on row CMASK, page ACPAGE, by command A.
; Registers: AF, AF'
draw_row:
                ex      af,af'
                push    hl
                push    de
                push    bc
                push    de
                ld      a,(CMASK)
                ld      d,a
                ld      e,1
                ld      b,0
                jp      dogrph_draw

; BC, DE = GXPOS, GYPOS, clipped by SCALXY below
scalxy_gpos:
                ld      bc,(GXPOS)
                ld      de,(GYPOS)

;-------------------------------------
; $008D SCALXY
; Function : Clips a coordinate to the screen, as SCALXY in the main ROM, but
;            SCREEN 2 and 4 are scaled to the multicolour grid as SCREEN 3 is
; Input    : BC - X, DE - Y
; Output   : BC, DE - clipped; A = $80 and C-flag set if nothing was clipped,
;            else A = 0 and C-flag clear
; Registers: AF, BC, DE
scalxy_sub:
                call    scalxy
                push    af
                ld      a,(SCRMOD)
                sub     2
                and     $FD
                jr      z,scalxy_sub_div        ; SCREEN 2 or 4
                pop     af
                ret
scalxy_sub_div:
                pop     af
                rlca                    ; the shifts leave S, Z and P/V
                srl     c
                srl     c
                srl     e
                srl     e
                rrca
                ret

;------------------------------
; $0089 GRPPRT
; Function:  Places a character on graphic screen, as an 8 x 8 cell at the
;            graphics accumulator, and moves that on
; Input:     A  - Character; 1 announces a graphic character, 13 starts a new
;                 line, the other codes below 32 do nothing
;            GRPACX, GRPACY for the position
;            FORCLR, BAKCLR for the colours
;            LOGOPR for logical operator
; Output:    ATRBYT = FORCLR after a character
; Registers: F, IX
; Remark:    The cell ends at the right edge and at line 211. From an
;            accumulator outside the screen nothing is drawn or moved on. In
;            SCREEN 2-4 nothing is drawn. Interrupts are on afterwards.
grpprt_sub:
                push    hl
                push    de
                push    bc
                push    af
                push    iy
                ld      ix,$00AB        ; CNVCHR
                call    call_main
                pop     iy
                jr      nc,grpsub_done  ; the 1 before a graphic character
                jr      nz,grpsub_print ; a graphic character
                cp      32
                jr      nc,grpsub_print
                cp      13
                call    z,grpsub_line
                jr      grpsub_done
grpsub_print:
                call    getpat
                ld      a,(FORCLR)
                ld      (ATRBYT),a
                ld      ix,PATWRK
                call    grpsub_cell
grpsub_done:
                pop     af
                pop     bc
                pop     de
                pop     hl
                ei
                ret

; Draws the 8 x 8 pattern at IX in ATRBYT and BAKCLR, and moves the accumulator
; to the next cell. Does nothing if that is outside the screen.
; Registers: AF, BC, DE, HL, AF'
grpsub_cell:
                ld      hl,(GRPACY)
                ld      de,-212
                add     hl,de
                ret     c
                ld      a,l
                neg                     ; the lines from here to 211
                cp      8
                jr      c,grpsub_lines
                ld      a,8
grpsub_lines:
                ld      b,a             ; B = the lines to draw
                call    screen_width
                ex      de,hl
                ld      hl,(GRPACX)
                and     a
                sbc     hl,de
                ret     nc
                push    hl
                ld      a,(SCRMOD)
                cp      5
                call    nc,grpsub_draw
                ld      hl,(GRPACX)
                ld      de,8
                add     hl,de
                ld      (GRPACX),hl
                pop     hl
                add     hl,de
                ret     nc              ; not at the right edge
grpsub_line:
                ld      hl,0
                ld      (GRPACX),hl
                ld      hl,GRPACY       ; the low byte only
                ld      a,(hl)
                add     a,8
                cp      212
                jr      c,grpsub_y
                xor     a
grpsub_y:
                ld      (hl),a
                ret

; Draws the first B lines of the pattern at IX.
; Registers: AF, BC, DE, HL, AF'
; Remark   : The VDP takes a dot sooner than the loop comes back.
;            At the right edge the VDP goes on with the next line while the
;            pattern's own line is not finished, so a clipped character's
;            lines run into each other.
grpsub_draw:
                push    ix
                pop     de
                ld      a,(BAKCLR)
                ld      h,a
                ld      a,(ATRBYT)
                ld      l,a             ; L = ATRBYT, H = BAKCLR
                push    hl
                ld      a,(de)
                rlca
                ld      a,l
                jr      c,grpsub_first
                ld      a,h
grpsub_first:
                ld      (ATRBYT),a      ; the first pixel goes with the command
                call    grpsub_lmmc
                di
                ld      a,$80 + 44
                call    scan_r17
                ei
        IF VDP = V9958
                call    yae_check
                jr      nz,grpsub_colours
                ld      a,(LOGOPR)
                cp      1               ; C: operation 0
                push    af
                ld      c,l
                call    yae_colour
                ld      l,a
                pop     af
                ld      c,h
                call    yae_colour
                ld      h,a
grpsub_colours:
        ENDIF
                ld      a,(de)
                scf
                adc     a,a
                jr      grpsub_sent
grpsub_row:
                ld      a,(de)
                scf                     ; the 1 behind the pattern line ends it
                adc     a,a
grpsub_pixel:
                ld      c,a
                ld      a,l
                jr      c,grpsub_out
                ld      a,h
grpsub_out:
                out     (VDP_REGS),a
                ld      a,c
grpsub_sent:
                add     a,a
                jr      nz,grpsub_pixel
                inc     de
                djnz    grpsub_row
                pop     hl
                ld      a,l
                ld      (ATRBYT),a
                ret

; Starts LMMC for 8 x B pixels at the graphics accumulator.
; Registers: AF, AF'
grpsub_lmmc:
                push    hl
                push    de
                push    bc
                ld      hl,(GRPACX)
                push    hl
                ld      (CLOC),hl       ; the graphics cursor goes along
                ld      a,$B0
                ex      af,af'
                ld      a,(GRPACY)
                ld      (CMASK),a
                ld      d,a
                ld      e,b
                ld      b,0
                ld      hl,8
                jp      dogrph_draw

;-------------------------------------
; $0091 MAPXYC
; Function : Places the graphics cursor at a coordinate, as MAPXYC in the
;            main ROM, but SCREEN 2 and 4 are handled as SCREEN 3
; Input    : BC - X, DE - Y
; Output   : CLOC, CMASK, HL, A: see MAPXYC in the main ROM
; Registers: AF, HL
mapxyc:
                ld      a,(SCRMOD)
                cp      5
                jp      nc,mapxy_bitmap
                jp      mapxy_sc3

;-------------------------------------
; $011D DSPFNK
; Function : Turns the function key line on (CNSDFG := $FF) and, in SCREEN 0
;            and 1, draws it on row CRTCNT, in the text width's span: the
;            labels of keys 1-5, or 6-10 while SHIFT is down (FNKSWI := 1 or
;            0), each in a slot of (LINLEN + 1) / 5 cells and cut to one cell
;            less
; Registers: AF, BC, DE, IX. Returns with interrupts on
; Remark   : A label's $01 makes the next character of $40-$5F a graphic
;            one; control codes show as spaces. With the cursor on the key
;            line's row, the rows above it first scroll up one, and the
;            cursor with them. SCREEN 2 and up: only CNSDFG is set.
dspfnk:
                ld      a,$FF
                ld      (CNSDFG),a
        IF VDP = V9958
                call    kanji_mode              ; it draws the line on a graphics screen too
                ld      ix,$4019
                jp      nz,kanji_call
        ENDIF
                ld      a,(SCRMOD)
                cp      2
                jr      nc,dspfnk_ei
                push    hl
                ld      hl,CSRY
                ld      a,(CRTCNT)
                cp      (hl)
                jr      nz,dspfnk_row
                dec     (hl)
                ld      l,1             ; the text rows scroll up one
                call    dellno
dspfnk_row:
                ld      hl,(CRTCNT)     ; L = the key line's row
                call    line_addr       ; B = 0
                push    hl
                ld      a,(LINLEN)
                ld      c,a
                ld      a,' '
                call    bigfil
                pop     hl
                call    nsetwr
                call    dspfnk_labels
                pop     hl
dspfnk_ei:
                ei
                ret

dspfnk_labels:
                ld      a,(LINLEN)
                inc     a
                ld      b,-1
dspfnk_slot:
                inc     b
                sub     5
                jr      nc,dspfnk_slot  ; B = the slot
                inc     b
                dec     b
                ret     z               ; LINLEN 1-3: no room for labels
                ld      de,FNKSTR
                ld      a,(NEWKEY+6)
                and     1               ; 0: SHIFT is down
                ld      (FNKSWI),a
                jr      nz,dspfnk_keys
                ld      de,FNKSTR+5*16
dspfnk_keys:
                ld      c,5
dspfnk_key:
                push    bc
                push    de
                jr      dspfnk_first    ; a label shows in slot - 1 cells
dspfnk_char:
                ld      a,(de)
                or      a
                jr      z,dspfnk_code   ; the label's end: spaces after it
                inc     de
dspfnk_code:
                call    cnvchr          ; a graphic header left from before counts for the first label
                jr      nc,dspfnk_char  ; a header takes no cell
                jr      nz,dspfnk_put   ; a graphic character
                cp      $20
                jr      nc,dspfnk_put
                ld      a,' '           ; a control code shows as a space
dspfnk_put:
                out     (VDP_DATA),a
dspfnk_first:
                djnz    dspfnk_char
                pop     de
                pop     bc
                inc     de
                ld      a,e
                or      $0F
                ld      e,a             ; the next label: FNKSTR's start
                                        ; addresses all end in $F
                dec     c
                ret     z
                ld      a,' '           ; the slot's last cell
                out     (VDP_DATA),a
                jr      dspfnk_key

;-------------------------------------
; The main ROM's DSPFNK, which calls the hook H.DSPF and then comes here.
dspfnk_main:
                ld      ix,$00CF
; Calls IX in the main ROM and turns interrupts on.
call_main:
                ld      iy,(EXPTBL-1)
                call    calslt
                ei
                ret

        IF VDP = V9958
; NZ: CALL KANJI's text screen is on, and SCRMOD is 0 or 1. Changes only F.
kanji_on:
                push    hl
                ld      l,a
                ld      a,(SCRMOD)
                cp      2
                ld      a,l
                pop     hl
                jr      c,kanji_mode
                cp      a               ; Z: a graphics screen
                ret
; NZ: the kanji mode is on, on any screen. The kanji driver is in this ROM's slot, and says so in the second of the slot's
; 8 bytes in SLTWRK. Changes only F.
kanji_mode:
                push    hl
                push    af
                ld      a,(EXBRSA)
                ld      l,a
                and     3
                add     a,a
                add     a,a
                ld      h,a
                ld      a,l
                rrca
                rrca
                and     3
                or      h
                add     a,a
                add     a,a
                add     a,a
                add     a,(SLTWRK + 1) & $FF
                ld      l,a
                ld      h,SLTWRK / 256
                ld      h,(hl)
                pop     af
                ld      l,a
                ld      a,h
                or      a
                ld      a,l
                pop     hl
                ret

; Calls IX in the kanji driver.
kanji_call:
                ld      iy,(EXBRSA - 1)
                call    calslt
                ei
                ret

; CLS is no statement for the kanji mode.
kanji_no_cls:
                call    kanji_on
                ret     z
                jp      bas_illegal
        ENDIF

;-------------------------------------
; The graphics cursor. Outside SCREEN 5-8 the sub-ROM always works on the
; multicolour grid: CLOC is the pattern byte, CMASK $F0 (left) or $0F.
; In SCREEN 5-8 CLOC is X and CMASK is Y.

;-------------------------------------
; $0095 READC
; Function : Reads the colour of the pixel at the graphics cursor
; Output   : A - the colour
; Registers: AF
; Remark   : Below SCREEN 5 only the low 14 bits of CLOC count.
readc:
                push    hl
                push    bc
                ld      a,(SCRMOD)
                cp      5
                jr      nc,readc_bitmap
                ld      hl,(CLOC)
                res     7,h
                res     6,h
                call    nrdvrm
                ld      c,a
                ld      a,(CMASK)
                rla
                ld      a,c
                jr      nc,readc_lower
readc_upper:
                rrca
                rrca
                rrca
                rrca
readc_lower:
                and     $0F
                jr      gc_pop
readc_bitmap:
                ld      a,32
                ld      b,$40           ; POINT
                call    gc_cmd
                call    wait_ce
                ld      a,7
                call    vdpsta          ; S#7: the colour
        IF VDP = V9958
                ld      b,a
                call    yae_check
                ld      a,b
                jr      nz,gc_pop
                bit     3,a
                jr      nz,readc_upper
                ld      a,$FF           ; a YJK pixel
        ENDIF
                jr      gc_pop

;-------------------------------------
; $009D SETC
; Function : Sets the pixel at the graphics cursor to the colour ATRBYT
; Output   : A - the byte written: the old one AND NOT CMASK, OR ATRBYT whole
;                (times 16 for the left block)
;                SCREEN 5-8: the VDP's command, PSET with LOGOPR
; Registers: AF
setc:
                push    hl
                push    bc
                ld      a,(SCRMOD)
                cp      5
                jr      nc,setc_bitmap
                ld      hl,(CLOC)
                call    nrdvrm
                ld      c,a
                ld      a,(CMASK)
                ld      b,a
                cpl
                and     c
                ld      c,a
                ld      a,(ATRBYT)
                rl      b
                jr      nc,setc_lower
                add     a,a
                add     a,a
                add     a,a
                add     a,a
setc_lower:
                or      c
                call    nwrvrm
                jr      gc_pop
setc_bitmap:
        IF VDP = V9958
                call    yae_check
                jr      nz,setc_pset
                push    de
                ld      de,(CLOC)
                ld      hl,1
                ld      a,$80           ; LMMV
                call    draw_row
                pop     de
                jr      gc_pop
setc_pset:
        ENDIF
                ld      a,(LOGOPR)
                and     $0F
                or      $50             ; PSET
                ld      b,a
                ld      a,36
                call    gc_cmd
                ld      a,b
gc_pop:
                pop     bc
                pop     hl
                ret

; Gives VDP command B at the graphics cursor, in colour ATRBYT.
; Input    : A - the register for X: 32 or 36
; Registers: AF, C, HL
gc_cmd:
                ld      hl,(CLOC)
                call    scan_xy
                ld      a,(ATRBYT)
                out     (c),a           ; CLR
                xor     a
                out     (c),a           ; ARG
                out     (c),b
                ei
                ret

;-------------------------------------
; $00A1 TRIGHT
; Function : As RIGHTC, but not past the right edge of the multicolour grid
; Output   : CLOC, CMASK; C-flag set and nothing moved at the right edge
; Registers: AF
tright:
                ld      a,(CMASK)
                add     a,a
                jr      c,rightc
                ld      a,(CLOC)
                and     $F8
                cp      $F8
                scf
                ret     z

;-------------------------------------
; $00A5 RIGHTC
; Function : Moves the graphics cursor half a multicolour cell to the right,
;            in every screen mode
; Output   : A - CMASK
; Registers: AF
rightc:
                ld      a,(CMASK)
                add     a,a
                ld      a,$0F
                jp      c,gc_mask
                ld      a,$F0
                push    hl
                ld      hl,8
                jr      gc_next

;-------------------------------------
; $00A9 TLEFTC
; Function : Moves the graphics cursor to the left: one pixel in SCREEN 5 and
;            up (CLOC is the X), else half a multicolour cell
; Input    : CLOC, CMASK, SCRMOD
; Output   : CLOC, CMASK; C-flag set and nothing moved at the left edge
; Registers: AF
tleftc:
                ld      a,(SCRMOD)
                cp      5
                jr      c,tleftc_cell
                push    hl
                ld      hl,(CLOC)
                ld      a,h
                or      l
                jr      z,tleftc_xstop
                dec     hl
                ld      (CLOC),hl
                ld      a,h
                pop     hl
                or      a
                ret
tleftc_xstop:
                pop     hl
                dec     a
                or      a
                scf
                ret
tleftc_cell:
                ld      a,(CMASK)
                add     a,a
                jr      nc,leftc
                ld      a,(CLOC)
                cp      8
                jr      c,gc_edge

;-------------------------------------
; $00AD LEFTC
; Function : Moves the graphics cursor half a multicolour cell to the left, in
;            every screen mode
; Output   : A - CMASK
; Registers: AF
leftc:
                ld      a,(CMASK)
                add     a,a
                ld      a,$F0
                jr      nc,gc_mask
                ld      a,$0F
                push    hl
                ld      hl,-8
gc_next:
                ld      (CMASK),a
gc_move:                                ; CLOC += HL
                push    de
                ld      de,(CLOC)
                add     hl,de
                ld      (CLOC),hl
                pop     de
                pop     hl
                and     a
                ret

;-------------------------------------
; $00B9 TUPC
; Function : Moves the graphics cursor up, unless it is on the top row; SCREEN
;            5-8: decrements Y
; Output   : C-flag set on the top row, A = 0; else as UPC, SCREEN 5-8: A = Y
; Registers: AF
tupc:
                ld      a,(SCRMOD)
                cp      5
                jr      nc,tupc_bitmap
                ld      a,(CLOC)
                and     7
                call    z,gc_row
                jr      z,gc_edge

;-------------------------------------
; $00BD UPC
; Function : Moves the graphics cursor to the byte above
; Output   : A - the row in the cell (0-7) before the move
; Registers: AF
upc:
                push    hl
                ld      hl,-1
                ld      a,(CLOC)
                and     7
                jr      nz,gc_move
                ld      l,7             ; -$F9: the cell above
                jr      gc_move

;-------------------------------------
; $00B1 TDOWNC
; Function : Moves the graphics cursor down, unless it is on the bottom row;
;            SCREEN 5-8: increments Y up to 211
; Output   : C-flag set on the bottom row, A = 0 (SCREEN 5-8: Y); else as
;            DOWNC, SCREEN 5-8: A = Y
; Registers: AF
tdownc:
                ld      a,(SCRMOD)
                cp      5
                jr      nc,tdownc_bitmap
                ld      a,(CLOC)
                inc     a
                and     7
                call    z,gc_row
                jr      c,gc_edge

;-------------------------------------
; $00B5 DOWNC
; Function : Moves the graphics cursor to the byte below
; Output   : A - the row in the cell (0-7) after the move
; Registers: AF
downc:
                push    hl
                ld      hl,1
                ld      a,(CLOC)
                inc     a
                and     7
                jr      nz,gc_move
                ld      l,$F9           ; the cell below
                jr      gc_move

tupc_bitmap:
                ld      a,(CMASK)
                sub     1
                jr      nc,gc_mask
gc_edge:
                xor     a
                scf
                ret
tdownc_bitmap:
                ld      a,(CMASK)
                cp      211
                ccf
                ret     c
                inc     a
gc_mask:
                ld      (CMASK),a
                and     a
                ret

; Output : C-flag set if the graphics cursor is on or beyond the last of the 6
;          cell rows from MLTCGP, Z-flag if it is on the first or above it
; Changes: AF
gc_row:
                push    hl
                push    de
                ld      de,(MLTCGP)
                ld      hl,(CLOC)
                and     a
                sbc     hl,de           ; H = the cursor's cell row
                ld      a,4
                jr      c,gc_row_above
                cp      h
                inc     h
                dec     h
                db      $3E             ; ld a,n: skips the xor
gc_row_above:
                xor     a
                pop     de
                pop     hl
                ret

;-------------------------------------
; $00C1 SCANR
; Function : PAINT's scan to the right along the graphics cursor's row: skips
;            pixels of the border colour (BRDATR), then paints the run of
;            other pixels up to the next border pixel or the row's end in
;            ATRBYT
; Input    : DE - more than the most border pixels to skip
; Output   : HL - the run's length; 0 when the skip used up DE or reached the
;                 row's end (DE is then 0)
;            DE - counted down once for each border pixel skipped
;            C  - not 0 if a pixel was painted, 0 if there was no run or it
;                 was all ATRBYT already
;            CLOC, CMASK   - the border pixel after the run, or the row's
;                            last pixel
;            CSAVEA, CSAVEM - the run's first pixel
; Registers: AF, BC, DE, HL
; Remark   : SCREEN 2-4 work on the multicolour grid. Interrupts are on
;            afterwards.
scanr_sub:
                ld      a,(SCRMOD)
                cp      5
                jr      c,scanr_mc
                ld      hl,(CLOC)
                ld      a,(BRDATR)
                ld      b,2             ; to the right, for another colour
                call    scan_srch       ; HL = the run's first pixel
                jr      nc,scanr_none
                push    hl
                ld      hl,(CLOC)
                add     hl,de
                pop     bc
                jr      c,scanr_none
                sbc     hl,bc           ; DE - the pixels skipped
                jr      c,scanr_none
                jr      z,scanr_none
                push    hl              ; DE on return
                ld      h,b
                ld      l,c
                call    scan_save
                push    hl
                ld      a,(BRDATR)
                ld      b,0             ; to the right, for this colour
                call    scan_srch       ; HL = the border
                ld      (CLOC),hl
                jr      c,scanr_length
                ld      hl,255
                ld      a,(SCRMOD)
                sub     6
                cp      2
                jr      nc,scanr_last
                inc     h               ; SCREEN 6 and 7: 511
scanr_last:
                ld      (CLOC),hl
                inc     hl
scanr_length:
                pop     de
                and     a
                sbc     hl,de
                ld      b,h
                ld      c,l             ; BC = the run's length
                ld      h,d
                ld      l,e
                ld      a,2
                call    scan_paint
                pop     de
                ret
scanr_none:
                ld      hl,0
                ld      d,h
                ld      e,l
                ld      c,l
                ret

scanr_mc:
                ld      hl,0
                ld      c,l             ; nothing painted
scanr_mc_skip:
                call    scan_mc_get
                jr      nz,scanr_mc_run
                dec     de
                ld      a,d
                or      e
                ret     z               ; DE ran out
                call    tright
                jr      nc,scanr_mc_skip
                ld      d,h             ; the row's end: DE = 0
                ld      e,l
                ret
scanr_mc_run:
                push    hl
                ld      hl,(CLOC)
                call    scan_save
                pop     hl
scanr_mc_count:
                inc     hl
                call    scan_mc_put
                call    tright
                ret     c               ; that was the row's last pixel
                call    scan_mc_get
                jr      nz,scanr_mc_count
                ret

; Saves the pixel HL, CMASK in CSAVEA and CSAVEM.
; Registers: AF
scan_save:
                ld      (CSAVEA),hl
                ld      a,(CMASK)
                ld      (CSAVEM),a
                ret

;-------------------------------------
; $00C5 SCANL
; Function : PAINT's scan to the left along the graphics cursor's row: paints
;            the pixels left of the cursor, up to the next one of the border
;            colour (BRDATR) or the row's start, in ATRBYT
; Output   : HL - the number of pixels
;            C  - not 0 if a pixel was painted, 0 if there was none or all
;                 were ATRBYT already
;            CLOC, CMASK - the leftmost of the pixels, or the start
; Registers: AF, BC, DE, HL
; Remark   : See SCANR
scanl_sub:
                ld      hl,0
                ld      c,l             ; nothing painted
                ld      a,(SCRMOD)
                cp      5
                jr      c,scanl_mc
                ld      hl,(CLOC)
                ld      a,h
                or      l
                ret     z
                push    hl
                dec     hl
                push    hl
                ld      a,(BRDATR)
                ld      b,4             ; to the left, for this colour
                call    scan_srch
                jr      c,scanl_left
                ld      hl,-1
scanl_left:
                inc     hl
                ld      (CLOC),hl
                ex      de,hl           ; DE = the leftmost pixel
                pop     bc              ; the pixel left of the start
                pop     hl
                and     a
                sbc     hl,de
                jr      nz,scanl_some
                ld      c,l             ; the border is next to the start
                ret
scanl_some:
                push    hl
                ld      h,b
                ld      l,c
                pop     bc              ; BC = the number of pixels
                ld      a,6             ; to the left, for another colour
                jr      scan_paint

scanl_mc:
                call    tleftc
                ret     c               ; the row's start
                call    scan_mc_get
                jp      z,tright        ; back off the border
                inc     hl
                call    scan_mc_put
                jr      scanl_mc

; Paints the BC pixels from X = DE of row CMASK in ATRBYT, unless they all have
; that colour.
; Input    : HL, A - X and direction (SCAN_SRCH's B) to look for a pixel of
;                    another colour
; Output   : HL = BC on entry; C = $FF if painted, else 0
; Registers: AF, BC, HL
scan_paint:
                push    bc
                ld      b,a
                ld      a,(ATRBYT)
                call    scan_srch
                pop     bc
                jr      nc,scan_paint_same
                and     a
                sbc     hl,de
                sbc     hl,bc
scan_paint_same:
                ld      h,b
                ld      l,c
                ld      c,0
                ret     nc              ; none, or beyond the run
                bit     7,h             ; a negative length: SCANR from past
                ret     nz              ; the right edge
                ld      a,(LOGOPR)
                push    af
                xor     a
                ld      (LOGOPR),a
                ld      c,$80           ; LMMV
                ld      a,(SCRMOD)
                cp      8
                jr      c,scan_paint_go
        IF VDP = V9958
                call    yae_check
                jr      nz,scan_paint_byte
                ld      a,(ATRBYT)      ; SCREEN 10: only the colour's low 4 bits
                ld      b,a
                and     $0F
                ld      (ATRBYT),a
                ld      a,c
                call    draw_row
                ld      a,b
                ld      (ATRBYT),a
                jr      scan_paint_end
scan_paint_byte:
        ENDIF
                ld      c,$C0           ; HMMV: a pixel is a byte
scan_paint_go:
                ld      a,c
                call    draw_row
scan_paint_end:
                pop     af
                ld      (LOGOPR),a
                ld      c,$FF
                ret

; Searches row CMASK of page ACPAGE by the VDP's SRCH command.
; Input    : HL - X to start from, A - colour, B - ARG: 0 for this colour, 2
;            for another one, plus 4 to search to the left
; Output   : C-flag set: found, HL = X; clear: not found
; Registers: AF, BC, HL
scan_srch:
                push    af
        IF VDP = V9958
                call    yae_check
                jr      z,yae_srch
        ENDIF
                ld      a,32
                call    scan_xy         ; SX, SY
                pop     af
                out     (c),a           ; CLR
                out     (c),b           ; ARG
                ld      a,$60           ; SRCH
                out     (c),a
                ei
                call    wait_ce         ; A = S#2, shifted right
                and     $08             ; BD: found
                ret     z
                ld      a,8
                call    vdpsta
                ld      l,a
                ld      a,9
                call    vdpsta
                and     1
                ld      h,a
                scf
                ret

        IF VDP = V9958
; SCAN_SRCH for SCREEN 10, where SRCH cannot leave out a pixel's low three bits.
yae_srch:
                pop     af
                ld      c,a
                scf
                call    yae_colour
                and     $F8
                ld      c,a
                ld      a,(CMASK)
                ld      h,a
                call    wait_ce         ; a command may still be drawing
                call    nsetrd
yae_srch_pixel:
                ld      a,l             ; a read near the end of row 63, 127 or 191
                cp      $FD             ; moves R#14 on to the next 16 KB
                jr      c,yae_srch_low
                call    nsetrd
                jr      yae_srch_read
yae_srch_low:
                di
                ld      a,l
                out     (VDP_ADDR),a
                ld      a,h
                and     $3F
                out     (VDP_ADDR),a
                ei
yae_srch_read:
                inc     hl              ; time for the VDP
                dec     hl
                in      a,(VDP_DATA)
                and     $F8
                sub     c
                jr      z,yae_srch_test
                ld      a,2             ; another colour
yae_srch_test:
                xor     b
                and     2
                jr      z,yae_srch_found
                bit     2,b
                jr      nz,yae_srch_left
                inc     l
                jr      nz,yae_srch_pixel
                ret                     ; NC
yae_srch_left:
                ld      a,l
                dec     l
                or      a
                jr      nz,yae_srch_pixel
                ret                     ; NC
yae_srch_found:
                ld      h,0
                scf
                ret
        ENDIF

; Waits for the VDP to be ready for a command and turns interrupts off.
; Registers: AF
scan_cmd:
                call    wait_ce
                di
                ret

; Waits for the VDP, sends X = HL and row CMASK of page ACPAGE from register A
; on, and gets ready to send R#44 and up. Interrupts are off afterwards.
; Registers: AF, C
scan_xy:
                push    af
                call    scan_cmd
                pop     af
                call    scan_r17
                out     (c),l
                out     (c),h
                call    scan_row
                ld      a,44
; Sets R#17 to A, for writes from that register on through port C.
; Registers: A, C
scan_r17:
                out     (VDP_ADDR),a
                ld      a,$80 + 17
                out     (VDP_ADDR),a
                ld      c,VDP_REGS
                ret

; Sends row CMASK, page ACPAGE to port C.
; Registers: AF
scan_row:
                ld      a,(CMASK)
                out     (c),a
                ld      a,(ACPAGE)
                out     (c),a
                ret

; Reads the graphics cursor's block of the multicolour grid.
; Output   : B - its colour; Z if that is the border colour
; Registers: AF, B
scan_mc_get:
                call    readc
                ld      b,a
                ld      a,(BRDATR)
                cp      b
                ret

; Sets the graphics cursor's block to ATRBYT, if it has another colour.
; Input    : B - its colour
; Output   : C - not 0 if set, else kept
; Registers: AF
scan_mc_put:
                ld      a,(ATRBYT)
                cp      b
                ret     z
                ld      c,1
                jp      setc

;-------------------------------------
; $00C9 NVBXLN
; Function : Draws the outline of a rectangle
; Input    : BC, DE         - X and Y of one corner
;            GXPOS, GYPOS   - X and Y of the opposite one
;            ATRBYT, LOGOPR - colour and logical operation
; Output   : GXPOS, GYPOS   - the end of the last line drawn
; Registers: AF, BC, DE, HL, AF'
; Remark   : Both corners are clipped by SCALXY. No pixel is drawn twice,
;            unless the rectangle is two pixels high.
nvbxln:
                call    scalxy_sub
                push    de
                push    bc
                call    scalxy_gpos
                pop     hl
                and     a
                sbc     hl,bc           ; Z: one pixel wide
                add     hl,bc           ; C: HL < BC, keeps Z
                jr      nc,nvbxln_x
                push    hl
                ld      h,b
                ld      l,c
                pop     bc
nvbxln_x:                               ; BC = the left side, HL the right
                ld      (GXPOS),hl
                pop     hl
                ex      de,hl
                ld      (GYPOS),hl
                jr      z,nvbxln_line
                ld      a,l
                cp      e
                jr      z,nvbxln_line   ; one pixel high
                jr      nc,nvbxln_y
                ex      de,hl
nvbxln_y:                               ; DE = the top, HL the bottom
                call    nvbxln_row      ; the bottom
                call    nvbxln_row      ; the top
                inc     e
                dec     l
                ld      (GYPOS),hl
                push    bc
                ld      bc,(GXPOS)
                call    dogrph          ; the right side, between the two
                pop     bc
                ld      (GXPOS),bc
nvbxln_line:
                jp      dogrph          ; the left side
nvbxln_row:
                ex      de,hl
                ld      (GYPOS),de
                jr      nvbxln_line

;-------------------------------------
; $00CD NVBXFL
; Function : Draws a filled rectangle
; Input    : BC, DE         - X and Y of one corner
;            GXPOS, GYPOS   - X and Y of the opposite one
;            ATRBYT, LOGOPR - colour and logical operation
; Output   : GXPOS, GYPOS   - clipped by SCALXY
; Registers: AF, HL, AF'
; Remark   : Both corners are clipped. Returns when the VDP has finished.
nvbxfl:
                push    bc
                push    de
                ld      a,$80           ; LMMV
                call    dogrph_cmd
                call    scalxy_gpos
                ld      (GXPOS),bc
                ld      (GYPOS),de
                call    wait_ce
                pop     de
                pop     bc
                ret

;-------------------------------------
; $0115 CLS
; Function : Clears the screen of the mode in SCRMOD; in SCREEN 0 and 1 as
;            CLRTXT; SCREEN 2-4 also get their border colour
; Input    : BAKCLR, BDRCLR, ACPAGE
; Registers: All
cls_sub:
        IF VDP = V9958
                call    c,kanji_no_cls          ; BASIC's statement CLS
        ENDIF
                ld      a,(SCRMOD)
                cp      2
                jr      c,clrtxt
                cp      5
                jp      nc,cls
                call    cls
                ld      a,(BDRCLR)
                ld      b,a
                ld      c,7
                jp      wrtvdp

;-------------------------------------
; $0119 CLRTXT
; Function : Clears 24 rows of text at NAMBAS in any screen mode, puts the
;            cursor home and draws the function key line if it is on
; Input    : ACPAGE; SCREEN 0: LINLEN (80 columns above 40)
; Registers: All
; Remark   : The interrupt state stays as it was, but with a V9938 the key
;            line leaves interrupts on.
clrtxt:
        IF VDP = V9958
                call    kanji_on
                ld      ix,$4013
                jp      nz,kanji_call
        ENDIF
                ld      a,i             ; P/V: interrupts on
                jp      pe,clrtxt_clear
                ld      a,i             ; again: an NMOS Z80 reads P/V 0 when
clrtxt_clear:                           ; an interrupt comes during LD A,I
                push    af
                ld      a,(SCRMOD)
                or      a
                call    z,cls_screen0   ; returns Z
                call    nz,cls_screen1
                ld      a,(CNSDFG)
                or      a
        IF VDP = V9958
                call    nz,dspfnk_main
                pop     bc
        ELSE
                pop     bc
                jp      nz,dspfnk_main
        ENDIF
                bit     2,c             ; P/V as it was
                ret     nz
clrtxt_di:
                di
                ret

;-------------------------------------
; $0121 DELLNO
; Function : Deletes a row of text: the rows below it move up and the bottom
;            row becomes blank. Nothing happens below the bottom row.
; Input    : L - the row, from 1; ACPAGE (the blank row is always in page 0)
; Registers: All
; Remark   : Interrupts are on afterwards, but with a V9958 as they were.
dellno:
                call    line_count
                jr      c,line_none
                ld      e,h
                push    de              ; E = the row to blank
                jr      z,line_blank
                push    af
                push    hl
                call    line_linttb
                inc     hl
                ldir
                ld      hl,FSTPOS
                dec     (hl)            ; INLIN's start row moves up too
                pop     hl
                call    line_addr
                jr      line_move

;-------------------------------------
; $0125 INSLNO
; Function : Inserts a blank row of text: the row and those below it move
;            down and the bottom row is lost. Nothing happens below that row.
; Input    : L - the row, from 1; ACPAGE (the blank row is always in page 0)
; Registers: All
; Remark   : Interrupts are on afterwards, but with a V9958 as they were.
inslno_sub:
                push    hl
                call    inslno
                pop     hl
                ret
inslno:
                call    line_count
                jr      c,line_none
                ld      e,l
                push    de              ; E = the row to blank
                jr      z,line_blank
                push    af
                ld      l,h
                push    hl
                call    line_linttb
                push    hl
                dec     hl
                lddr
                pop     hl
                ld      (hl),h          ; the bottom row's line ends there
                pop     hl
                call    line_addr
                xor     a               ; BC = -BC
                ld      b,a
                sub     c
                ld      c,a
                dec     b
line_move:                              ; row HL + BC to row HL, and so on
                pop     af
line_move_loop:
                push    af
                push    bc
                ld      d,h
                ld      e,l
                add     hl,bc
                push    hl
                call    line_copy
                pop     hl
                pop     bc
                pop     af
                dec     a
                jr      nz,line_move_loop
line_blank:
                pop     hl
                ld      h,1
                ld      ix,$0168        ; EOL
                jp      call_main
line_none:
                ei
                ret

; Input    : L - a row
; Output   : H - the bottom row, above the function key line
;            A - the number of rows below row L; Z: none, C: L is below H
; Registers: BC, DE
; Remark   : With a V9958 and interrupts off, the caller's RET turns them off
;            again, unless L is below H.
line_count:
                ld      a,(CNSDFG)      ; -1: the key line is on
                ld      h,a
                ld      a,(CRTCNT)
                add     a,h
                ld      h,a
                sub     l
        IF VDP = V9958
                ret     c
                ld      b,a
                pop     de
                ld      a,i             ; P/V: interrupts on
                jp      pe,line_count_int
                ld      a,i             ; see CLRTXT
                jp      pe,line_count_int
                push    hl
                ld      hl,clrtxt_di
                ex      (sp),hl
line_count_int:
                push    de
                ld      a,b
                or      a
        ENDIF
                ret

; Input    : L - a row, A - a number
; Output   : HL, DE - the row's entry in LINTTB, BC = A
; Registers: F
line_linttb:
                ld      c,a
                ld      b,0
                ld      h,b
                ld      de,LINTTB-1
                add     hl,de
                ld      d,h
                ld      e,l
                ret

; Input    : L - a row, from 1
; Output   : HL - the VRAM address of its first character, BC - a row's width
; Registers: AF, DE
line_addr:
                ld      e,l
                ld      a,(SCRMOD)
                call    mode_width
                ld      bc,80
                or      a
                jr      z,line_addr_width
                ld      c,40
                dec     a
                jr      z,line_addr_width
                ld      c,32
line_addr_width:
                ld      a,(LINLEN)
                ld      l,a
                ld      a,c
                sub     l
                inc     a
                srl     a               ; the left margin, rounded up
                ld      hl,(NAMBAS)
                ld      d,b
                push    de
                ld      e,a
                add     hl,de
                pop     de
line_addr_row:
                dec     e
                ret     z
                add     hl,bc
                jr      line_addr_row

;-------------------------------------
; $0129 PUTVRM
; Function : Writes a character to the text screen, in the active page
; Input    : C - the character
;            H - the column, L - the row, both from 1
; Registers: AF, DE
putvrm:
                push    hl
                push    bc
                push    hl
                call    line_addr
                pop     de
                ld      e,d
                dec     e
                ld      d,0
                add     hl,de
                call    nsetwr
                pop     bc
                pop     hl
                ld      a,c
                out     (VDP_DATA),a
                ret

; Copies LINLEN characters in the active page, 40 at a time (LINWRK's size)
; Input    : HL - from, DE - to
; Registers: All
line_copy:
                ld      a,(LINLEN)
line_copy_part:
                ld      bc,40
                cp      c
                jr      nc,line_copy_size
                ld      c,a
line_copy_size:
                sub     c
                push    af              ; the characters after this part
                push    de
                push    bc
                ld      de,LINWRK
                push    de
                call    ldirmv_new      ; keeps HL
                pop     de
                pop     bc
                ex      (sp),hl
                push    bc
                call    ldirvm_new      ; keeps HL too
                pop     bc
                add     hl,bc
                ex      de,hl
                pop     hl
                add     hl,bc
                pop     af
                jr      nz,line_copy_part
                ret

;-------------------------------------
; $0135 KYKLOK
; Function : Switches the kana lock (KANAST) and its lamp. With bit 0 of MODE
;            set it clears that bit and only turns the lamp off. Does nothing
;            outside Japan.
; Registers: AF, B, HL
kyklok:
                call    japanese_only
                ld      b,$80           ; bit 7 of PSG register 15: lamp off
                ld      hl,MODE
                bit     0,(hl)
                res     0,(hl)
                jr      nz,kyklok_lamp
                ld      hl,KANAST
                ld      a,(hl)
                inc     a
                jr      z,kyklok_kana   ; $FF, on: off
                ld      a,$FF
                ld      b,0
kyklok_kana:
                ld      (hl),a
kyklok_lamp:
                ld      a,15
                out     (PSG_REGS),a
                in      a,(PSG_STAT)
                and     $7F
                or      b
                out     (PSG_DATA),a
                ei
                ret

;-------------------------------------
; $0105 GETPAT, which keeps C, and $012D WRTVDP, which keeps B
getpat_sub:
                push    bc
                call    getpat
                pop     bc
                ei
                ret

wrtvdp_sub:
                push    bc
                call    wrtvdp
                pop     bc
                ret

;-------------------------------------
; $0139 PUTCHR
; Function : Puts a character in the key buffer, as if it was typed. Does
;            nothing outside Japan.
; Input    : A  - the character
;            Z  - put it in as it is
;            NZ - with bit 0 of MODE set: a letter waits until it makes a
;                 syllable, which goes in as kana, and a few signs become
;                 Japanese ones. With that bit clear: as it is.
; Output   : Z - put in as it is: the buffer is full, the character is lost
; Registers: AF, HL
; Cells    : CHRCNT: how many letters wait; ROMA: which, as capitals;
;            bit 7 of MODE: the last letter was a capital, so katakana
putchr:
                call    japanese_only
                jr      z,putchr_as_is
                ld      hl,MODE
                bit     0,(hl)
                jr      z,putchr_as_is
                push    de
                push    bc
                call    romaji
                pop     bc
                pop     de
                ei
                ret
putchr_as_is:
                call    putchr_put
                ei
                ret

; Puts A in the key buffer. Z: it was full.
; Registers: AF, HL
putchr_put:
                ld      hl,(PUTPNT)
                ld      (hl),a
                inc     hl
                ld      a,l
                cp      (KEYBUF + 40) % 256
                jr      nz,putchr_next
                ld      hl,KEYBUF
putchr_next:
                ld      a,(GETPNT)
                cp      l
                ret     z
                ld      (PUTPNT),hl
                ret

; Puts A in the key buffer: hiragana ($80-$9F, $E0-$FF), which becomes
; katakana when the last letter was a capital, or a sign ($A0-$DF).
; Registers: AF
kana_put:
                push    hl
                ld      hl,MODE
                bit     7,(hl)
                jr      z,kana_put_it
                ld      h,a
                add     a,a
                xor     h
                and     $40             ; bits 5 and 6 differ: a sign
                ld      a,h
                jr      nz,kana_put_it
                xor     $20
kana_put_it:
                call    putchr_put
                pop     hl
                ret

; The character A is typed in Latin letters, to become kana.
; Registers: AF, BC, DE, HL
romaji:
                ld      e,a
                and     $DF
                cp      'A'
                jr      c,romaji_sign
                cp      'Z' + 1
                jr      nc,romaji_sign
                ld      hl,MODE
                res     7,(hl)
                bit     5,e
                jr      nz,romaji_letter
                set     7,(hl)
romaji_letter:
                ld      e,a
                ld      hl,romaji_vowels
                ld      bc,5
                cpir
                ld      hl,CHRCNT
                jr      z,romaji_vowel  ; C = 0-4 for A I U E O

                ; A consonant. X is the long vowel sign, whatever waits.
                cp      'X'
                jr      z,romaji_long
                ld      a,(hl)
                inc     hl              ; ROMA
                and     a
                jr      nz,romaji_waits
                ld      a,e
                cp      'Q'             ; does not start a syllable
                ret     z
                jr      romaji_first
romaji_waits:
                dec     a
                jr      z,romaji_second
                ; Two wait: the first of them is dropped.
                inc     hl
                ld      a,(hl)
                dec     hl
                ld      (hl),a
romaji_second:
                ld      a,(hl)
                cp      'N'
                jr      nz,romaji_not_n
                ; N without a vowel or Y behind it is a syllable; NN makes one.
                ld      a,e
                cp      'Y'
                jr      z,romaji_two
                ld      a,$FD
                call    kana_put
                ld      a,e
                cp      'N'
                jr      nz,romaji_first
                xor     a
                ld      (CHRCNT),a
                ret
romaji_not_n:
                cp      e
                jr      nz,romaji_two
                ld      a,$8F           ; the same letter twice: the small TU
                call    kana_put
romaji_first:
                ld      (hl),e
                dec     hl
                ld      (hl),1
                ret
romaji_two:
                inc     hl
                ld      (hl),e
                dec     hl
                dec     hl
                ld      (hl),2
                ret
romaji_long:
                ld      (hl),0
                ld      a,$B0
                jp      kana_put

; No letter: what waits is dropped.
romaji_sign:
                xor     a
                ld      (CHRCNT),a
                ld      hl,romaji_signs_jis
                ld      a,(KANAMD)
                and     a
                jr      nz,romaji_sign_get
                ld      hl,romaji_signs
romaji_sign_get:
                ld      a,e
                ld      bc,8
                cpir
                jp      nz,putchr_put
                ld      c,7
                add     hl,bc
                ld      a,(hl)
                jp      putchr_put

; A vowel: C = 0-4 for A I U E O, HL = CHRCNT. B and E become the letters
; that wait, 0 for none.
romaji_vowel:
                ld      a,(hl)
                ld      (hl),b          ; B = 0
                inc     hl
                ld      e,b
                and     a
                jr      z,romaji_pair
                dec     a
                jr      z,romaji_one
                ld      b,(hl)
                inc     hl
romaji_one:
                ld      e,(hl)
romaji_pair:
                ; TSU is TU; before the other vowels the T is dropped.
                ld      a,b
                cp      'T'
                jr      nz,romaji_find
                ld      a,e
                cp      'S'
                jr      nz,romaji_find
                ld      a,c
                cp      2
                jr      nz,romaji_find
                ld      e,'T'
                ld      b,0
romaji_find:
                ld      hl,romaji_pairs
romaji_find_lp:
                ld      a,(hl)
                inc     hl
                inc     a
                jr      z,romaji_plain  ; the end of the list: only E counts
                dec     a
                cp      b
                ld      a,(hl)
                inc     hl
                jr      nz,romaji_find_no
                cp      e
                jr      z,romaji_small_y
romaji_find_no:
                inc     hl
                inc     hl
                jr      romaji_find_lp

romaji_small_y:
                ; Another syllable with a small YA, YI, YU, YE or YO behind it.
                ld      e,(hl)
                inc     hl
                ld      d,(hl)          ; its vowel; bit 7: with I it stays alone
                push    bc
                ld      a,d
                and     $7F
                ld      c,a
                ld      a,e
                and     a
                call    nz,romaji_plain
                pop     bc
                ld      a,d
                add     a,a
                jr      nc,romaji_small_y_put
                ld      a,c
                dec     a
                ret     z
romaji_small_y_put:
                ld      hl,romaji_small
                ld      b,0
                add     hl,bc
                ld      a,(hl)
                jp      kana_put

; One consonant E (0: none) and the vowel C.
; Registers: AF, B, HL
romaji_plain:
                ld      a,e
                ld      hl,romaji_y
                cp      'Y'
                jr      z,romaji_word
                ld      hl,romaji_w
                cp      'W'
                jr      z,romaji_word
                cp      'F'
                ld      a,$EC
                jr      z,romaji_f
                ld      a,e
                cp      'V'
                jr      z,romaji_v
                ld      hl,romaji_rows
                ld      b,ROMAJI_ROWS
romaji_rows_lp:
                ld      a,(hl)
                inc     hl
                cp      e
                jr      z,romaji_row
                inc     hl
                inc     hl
                djnz    romaji_rows_lp
                ret
romaji_row:
                ld      a,(hl)
                add     a,c
                call    kana_put
                inc     hl
romaji_mark:
                ld      a,(hl)
                and     a
                ret     z
                jp      kana_put
romaji_word:
                ld      b,0
                add     hl,bc
                add     hl,bc
                ld      a,(hl)
                call    kana_put
                inc     hl
                jr      romaji_mark
romaji_v:
                ld      a,$93
                call    kana_put
                ld      a,$DE
romaji_f:
                call    kana_put
                ld      a,c
                cp      2
                ret     z               ; U needs no small vowel
                add     a,$87
                jp      kana_put

romaji_vowels:  db      "OEUIA"
; The signs that change, then what they become: for KANAMD other than 0, and 0.
romaji_signs_jis:
                db      $40,$5B,$5C,$7B,$7D,$3C,$3E,$3F
                db      $DE,$DF,$B0,$A2,$A3,$A4,$A1,$A5
romaji_signs:
                db      $3A,$5D,$7B,$2A,$7D,$3E,$3F,$5F
                db      $DE,$A1,$A2,$B0,$A3,$A4,$DF,$A5
; Two letters (0: one letter only), the syllable that stands for them before
; the small YA (0: none) and its vowel, bit 7: with I nothing small behind it.
romaji_pairs:
                db      0,"JZ",$81
                db      "CHT",$81
                db      "SHS",$81
                db      "THT",3
                db      "DHD",3
                db      "BYB",1
                db      "CYT",1
                db      "DYD",1
                db      "FYF",2
                db      "GYG",1
                db      "HYH",1
                db      "JYZ",1
                db      "KYK",1
                db      "LY",0,0
                db      "MYM",1
                db      "NYN",1
                db      "PYP",1
                db      "QYQ",1
                db      "RYR",1
                db      "SYS",1
                db      "TYT",1
                db      "VYV",1
                db      "ZYZ",1
                db      $FF
romaji_small:   db      $8C,$88,$8D,$8A,$8E
; A consonant, its kana with A (the other vowels follow) and the mark behind it.
romaji_rows:
                db      0,$91,0
                db      "C",$91,0
                db      "Q",$91,0
                db      "K",$96,0
                db      "G",$96,$DE
                db      "S",$9B,0
                db      "Z",$9B,$DE
                db      "T",$E0,0
                db      "D",$E0,$DE
                db      "N",$E5,0
                db      "H",$EA,0
                db      "B",$EA,$DE
                db      "P",$EA,$DF
                db      "M",$EF,0
                db      "R",$F7,0
                db      "L",$87,0
ROMAJI_ROWS:    equ     ($ - romaji_rows) / 3
; Y and W with the five vowels.
romaji_y:       db      $F4,0,$92,0,$F5,0,$92,$8A,$F6,0
romaji_w:       db      $FC,0,$93,$88,$93,0,$93,$8A,$86,0

; Returns if the main ROM's character set (the low 4 bits
; of $002B) is Japanese; else it returns to the caller's caller.
; Registers: none
japanese_only:
                push    hl
                push    de
                push    bc
                push    af
                ld      hl,$002B
                ld      a,(EXPTBL)
                call    rdslt
                and     $0F
                jr      nz,japanese_only_no
                pop     af
                pop     bc
                pop     de
                pop     hl
                ret
japanese_only_no:
                pop     af
                pop     bc
                pop     de
                pop     hl
                inc     sp              ; the caller's own return address
                inc     sp
                ret

;-------------------------------------
; $013D SETPAG
; Function:  Switches to display page DPPAGE: makes the copies of the VDP's
;            registers fit SCRMOD and the page, and sends them all
; Input:     DPPAGE, SCRMOD, LINLEN (SCREEN 0: 80 columns above 40), the
;            addresses of the mode's tables
; Output:    A - SCRMOD
; Registers: A
; Remark:    Does nothing with SCRMOD above 8. Interrupts are on afterwards.
setpag:
                push    af
                push    hl
                push    de
                push    bc
                ld      a,(SCRMOD)
                cp      9
                call    c,setmode_dppage
                pop     bc
                pop     de
                pop     hl
                pop     af
                ld      a,(SCRMOD)
                ret

;-------------------------------------
; $00E5 SETTXT, $00E9 SETT32, $00ED SETGRP, $00F1 SETMLT
; Function : Switch the VDP, not the work area, to SCREEN 0, 1, 2 or 3
; Input    : LINLEN (SCREEN 0: 80 columns above 40), the addresses of the
;            mode's tables, DPPAGE
; Registers: All; interrupts are on afterwards
settxt:
                xor     a
                db      $21             ; LD HL,nn: skips the next LD A
sett32:
                ld      a,1
                db      $21
setgrp:
                ld      a,2
                db      $21
setmlt:
                ld      a,3
setmode_dppage:
                push    af
                call    wait_retrace
                pop     af
                ld      bc,(DPPAGE)     ; C = the page shown
                call    setmode
                ei
                ret

; Waits until the VDP has just finished the picture (bit 6 of S#2 goes to 1): all calls that set a mode or a page do,
; and come back right after it. Evidence: evidence/modeframe_probe.py.
; Output   : interrupts are off, with that moment's interrupt waiting, so the clock loses no tick
; Registers: AF
wait_retrace:
                ld      a,2
                call    vdpsta          ; with interrupts on between two looks
                and     $40
                jr      nz,wait_retrace
                ld      a,2
                di
                out     (VDP_ADDR),a
                ld      a,$80 + 15
                out     (VDP_ADDR),a
wait_retrace_lp:
                in      a,(VDP_STAT)
                and     $40
                jr      z,wait_retrace_lp
                xor     a
                out     (VDP_ADDR),a
                ld      a,$80 + 15
                out     (VDP_ADDR),a
                ret

;-------------------------------------
; $00D1 CHGMOD, $00D5 INITXT, $00D9 INIT32, $00DD INIGRP, $00E1 INIMLT
; Function : Switch to a screen mode, 0-8, and clear it
; Input    : CHGMOD: A - the mode; above 8 nothing happens
;            LINL40, LINL32, the colours, the addresses of the mode's tables
; Output   : SCRMOD, OLDSCR, LINLEN, the ...BAS cells, the pages
; Registers: All
; Remark   : Interrupts are off afterwards, as CALSLT turned them off; the
;            main ROM's EXTROM puts them back as they were.
initxt:
                xor     a
                db      $21             ; LD HL,nn: skips the next LD A
init32:
                ld      a,1
                db      $21
inigrp:
                ld      a,2
                db      $21
inimlt:
                ld      a,3
chgmod:
                cp      9
                jr      c,chgmod_valid
                ei
                ret
chgmod_valid:
                ld      (SCRMOD),a
                ld      e,a
        IF VDP = V9958
                call    kanji_mode      ; its text screen has no sprites, and can be interlaced
                jr      z,chgmod_registers
                ld      hl,(RG8SAV)
                res     1,l
                ld      a,h
                and     $F3
                ld      h,a
                ld      (RG8SAV),hl
chgmod_registers:
        ENDIF
                ld      bc,(RG0SAV - 1) ; R#0 as in its copy before interrupts are
                ld      c,0             ; let in: a line interrupt switched on
                call    wrtvdp          ; past the copy would never end
                ei
                call    disscr

                ld      hl,0
                ld      (DPPAGE),hl     ; and ACPAGE
        IF VDP = V9958
                ld      (RG25SAV + 1),hl ; no horizontal scroll
                ld      a,(RG25SAV)     ; ends SCREEN 10-12: YJK and YAE off,
                and     $E4             ; and the scroll's MSK and SP2
                ld      (RG25SAV),a
        ENDIF
                xor     a
                ld      (RG8SAV + 23 - 8),a
                ld      hl,RG1SAV
                res     7,(hl)          ; no use on MSX2
                set     5,(hl)          ; VDP interrupts on
                ; The aspect ratio is 1, in SCREEN 6 and 7 (512 pixels) 2
                ld      hl,$0100
                ld      b,h
                ld      c,l
                ld      a,e
                sub     6
                cp      2
                jr      nc,chgmod_aspect
                inc     h
                ld      bc,$0080
chgmod_aspect:
                ld      (ASPCT1),hl
                ld      (ASPCT2),bc

                ld      a,e
                cp      5
                jr      nc,chgmod_bitmap
                cp      2
                jr      nc,chgmod_bases
                ld      (OLDSCR),a
                or      a
                ld      a,(LINL32)
                jr      nz,chgmod_linlen
                ld      a,(LINL40)
chgmod_linlen:
                ld      (LINLEN),a
                ld      a,e
chgmod_bases:
                bit     2,a
                jr      z,chgmod_not4
                rrca                    ; SCREEN 4 has SCREEN 2's cells
chgmod_not4:
                add     a,a
                ld      l,a
                add     a,a
                add     a,a
                add     a,l
                add     a,TXTNAM & $FF
                ld      l,a
                ld      h,TXTNAM / 256  ; HL = the mode's NAM, COL, CGP, ATR, PAT
                ld      de,NAMBAS
                ldi
                ldi
                inc     hl
                inc     hl
                ldi
                ldi                     ; CGPBAS
                ld      a,(SCRMOD)
                or      a
                jr      z,chgmod_text
                push    hl
                inc     hl
                inc     hl
                ldi
                ldi                     ; PATBAS
                pop     hl
                ldi
                ldi                     ; ATRBAS
                bit     2,a
                jr      z,chgmod_regs
                ld      bc,$1E00        ; past SCREEN 4's sprite colours
                jr      chgmod_atrbas
chgmod_text:
                ld      hl,$0800        ; the blink table of 80 columns
                ld      (TXTCOL),hl
                ld      a,(LINLEN)
                cp      41
                jr      c,chgmod_regs
                ld      h,$10
                ld      (CGPBAS),hl
                jr      chgmod_regs
chgmod_bitmap:
                ld      hl,0
                ld      (NAMBAS),hl
                cp      7
                ld      hl,$7800
                ld      bc,$7600
                jr      c,chgmod_patbas
                ld      hl,$F000
                ld      bc,$FA00
chgmod_patbas:
                ld      (PATBAS),hl
chgmod_atrbas:
                ld      (ATRBAS),bc

                ; The registers before the tables: in SCREEN 7 and 8 the VDP
                ; puts bytes at other places in its memory.
chgmod_regs:
                ld      a,(SCRMOD)
                ld      c,0
                di
                call    setmode
                ld      a,(SCRMOD)
                cp      2
                jr      nc,chgmod_graphic
                or      a
                call    nz,clrspr_tables
                call    chgclr
        IF VDP = V9958
                call    kanji_on
                ld      ix,$4010
                jr      z,chgmod_normal
                call    kanji_call      ; it becomes a bitmap
                jr      chgmod_end
chgmod_normal:
        ENDIF
                call    cls
                ld      ix,$00C9        ; FNKSB: the function key line
                call    call_main
        IF COMPILE_FONT != NO
                call    init_font       ; last: it stays whole if tables overlap
        ENDIF
                ; DE and HL as the MSX2 machines leave them: HL behind the font, E 0,
                ; D the primary slots the main ROM runs with.
                ld      hl,(CGPNT+1)
                ld      de,$0800
                add     hl,de
                in      a,(PSL_STAT)
                and     $FC             ; it is in slot 0
                ld      d,a
                jr      chgmod_end
chgmod_graphic:
                cp      5
                push    af
                call    c,chgmod_names
                pop     af
                push    af
                call    nc,chgclr
                call    cls             ; SCREEN 2-4: with all 8 bits of BAKCLR,
                pop     af
                call    c,chgclr        ; which CHGCLR cuts to 4
                call    clrspr_tables
                ld      d,0             ; D, HL as the MSX2 machines leave them
                ld      a,(SCRMOD)
                cp      3
                jr      nz,chgmod_end
                ld      d,$C0
; Out: A = 0, F = $40, B = the value of R#1, C = 1. A game that starts in
; SCREEN 2 with INIGRP uses that 0.
chgmod_end:
                call    wait_retrace
                ld      a,(RG1SAV)
                or      $40             ; the screen on; ENASCR would let the interrupt in
                ld      (RG1SAV),a
                ld      b,a
                out     (VDP_ADDR),a
                ld      a,$80 + 1
                ld      c,1
                out     (VDP_ADDR),a
                xor     a
                add     a,a
                ret

; Fills the name table of SCREEN 2-4: 0-255 three times, in SCREEN 3 each four
; rows the same 32 numbers.
chgmod_names:
                ld      hl,(NAMBAS)
                call    setwrt
                ld      d,0             ; the row
chgmod_names_row:
                ld      a,(SCRMOD)
                cp      3
                ld      a,d
                jr      z,chgmod_names_sc3
                add     a,a
                add     a,a
chgmod_names_sc3:
                add     a,a
                add     a,a
                add     a,a
                and     $E0
                ld      b,32
chgmod_names_byte:
                out     (VDP_DATA),a
                inc     a
                djnz    chgmod_names_byte
                inc     d
                ld      a,d
                cp      24
                jr      nz,chgmod_names_row
                ret

;-------------------------------------
; $00F5 CLRSPR
; Function : Initialises all sprites; with a V9958 not in SCREEN 0
; Input    : SCRMOD, ACPAGE, PATBAS, ATRBAS, FORCLR
; Output   : E - FORCLR
; Registers: AF, BC, E, HL
clrspr:
                ld      a,(RG1SAV)      ; R#1 as RG1SAV says
                call    wrtvdp_r1
        IF VDP = V9958
                ld      a,(SCRMOD)
                or      a
                ret     z
        ENDIF
                ld      hl,(PATBAS)     ; the patterns first: the attributes stay
                ld      bc,256 * 8      ; where the two overlap
                xor     a
                call    bigfil
                ld      bc,1700         ; 14 ms: the MSX2 machines take 32 ms in
clrspr_pace:                            ; all. Psycho Pig U.X.B. counts on the
                dec     bc              ; frame's interrupt before it is back.
                ld      a,b
                or      c
                jr      nz,clrspr_pace
clrspr_tables:                          ; the attributes, then the colours
                ld      a,(FORCLR)
                ld      e,a
                push    de
                ld      a,(SCRMOD)
                cp      4
                push    af
                ld      d,209           ; Y, sprite mode 1
                jr      c,clrspr_attr
                ld      d,217           ; mode 2
clrspr_attr:
                ld      hl,(ATRBAS)
                call    nsetwr
                ld      bc,$2000        ; B = counter, C = pattern number
                di
clrspr_attr_lp:
                ld      a,d
                out     (VDP_DATA),a
                inc     hl              ; wait between VRAM accesses
                inc     hl
                in      a,(VDP_DATA)    ; X is kept
                ld      a,c
                inc     hl              ; SCREEN 0 has the fewest access slots
                inc     hl
                nop
                out     (VDP_DATA),a
                inc     c
                call    gspsiz
                jr      nc,clrspr_attr_8
                inc     c
                inc     c
                inc     c
clrspr_attr_8:
                ld      a,e
                out     (VDP_DATA),a    ; colour
                djnz    clrspr_attr_lp
                ei
                pop     af
                ld      a,e
                pop     de
                ret     c               ; no colour table in mode 1
                ld      hl,(ATRBAS)
                dec     h
                dec     h
                ld      bc,32 * 16
                jp      bigfil

; Makes the copies of the registers fit a screen mode and page, and sends all
; copies to the VDP.
; Input:     A = the mode (0-8), C = the page; interrupts off
; Registers: AF, BC, DE, HL, BC', DE', HL'
setmode:
                call    mode_width
                ld      e,a
                add     a,a
                add     a,e
                ld      e,a
                ld      d,0
                ld      hl,setmode_modes
                add     hl,de
                ld      b,(hl)          ; B = the mode bits
                push    hl
                ld      hl,RG0SAV
                ld      a,b
                xor     (hl)
                and     $0E
                xor     (hl)
                ld      (hl),a
                inc     hl              ; RG1SAV
                ld      a,b
                rrca
                xor     (hl)
                and     $18
                xor     (hl)
                ld      (hl),a
                bit     7,b
                jr      z,setmode_lines
                ld      a,(NAMBAS + 1)  ; SCREEN 5-8: R#2 is the page, one
                rla                     ; further with NAMBAS at $8000 or up
                ld      a,c
                adc     a,0
                rrca
                rrca
                rrca
                or      $1F
                ld      (RG2SAV),a
setmode_lines:
                ld      hl,RG8SAV + 9 - 8
                ld      a,b
                xor     (hl)
                and     $80             ; 212 lines in SCREEN 5-8, else 192
                xor     (hl)
                ld      (hl),a
                pop     hl
                inc     hl
                ld      a,(hl)
                inc     hl
                ld      e,(hl)
                ld      hl,setmode_lists
                add     hl,de
                push    hl
                ld      l,c
                ld      h,d
setmode_page:
                add     hl,hl
                dec     a
                jr      nz,setmode_page
                ex      de,hl           ; DE = the page's address / 64
                pop     hl              ; HL = the mode's list

                exx
                ld      hl,RG2SAV
                ld      de,setmode_shifts
                exx
setmode_table:
                ld      a,(hl)
                inc     hl
                or      a
                jr      z,setmode_next  ; the register stays as it is
                ld      c,(hl)          ; C = the bits that are always 1
                inc     hl
                push    hl
                ld      l,a
                ld      h,TXTNAM / 256
                rla
                jr      c,setmode_cell
                ld      h,ATRBAS / 256
setmode_cell:
                ld      a,(hl)
                inc     hl
                ld      h,(hl)
                ld      l,a
                xor     a
                add     hl,hl
                rla
                add     hl,hl
                rla
                ld      l,h
                ld      h,a
                add     hl,de           ; HL = the table's address / 64
                exx
                ld      a,(de)
                exx
                ld      b,a
                inc     b
                jr      setmode_shifted
setmode_shift:
                srl     h
                rr      l
setmode_shifted:
                djnz    setmode_shift
                ld      a,l
                or      c
                push    hl
                exx
                pop     bc
                ld      (hl),a
                ld      a,(de)
                cp      2
                jr      nc,setmode_low
                push    hl
                ld      hl,RG8SAV + 10 - 8
                add     a,l
                ld      l,a
                ld      (hl),b          ; R#3 goes on in R#10, R#5 in R#11
                pop     hl
setmode_low:
                exx
                pop     hl
setmode_next:
                exx
                inc     de
                inc     hl
                ld      a,l
                exx
                cp      RG7SAV & $FF
                jr      nz,setmode_table

                xor     a
                call    scan_r17
                ld      hl,RG0SAV
                ld      b,8
                otir
                ld      hl,RG8SAV
                ld      b,16
                otir
        IF VDP = V9958
; Writes R#25 to R#27 from their copies. Interrupts have to be off.
; Registers: A, BC, HL
write_r25:
                ld      a,25
                call    scan_r17
                ld      hl,RG25SAV
                ld      b,3
                otir
        ENDIF
                ret

; Input    : A - a screen mode
; Output   : A - 0 for SCREEN 0 with 80 columns, 1 with 40, else the mode + 1
; Registers: F
mode_width:
                or      a
                jr      nz,mode_width_found
                ld      a,(LINLEN)
                cp      41
                ccf
                sbc     a,a             ; -1: 80 columns
mode_width_found:
                inc     a
                ret

; For R#2-R#6: the table's address / 64 is shifted right by
setmode_shifts:
                db      4,0,5,1,5

; For SCREEN 0 with 80 columns, with 40, SCREEN 1-8:
; - bit 7: 212 lines, bit 5-4: M1-M2 (R#1), bit 3-1: M5-M3 (R#0)
; - a page is 64 bytes shifted left by this
; - the list below
setmode_modes:
                db      $24,7,setmode_text80 - setmode_lists
                db      $20,6,setmode_text40 - setmode_lists
                db      $00,8,setmode_sc1 - setmode_lists
                db      $02,8,setmode_sc2 - setmode_lists
                db      $10,8,setmode_sc3 - setmode_lists
                db      $04,8,setmode_sc4 - setmode_lists
                db      $86,9,setmode_bitmap - setmode_lists
                db      $88,9,setmode_bitmap - setmode_lists
                db      $8A,10,setmode_bitmap - setmode_lists
                db      $8E,10,setmode_bitmap - setmode_lists

; For R#2-R#6: 0, or where the table's address is and the bits always 1
setmode_lists:
setmode_text80:
                db      TXTNAM & $FF,3,TXTCOL & $FF,7,CGPBAS & $FF,0,0,0
setmode_sc1:
                db      T32NAM & $FF,0,T32COL & $FF,0,T32CGP & $FF,0
                db      T32ATR & $FF,0,T32PAT & $FF,0
setmode_sc2:
                db      GRPNAM & $FF,0,GRPCOL & $FF,$7F,GRPCGP & $FF,3
                db      GRPATR & $FF,0,GRPPAT & $FF,0
setmode_sc3:
                db      MLTNAM & $FF,0,0,MLTCGP & $FF,0
                db      MLTATR & $FF,0,MLTPAT & $FF,0
setmode_sc4:
                db      GRPNAM & $FF,0,GRPCOL & $FF,$7F,GRPCGP & $FF,3
                db      ATRBAS & $FF,3,GRPPAT & $FF,0
setmode_text40:
                db      TXTNAM & $FF,0,0,TXTCGP & $FF
setmode_bitmap:                         ; the 0s also end the list above
                db      0,0,0,ATRBAS & $FF,3,PATBAS & $FF,0

;-------------------------------------
; $0141 INIPLT
; Function:  Initialises the palette (current palette is saved in VRAM)
; Registers: AF, B, DE
iniplt:
                push    hl
                push    bc
                call    palette_vram
                call    nsetwr
                ld      bc,16
                call    wrtvdp          ; set palette index
                ld      a,15                    ; R#16's copy: the last colour
                ld      (RG8SAV + 16 - 8),a
                ld      b,32
                ld      hl,palette_vram_init
iniplt_loop:    ld      a,(hl)
                out     (VDP_DATA),a
                inc     hl
                out     (VDP_PALT),a
                djnz    iniplt_loop
                pop     bc              ; the registers as the originals leave them: B 0, C kept, DE, A 7, F $11
                ld      b,0
                pop     hl
                ld      de,$1007
                ld      a,8
                add     a,$FF
                ret

;-------------------------------------
; $0145 RSTPLT
; Function:  Restore palette from VRAM
; Registers: AF, BC, DE
rstplt:
                push    hl
                call    palette_vram
                call    nsetrd
                pop     hl
                ld      bc,16
                call    wrtvdp          ; set palette index
                ld      b,32
rstplt_loop:    in      a,(VDP_DATA)
                out     (VDP_PALT),a
                djnz    rstplt_loop
                ret

;-------------------------------------
; $0149 GETPLT
; Function:  Obtains the colorcodes from the palette
; Input:     A  - Colorcode
; Output:    B  - RRRRBBBB
;            C  - xxxxGGGG
; Registers: AF,BC,DE
getplt:
                push    hl
                ld      d,a
                call    palette_colour
                call    nsetrd
                in      a,(VDP_DATA)
                ld      b,a
                ex      (sp),hl         ; the VDP needs time between two reads
                ex      (sp),hl
                in      a,(VDP_DATA)
                ld      c,a
                pop     hl
                ret

;-------------------------------------
; $014D SETPLT
; Sets a palette index to a given RGB value.
; Input:   D = palette index
;          E = xxxxxGGG
;          A = xRRRxBBB
; Changes: AF
setplt:
                push    af
                push    bc
                push    hl
                call    palette_colour
                call    nsetwr
                pop     hl
                ld      b,d
                ld      c,16
                call    wrtvdp          ; set palette index
                pop     bc
                pop     af
                out     (VDP_PALT),a    ; set red and blue
                out     (VDP_DATA),a
                ld      a,e
                out     (VDP_PALT),a    ; set green
                out     (VDP_DATA),a
                ret

; Input    : D - a colour; above 15 it is past the table
; Output   : HL - its address in the palette table in VRAM
; Registers: AF, BC
palette_colour:
                call    palette_vram
                ld      c,d
                ld      b,0
                add     hl,bc
                add     hl,bc
                ret

; Output   : HL - the address of the screen mode's palette table in VRAM
; Registers: AF, BC
palette_vram:
                ld      a,(SCRMOD)
                call    mode_width
                ld      l,a
                ld      h,0
                add     hl,hl
                ld      bc,palette_vram_table
                add     hl,bc
                ld      a,(hl)
                inc     hl
                ld      h,(hl)
                ld      l,a
                ret

palette_vram_table:
                dw      $0f00           ; SCREEN 0 - 80 columns
                dw      $0400           ; SCREEN 0 - 40 columns
                dw      $2020           ; SCREEN 1
                dw      $1b80           ; SCREEN 2
                dw      $2020           ; SCREEN 3
                dw      $1b80           ; SCREEN 4
                dw      $7680           ; SCREEN 5
                dw      $7680           ; SCREEN 6
                dw      $fa80           ; SCREEN 7
                dw      $fa80           ; SCREEN 8

palette_vram_init:
                dw      $000,$000,$611,$733,$117,$327,$151,$627
                dw      $171,$373,$661,$664,$411,$265,$555,$777

;-------------------------------------
; $017D BEEP
; Function:  Plays the beep that SET BEEP stored in the clock chip (block 2,
;            register 10: bits 3-2 the sound, bits 1-0 the volume), then
;            GICINI
; Registers: AF, BC, IX
; Remark:    Interrupts are on during the beep, and on an MSX2 afterwards; on
;            an MSX2+ the caller's state comes back, through EXTROM.
beep:
                push    hl
                push    de
                call    beep_play
                pop     de
                pop     hl
                ret

; H in beep_play: the length of a wait. Bit 2 is 0 for sound 0 alone.
        IF TURBO_R = YES
BEEP_LONG:      equ     36              ; in ticks of 3.9 us, six of these waits for 18 * 167, 54 and 240 cycles
BEEP_SHORT:     equ     12
BEEP_PLAIN:     equ     51
        ELSE
BEEP_LONG:      equ     167
BEEP_SHORT:     equ     54
BEEP_PLAIN:     equ     240
        ENDIF
beep_play:
                ld      a,13            ; the clock chip's MODE is put back
                out     (RTC_ADDR),a
                in      a,(RTC_DATA)
                push    af
                ld      c,$2A
                call    redclk
                ld      b,a
                ld      a,13
                out     (RTC_ADDR),a
                pop     af
                out     (RTC_DATA),a
                ld      a,b
                and     3
                ld      e,a
                ld      d,0
                ld      hl,beep_volumes
                add     hl,de
                ld      c,(hl)          ; C = volume
                ld      e,4
                add     hl,de
                ld      a,b
                ld      b,(hl)          ; a volume step lasts B waits of length H
                and     $0C
                ld      e,a             ; 4 * the sound
                ld      ix,beep_tones
                add     ix,de
                ld      hl,BEEP_LONG*256 + $BE ; L = mixer: channel A
                sub     4
                jr      nz,beep_length
                ld      l,$B8           ; sound 1 is a chord: A, B and C
                ld      de,$02A7
                call    beep_period
                ld      de,$04A8
                call    beep_period     ; A = 0
beep_length:
                cp      8
                jr      c,beep_mixer    ; sounds 1 and 2: 365 ms a tone
                ld      h,BEEP_SHORT
                jr      z,beep_mixer    ; sound 3: 122 ms
                ld      h,BEEP_PLAIN    ; sound 0; its bit 2 is 0
beep_mixer:
                ld      d,7
                ld      e,l
                call    beep_psg
beep_note:
                ld      a,(ix+0)
                or      a
                jr      z,beep_end
                inc     ix
                ld      e,a
                ld      d,0
                call    beep_period
                push    bc
beep_step:                              ; from volume C down to 1
                ld      d,8
                ld      e,c
                call    beep_psg
                bit     2,h
                jr      nz,beep_abc
                ld      bc,34*256 + 1   ; sound 0: one step of 43 ms
                jr      beep_wait
beep_abc:
                inc     d
                call    beep_psg
                inc     d
                call    beep_psg
beep_wait:
        IF TURBO_R = YES
                push    hl              ; B * 6 * H ticks of the system timer, as the
                push    bc              ; sounds last as long on the R800 as on the Z80
                ld      l,h
                ld      h,0
                add     hl,hl
                ld      d,h
                ld      e,l
                add     hl,hl
                add     hl,de           ; HL = 6 * H
                push    hl
                call    beep_now
                ex      de,hl
                pop     hl
beep_wait_b:
                ex      de,hl
                add     hl,de
                ex      de,hl           ; DE = the moment to wait for
beep_wait_tick:
                push    hl
                call    beep_now
                or      a
                sbc     hl,de
                pop     hl
                jp      m,beep_wait_tick
                djnz    beep_wait_b
                pop     bc
                pop     hl
        ELSE
                ld      d,b
beep_wait_h:
                ld      e,h
beep_wait_e:
                dec     e
                jr      nz,beep_wait_e
                dec     d
                jr      nz,beep_wait_h
        ENDIF
                dec     c
                jr      nz,beep_step
                pop     bc
                jr      beep_note
beep_end:
                ld      ix,$0090        ; GICINI
        IF VDP = V9958
                call    call_main
                di
                ret
        ELSE
                jp      call_main
        ENDIF

        IF TURBO_R = YES
; HL := the system timer. Changes: AF
beep_now:
                in      a,(SYSTIMER+1)
                ld      h,a
                in      a,(SYSTIMER)
                ld      l,a
                in      a,(SYSTIMER+1)
                cp      h               ; a carry between the two reads
                jr      nz,beep_now
                ret
        ENDIF

; PSG registers D and D+1, a tone's period := E. Output: A, E = 0
beep_period:
                call    beep_psg
                inc     d
                ld      e,0
; PSG register D := E; the interrupt routine selects registers too.
; Changes: A
beep_psg:
                di
                ld      a,d
                out     (PSG_REGS),a
                ld      a,e
                out     (PSG_DATA),a
                ei
                ret

beep_volumes:   db      4,7,10,15
                db      105,60,42,28    ; 420 / volume
beep_tones:     db      $55,0,0,0, $A6,0,0,0, $2A,$35,0,0, $6B,$47,$55,0

;-------------------------------------
; $0181 PROMPT
; Function:  Prints the prompt that SET PROMPT stored in the clock chip, or
;            "Ok", and a new line. Block 3 holds it: the ID 2, then up to 6
;            characters, the low four bits first.
; Registers: All but IY
; Remark:    Interrupts are on afterwards.
prompt:
                ld      c,$30
                call    redclk
                cp      2
                jr      nz,prompt_default
                ld      b,6
prompt_lp:
                inc     c
                call    redclk_byte
                jr      z,prompt_end
                call    outdo_main
                djnz    prompt_lp
prompt_end:
                call    H_CRDO
                ld      a,13
                call    outdo_main
                ld      a,10
                call    outdo_main
isflio_main:
                ld      ix,$014A
                jp      call_main
prompt_default:
                ld      de,TEMPST               ; BASIC prints the Ok as a string, a kept prompt not
                call    H_FRET
                ld      hl,prompt_ok            ; and asks after a CR whether it goes to a file
prompt_ok_lp:
                ld      a,(hl)
                or      a
                ret     z
                inc     hl
                call    outdo_main
                cp      13
                call    z,isflio_main
                jr      prompt_ok_lp

;-------------------------------------
; $0185 SDFSCR
; Function:  Applies the settings in the clock chip, block 2, whatever its ID:
;            screen mode 0 or 1, interlace, width, colours, key click, printer
;            type and cassette speed. The function key line is off afterwards,
;            ATRBYT is the foreground colour.
; Registers: All but IY
sdfscr:
                ld      c,$29           ; bit 3: 2400 baud, 2: no MSX printer,
                call    redclk          ; 1: key click, 0: key line, for SETSCR
                ld      b,a
                rr      b
                rr      b
                sbc     a,a             ; $FF if the bit is set, else 0
                ld      (CLIKSW),a
                rr      b
                sbc     a,a
                ld      (NTMSXP),a
                ld      hl,CS120
                rr      b
                jr      nc,sdfscr_tape
                ld      hl,CS240
sdfscr_tape:
                ld      de,LOW_         ; and HIGH_ and HEADER
                ld      bc,5
                ldir
                xor     a
                ld      (CNSDFG),a
                ld      hl,BDRCLR       ; then BAKCLR and FORCLR
                ld      bc,3*256 + $28
sdfscr_colour:
                call    redclk
                ld      (hl),a
                dec     hl
                dec     c
                djnz    sdfscr_colour
                ld      (ATRBYT),a      ; the foreground
                ld      c,$24
                call    redclk_byte
                ld      b,a             ; B = the width
                call    set_clmlst
                ld      c,$23           ; bit 1: interlace, 0: SCREEN 1
                call    redclk
                ld      hl,RG8SAV + 9 - 8
                res     3,(hl)
                bit     1,a
                jr      z,sdfscr_mode
                set     3,(hl)
sdfscr_mode:
                rra
                ld      a,b
                jr      c,sdfscr_screen1
                ld      (LINL40),a
                ld      hl,RG0SAV
                ld      a,(hl)
                push    af
                call    initxt
                pop     af
                cpl
                ld      hl,RG0SAV
                and     (hl)
                and     4
                ret     z
                ei                      ; now 80 columns, and it was not before
                ret
sdfscr_screen1:
                ld      (LINL32),a
                jp      init32

;-------------------------------------
; $0189 SETSCR
; Function:  SDFSCR, then the function key line if the settings have it on, and
;            the version
; Registers: All but IY
; Remark:    Interrupts are on afterwards.
setscr:
                call    sdfscr
                ld      c,$29
                call    redclk
                rra
                call    c,dspfnk_main
                ld      hl,setscr_text
; Prints the string at HL, up to a 0, or up to two spaces and then a new line.
print_line:
                ld      a,(hl)
                or      a
                ret     z
                inc     hl
                cp      ' '
                jr      nz,print_line_chr
                cp      (hl)
                jr      z,print_line_end
print_line_chr:
                call    outdo_main
                jr      print_line
print_line_end:
                ld      a,13
                call    outdo_main
                ld      a,10
                ; continue with outdo_main

; OUTDO in the main ROM. Registers: IX, IY
outdo_main:
                ld      ix,$0018
                jp      call_main

prompt_ok:      db      "Ok",$0D,$0A,0

; A = the byte in the clock chip's memory at C, low half, and C + 1
; Output: Z - it is 0. C := C + 1. Changes: E
redclk_byte:
                call    redclk
                ld      e,a
                inc     c
                call    redclk
                rlca
                rlca
                rlca
                rlca
                or      e
                ret

;
; internal, wait for VDP command to end and execute the next one
;
exec_cmd:
                ld      a,2
                call    vdpsta
                rra
                jr      c,exec_cmd

                di
                ld      a,32
                out     (VDP_ADDR),a
                ld      a,128+ 17
                out     (VDP_ADDR),a

                ld      bc,14 *256+ VDP_REGS
                ld      hl,SX
                otir
                ret

blt_clip:
                ld      a,b
                or      c
                scf
                ret     z

                ld      a,d
                or      e
                scf
                ret     z

                push    hl
                call    screen_width
                or      a
                sbc     hl,bc
                pop     hl
                ret     c

                push    hl
                ld      hl,212
                or      a
                sbc     hl,de
                pop     hl
                ret

; HL = the pixels of a line: 512 in SCREEN 6 and 7, else 256
; Registers: AF, HL
screen_width:
                ld      hl,256
                ld      a,(SCRMOD)
                and     6
                cp      6
                ret     nz
                inc     h
                ret

;-------------------------------------
; $0191 BLTVV
; Function:  Copy from VRAM to VRAM
; Input:     SX, SY, DX, DY, NX, NY, ARG_, L_OP
; Registers: All
bltvv:
                ld      bc,(NX)
                ld      de,(NY)
                call    blt_clip
                ret     c

                call    exec_cmd

                ld      a,(hl)
                and     15
                or      $90                     ; LMMM
                out     (c),a
                ei
                or      a
                ret

;-------------------------------------
; $0195 BLTVM
; Function:  Copy from RAM to VRAM
; Input:     SX = address of screen data in RAM: NX, NY (words), the dots
;            DX, DY, ARG_, L_OP
; Output:    NX, NY as in the screen data
;            C-flag set, and nothing done, if NX or NY is 0 or more than the
;            screen has
; Registers: All
bltvm:
                ld      hl,(SX)
                ld      ix,bltvm_dot
; HL = the screen data; IX = bltvm_dot, or blt_in for a file's
bltvm_from:
                ld      c,(hl)                  ; read NX from screen data to BC
                inc     hl
                ld      b,(hl)
                inc     hl

                ld      e,(hl)                  ; read NY from screen data to DE
                inc     hl
                ld      d,(hl)
                inc     hl

                call    blt_clip
                ret     c
                ld      (NX),bc
                ld      (NY),de
                ld      b,e                     ; B = the rows, 212 at most

                ; E = a dot's bits; D has a 1 for each dot that needs a new byte
                ld      a,(SCRMOD)
                ld      de,$FFFF
                cp      8
                jr      z,bltvm_first
                ld      de,$1103
                cp      6
                jr      z,bltvm_first
                ld      de,$550F
bltvm_first:
                call    bltvm_byte
                ld      (CDUMMY),a              ; the first dot goes with the command
                push    bc
                push    hl
                call    exec_cmd

                ld      a,(hl)
                and     15
                or      $b0                     ; LMMC
                out     (c),a
                ld      a,$80 + 44
                call    scan_r17
                ei
                pop     hl
                pop     bc

                ; DE' = minus the dots of a row on the screen, HL' = those past its
                ; edge. First DE' = minus the dots between X and the edge.
                exx
                ld      de,(DX)
                ld      a,(ARG_)
                and     4                       ; DIX
                jr      z,bltvm_right
                ld      a,e
                cpl
                ld      e,a
                ld      a,d
                cpl
                ld      d,a
bltvm_right:
                ld      a,(SCRMOD)
                sub     6
                cp      2
                sbc     a,a
                cpl
                or      $FE                     ; SCREEN 6 and 7: X has 9 bits
                or      d
                ld      d,a
                ld      hl,(NX)
                add     hl,de
                jr      c,bltvm_clipped
                ex      de,hl
                sbc     hl,de                   ; HL := -NX
                ex      de,hl
                ld      hl,0
bltvm_clipped:
                ld      b,d
                ld      c,e
                jr      bltvm_sent              ; the first dot went with the command

; The VDP takes a dot sooner than the loop comes back: no wait for TR.
bltvm_row:
                ld      b,d
                ld      c,e
bltvm_loop:
                exx
                call    bltvm_get
                exx
                out     (VDP_REGS),a
bltvm_sent:
                inc     c
                jr      nz,bltvm_loop
                inc     b
                jr      nz,bltvm_loop
                ld      b,h
                ld      c,l
bltvm_past:
                ld      a,b
                or      c
                jr      z,bltvm_next
                exx                             ; past the edge: the VDP is at the
                call    bltvm_get               ; next row already
                exx
                dec     bc
                jr      bltvm_past
bltvm_next:
                exx
                dec     b
                exx
                jr      nz,bltvm_row
                jp      wait_ce                 ; returns C clear

; A = the next dot of the screen data
; Input:     C = the current byte, HL = the next one, D and E: see above
; Registers: AF, C, D, HL
bltvm_get:
                rlc     d
                jr      nc,bltvm_dot
bltvm_byte:
                ld      c,(hl)
                inc     hl
                jp      (ix)                    ; bltvm_dot or blt_in
bltvm_dot:
                ld      a,c
                bit     7,e
                ret     nz                      ; SCREEN 8
                rlca
                rlca
                bit     2,e
                jr      z,bltvm_mask            ; SCREEN 6
                rlca
                rlca
bltvm_mask:
                ld      c,a
                and     e
                ret

;-------------------------------------
; $0199 BLTMV
; Function:  Copy from VRAM to RAM
; Input:     SX, SY, NX, NY, ARG_
;            DX = address of screen data in RAM
; Output:    the screen data: NX, NY (words), then the dots row by row, the
;            first in a byte's highest bits, without a gap between rows; the
;            rest of the last byte is 0
;            C-flag set if NX or NY is 0
; Registers: All
; Remark:    Always writes NX x NY dots: when the source runs off the screen
;            the VDP stops early and the last dot it gave is repeated.
bltmv:
                ld      hl,(DX)
                ld      ix,bltmv_stored
; HL = where it goes; IX = bltmv_stored, or blt_out for a file
bltmv_to:
                ld      bc,(NX)
                ld      de,(NY)
                ld      (hl),c                  ; write NX to screen data
                inc     hl
                ld      (hl),b
                inc     hl
                ld      (hl),e                  ; write NY to screen data
                inc     hl
                ld      (hl),d
                inc     hl

                call    blt_clip
                jr      nz,bltmv_start
                ret     c                       ; C and Z: NX or NY is 0
bltmv_start:
                push    hl
                call    exec_cmd
                ld      a,$A0                   ; LMCM
                out     (c),a
                ei
                pop     hl

                ld      a,(SCRMOD)              ; B = 1 shifted left by 8 minus the
                ld      b,$01                   ; bits in a dot
                cp      8
                jr      z,bltmv_bits
                ld      b,$40
                cp      6
                jr      z,bltmv_bits
                ld      b,$10
bltmv_bits:
                ld      c,1                     ; the byte being filled; the 1
                                                ; leaves it when it is full
bltmv_wait:                                     ; for the first dot; the others are
                ld      a,2                     ; there before the loop comes back
                call    vdpsta
                and     $81                     ; TR: a dot is ready, CE: busy
                dec     a
                jr      z,bltmv_wait            ; not ready, but busy
bltmv_row:
                push    de
                ld      de,(NX)
bltmv_dot:
                ld      a,b
                cp      1
                jr      nz,bltmv_shift
                dec     c                       ; SCREEN 8: C := 0, a dot is a byte
                jr      bltmv_read
bltmv_shift:
                sla     c                       ; make room for the dot
                rla
                jr      nc,bltmv_shift
bltmv_read:
                push    af                      ; A = 1: the byte is full, else 0
                ld      a,7
                call    vdpsta
                or      c
                ld      c,a
                pop     af
                dec     a
                jr      nz,bltmv_next
                ld      (hl),c
                inc     hl
                jp      (ix)                    ; bltmv_stored or blt_out
bltmv_stored:
                ld      c,1
bltmv_next:
                dec     de
                ld      a,d
                or      e
                jr      nz,bltmv_dot
                pop     de
                dec     de
                ld      a,d
                or      e
                jr      nz,bltmv_row
                ld      a,c
                dec     a
                ret     z                       ; no byte is left half filled
                ld      a,c
bltmv_fill:
                add     a,a
                jr      nc,bltmv_fill
                ld      (hl),a
                inc     hl
                or      a
                ret

;-------------------------------------
; The calls that copy to and from a disk file. A file name is a quoted string,
; "D:NAME.EXT", and a 0; on the turbo R with MSX-DOS 2 it can have directories. An error goes to H.ERRO with BASIC's number in E: 13 no
; quote, 53 not found, 55 the file ends too soon, 56 bad name, 62 bad drive,
; 66 disk full, 67 directory full. In BUF, after the block, are the FCB, the
; place of the buffer and a small buffer. BASIC's COPY takes BASIC's free memory
; as the buffer when there is enough, as the original machines do: with a small
; one the disk turns once for every sector.
BLT_FCB:        equ     SX + 15
BLT_TOP:        equ     BLT_FCB + 37            ; the buffer's first byte
BLT_END:        equ     BLT_TOP + 2             ; the byte behind it: its low byte is that of ENDBUF
BLT_BUF:        equ     BLT_END + 2             ; the small buffer, up to ENDBUF
BLT_STACK:      equ     512                     ; free memory left for the stack
BLT_BDOS:       equ     $23BF                   ; in the main ROM
BLT_ERROR:      equ     $23C2

;-------------------------------------
; $019D BLTVD
; Function:  Copy from a disk file to VRAM
; Input:     SX = address of the file's name; DX, DY, ARG_, L_OP
; Output:    NX, NY as in the file, which is screen data as BLTVM's
;            C-flag set if NX or NY is 0
; Registers: All
bltvd:
                call    blt_small
bltvd_buffer:                                   ; with the buffer of blt_small or blt_free
                ld      de,(SX)
                ld      c,$0F
                call    blt_open
                call    blt_fill
                ld      ix,blt_in
        IF TURBO_R = YES
                call    bltvm_from              ; a handle has to be closed after reading too
                push    af
                call    blt_close
                pop     af
                ret
        ELSE
                jp      bltvm_from
        ENDIF

; bltvm_byte read C from HL - 1: was that past the buffer?
blt_in:
                ld      a,l
                cp      (ENDBUF + 1) & $FF
                jp      nz,bltvm_dot
                ld      a,(BLT_END + 1)
                cp      h
                jp      nz,bltvm_dot
                call    blt_fill
                jp      bltvm_byte

; The buffer: the rest of BUF
; Registers: AF, HL
blt_small:
                ld      hl,BLT_BUF
                ld      (BLT_TOP),hl
                ld      hl,ENDBUF
                ld      (BLT_END),hl
                ret

; The buffer: BASIC's free memory, in sectors, or the rest of BUF when less than one fits
; Registers: AF, DE, HL
blt_free:
                ld      hl,-(BLT_STACK + 256)
                add     hl,sp
                ld      l,ENDBUF & $FF
                ld      (BLT_END),hl
                ld      de,(STREND)
                ld      a,h
                or      a
                sbc     hl,de
                jr      c,blt_small
                ld      e,a
                ld      a,h
                and     $FE
                jr      z,blt_small
                ld      h,a
                ld      a,e
                sub     h
                ld      h,a
                ld      l,ENDBUF & $FF
                ld      (BLT_TOP),hl
                ret

;-------------------------------------
; $01A1 BLTDV
; Function:  Copy from VRAM to a disk file
; Input:     SX, SY, NX, NY, ARG_; DX = address of the file's name
; Output:    the file: screen data as BLTMV's
;            C-flag set if NX or NY is 0
; Registers: All
bltdv:
                call    blt_small
bltdv_buffer:                                   ; with the buffer of blt_small or blt_free
                ld      de,(DX)
                ld      c,$16
                call    blt_open
                ld      hl,(BLT_TOP)
                ld      ix,blt_out
                call    bltmv_to
                push    af
                call    blt_flush
                call    blt_close
                pop     af
                ret

blt_out:
                ld      a,l
                cp      ENDBUF & $FF
                jp      nz,bltmv_stored
                ld      a,(BLT_END + 1)
                cp      h
                call    z,blt_flush
                jp      bltmv_stored

;-------------------------------------
; $01A5 BLTMD
; Function:  Copy from a disk file to RAM
; Input:     HL = the block: the address of the file's name, a word not used,
;                 the first and the last address in RAM
; Output:    C-flag clear
; Registers: All
; Remark:    Stops at the end of the file.
bltmd:
                ld      d,h
                ld      e,l
                inc     hl
                inc     hl
                inc     hl
                inc     hl
                ld      a,$0F
                jr      blt_ram

;-------------------------------------
; $01A9 BLTDM
; Function:  Copy from RAM to a disk file
; Input:     HL = the block: the first and the last address in RAM, the address
;                 of the file's name
; Output:    C-flag clear
; Registers: All
bltdm:
                ld      d,h
                ld      e,l
                inc     de
                inc     de
                inc     de
                inc     de
                ld      a,$16
; HL -> first and last address, DE -> address of the name, A = open or create
blt_ram:
                push    af
                ld      c,(hl)
                inc     hl
                ld      b,(hl)
                inc     hl
                ld      a,(hl)
                inc     hl
                ld      h,(hl)
                ld      l,a
                or      a
                sbc     hl,bc
                inc     hl                      ; HL = how many
                ex      de,hl
                ld      a,(hl)
                inc     hl
                ld      h,(hl)
                ld      l,a
                ex      de,hl
                pop     af
                push    hl
                push    bc
                ld      c,a
                call    blt_open
                ld      a,c
                ld      c,$27
                rra
                jr      c,blt_ram_io            ; $0F: read
                dec     c
blt_ram_io:
                pop     de
                pop     hl
                call    blt_io
                xor     a
blt_close:
        IF TURBO_R = YES
                ld      a,(BLT_FCB)
                inc     a
                jr      nz,blt_close_fcb
                push    bc
                ld      bc,(BLT_FCB)            ; B = the handle
                ld      c,$45
                call    blt_bdos
                pop     bc
                xor     a
                ret
blt_close_fcb:
        ENDIF
                ld      c,$10
; Calls the disk ROM's function C for the FCB
; Output   : A, HL - the function's
; Registers: F, DE; interrupts are on
blt_fcb:
                ld      de,BLT_FCB
blt_bdos:
                push    bc
                call    blt_bdos_bc
                pop     bc
                ret
; The same, and BC is the function's
blt_bdos_bc:
                push    ix
                exx
                push    hl
                push    de
                push    bc
                exx
                ld      ix,BLT_BDOS
                call    call_main
                exx
                pop     bc
                pop     de
                pop     hl
                exx
                pop     ix
                ret

; Fills the buffer from the file, up to its end: what is left of a file can be less
; Output   : HL - the first byte
; Registers: AF
blt_fill:
                push    de
                push    bc
                ld      hl,(BLT_END)
                ld      de,(BLT_TOP)
                or      a
                sbc     hl,de
                push    hl
                ld      c,$27                   ; random block read
                call    blt_io
                pop     bc
                ld      d,h                     ; DE = how many came
                ld      e,l
                ld      h,b
                ld      l,c
                or      a
                sbc     hl,de                   ; HL = how many are missing
                ld      b,d
                ld      c,e
                ex      de,hl
                ld      hl,(BLT_TOP)
                jr      z,blt_filled
                add     hl,bc                   ; the last bytes go to the buffer's end
                dec     hl
                ld      de,(BLT_END)
                dec     de
                ld      a,b
                or      c
                jr      z,blt_fill_none
                lddr
blt_fill_none:
                ex      de,hl
                inc     hl
blt_filled:
                pop     bc
                pop     de
                ret

; Writes what is in the buffer before HL
; Output   : HL - the buffer
; Registers: AF
blt_flush:
                push    de
                push    bc
                ld      c,$26                   ; random block write
                ld      de,(BLT_TOP)
                or      a
                sbc     hl,de
                call    blt_io
                pop     bc
                pop     de
                ld      hl,(BLT_TOP)
                ret

; Reads (C = $27) or writes (C = $26) HL bytes at DE
; Registers: AF, DE, HL
blt_io:
        IF TURBO_R = YES
                ld      a,(BLT_FCB)
                inc     a
                jr      nz,blt_io_fcb
                push    bc
                bit     0,c
                ld      c,$48                   ; read from a handle
                jr      nz,blt_io_handle
                inc     c                       ; write
blt_io_handle:
                ld      a,(BLT_FCB + 1)
                ld      b,a
                push    hl
                ld      hl,(BREAKVECT)          ; a disk error would end the program: here it has to come back
                ld      (BLT_FCB + 5),hl
                ld      hl,BLT_FCB + 4
                ld      (hl),$C9                ; a RET, its address, and the place of that for the kernel
                ld      (BLT_FCB + 2),hl
                dec     hl
                dec     hl
                ld      (BREAKVECT),hl
                pop     hl
                call    blt_bdos_bc             ; B = the disk's error after an abort
                push    hl
                ld      hl,(BLT_FCB + 5)
                ld      (BREAKVECT),hl
                pop     hl
                cp      $9D
                jr      z,blt_io_abort
                pop     bc
                jr      blt_io_done
blt_io_abort:
                call    blt_close               ; keeps BC
                ld      c,$62                   ; the program's end with the disk's error, for which BASIC has its own
                call    blt_bdos
                ld      e,69                    ; a routine of the program's own has come back
                jr      blt_error
blt_io_fcb:
        ENDIF
                push    hl
                push    bc
                ld      c,$1A                   ; set the transfer address
                call    blt_bdos
                pop     bc
                pop     hl
                call    blt_fcb
blt_io_done:
                or      a
                ret     z
        IF TURBO_R = YES
                push    hl
                ld      a,(BLT_FCB)
                inc     a
                call    z,blt_close             ; no handle stays open behind an error
                pop     hl
        ENDIF
                ld      e,66
                bit     0,c
                jr      z,blt_error
                ld      a,h                     ; the end of the file: an error if
                or      l                       ; nothing was left
                ret     nz
                ld      e,55
blt_error:
                ld      ix,BLT_ERROR
                jp      call_main

;-------------------------------------
; $0131 VDPSTA
; Input:   A - status register
; Output:  A - its value; interrupts off
; Changes: F
; Remark:  Called through EXTROM, the caller's interrupt state comes back.
vdpsta_sub:
                call    vdpsta
                di
                ret

;-------------------------------------
; $01AD NEWPAD
; Function:  Reads a light pen, mouse or trackball; GTPAD calls it for 8-19
; Input:     A  - 8: light pen: not supported, $00
;                 9: X (XSAVE), 10: Y (YSAVE), 11: pen switch: $00
;                 12-15: mouse or trackball in port 1, 16-19: in port 2
;                 +0: read the device, store X and Y, $FF
;                 +1: X offset (XSAVE)
;                 +2: Y offset (YSAVE)
;                 +3: $00
;                 other numbers go by their low two bits: 0 and 1 are +1
; Output:    A  - value; interrupts on
; Registers: All
; Remark:    Each flip of pin 8 makes a mouse show the next 4 bits of its
;            offsets on pins 1-4: X high, X low, Y high, Y low, then a second
;            round in which the offsets are 0. A trackball shows its X offset
;            + 8 while pin 8 is low and Y + 8 while it is high. Read 6, the
;            first of the second round, is 7-9 only for a trackball.
newpad:
        IF TURBO_R = YES
                cp      12              ; no touch pad or light pen
                jr      nc,newpad_mouse
                xor     a
                ret
newpad_mouse:
        ENDIF
                sub     8
                ret     z               ; 8: no light pen: A = $00
                ld      b,a             ; bit 3: port 2
                sub     4
                jr      z,newpad_fetch  ; 12
                sub     4
                jr      z,newpad_fetch  ; 16
                or      $FC             ; the low two bits: $FC-$FF
                inc     a
                ret     z               ; 3: A = $00
                ld      hl,YSAVE
                inc     a
                jr      z,newpad_read   ; 2: Y
                dec     hl
                dec     hl              ; 0 and 1: X
newpad_read:
                ld      a,(hl)
                ret
newpad_fetch:
                di
                ld      a,15
                out     (PSG_REGS),a
                in      a,(PSG_STAT)
                and     $80             ; keep the kana lamp
                or      $0F             ; pins 6 and 7 high, pin 8 low
                ld      d,$10           ; D = pin 8: R15 bit 4 for port 1
                bit     3,b
                jr      z,newpad_port1
                or      $40             ; port 2
                ld      d,$20           ;   pin 8: bit 5
newpad_port1:
                ld      c,0
                call    newpad_io       ; read 1: trackball X
                ld      e,a
                ld      b,4
newpad_xy:
                ld      a,d
                call    newpad_io       ; reads 2-5: mouse X and Y, 2: trackball Y
                add     hl,hl
                add     hl,hl
                add     hl,hl
                add     hl,hl
                or      l
                ld      l,a             ; H = mouse X, L = mouse Y
                djnz    newpad_xy
                ld      a,d
                call    newpad_io       ; read 6
                push    af
                ld      b,3
newpad_end:
                ld      a,d
                call    newpad_io       ; pin 8 back low
                djnz    newpad_end
                pop     af
                sub     7
                cp      3
                jr      c,newpad_trackball
                xor     a
                sub     h
                ld      (XSAVE),a       ; the mouse counts the other way
                xor     a
                sub     l
                jr      newpad_y
newpad_trackball:
                ld      a,e
                sub     8
                ld      (XSAVE),a
                ld      a,h
                rrca
                rrca
                rrca
                rrca
                and     $0F
                sub     8
newpad_y:
                ld      (YSAVE),a
                ld      a,$FF
                ei
                ret

; Flip the R15 bits in A, write R15, wait and read pins 1-4.
; Input:   C = R15
; Output:  A = pins 1-4, C = new R15
; Changes: F
newpad_io:
                xor     c
                ld      c,a
                ld      a,15
                out     (PSG_REGS),a
                ld      a,c
                out     (PSG_DATA),a
                ld      a,14
                out     (PSG_REGS),a
                push    bc
                ld      b,24            ; about 400 cycles for the device
newpad_wait:
                djnz    newpad_wait
                pop     bc
                in      a,(PSG_STAT)
                and     $0F
                ret

;-------------------------------------
; $01B5 CHGMDP
; Input:   A = screen mode
; Changes: all
chgmdp:
                call    chgmod
        IF VDP = V9958
                call    kanji_on
                jr      z,chgmdp_plt    ; IX as it was: a cartridge calls again with it
                ld      ix,$401C        ; the registers only
                jp      kanji_call
chgmdp_plt:
        ENDIF
                call    iniplt
                ccf                     ; F $10, as the originals leave it
                ret

;-------------------------------------
; $01BD KNJPRT
; Function:  Draws a character of the kanji ROM at the graphics accumulator, in
;            SCREEN 5 and up, and moves that 16 to the right
; Input:     BC - JIS code: B $21-$27 or $30-$4F, on an MSX2+ also $50-$74;
;                 C $21-$7E. Another code does nothing
;            A  - 0: 16 x 16; 1: the even rows only, as 8 lines; other: the
;                 odd rows
;            GRPACX, GRPACY for the position
;            ATRBYT, BAKCLR for the colours
;            LOGOPR for logical operator
; Registers: F
; Remark:    Drawn as GRPPRT draws its cells: the right half goes to the next
;            line if it starts at the right edge. Without a kanji ROM the
;            character is a solid block. Interrupts are on afterwards.
KNJ_BUF:        equ     SX + 15                 ; in BUF

knjprt:
                push    ix
                call    knj_print
                pop     ix
                ret
knj_print:
                push    hl
                push    de
                push    bc
                push    af
                ld      a,c
                sub     $20
                ld      e,a
                dec     a
                cp      $7E - $20
                jr      nc,knj_done
                ld      d,-2                    ; the ROM has no rows $28-$2F
                ld      a,b
                sub     $30
        IF VDP = V9958
                cp      $75 - $30
        ELSE
                cp      $50 - $30
        ENDIF
                jr      c,knj_row
                ld      d,0
                add     a,$30 - $21
                cp      $28 - $21
knj_done:
                jp      nc,grpsub_done
knj_row:
                ld      a,b
                sub     $20
                ld      b,a
                add     a,a
                add     a,b
                ld      l,a
                ld      h,0
                ld      b,5
knj_number:
                add     hl,hl
                djnz    knj_number
                add     hl,de                   ; the number: 96 to a row

                ld      c,$D8                   ; the ports for 0-$FFF
        IF VDP = V9958
                bit     4,h
                jr      z,knj_port
                ld      c,$DA                   ; and for $1000-$1FFF
knj_port:
        ENDIF
                out     (c),l                   ; bits 0-5
                add     hl,hl
                add     hl,hl
                inc     c
                out     (c),h                   ; bits 6-11
                pop     af
                push    af
                ld      hl,KNJ_BUF
                or      a
                jr      nz,knj_half
                ld      b,32                    ; upper left, upper right, lower
                inir                            ; left, lower right
                jr      knj_draw
knj_half:
                dec     a
                jr      z,knj_even
                in      a,(c)
knj_even:
                call    knj_rows                ; to two cells: left, right
                ld      l,(KNJ_BUF + 8) & $FF
                call    knj_rows
                ld      l,(KNJ_BUF + 4) & $FF
                call    knj_rows
                ld      l,(KNJ_BUF + 12) & $FF
                call    knj_rows
knj_draw:
                ld      ix,KNJ_BUF
                ld      de,(GRPACY)
                ld      hl,(GRPACX)
                push    de
                push    hl
                call    knj_pair
                pop     hl
                pop     de
                pop     af
                push    af
                push    de
                push    hl
                or      a
                jr      nz,knj_drawn
                ld      (GRPACX),hl
                ld      hl,8
                add     hl,de
                ld      (GRPACY),hl
                call    knj_pair
knj_drawn:
                pop     hl
                ld      de,16
                add     hl,de
                ld      (GRPACX),hl
                pop     hl
                ld      (GRPACY),hl
                jp      grpsub_done

; HL gets every second one of 8 bytes from port C. Registers: AF, B, HL
knj_rows:
                ld      b,4
knj_rows_lp:
                ini
                inc     b
                in      a,(c)
                djnz    knj_rows_lp
                ret

; Draws two cells. Registers: as grpsub_cell
knj_pair:
                call    knj_cell
knj_cell:
                call    grpsub_cell
                ld      de,8
                add     ix,de
                ret

;-------------------------------------
; $01F5 REDCLK
; Function:  Read clock-RAM
; Input:     C  - clock-RAM address
;                 xxBBAAAA
;                   ||++++-- address
;                   ++------ Block-number
; Output:    A  - Read value in lowest four bits
; Registers: F
redclk:
                call    rtc_select
                in      a,(RTC_DATA)
                and     15
                ret

;-------------------------------------
; $01F9 WRTCLK
; Function:  Write clock-RAM
; Input:     C  - clock-RAM address
;                 xxBBAAAA
;                   ||++++-- address
;                   ++------ Block-number
;            A  - Value to write
; Registers: F
wrtclk:
                push    af
                call    rtc_select
                pop     af
                and     15
                out     (RTC_DATA),a
                ret

; Select clock-RAM block and address C (xxBBAAAA). Changes AF.
rtc_select:
                push    bc
                ld      a,13
                out     (RTC_ADDR),a
                ld      a,c
                rrca
                rrca
                rrca
                rrca
                ld      b,a
                in      a,(RTC_DATA)
                xor     b
                and     $0C             ; keep the timer and alarm enables
                xor     b
                out     (RTC_DATA),a
                pop     bc
                ld      a,c
                and     15
                out     (RTC_ADDR),a
                ret

; CLMLST: 14 less than the last multiple of 14 in the width
; Input    : A = B - the width
; Registers: AF
set_clmlst:
                sub     14
                jr      nc,set_clmlst
                cpl
                add     a,b
                sub     27
                ld      (CLMLST),a
                ret

; Once, when the machine starts: the screen off, until the logo or BASIC has something to show; the AV control port; the
; size of the video memory in MODE (bit 1: 64 KB, bit 2: 128 KB); and the clock's settings.
start_msx2:
                ld      e,a                     ; the main ROM's character set, for the clock's defaults
                call    disscr
                ld      a,$D3                   ; the AV control port and its copy, as MSX2 machines start with
                ld      (AVCSAV),a
                out     ($F7),a
                call    start_bank4             ; write at $10000: does it stay?
                ld      a,$76
                out     (VDP_DATA),a
                xor     a
                out     (VDP_ADDR),a
                out     (VDP_ADDR),a
                in      a,(VDP_DATA)
                cp      $76
                ld      hl,MODE
                set     2,(hl)
                jr      z,start_vram
                res     2,(hl)
                set     1,(hl)
start_vram:
                call    start_bank4
                xor     a
                out     (VDP_DATA),a
                out     (VDP_ADDR),a
                ld      a,$8E
                out     (VDP_ADDR),a
                ei
; The settings in the clock chip, block 2: adjust X and Y (registers 1 and 2),
; SCREEN mode (3, bit 0), width (4 and 5, low and high), colours, beep. They
; are valid with the ID 10 in register 0 and a width of 1-80, or 1-32 in
; SCREEN 1. If not, writes this region's defaults and clears block 3 (title,
; password or prompt) and the alarm. Then sets the screen's position, VDP R#18.
; Registers: AF, BC, HL
start_clock:
                ld      a,13
                out     (RTC_ADDR),a
                ld      a,8+2           ; the clock runs, block 2
                out     (RTC_DATA),a
                xor     a
                call    clock_read
                cp      10
                jr      nz,start_clock_set
                ld      a,5
                call    clock_byte
                ld      b,a
                dec     b               ; width - 1
                ld      a,3
                call    clock_read
                rra
                ld      a,79
                jr      nc,start_clock_width
                ld      a,31
start_clock_width:
                cp      b
                jr      c,start_clock_set
                ld      a,2
                call    clock_byte
                ld      b,a
                jr      start_clock_adjust
start_clock_set:
                ld      hl,clock_defaults_jp
                ld      a,e
                cp      LOCAL_CHSET_JP
                jr      z,start_clock_out
                ld      hl,clock_defaults
start_clock_out:
                ld      bc,16*256 + RTC_DATA
start_clock_lp:
                ld      a,b
                dec     a
                out     (RTC_ADDR),a
                outi                    ; B := B - 1
                jr      nz,start_clock_lp
                ld      a,13
                out     (RTC_ADDR),a
                ld      b,a
                ld      a,8+3           ; block 3
                out     (RTC_DATA),a
start_clock_clr:
                ld      a,b
                dec     a
                out     (RTC_ADDR),a
                xor     a
                out     (RTC_DATA),a
                djnz    start_clock_clr
start_clock_adjust:                      ; B = Y and X, 0 with the defaults
                ld      c,18
                jp      wrtvdp

; A = the byte in registers A (high half) and A - 1. Changes: BC
clock_byte:
                ld      c,a
                call    clock_read
                rlca
                rlca
                rlca
                rlca
                ld      b,a
                ld      a,c
                dec     a
                call    clock_read
                or      b
                ret

; A = the clock's register A
clock_read:
                out     (RTC_ADDR),a
                in      a,(RTC_DATA)
                and     15
                ret

; Registers 15-0: the alarm to 0 and the pulses off, no test, the clock runs with
; block 2; one more, title colour, beep, switches (key line and click
; on), border, background, foreground, width (high, low), mode, adjust Y and X,
; the ID.
clock_defaults:
                db      13,0,10,2,0,1,3,4,4,15,2,5,0,0,0,10     ; SCREEN 0, width 37
clock_defaults_jp:
                db      13,0,10,0,0,0,3,7,4,15,1,13,1,0,0,10    ; SCREEN 1, width 29

; Video memory from $10000 on, written from its first byte.
start_bank4:
                di
                ld      a,4
                out     (VDP_ADDR),a
                ld      a,$8E
                out     (VDP_ADDR),a
                xor     a
                out     (VDP_ADDR),a
                ld      a,$40
                out     (VDP_ADDR),a
                ret

                include "basic_sub.asm"

;-------------------------------------
; The other half of the calls that copy to and from a disk file
; Opens (C = $0F) or creates (C = $16) the file with the name at DE. BASIC's
; own routine reads the name: a string expression, so the quote has to be there.
; Registers: AF, B, DE, HL
blt_open:
                push    bc
                push    de
                call    blt_name
                pop     hl
                pop     bc
                cp      9
                jr      nc,blt_open_bad         ; a device
        IF TURBO_R = YES
                ld      b,a
                ld      a,(DOSVER)
                cp      $20
                jr      nc,blt_open_path
                ld      a,b
        ENDIF
                ld      hl,BLT_FCB + 36
                ld      b,25
blt_open_zeros:
                ld      (hl),0
                dec     hl
                djnz    blt_open_zeros
                ld      de,FILNAM + 10
                ld      b,11
blt_open_letters:
                push    af
                push    hl
                push    bc
                ld      a,(de)
                ld      hl,blt_open_no
                ld      bc,blt_open_no_end - blt_open_no
                cpir                            ; no file has these in its name
                pop     bc
                pop     hl
                jr      z,blt_open_none
                ld      (hl),a
                pop     af
                dec     de
                dec     hl
                djnz    blt_open_letters
                ld      (hl),a
                inc     hl
                ld      a,(hl)
                cp      ' '
                jr      z,blt_open_none
                or      $FF                     ; stays without a disk ROM
                call    blt_fcb
                ld      hl,1                    ; records of one byte
                ld      (BLT_FCB + 14),hl
                inc     a
                ret     nz
blt_open_none:
                ld      e,53
                bit     0,c
                jr      nz,blt_open_error
                ld      e,67
blt_open_error:
                jp      blt_error
blt_open_bad:
                ld      e,56
                jr      blt_open_error
blt_open_no:
                db      '"+,./:;=[]'
blt_open_no_end:

        IF TURBO_R = YES
; MSX-DOS 2: a path, by its calls with a handle. FILNAM is empty when the name
; has a directory, or is . or .. or a drive alone: the string itself goes then.
blt_open_path:
                ld      de,BLT_BUF
                ld      a,(FILNAM)
                cp      ' '
                jr      z,blt_path_quote
                ld      a,b
                or      a
                jr      z,blt_path_name
                add     a,'A' - 1
                ld      (de),a
                inc     de
                ld      a,':'
                ld      (de),a
                inc     de
blt_path_name:
                ld      hl,FILNAM
                ld      b,8
                call    blt_path_part
                ld      a,'.'
                ld      (de),a
                inc     de
                ld      b,3
                call    blt_path_part
                jr      blt_path_end
blt_path_quote:
                ld      a,(hl)
                inc     hl
                cp      '"'
                jr      nz,blt_path_quote
blt_path_copy:
                ld      a,(hl)
                inc     hl
                cp      '"'
                jr      z,blt_path_end
                ld      (de),a
                inc     de
                or      a
                jr      nz,blt_path_copy
                dec     de
blt_path_end:
                xor     a
                ld      (de),a
                ld      de,BLT_BUF
                ld      b,a
                push    bc
                bit     0,c
                ld      c,$44                   ; create
                jr      z,blt_path_call
                dec     c                       ; open, to read only
                inc     a
blt_path_call:
                call    blt_bdos_bc
                ld      hl,BLT_FCB
                ld      (hl),$FF                ; no FCB but a handle
                inc     hl
                ld      (hl),b
                pop     bc
                or      a
                ret     z
                ld      d,a
                ld      hl,blt_path_errors
blt_path_which:
                ld      a,(hl)
                inc     hl
                ld      e,(hl)
                inc     hl
                or      a                       ; a 0 ends the list
                jr      z,blt_open_none
                cp      d
                jr      nz,blt_path_which
                jr      blt_open_error

; B characters from HL to DE, without the blanks
blt_path_part:
                ld      a,(hl)
                inc     hl
                cp      ' '
                jr      z,blt_path_blank
                ld      (de),a
                inc     de
blt_path_blank:
                djnz    blt_path_part
                ret

; DOSVER: the version of MSX-DOS's kernel, 0 without MSX-DOS 2; there only with a disk ROM
DOSVER:         equ     $F313
; BREAKVECT: the address of a word with the address of the routine for a program's end
BREAKVECT:      equ     $F325
; MSX-DOS 2's error codes, and BASIC's error for each
blt_path_errors:
                db      $DB,62, $DA,56, $D9,53, $D8,56, $CE,56, $D6,74, $D5,67, $D4,66, $D3,65, $D1,72, $CC,5, $CA,54, 0,0
        ENDIF

; The name at DE to FILNAM, and A = the drive, 0 for the default one. Page 1
; can hold the caller, a cartridge: BASIC takes its place for the while.
blt_name:
                in      a,(PSL_STAT)
                rrca
                rrca
                and     3
                ld      c,a
                ld      b,0
                ld      hl,EXPTBL
                add     hl,bc
                ld      a,(hl)
                and     $80
                or      c
                jp      p,blt_name_slot
                ld      c,a
                inc     hl
                inc     hl
                inc     hl
                inc     hl                      ; SLTTBL
                ld      a,(hl)
                and     $0C
                or      c
blt_name_slot:
                push    af                      ; [the slot in page 1]
                push    de
                ld      a,(EXPTBL)
                ld      h,$40
                call    enaslt
                ei
                pop     hl
                ld      ix,BAS_NAMFIL
                call    bas_main
                pop     bc
                push    af
                ld      a,b
                ld      h,$40
                call    enaslt
                ei
                pop     af
                ret


        IF TURBO_R = YES
                include "pcm.asm"
        ENDIF

; C-BIOS's own entries, for its main ROM only
                ds      SUB_START - $
                jp      start_msx2
                jp      mem_device
                jp      mem_error_text
        IF TURBO_R = YES
                ds      SUB_PCMPLY - $
                jp      pcmply
                jp      pcmrec
        ENDIF

; Empty space until end of page.
                ds      $4000 - $

; vim:ts=8:expandtab:filetype=z8a:syntax=z8a:
