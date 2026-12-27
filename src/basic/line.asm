; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
; CLEAN-ROOM: own code, from black-box measurements: evidence/drawcalls_probe.out (which published BIOS calls the references make for
; each drawing statement, and how often). No disassembly.
;
; line.asm -- LINE. Every dot goes through the BIOS's pixel calls, as on the references: SCALXY puts a point on the screen (and in
; SCREEN 3 into blocks), MAPXYC puts the cursor there, SETC sets the dot in ATRBYT, and RIGHTC, LEFTC and DOWNC move the cursor.
; They keep every register but AF (MAPXYC: D and HL too). CIRCLE (basic/circle.asm) uses the routines here too.

GR_FETCHC       equ     $0114
GR_STOREC       equ     $0117
GR_SCALXY       equ     $010E
GR_MAPXYC       equ     $0111
GR_SETC         equ     $0120
GR_NSETCX       equ     $0123
GR_RIGHTC       equ     $00FC
GR_LEFTC        equ     $00FF
GR_DOWNC        equ     $0108

; A point on the screen is one word here, y in the high byte and x in the low one; the first one of two is in DE, the second in HL.

; LINE [(x,y)]-(x,y)[,colour][,B|BF]. HL = behind the token.
gr_line:
                call    coord_first
                call    gr_screen
                push    de                  ; [the first point]
                rst     $08
                db      MINUS_TOKEN
                call    parse_coord         ; the second point is the last point from here on: GRPACX, GRPACY
                call    gr_screen
                push    de                  ; [the second one]
                call    gr_colour
                ld      c,0
                cp      ','
                jr      nz,gr_ln_end
                rst     $10
                rst     $08
                db      'B'
                ld      c,1                 ; (keeps the flags)
                jr      z,gr_ln_go
                rst     $08
                db      'F'
                inc     c
                jr      gr_ln_go
gr_ln_end:
                call    stmt_must_end
gr_ln_go:
                pop     de
                ex      (sp),hl             ; [the text]
                ex      de,hl
                push    hl
                ld      hl,pop_exec
                ex      (sp),hl
                dec     c
                jp      m,gr_seg
                jp      nz,gr_fill
; The box's outline: top, bottom, left and right, each a whole side.
                push    hl
                push    de
                ld      h,d
                call    gr_seg
                pop     de
                pop     hl
                push    hl
                push    de
                ld      d,h
                call    gr_seg
                pop     de
                pop     hl
                push    hl
                push    de
                ld      l,e
                call    gr_seg
                pop     de
                pop     hl
                ld      e,l
                jp      gr_seg
