; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
; CLEAN-ROOM: own code, from black-box measurements: evidence/drawcalls_probe.out (which published BIOS calls the references make for
; each drawing statement, and how often). No disassembly.
;
; linefill.asm -- LINE's filled box, and the points and the cursor for LINE and CIRCLE.

; The point BC, DE (int16) -> DE, at the screen's edge if it is outside. HL is kept.
gr_screen:
                call    GR_SCALXY
                ld      d,e
                ld      e,c
                ret

; The filled box, a row at a time from the top. GXPOS, GYPOS: its lower right corner, on the screen.
; Evidence: evidence/linecells_probe.py@75c35e018.
gr_fill:
                ld      a,h
                cp      d
                jr      nc,gr_f_y
                ld      h,d
                ld      d,a
gr_f_y:
                ld      a,l
                cp      e
                jr      nc,gr_f_x
                ld      l,e
                ld      e,a
gr_f_x:                                     ; DE = the upper left, HL = the lower right
                call    gr_pos
                ld      a,h
                sub     d
                inc     a
                ld      b,a                 ; the rows
                ld      a,l
                sub     e
                ld      l,a
                ld      h,0
                inc     hl                  ; the dots in a row, 1 to 256
                push    bc
                push    hl
                call    gr_map
                pop     de
                pop     bc
gr_f_row:
                call    GR_FETCHC
                push    hl
                push    af
                push    de
                push    bc
                ex      de,hl
                call    GR_NSETCX
                pop     bc
                pop     de
                pop     af
                pop     hl
                call    GR_STOREC
                call    GR_DOWNC
                djnz    gr_f_row
                ret

; GXPOS, GYPOS := the point HL. Clobbers AF.
gr_pos:
                ld      a,l
                ld      (GXPOS),a
                ld      a,h
                ld      (GYPOS),a
                xor     a
                ld      (GXPOS+1),a
                ld      (GYPOS+1),a
                ret

; The cursor on the point DE. Clobbers AF, BC, DE, HL.
gr_map:
                ld      c,e
                ld      e,d
                ld      b,0
                ld      d,b
                jp      GR_MAPXYC
