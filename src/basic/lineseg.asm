; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
; CLEAN-ROOM: own code, from black-box measurements: evidence/drawcalls_probe.out (which published BIOS calls the references make for
; each drawing statement, and how often). No disassembly.
;
; lineseg.asm -- the straight line that LINE and CIRCLE draw.

; [,colour]: A = the character behind it. The screen must be a drawing one.
gr_colour:
                call    gfx_mode_gate
                jp      gfx_attr_fg

; The segment DE - HL, both ends included, from its upper end down; at equal height from the second point.
; Over dots that are there already the colours depend on that. The longer side moves with every dot, the other one when the error,
; half the longer side at first, reaches it. Clobbers everything.
; Evidence: probes/basic/basic_probe_hrun.py.
gr_seg:
                ld      a,d
                cp      h
                jr      c,gr_s_down
                ex      de,hl
gr_s_down:
                push    hl
                push    de
                call    gr_map
                pop     de
                pop     hl
                ld      a,h
                sub     d
                ld      b,a                 ; the height
                ld      c,1
                ld      a,l
                sub     e
                jr      nc,gr_s_right
                neg
                ld      c,$FF
gr_s_right:
                ld      h,a                 ; the width
                ld      l,b
                ld      e,c                 ; E = x's step
                ld      a,h
                cp      l
                sbc     a,a
                ld      d,a                 ; D = $FF: higher than wide
                jr      z,gr_s_wide
                ld      a,h
                ld      h,l
                ld      l,a
gr_s_wide:                                  ; H = the longer side, L = the other one
                ld      b,h
                ld      c,h
                srl     c
gr_s_dot:
                call    GR_SETC
                ld      a,b
                or      a
                ret     z
                dec     b
                ld      a,d
                or      a
                jr      nz,gr_s_steep
                call    gr_s_x
                call    gr_s_err
                call    c,GR_DOWNC
                jr      gr_s_dot
gr_s_steep:
                call    GR_DOWNC
                call    gr_s_err
                call    c,gr_s_x
                jr      gr_s_dot
gr_s_x:
                ld      a,e
                rla
                jp      c,GR_LEFTC
                jp      GR_RIGHTC
; C-flag: the shorter side moves too.
gr_s_err:
                ld      a,c
                add     a,l
                jr      c,gr_s_less
                cp      h
                ld      c,a
                ccf
                ret     nc
gr_s_less:
                sub     h
                ld      c,a
                scf
                ret
