; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
; CLEAN-ROOM: own code, from black-box measurements: evidence/drawcalls_probe.out, evidence/circcells_probe.out and
; evidence/circcount_probe.out. No disassembly.
;
; circle.asm -- CIRCLE. Its parts stand in gaps between the fixed entries: the file is included once for each, with CIRCLE_PART its
; number.

    IF CIRCLE_PART = 1
; ===========================================================================
; CIRCLE (x,y),radius[,colour][,start][,end][,aspect]. HL = on the token.
;
; The radius r and the published cells: CNPNTS = r * .707107, the dots in an eighth of the circle. The dots are counted from the
; right, counterclockwise: 8 * CNPNTS go round. CSTCNT and CENCNT are the counts of the start and the end, $FFFF without an end; when
; the end comes first they change places and CPLOTF says so. A dot is set if its count is between them, or, with CPLOTF, if it is
; not; the two themselves always are. CLINEF: bit 0 and bit 7, a line from the centre at CSTCNT and CENCNT. ASPECT: the
; shorter axis in 256ths, x's if CSCLXY is not 0. CRCSUM: the error of the midpoint method, which goes by half dots. The centre
; is the last point.
; ===========================================================================
ex_circle:
                call    coord_first
                rst     $08
                db      ','
                call    eval_int16_checked
gr_c_radius:
                push    hl
                push    de
                ld      (GXPOS),de              ; r, with its sign
                ld      hl,gr_c_eighth
                call    ld_dac
                pop     de
                call    gr_c_times
                ld      (CNPNTS),de
                ld      hl,0
                ld      (CSTCNT),hl
                dec     hl
                ld      (CENCNT),hl
                xor     a
                ld      (CLINEF),a
                ld      (CPLOTF),a
                ld      hl,(ASPCT2)         ; the aspect of the screen's dots
                ld      a,h
                or      a
                jr      z,gr_c_asp
                ld      hl,(ASPCT1)         ; (A = 1)
gr_c_asp:
                call    gr_c_setasp
                pop     hl
                call    gr_colour
                jp      gr_c_args
    ENDIF

    IF CIRCLE_PART = 2
gr_c_args:
                call    gr_c_arg
                jr      c,gr_c_end
                ld      a,1
                call    gr_c_angle
                ld      (CSTCNT),de
gr_c_end:
                call    gr_c_arg
                jr      c,gr_c_aspect
                ld      a,$80
                call    gr_c_angle
                ld      (CENCNT),de
gr_c_aspect:
                call    gr_c_arg
                jp      c,err_syntax
                push    hl
                ld      a,(DAC)
                dec     a
                jp      m,err_illegal        ; 0 or negative
                cp      64
                ld      a,0
                jr      c,gr_c_ratio
                call    math_steps          ; 1 or more: 1/aspect, for x
                db      M_ST+M_T,M_LD+K_ONE,M_DIV+M_T,0
                ld      a,1
gr_c_ratio:
                push    af
                ld      de,256
                call    gr_c_times
                pop     af
                ex      de,hl
                bit     0,h
                jr      z,gr_c_less
                xor     a                   ; exactly 1
gr_c_less:
                call    gr_c_setasp
                pop     hl
                jp      gr_c_go
    ENDIF

    IF CIRCLE_PART = 3
gr_c_go:
                push    hl
                ld      hl,(CENCNT)
                ld      de,(CSTCNT)
                or      a
                sbc     hl,de
                jr      nc,gr_c_draw
                add     hl,de
                ld      (CSTCNT),hl
                ld      (CENCNT),de
                ld      a,(CLINEF)
                ld      b,a
                rlca
                rrc     b
                or      b
                ld      (CLINEF),a
                ld      a,$FF
                ld      (CPLOTF),a
gr_c_draw:
                ld      hl,(GXPOS)
                add     hl,hl
                ld      b,h
                ld      c,l                 ; BC = 2 * y, y = r at first, without its sign
                ld      hl,0
                ld      (CRCSUM),hl
                ex      de,hl               ; DE = 2 * x, x = 0 at first
                jp      gr_c_step
    ENDIF

    IF CIRCLE_PART = 4
gr_c_step:
                push    bc
                push    de
                srl     d
                rr      e                   ; x
                jr      c,gr_c_half         ; half a dot: nothing to draw, C-flag: go on
                inc     bc
                srl     b
                rr      c                   ; y, a half rounded up
                push    bc
                push    de
                ; x dots along from each of the four axes: (y,-x), counted x
                ld      h,d
                ld      l,e
                call    neg_de
                call    gr_c_four
                ; and x dots before the next axis: (x,-y), counted 2 * CNPNTS - x
                pop     bc
                pop     de
                push    de
                push    bc
                call    neg_de
                ld      hl,(CNPNTS)
                add     hl,hl
                or      a
                sbc     hl,bc
                call    gr_c_four
                pop     hl
                pop     de
                or      a
                sbc     hl,de               ; NC: the next x is past the eighth. The last x can be y + 1, and then a radius
gr_c_half:                                  ; at its count is drawn a second time, a dot beside the first
                pop     de
                pop     bc
                jp      nc,pop_exec
                ld      hl,(CRCSUM)         ; the sum has 16 bits as on the references, and runs over from a radius of 8192 up
                add     hl,de
                add     hl,de
                inc     hl
                inc     de
                bit     7,h
                jr      nz,gr_c_x           ; below 0: y stays
                or      a
                sbc     hl,bc
                dec     bc
                or      a
                sbc     hl,bc
gr_c_x:
                ld      (CRCSUM),hl
                jr      gr_c_step
    ENDIF

    IF CIRCLE_PART = 5
; The dots (BC,DE), (DE,-BC), (-BC,-DE) and (-DE,BC) from the centre, HL = the count of the first; a quarter further each.
gr_c_four:
                ld      a,4
gr_c_quarter:
                push    af
                push    hl
                push    de
                push    bc
                call    gr_c_dot
                pop     de                  ; the old BC, to be negated
                pop     bc
                call    neg_de
                pop     hl
                push    bc
                ld      bc,(CNPNTS)
                add     hl,bc
                add     hl,bc
                pop     bc
                pop     af
                dec     a
                jr      nz,gr_c_quarter
                ret
    ENDIF

    IF CIRCLE_PART = 6
; The dot (BC,DE) from the centre with the count HL, if the arc has it. Clobbers everything.
gr_c_dot:
                push    de
                ld      a,(CLINEF)
                ld      de,(CSTCNT)
                or      a
                sbc     hl,de
                jr      z,gr_c_isend        ; bit 0: a line
                add     hl,de
                ld      de,(CENCNT)
                ccf                         ; C-flag: before the start
                jr      nc,gr_c_out
                or      a
                sbc     hl,de
                jr      z,gr_c_isend7
gr_c_out:                                   ; NC: outside
                sbc     a,a
                ld      hl,CPLOTF
                cp      (hl)
                pop     de
                ret     z
                xor     a
                jr      gr_c_to
gr_c_isend7:                                ; bit 7
                rlca
gr_c_isend:
                pop     de
                and     1
gr_c_to:
                jp      gr_c_place
    ENDIF

    IF CIRCLE_PART = 7
gr_c_place:                                 ; A = 1: a line from the centre
                push    af
                ld      a,(ASPECT+1)
                or      a
                jr      nz,gr_c_offset      ; 256: neither is made shorter
                ld      a,(CSCLXY)
                or      a
                jr      z,gr_c_flat
                push    de
                ld      d,b
                ld      e,c
                call    gr_c_scale
                ld      b,d
                ld      c,e
                pop     de
                jr      gr_c_offset
gr_c_flat:
                call    gr_c_scale
gr_c_offset:
                call    gr_from_last
                pop     af
                jr      nz,gr_c_line
                call    GR_SCALXY
                ret     nc
                call    GR_MAPXYC
                jp      GR_SETC
gr_c_line:
    IF DEFINED MSX2_BASIC
                ld      a,(SCRMOD)
                cp      5
                jr      c,gr_c_pixels
                ld      hl,(GRPACX)
                ld      (GXPOS),hl
                ld      hl,(GRPACY)
                ld      (GYPOS),hl
                ld      ix,$0085            ; DOGRPH, by EXTROM
                jp      $015F
gr_c_pixels:
    ENDIF
                call    gr_screen
                push    de
                ld      bc,(GRPACX)
                ld      de,(GRPACY)
                call    gr_screen
                pop     hl
                ld      a,h
                cp      d
                jr      nc,gr_cl_low
                ex      de,hl
gr_cl_low:
                call    gr_pos              ; GXPOS, GYPOS: the lower end, at equal height the dot (evidence/circgrp1_probe.out)
                jp      gr_s_down           ; at equal height from the centre, or DRAW's last point
    ENDIF

    IF CIRCLE_PART = 8
; DE := DE * ASPECT / 256, ASPECT under 256, rounded, with its sign. Keeps BC. Clobbers AF, HL.
gr_c_scale:
                bit     7,d
                jr      z,gr_c_mag
                call    neg_de
                call    gr_c_mag
                jp      neg_de
gr_c_mag:
                push    bc
                ld      a,(ASPECT)
                ld      hl,0
                ld      b,8
gr_c_mbit:                                  ; HL:C = the product, from its low end
                rrca
                jr      nc,gr_c_mskip
                add     hl,de
gr_c_mskip:
                rr      h
                rr      l
                rr      c
                djnz    gr_c_mbit
                ex      de,hl
                rl      c
                jr      nc,gr_c_mdown
                inc     de
gr_c_mdown:
                pop     bc
                ret

; ASPECT := HL, CSCLXY := A.
gr_c_setasp:
                ld      (ASPECT),hl
                ld      (CSCLXY),a
                ret
    ENDIF

    IF CIRCLE_PART = 9
; The next argument. At the end of the statement: straight on to the drawing. C-flag: left out. Else DAC = its value, a double.
gr_c_arg:
                dec     hl
                rst     $10
                jr      z,gr_c_last
                rst     $08
                db      ','
                cp      ','
                scf
                ret     z
                call    req_operand
                call    eval
                push    hl
                call    dac_dbl
                pop     hl
                or      a
                ret
gr_c_last:
                pop     de
                jp      gr_c_go
    ENDIF

    IF CIRCLE_PART = 10
; DE = the count of the angle in DAC: |angle| * .159155, cut off at six digits, * 8 * CNPNTS. A = CLINEF's bit for a negative one.
gr_c_angle:
                push    hl
                ld      hl,DAC
                bit     7,(hl)
                jr      z,gr_ca_pos
                res     7,(hl)
                ld      hl,CLINEF
                or      (hl)
                ld      (hl),a
gr_ca_pos:
                ld      hl,gr_ca_max
                call    ld_arg
                call    fp_cmp
                dec     a
                jp      nz,err_illegal       ; more than 2 pi
                call    dac_sng
                call    dac_dbl
                ld      hl,gr_ca_turn
                call    ld_arg
                call    fp_mul
                ld      hl,0
                ld      (DAC+4),hl
                ld      (DAC+6),hl
                ld      hl,(CNPNTS)
                add     hl,hl
                add     hl,hl
                add     hl,hl
                ex      de,hl
                call    gr_c_times
                pop     hl
                ret
    ENDIF

    IF CIRCLE_PART = 11
gr_ca_max:      db      $41,$62,$83,$24,$50,0,0,0           ; 6.283245
gr_c_eighth:    db      $40,$70,$71,$07,0,0,0,0             ; .707107
gr_ca_turn:     db      $40,$15,$91,$55,0,0,0,0             ; 1 / (2 pi)

; DE := DE * DAC, cut off.
gr_c_times:
                ld      hl,ARG
                call    dbl_int
                call    fp_mul
                jp      fac_to_int_strict
    ENDIF
