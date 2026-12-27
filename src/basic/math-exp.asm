; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
;
; math-exp.asm -- EXP
; CLEAN-ROOM: own design; the constants are our own fits (tools/gen_math_coeffs.py). How it works: basic/math-steps.asm.

; --- EXP. Too large is Overflow. Too small is 0 or Overflow, as on the references: Overflow from 1E-65 down to 1E-129 and when
; x * LOG10(e), cut to a whole number, is below -32768; 0 for the rest (evidence/expneg_measure.bas).
; x less n times LOG(10)/2, n the nearest whole number, gives r; EXP(r) = 1 + 2a/(Q - a), a = r*P of r*r; then times SQR(10) for
; an odd n, and n/2 on the scale -------------------------------------------------------------
fn_exp:
                call    fn_math
fp_exp:
                ld      a,(DAC)
                ld      h,a
                and     $7F                 ; 64 + the digits before the point
                cp      68
                jr      c,fexp_go
                add     hl,hl               ; CF = the sign
                jp      nc,err_overflow
                call    math_steps
                db      M_MUL+K_EXPN,M_MUL+K_HALF,0
                call    flt_to_int16        ; 0 if it does not fit
                ld      a,d
                or      e
                jp      nz,raf_zero_ok
fexp_over:
                jp      err_overflow
fexp_go:
                call    math_steps
                db      M_ST+M_A,M_MUL+K_EXPN,M_ADD+K_1000,0
                call    flt_to_int16        ; DE = n + 1000: 1000.5 was added
                ld      hl,-1000
                add     hl,de
                push    hl                  ; [n]
                call    math_scale
                call    math_steps
                db      M_ST+M_A,M_MUL+M_A,M_ST+M_T,M_POLY+3,low K_EXPP,M_MUL+M_A,M_ST+M_A,M_POLY+3,low K_EXPQ,M_SUB+M_A,M_ST+M_T
                db      M_LD+M_A,M_ADD+M_A,M_DIV+M_T,0
                pop     hl
                sra     h
                rr      l
                push    hl                  ; [n/2, down; CF: n was odd]
                jr      c,fexp_odd
                call    math_steps
                db      M_ADD+K_ONE,0
                jr      fexp_scale
fexp_odd:
                call    math_steps
                db      M_MUL+K_SQR10,M_ADD+K_SQR10,0
fexp_scale:
                pop     hl
                ld      a,(DAC)
                ld      e,a
                ld      d,0
                add     hl,de
                bit     7,h
                jr      z,fexp_fits
                ld      e,64
                add     hl,de
                jr      c,fexp_over
                jp      raf_zero_ok
fexp_fits:
                ld      a,h
                or      a
                jp      nz,err_overflow
                or      l
                jp      m,err_overflow
                ld      (DAC),a             ; 0, one scale too low: a zero with the digits behind it, as the reference's
                ret
