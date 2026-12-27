; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
;
; math-pow.asm -- `^`
; CLEAN-ROOM: own design; the constants are our own fits (tools/gen_math_coeffs.py). How it works: basic/math-steps.asm.

; --- ^: x in DAC, y in ARG, DE = |y| and L = 1 for a negative y; or bit 7 of L: y has a fraction, or is beyond an integer, and x > 0.
; A whole y squares and multiplies from the lowest bit on, as the reference does, and takes 1/x last. It begins with
; the first power it needs, not with 1: that saves the product 1*x ------
op_pow:
                call    math_dbl
                ld      hl,ARG
                ld      de,MATH_X
                call    cpy8
                call    math_steps
                db      M_ST+M_T,M_LD+M_X,0 ; x to T, y in hand
                ld      a,(DAC)
                or      a
                jr      z,fpw_one           ; y = 0: 1, for x = 0 too
                ld      c,a
                ld      a,(MATH_T)
                or      a
                jr      nz,fpw_whole
                or      c
                jp      p,raf_zero_ok       ; x = 0, y > 0: 0
                jp      err_div0
fpw_whole:
                call    fp_trunc
                jr      c,fpw_frac
                ld      c,0
                call    domain_convert_core
                jr      c,fpw_frac
                ld      a,d
                ld      (MATH_J),a
                rla
                call    c,neg_de
                ld      (MATH_N),de
                ld      a,(MATH_T)
                and     $7F
                inc     a
                jp      m,err_overflow      ; 1D62^1 is too large on the reference, whose 1*x is
                call    math_steps
                db      M_LD+M_T,0
fpw_even:                                   ; square while y is even: DAC and T are the same
                call    fpw_half
                jr      c,fpw_no_mul
                call    math_steps
                db      M_MUL+M_T,M_ST+M_T,0
                jr      fpw_even
fpw_lp:
                call    fpw_half
                jr      nc,fpw_no_mul
                call    math_steps
                db      M_MUL+M_T,0
fpw_no_mul:
                ld      hl,(MATH_N)
                ld      a,h
                or      l
                jr      z,fpw_done
                call    math_steps
                db      M_ST+M_A,M_LD+M_T,M_MUL+M_T,M_ST+M_T,M_LD+M_A,0
                jr      fpw_lp
fpw_done:
                ld      a,(MATH_J)
                rla
                ret     nc
                ld      a,(DAC)             ; y < 0: 1/x
                or      a
                jp      z,err_overflow     ; of an underflowed 0 (.5^-2000)
                call    math_steps
                db      M_ST+M_T,M_LD+K_ONE,M_DIV+M_T,0
                ret
fpw_half:                                   ; y := y / 2, CF = its lowest bit
                ld      hl,MATH_N+1
                srl     (hl)
                dec     hl
                rr      (hl)
                ret
fpw_one:
                call    math_steps
                db      M_LD+K_ONE,0
                ret
fpw_frac:
                call    math_steps
                db      M_LD+M_T,0
                call    fp_log              ; (-x)^frac: Illegal function call
                call    math_steps
                db      M_MUL+M_X,0
                call    fp_exp
                ld      a,(DAC)
                or      a
                ret     nz
                jp      raf_zero_ok         ; ^'s zero has no digits
