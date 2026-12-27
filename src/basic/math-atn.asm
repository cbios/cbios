; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
;
; math-atn.asm -- ATN
; CLEAN-ROOM: own design; the constants are our own fits (tools/gen_math_coeffs.py). How it works: basic/math-steps.asm.

; --- ATN: 1/|x| for |x| >= 1, then (a*SQR(3) - 1)/(a + SQR(3)) from .27 on --------------
fn_atn:
                call    fn_math
                ld      hl,DAC
                ld      a,(hl)
                and     $7F
                jp      z,fat_zero          ; a signed zero is one too
                xor     (hl)
                ld      (MATH_N),a          ; the sign
                res     7,(hl)
                ld      a,(hl)
                cp      65
                push    af                  ; [CF: below 1]
                jr      c,fat_below1
                call    math_steps
                db      M_ST+M_T,M_LD+K_ONE,M_DIV+M_T,0
fat_below1:
                ld      a,$27
                call    dac_below
                push    af                  ; [CF: below .27]
                jr      c,fat_small
                call    math_steps
                db      M_ST+M_T,M_MUL+K_SQR3,M_SUB+K_ONE,M_ST+M_A,M_LD+M_T,M_ADD+K_SQR3,M_ST+M_T,M_LD+M_A,M_DIV+M_T,0
fat_small:
                call    math_steps
                db      M_ST+M_A,M_MUL+M_A,M_ST+M_T,M_POLY+8,low K_ATN,M_MUL+M_A,0
                pop     af
                jr      c,fat_no30
                call    math_steps
                db      M_ADD+K_PI6,0
fat_no30:
                pop     af
                jr      c,fat_no90
                call    math_steps
                db      M_ST+M_T,M_LD+K_PI2,M_SUB+M_T,0
fat_no90:
                ld      a,(MATH_N)
                ld      hl,DAC
                or      (hl)
                ld      (hl),a
                ret
