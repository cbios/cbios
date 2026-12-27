; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
;
; math-log.asm -- LOG
; CLEAN-ROOM: own design; the constants are our own fits (tools/gen_math_coeffs.py). How it works: basic/math-steps.asm.

; --- LOG: Illegal function call but for x > 0. The digits as .32 .. 3.2, LOG((1 + s)/(1 - s)) of s = (m - 1)/(m + 1), and the scale times LOG(10) ---
fn_log:
                call    fn_math
fp_log:
                ld      hl,DAC
                ld      a,(hl)
                or      a
                jr      z,math_domain
                jp      m,math_domain
                ld      (hl),65
                inc     hl
                ld      b,a
                ld      a,(hl)
                cp      $32
                ld      a,b
                jr      c,flog_scale
                dec     hl                  ; from 3.2 on: a tenth, one scale up
                dec     (hl)
                inc     a
flog_scale:
                sub     65                  ; the scale, negated, and twice for math_scale
                neg
                push    af
                call    math_steps
                db      M_ST+M_T,M_SUB+K_ONE,M_ST+M_A,M_LD+M_T,M_ADD+K_ONE,M_ST+M_T,M_LD+M_A,M_DIV+M_T,M_ST+M_A
                db      M_MUL+M_A,M_ST+M_T,M_POLY+5,low K_LOGP,M_MUL+M_A,M_ST+M_A,M_POLY+5,low K_LOGQ,M_ST+M_T,M_LD+M_A,M_DIV+M_T,M_ST+M_A,0
                pop     af
                ld      l,a
                rla
                sbc     a,a
                ld      h,a
                add     hl,hl

; math_scale: DAC := MATH_A - HL * LOG(10)/2. The first of the two parts has 11 digits, so its product with HL is exact.
math_scale:
                ex      de,hl
                ld      hl,MATH_T
                call    dbl_int
                call    math_steps
                db      M_LD+M_T,M_MUL+K_LN1,M_ADD+M_A,M_ST+M_A,M_LD+M_T,M_MUL+K_LN2,M_ADD+M_A,0
                ret

math_domain:
                ld      a,5
                jp      raise_now8          ; VALTYP 8, as the references have it

; zb_chget -- waits for a key without a cursor of CHGET's own, and takes it (it sits here for room). CHSNS keeps the key line as SHIFT is.
zb_chget:
                call    CHSNS
                jp      nz,CHGET            ; a key is waiting: CHGET takes it
                halt                        ; (CHSNS enabled interrupts)
                jr      zb_chget

; the end of parse_lineno, here for room: a blank behind the number, not behind line 0
pl_blank:
                ld      a,(hl)
                cp      ' '
                ret     nz
                ld      a,d
                or      e
                ret     z
                inc     hl
                ret
