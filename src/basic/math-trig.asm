; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
;
; math-trig.asm -- SIN and COS, and what a zero argument gives
; CLEAN-ROOM: own design; the constants are our own fits (tools/gen_math_coeffs.py). How it works: basic/math-steps.asm.

; --- SIN, COS, TAN: the angle in turns; a whole number of turns goes, half turns fold what is left to .26 of a turn at most,
; and SIN's polynomial does the rest ----------------------------------------------------
fn_cos:
                call    fn_math
fp_cos:                                     ; SIN(a quarter turn - |x|)
                ld      hl,DAC
                res     7,(hl)
                call    math_steps
                db      M_MUL+K_TURN,M_ST+M_T,M_LD+K_QUARTER,M_SUB+M_T,0
                jr      fsn_turns
fn_sin:
                call    fn_math
fp_sin:
                call    math_steps
                db      M_MUL+K_TURN,0
fsn_turns:
                call    math_steps
                db      M_ST+M_A,0
                call    fp_trunc
                call    math_steps
                db      M_ST+M_T,M_LD+M_A,M_SUB+M_T,0
fsn_fold:
                ld      a,$26
                call    dac_below           ; CF: below .26
                jr      c,fsn_poly
                ld      a,(DAC)
                and     $80
                push    af
                call    math_steps
                db      M_ST+M_T,M_LD+K_HALF,0
                pop     af
                ld      hl,DAC
                or      (hl)
                ld      (hl),a              ; half a turn, with the angle's sign
                call    math_steps
                db      M_SUB+M_T,0
                jr      fsn_fold
fsn_poly:
                call    math_steps
                db      M_ST+M_A,M_MUL+M_A,M_ST+M_T,M_POLY+8,low K_SIN,M_MUL+M_A,0
                ld      a,(DAC)
                or      a
                ret     nz
                call    math_steps          ; a zero has the digits of 2 pi, as the reference's
                db      M_POLY+1,low (K_SIN+56),0
                xor     a
                ld      (DAC),a
                ret
; dac_below: CF := |DAC| < .nn, A = nn packed
dac_below:
                ld      hl,(DAC)            ; L = the lead byte, H = two digits
                ld      b,a
                ld      a,l
                and     $7F
                cp      64
                ret     nz                  ; another scale tells
                ld      a,h
                cp      b
                ret

; --- fat_zero: FAC := ATN or SQR of a zero x, the double the VG-8020 returns -
; for it. DAC and FACTYP still hold the argument as evaluated. A single whose exponent
; byte is 0 keeps its three digit bytes; with the sign bit (exponent byte $80)
; it is 00 10 00 00 00 00 00 00 whatever the digits; every other zero (integer,
; double, any other single) gives 8 zero bytes (SQR never sees the signed one:
; a negative x is an error). Returns A = 0. Clobbers B, H, L.
fat_zero:
                ld      a,(FACTYP)
                cp      4
                jr      nz,fatz_clear       ; integer / double: all 8 bytes
                ld      hl,FAC
                ld      a,(hl)
                or      a
                jr      z,fatz_keep         ; exponent byte 0: keep the digits
                cp      $80
                jr      nz,fatz_clear       ; any other zero: all 8 bytes
                ld      (hl),0              ; exponent byte 0, no sign
                inc     hl
                ld      (hl),$10            ; signed: 10 00 00
                inc     hl
                ld      (hl),0
                inc     hl
                ld      (hl),0
                inc     hl
                jr      fatz_rest
fatz_keep:
                ld      hl,FAC+4
fatz_rest:
                ld      b,4                 ; the double's last 4 bytes
                jr      fatz_lp
fatz_clear:
                ld      hl,FAC
                ld      b,8
fatz_lp:
                jp      zero_fill           ; A = 0, Z
