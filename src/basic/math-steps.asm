; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
; =============================================================================
; math-steps.asm -- how SQR ATN EXP LOG ^ SIN COS TAN are worked out on + - * /, and SQR and TAN
; =============================================================================
; CLEAN-ROOM: own design. That every function is a short row of + - * / with one way of working out a polynomial, and that SIN, COS and
; TAN use one polynomial, is what the references' calls of their published math-pack entries show (evidence/mathcalls_probe.out).
; The constants are our own fits (tools/gen_math_coeffs.py).
;
; A function is a row of steps of one byte behind `call math_steps`, up to a 0; the code goes on behind that. Each step works on DAC
; and a number: one of the three passing doubles, or a constant below 32 (K_*, math-coeffs.inc):
;   LD x  DAC := x     ST x  x := DAC     ADD SUB MUL DIV x  DAC := DAC op x     POLY n,c  DAC := the polynomial of T with the n
;   coefficients from constant c on, the highest first
; An error in + - * / is raised in main and does not come back here.

M_LD            equ     $20
M_ST            equ     $40
M_ADD           equ     $60
M_SUB           equ     $80
M_MUL           equ     $A0
M_DIV           equ     $C0
M_POLY          equ     $E0
M_T             equ     0                   ; MATH_T, MATH_A, MATH_X
M_A             equ     1
M_X             equ     2

; --- fn_math: how a function begins: DAC := its argument as a double, and FACTYP := 8 when it is done. --- math_dbl: the
; second half alone. Clobber A, BC, DE, HL.
fn_math:
                call    dac_dbl
math_dbl:
                pop     hl
                ld      de,fac_is_dbl
                push    de
mw_jphl:        jp      (hl)

; --- math_steps ------------------------------------------------------------------
math_steps:
                pop     hl
ms_next:
                ld      a,(hl)
                inc     hl
                or      a
                jr      z,mw_jphl
                push    hl
                ld      c,a
                and     $1F
                call    math_const
                ld      a,c
                and     $E0
                cp      M_ST
                jr      z,ms_st
                jr      c,ms_ld
                cp      M_POLY
                jr      z,ms_poly
                push    af
                call    ld_arg
                pop     af
                ld      hl,ms_done
                push    hl
                cp      M_SUB
                jp      c,fp_add
                jp      z,fp_sub
                cp      M_MUL
                jp      z,fp_mul
                jp      fp_div
ms_st:
                ex      de,hl
                ld      hl,DAC
                call    cpy8
                jr      ms_done
ms_poly:
                ld      a,c
                and     $1F
                ld      b,a                 ; the coefficients
                pop     hl
                ld      a,(hl)
                inc     hl
                push    hl
                push    bc
                ld      l,a
                ld      h,high MATH_P
                call    ld_dac
                pop     bc
                jr      msp_test
msp_loop:
                push    bc
                push    hl
                ld      hl,MATH_T
                call    ld_arg
                call    fp_mul
                pop     hl
                call    ld_arg
                push    hl
                call    fp_add
                pop     hl
                pop     bc
msp_test:
                djnz    msp_loop
                jr      ms_done
ms_ld:
                call    ld_dac
ms_done:
                pop     hl
                jr      ms_next

; math_const: HL := the address of number A; 0..2 are the passing doubles. Clobbers DE.
math_const:
                ld      l,a
                ld      h,0
                add     hl,hl
                add     hl,hl
                add     hl,hl
                ld      de,MATH_T
                cp      M_X+1
                jr      c,mc_add
                ld      de,MATH_K - 8*(M_X+1)
mc_add:
                add     hl,de
                ret

; --- SQR: Illegal function call below 0. Five steps y := y + (x/y - y)/2 from (x + 1)/2, on x brought to .1..10; the last step adds a small part to y,
; so a square's root is exact ---------------------------------------------------------
fn_sqr:
                call    fn_math
                ld      hl,DAC
                ld      a,(hl)
                or      a
                jp      z,fat_zero          ; the zero the reference returns
                jp      m,math_domain
                sub     64
                sra     a                   ; half the scale, down; CF: it was odd
                ld      (MATH_J),a
                ld      a,64
                adc     a,0
                ld      (hl),a
                call    math_steps
                db      M_ST+M_T,M_ADD+K_ONE,M_MUL+K_HALF,M_ST+M_A,0
                ld      b,5
fsq_lp:
                push    bc
                call    math_steps
                db      M_LD+M_T,M_DIV+M_A,M_SUB+M_A,M_MUL+K_HALF,M_ADD+M_A,M_ST+M_A,0
                pop     bc
                djnz    fsq_lp
                ld      a,(MATH_J)
                ld      hl,DAC
                add     a,(hl)
                ld      (hl),a
                ret

fn_tan:
                call    fn_math
                call    math_steps
                db      M_ST+M_X,0
                call    fp_cos
                or      a                   ; the lead byte, or the 0 fp_cos leaves
                jp      z,err_overflow
                ld      hl,MATH_X
                call    ld_arg              ; ARG := x, and X := COS(x)
                call    math_steps
                db      M_ST+M_X,0
                ld      hl,ARG
                call    ld_dac
                call    fp_sin
                or      a
                ret     z                   ; SIN 0, COS not: SIN's zero
                call    math_steps
                db      M_DIV+M_X,0
                ret
