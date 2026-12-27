; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
;
; =============================================================================
; dacmath.asm -- + - * / and compare on the published pair DAC and ARG
; =============================================================================
; CLEAN-ROOM: own design from the published number format; every rounding rule was
; measured black box on the VG-8020 (docs/concepts/numbers.md).
;
; An operand is a double as BASIC stores it, 8 bytes: the lead byte (bit 7 the sign, the
; rest the decimal exponent + 64, the value being 0.d0d1..d13 x 10^exponent) and seven
; bytes of packed decimal digits. A lead byte of 0 is the number 0. The result goes to DAC,
; FACTYP := 8. DE is no part of the result. ARG is not kept.
;
; The byte behind each operand is its guard: the 15th and the 16th digit.
; Scratch: HOLD8 (the multiples, then the product or the quotient) and FPD_N.
; Overflow is raised at once; a result too small is 0.
DACG            equ     DAC+8               ; the guard digits of each
ARGG            equ     ARG+8

; --- fp_sub: DAC := DAC - ARG ----------------------------------------------------
fp_sub:
                ld      hl,ARG
                ld      a,(hl)
                or      a
                jr      z,dop_done          ; x - 0
                xor     $80
                ld      (hl),a
; --- fp_add: DAC := DAC + ARG ----------------------------------------------------
; The operand with the smaller exponent is shifted right to the other's scale, keeping two
; guard digits; the digits are added or subtracted, and the result rounds half up. In a
; difference, guard digits of exactly 50 count as 51, so that 2-5E-14 is below 2
; (docs/spec-float-subtract-tie-compat.md).
; x + 0 and 0 + x are x, untouched.
; Clobbers A, B, C, D, E, H, L.
fp_add:
                ld      a,(ARG)
                or      a
                jr      z,dop_done
                ld      c,a                 ; C = ARG's lead byte
                ld      hl,DAC
                ld      a,(hl)
                or      a
                jr      z,dad_take
                ld      b,a                 ; B = DAC's lead byte
                xor     c
                push    af                  ; [S: the signs differ]
                ld      a,c
                and     $7F
                ld      c,a
                ld      a,b
                and     $7F
                sub     c                   ; how far ARG is below DAC
                jr      nc,dad_order
                neg
                push    af
                call    dac_swap
                pop     af
dad_order:
                cp      16
                jr      nc,dad_far          ; it does not even reach the guard digits
                ld      hl,DACG
                ld      (hl),0
                call    arg_shr
                pop     af
                ld      hl,ARGG
                ld      de,DACG
                ld      b,8
                jp      m,dad_minus
                or      a
dad_plus:
                ld      a,(de)
                adc     a,(hl)
                daa
                ld      (de),a
                dec     e
                dec     l
                djnz    dad_plus
                jr      nc,dop_round
                ld      hl,DAC+1            ; one digit more: a 1 in front
                ld      a,1
                ld      b,8
                call    nib_right
                call    dac_expinc
dop_round:
                ld      a,(DACG)
                cp      $50
                jr      c,dop_done
                ld      hl,DAC+7
                ld      b,7
                call    bcd_up
                jr      dop_done

dad_take:                                   ; 0 + y
                ld      hl,ARG
                call    ld_dac
                jr      dop_done
dad_far:
                pop     af
; --- dop_done: every operation's end: DAC holds the result ---------------------
; A digit string of zeros (only foreign bytes make one) is the number 0.
dop_done:
                ld      a,(DAC+1)
                or      a
                jp      nz,fac_is_dbl
                ld      b,7
                call    dig_any
                jp      nz,fac_is_dbl
                jp      raf_zero_ok

dad_minus:
                ld      a,(hl)
                sub     $50
                sub     1                   ; CF: they are 50; one more goes off
dad_minus_lp:
                ld      a,(de)
                sbc     a,(hl)
                daa
                ld      (de),a
                dec     e
                dec     l
                djnz    dad_minus_lp
                jr      nc,dad_norm
                ld      hl,DACG             ; ARG was the larger: the difference the other
                ld      b,8                 ; way round, with the other sign
                or      a
dad_neg:
                ld      a,0
                sbc     a,(hl)
                daa
                ld      (hl),a
                dec     l
                djnz    dad_neg
                ld      a,(hl)              ; HL = DAC
                xor     $80
                ld      (hl),a
dad_norm:
                ld      a,(DAC+1)
                or      a
                jr      nz,dad_nibble
                ld      b,8
                call    dig_any
                jp      z,raf_zero_ok       ; nothing left: 0
; --- dad_nibble: the 16 digits behind DAC's lead byte, not all 0, up until the first one is not, and rounded.
dad_nibble:
                ld      hl,DAC+1
                ld      a,(hl)
                cp      $10
                jr      nc,dop_round
                ld      l,low DACG
                ld      b,8
                call    nib_left
                call    dac_expdec
                jr      dad_nibble

; --- dig_any: Z = the B bytes behind DAC's lead byte are 0.
dig_any:
                ld      hl,DAC+1
                xor     a
dga_lp:
                or      (hl)
                inc     l
                djnz    dga_lp
                ret

; --- nib_left: the B bytes that end at HL one digit up, a 0 behind them.
nib_left:
                xor     a
nbl_lp:
                rld
                dec     l
                djnz    nbl_lp
                ret

; --- dac_expdec: DAC's exponent one less; below the range the result is 0 and the
; operation's caller gets it. --- dac_expinc: one more; past the range is Overflow.
; Both are called at the operation's own stack level. Clobber A, HL.
dac_expdec:
                ld      hl,DAC
                dec     (hl)
                ld      a,(hl)
                and     $7F
                ret     nz
des_zero:
                pop     hl                  ; not back to the operation
                jp      raf_zero_ok
; bcd_up: DAC's first B digit bytes, HL at the last of them, one up in the last place.
bcd_up:
                ld      a,(hl)
                add     a,1
                daa
                ld      (hl),a
                ret     nc
                dec     l
                djnz    bcd_up
                inc     l
                ld      (hl),$10            ; 99..9 and one: 1 and a scale up
dac_expinc:
                ld      hl,DAC
                ld      a,(hl)
                inc     (hl)
                xor     (hl)
                ret     p                   ; bit 7 is the sign: it must not have moved
                jp      err_overflow

; --- dac_swap: DAC and ARG change places. Clobbers A, B, C, DE, HL. --------------
dac_swap:
                ld      hl,DAC
                ld      de,ARG
                ld      b,8
; mem_swap: the B bytes at HL and at DE change places. HL and DE end behind them. Clobbers A, B, C.
mem_swap:
                ld      a,(de)
                ld      c,(hl)
                ld      (hl),a
                ld      a,c
                ld      (de),a
                inc     hl
                inc     de
                djnz    mem_swap
                ret

; --- eight bytes from HL to ARG, to DAC, to DE. In page 0: a disk ROM adds and multiplies with itself in page 1. ---
ld_arg:         ld      de,ARG
                jr      cpy8
ld_dac:         ld      de,DAC
cpy8:                                       ; (DE) := (HL), 8 bytes; HL and DE past them, BC = 0
                ld      bc,8
                ldir
                ret

; --- arg_shr: ARG's digits A places right (0..15), zeros in front; what passes the
; guard digits is dropped. Clobbers A, B, C, DE, HL. ------------------------------
arg_shr:
                ld      hl,ARGG
                ld      (hl),0
                or      a
                ret     z
                srl     a
                push    af                  ; [CF: an odd digit]
                jr      z,ash_odd
                ld      c,a                 ; whole bytes
                ld      de,ARGG
                ld      a,e
                sub     c
                ld      l,a
                ld      a,8
                sub     c
                ld      b,c                 ; B = the zero bytes
                push    bc
                ld      c,a
                ld      b,0
                lddr
                pop     bc
                xor     a
ash_zero:
                ld      (de),a
                dec     e
                djnz    ash_zero
ash_odd:
                pop     af
                ret     nc
                ld      hl,ARG+1
                ld      b,8
                xor     a
; --- nib_right: B bytes from HL one digit down, A's low digit in front.
nib_right:
                rrd
                inc     l
                djnz    nib_right
                ret

; --- fp_mul: DAC := DAC * ARG ----------------------------------------------------
; The sum of the exponents is checked first: above 63 is Overflow and below -63 is 0, even
; when the product would fit (spec §10.2). The product is cut to 15 digits, then rounded
; half up. Clobbers A, B, C, D, E, H, L.
; Evidence: tests/test_dacmath.py.
fp_mul:
                ld      a,(DAC)
                or      a
                jp      z,raf_zero_ok
                ld      b,a
                ld      a,(ARG)
                or      a
                jp      z,raf_zero_ok
                ld      c,a
                res     7,b
                and     $7F
                add     a,b                 ; both + 64
                sub     64
                call    dop_lead
                call    mul_digits
fpm_take:                                   ; 16 of its digits; the first one may be 0
                ld      hl,MP_ACC
                ld      de,DAC+1
                call    cpy8
                jp      dad_nibble

; dop_lead: the result's lead byte, for * and /. A = its exponent byte (may be past the range),
; CF = it went below 0, C = ARG's lead byte. Out of range: Overflow, or 0 to the operation's caller.
dop_lead:
                jp      c,des_zero
                jp      z,des_zero
                jp      m,err_overflow
                ld      b,a
                ld      hl,DAC
                ld      a,(hl)
                xor     c
                and     $80
                or      b
                ld      (hl),a
                ret

; --- mul_digits: MP_ACC := DAC's 14 digits times ARG's, all 28, MSD first. The lead bytes are
; not read. RND calls it for the low half (basic/math-rnd.asm). DAC and ARG are kept.
; 1, 2, 4 and 8 times DAC's digits are made once, and each digit of ARG adds those its bits
; name: the high digits of the seven bytes first, then the sum moves one digit up, then the
; low ones. Only the bytes up to DAC's last nonzero digit are added, and a zero digit adds
; nothing, so short numbers are quick. Clobbers A, B, C, D, E, H, L.
mul_digits:
                ld      hl,MP_ACC
                ld      b,14
                call    zero_fill           ; A = 0
                ld      de,MP_T
                ld      (de),a              ; room for the multiples to grow into
                inc     e
                ld      hl,DAC+1
                ld      bc,7
                ldir
                ld      l,low (MP_T+7)
                ld      h,d
                ld      c,8
mdg_last:                                   ; C = the bytes that count, 2..8
                ld      a,(hl)
                or      a
                jr      nz,mdg_multiples
                dec     l
                dec     c
                jr      nz,mdg_last
                ret                         ; no digits: 0
mdg_multiples:
                ld      a,0 + (low MP_T) - 1 ; each row from the one above it, its C bytes from the last one on
                add     a,c
mdg_double:
                ld      e,a
                ld      hl,8
                add     hl,de
                ld      b,c
                or      a
mdg_dbl_lp:
                ld      a,(de)
                adc     a,a
                daa
                ld      (hl),a
                dec     e
                dec     l
                djnz    mdg_dbl_lp
                ld      a,e
                add     a,c
                add     a,8
                cp      0 + (low MP_T) + 24
                jr      c,mdg_double
                set     7,c                 ; the high digits
                call    mdg_pass
                ld      hl,MP_ACC+13
                ld      b,14
                call    nib_left
                res     7,c
; mdg_pass: one digit of each of ARG's bytes, last byte first. C = the bytes that count, bit 7
; set for the high digits. C is kept.
mdg_pass:
                ld      a,c
                and     $7F
                add     a,0 + (low (MP_ACC+5))
                ld      e,a                 ; DE = the last product byte ARG+7 adds to
                ld      d,high MP_ACC
                ld      hl,ARG+7
                ld      b,7
mdg_digit:
                ld      a,(hl)
                dec     l
                bit     7,c
                jr      z,mdg_low
                rrca
                rrca
                rrca
                rrca
mdg_low:
                and     $0F
                jr      z,mdg_next
                push    hl
                push    bc
                res     7,c
                ld      h,a                 ; H = the digit
                ld      a,0 + (low MP_T) - 1
                add     a,c
                ld      l,a                 ; L = the last byte that counts of 1 x
mdg_bit:
                srl     h
                jr      nc,mdg_skip
                push    hl
                push    de
                ld      h,d
                ld      b,c
                or      a
mdg_add:
                ld      a,(de)
                adc     a,(hl)
                daa
                ld      (de),a
                dec     e
                dec     l
                djnz    mdg_add
                jr      nc,mdg_added
mdg_carry:
                ld      a,(de)
                add     a,1
                daa
                ld      (de),a
                dec     e
                jr      c,mdg_carry
mdg_added:
                pop     de
                pop     hl
mdg_skip:
                ld      a,l
                add     a,8
                ld      l,a
                inc     h
                dec     h
                jr      nz,mdg_bit
                pop     bc
                pop     hl
mdg_next:
                dec     e
                djnz    mdg_digit
                ret

; --- fp_div: DAC := DAC / ARG ----------------------------------------------------
; Divisor 0: Division by zero. The difference of the exponents, + 1, is checked first, as in
; fp_mul. Long division on the digits where they are: DAC is the rest and ARG the divisor, eight bytes each with a 0
; in place of the lead byte, so the rest has room for ten times the divisor. A digit is how often the divisor comes off;
; then the rest moves one digit up. 16 digits go to MP_ACC, less when nothing is left, and fp_mul's end makes the
; result of them. Only the bytes up to the last one that is not 0 in either take part (FPD_N).
; Clobbers A, B, C, D, E, H, L.
; Evidence: tests/test_dacmath.py.
fp_div:
                ld      a,(ARG)
                or      a
                ld      c,a
                jp      z,err_div0
                ld      a,(DAC)
                or      a
                jp      z,raf_zero_ok
                res     7,a
                add     a,65
                ld      b,c
                res     7,b
                sub     b                   ; 65 + a - b
                call    dop_lead
                ld      hl,DAC
                ld      de,ARG
                ld      a,(hl)
                push    af                  ; [the result's lead byte]
                xor     a
                ld      (hl),a
                ld      (de),a
                ld      l,low (DAC+8)
                ld      e,low (ARG+8)
                ld      b,8
fpd_len:
                dec     l
                dec     e
                ld      a,(de)
                or      (hl)
                jr      nz,fpd_len1
                djnz    fpd_len
fpd_len1:
                ld      a,b
                ld      (FPD_N),a
                ld      hl,MP_ACC
                ld      b,8
                push    hl
                call    zero_fill
                pop     hl
fpd_byte:
                call    fpd_digit
                call    fpd_digit
                inc     l
                ld      a,l
                cp      low (MP_ACC+8)
                jr      z,fpd_end
                ld      de,DAC
                ld      b,8
fpd_rest:
                ld      a,(de)
                or      a
                jr      nz,fpd_byte
                inc     e
                djnz    fpd_rest
fpd_end:
                pop     af
                ld      (DAC),a
                jp      fpm_take

; fpd_digit: the next digit to the byte at HL, behind the one it holds. HL is kept.
fpd_digit:
                push    hl
                ld      c,0
fpd_trial:
                ld      de,DAC
                ld      hl,ARG
                ld      a,(FPD_N)
                ld      b,a
fpd_cmp:
                ld      a,(de)
                cp      (hl)
                jr      c,fpd_done
                jr      nz,fpd_sub
                inc     l
                inc     e
                djnz    fpd_cmp             ; all equal: it goes in once more
fpd_sub:
                ld      a,(FPD_N)
                ld      b,a
                add     a,(low ARG)-1
                ld      l,a
                ld      a,b
                add     a,(low DAC)-1       ; CF = 0
                ld      e,a
fpd_slp:
                ld      a,(de)
                sbc     a,(hl)
                daa
                ld      (de),a
                dec     l
                dec     e
                djnz    fpd_slp
                inc     c
                jr      fpd_trial
fpd_done:
                ld      a,(FPD_N)
                ld      b,a
                add     a,(low DAC)-1
                ld      l,a
                ld      h,high DAC
                call    nib_left
                pop     hl
                ld      a,c
                rld
                ret

; --- fp_trunc: DAC (a double) := its integer part, toward 0. Out: CF = digits other than 0
; were dropped. |x| < 1 gives a zero lead byte and keeps the digits. FACTYP and DE are not
; touched. Clobbers A, B, C, HL.
fp_trunc:
                ld      hl,DAC
                ld      a,(hl)
                and     $7F
                sub     65
                jr      nc,fpt_some
                add     a,65
                ld      (hl),0
                add     a,$FF               ; CF: it was not 0
                ret
fpt_some:
                inc     a                   ; the digits in front of the point
                cp      14
                ret     nc
                ld      b,a
                srl     a
                add     a,0 + (low (DAC+1))
                ld      l,a
                ld      c,0
                bit     0,b
                jr      z,fpt_bytes
                ld      a,(hl)
                and     $0F
                ld      c,a
                ld      a,(hl)
                and     $F0
                ld      (hl),a
                inc     l
fpt_bytes:
                ld      a,l
                cp      low DACG
                jr      z,fpt_done
                ld      a,(hl)
                or      c
                ld      c,a
                ld      (hl),0
                inc     l
                jr      fpt_bytes
fpt_done:
                ld      a,c
                add     a,$FF
                ret
    IF (high DAC) != (high DACG) || (high ARG) != (high ARGG) || (high MP_T) != (high (MP_ACC+14))
                db      DACMATH_AN_ARRAY_CROSSES_A_PAGE
    ENDIF
