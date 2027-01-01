; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; numtext.asm -- a number's text: for PRINT, STR$, LIST and PRINT USING.
;
; CLEAN-ROOM: own design. The format byte and the two counts are those of PUFOUT, an entry of the math pack that the MSX2 Technical
; Handbook describes; the texts are measured on two references (evidence/pufout_probe.out, evidence/usingmany_probe.out).
;
; The digits go to FO_DIG, one a byte, and are rounded there. The text is then written (basic/numwrite.asm) from right to left, so that the commas, the
; sign, the `$` and the blanks in front come where they belong without moving anything.

NF_FORM         equ     FO_DIG+14               ; the format byte
NF_EXP          equ     FO_DIG+15               ; the exponent to show
NF_END          equ     $F7F4                   ; where the text ends (its 0). It has room down to FBUFFR; the longest one is 46

; --- line_text: DE = a line number -> HL = its digits.
line_text:
                call    flt_ret_uint
                call    num_text
                inc     hl
                ret

; --- num_text: the number in hand as PRINT shows it, without the blank behind it.
; --- num_fmt: A = the format, B = the columns in front of the point, C = those behind it and the point itself, C = 0 for no point:
;   bit 7 a format (0: as PRINT, B and C do not count), 6 commas, 5 `**`, 4 `$$`, 3 `+`, 2 the sign behind, 0 with an exponent.
; out: HL = the text, 0 at its end. A string is Type mismatch. DAC is the number as a double then. Clobbers all.
num_text:
                xor     a
num_fmt:
                push    af
                push    bc
                call    fac_to_dbl
                ld      hl,DAC
                ld      de,FO_DIG
                ld      b,7
nf_unpack:
                inc     hl
                ld      a,(hl)
                rrca
                rrca
                rrca
                rrca
                call    nf_digit
                ld      a,(hl)
                call    nf_digit
                djnz    nf_unpack
                ex      de,hl
                ld      e,14                    ; E = the digits without the zeros behind them
nf_strip:
                dec     hl
                ld      a,(hl)
                or      a
                jr      nz,nf_stripped
                dec     e
                jr      nz,nf_strip
nf_stripped:
                ld      a,(DAC)
                or      a                       ; $80 is no zero: -.1E-64
                jr      nz,nf_point
                ld      e,a                     ; 0, whatever its digits say
                ld      a,64
nf_point:
                and     $7F
                sub     64
                ld      d,a                     ; D = the digits in front of the point
                pop     bc
                pop     af
                ld      hl,NF_FORM
                ld      (hl),a
                rla
                jr      c,nf_using
                ld      a,d                     ; as PRINT: with an exponent outside .01 to 99999999999999
                inc     a
                cp      16
                jr      c,nf_plain
                inc     (hl)
                ld      b,1
                call    nf_scale
nf_plain:
                ld      c,0                     ; as many places as there are digits
                ld      a,e
                sub     d
                jp      z,nf_write
                jp      m,nf_write
                inc     a
                ld      c,a
                jp      nf_write

nf_digit:
                and     $0F
                ld      (de),a
                inc     de
                ret

; With an exponent: B digits in front of the point.
nf_scale:
                ld      a,e
                or      a
                jr      z,nf_scale0             ; 0 has exponent 0, and one digit
                ld      a,d
                sub     b
                ld      d,b
nf_scale0:
                ld      (NF_EXP),a
                ret

; IMULT, the math pack's published entry: HL := DE times HL, two integers, FACTYP 2. Past the integers the product is in DAC, as `*`
; gives it: 32768 a single, anything else a double. Page 0 alone, as a cartridge that calls it can have page 1.
; Evidence: evidence/imult_probe.py.
                ds      $3193 - $, $00
                call    set_factyp2
                call    opi_times
                jp      int_hl

nf_using:
                bit     0,(hl)
                jr      nz,nf_uexp
                ld      a,d
                sub     15
                jp      m,nf_round
                ld      hl,DAC                  ; 1E14 and up: `%` and the number as PRINT shows it, without its sign
                res     7,(hl)
                call    num_text
                jp      nf_over
nf_uexp:
                push    bc
                bit     2,(hl)
                jr      nz,nf_uscale
                dec     b                       ; a column for the sign in front, even if there is none
nf_uscale:
                call    nf_scale
                pop     bc
; Round at the last place wanted: half goes up. A 9 that goes up is dropped: digits that are not there are zeros.
nf_round:
                ld      a,c
                or      a
                jr      z,nf_rnd0
                dec     a
nf_rnd0:
                add     a,d                     ; the first digit that is left out
                jp      p,nf_rnd1
                ld      e,0                     ; they all are
nf_ready:
                jp      nf_write                ; basic/numwrite.asm
nf_rnd1:
                cp      e
                jr      nc,nf_ready
                ld      e,a
                call    nf_at
                cp      5
                jr      c,nf_ready
nf_up:
                dec     e
                jp      m,nf_carry              ; basic/expr.asm
                ld      a,e
                call    nf_at
                inc     (hl)
                cp      9
                jr      z,nf_up
                inc     e
                jr      nf_ready

; IDIV, the math pack's published entry: HL := DE divided by HL, two integers, FACTYP 2; DE = twice the remainder, without a sign.
; -32768 divided by -1 is a single in DAC. HL = 0 is Division by zero. Page 0 alone, as IMULT. Evidence: evidence/idiv_probe.py.
lg_and:         and     e
                ret

                ds      $31E6 - $, $00
                call    signed_div
                jr      int_hl

; --- udiv16: DE / BC -> DE = quotient, HL = remainder ----------------------
; Restoring division: shift the dividend (DE) left into the remainder (HL) one
; bit at a time, subtracting the divisor when it fits and setting the quotient
; bit in DE's vacated low end. Counter in A (untouched by the body). 16 steps.
udiv16:
                ld      hl,0                ; remainder
                ld      a,16
udiv_lp:
                ex      de,hl
                add     hl,hl               ; DE <<= 1; CF = old bit15
                ex      de,hl
                adc     hl,hl               ; HL = HL<<1 | CF (32-bit shift of HL:DE)
                inc     e                   ; the quotient's low bit; C-flag is off: BC is 32768 at most, so HL was less
                sbc     hl,bc               ; HL -= divisor; CF set if it didn't fit
                jr      nc,udiv_next
                add     hl,bc               ; it did not go in: the remainder back, the bit 0
                dec     e
udiv_next:
                dec     a
                jr      nz,udiv_lp
                ret
