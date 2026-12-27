; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; number.asm -- a number in text: the one reader for a typed line's constants, VAL, INPUT, READ and a number left as
; text in a program. The digits go into DAC as a packed double, and the roundings and conversions of the arithmetic
; make the integer, single or double of it.
;
; CLEAN-ROOM: original code. The rules (which type a constant gets, where blanks may stand, what is Overflow) were
; measured from outside on the VG-8020 and the CF-3300 (docs/spec-basic-valfloat.md, docs/spec-basic-decblank.md,
; tests/test_float.py); the number format is the public MSX2 Technical Handbook's. No disassembly.

; --- val_read: a number with its sign, or `&H`, `&O`, `&B`, at HL. It ends at the first character that cannot be in it.
; out: CF clear: FACTYP 2 and DE, or FACTYP 4 / 8 and DAC; HL behind it. CF set: A = the error, 6 or (a bare `&`) 2.
; Clobbers A, B, C, DE. Evidence: evidence/inpnum_run2.out, evidence/val_probe.py.
val_read:
                call    nr_char
                cp      '&'
                jr      z,num_base
                inc     hl
                cp      '-'
                jr      z,vr_minus
                cp      '+'
                jr      z,num_read
                dec     hl
                jr      num_read
vr_minus:
                call    num_read
                ret     c
                rst     $28
                jp      p,vr_real
                call    neg_de
                or      a
                ret
vr_real:
                call    flt_neg
                or      a
                ret

; --- num_base: the digits behind `&H`, `&O` or `&B`, HL on the `&`. out: as val_read, always an integer.
num_base:
                inc     hl
                call    nr_char             ; blanks may stand before the letter
                inc     hl
                ld      bc,$0410            ; B = the bits of a digit, C = the base
                cp      'H'
                jr      z,nb_go
                ld      bc,$0308
                cp      'O'
                jr      z,nb_go
                ld      bc,$0102
                cp      'B'
                jr      z,nb_go
                ld      a,2
                scf
                ret
nb_go:
                ld      de,0
nb_digit:
                ld      a,(hl)
                call    upcase
                sub     '0'
                jr      c,nb_end
                cp      10
                jr      c,nb_value
                sub     'A'-'0'-10
                cp      10
                jr      c,nb_end
nb_value:
                cp      c
                jr      nc,nb_end
                push    bc
                ex      de,hl
nb_shift:
                add     hl,hl
                jr      c,nb_over
                djnz    nb_shift
                or      l
                ld      l,a
                ex      de,hl
                pop     bc
                inc     hl
                jr      nb_digit
nb_over:
                pop     bc
                ld      a,6
                ret                         ; CF set
nb_end:
                ld      a,2
                ld      (FACTYP),a
                or      a
                ret

; --- num_read: a number without a sign at HL. out: as val_read. Blanks between its characters are passed over, those
; behind it are not. DE = where the point stands: the value is 0.<digits> times 10^DE; B = how many digits, from the
; first that is not 0; C = what was seen:
NRF_POINT       equ     0                   ; a `.`
NRF_INTEGER     equ     1                   ; `%`: bits 1 to 3 are the type's own number, 2, 4 or 8
NRF_SINGLE      equ     2                   ; `!`
NRF_DOUBLE      equ     3                   ; `#` or a D exponent
NRF_EXP         equ     4                   ; an exponent
NRF_MINUS       equ     7                   ; the exponent's sign
num_read:
                push    hl
                ld      hl,DAC
                ld      b,DACG+1-DAC
                call    zero_fill           ; B = 0
                pop     hl
                ld      c,b
                ld      d,b
                ld      e,b
nr_next:
                call    nr_char
                sub     '0'
                cp      10
                jr      nc,nr_other
                inc     hl
                inc     b
                dec     b
                jr      nz,nr_digit
                or      a
                jr      nz,nr_digit
                bit     NRF_POINT,c         ; a 0 in front counts behind the point only
                jr      z,nr_next
                dec     de
                jr      nr_next
nr_digit:
                push    hl
                ld      l,a                 ; L = the digit
                ld      a,b
                inc     b
                cp      (DACG+1-DAC-1)*2
                jr      nc,nr_kept          ; DAC and its guard byte are full: it only counts
                srl     a                   ; CF: the low half of the byte
                ld      h,a
                ld      a,l
                jr      c,nr_low
                rlca
                rlca
                rlca
                rlca
nr_low:
                push    af
                ld      a,h
                add     a,low (DAC+1)
                ld      l,a
                ld      h,high DAC
                pop     af
                or      (hl)
                ld      (hl),a
nr_kept:
                pop     hl
                bit     NRF_POINT,c
                jr      nz,nr_next
                inc     de
                jr      nr_next
nr_other:
                add     a,'0'
                cp      '.'
                jr      nz,nr_nopoint
                bit     NRF_POINT,c
                jr      nz,nr_end           ; a second point is not in it
                set     NRF_POINT,c
                inc     hl
                jr      nr_next
nr_nopoint:
                cp      'D'
                jr      z,nr_expd
                cp      'E'
                jr      nz,nr_type
                push    hl                  ; `EL` and `EQ` are ELSE and EQV
                inc     hl
                call    nr_char
                pop     hl
                cp      'L'
                jr      z,nr_end
                cp      'Q'
                jr      z,nr_end
                jr      nr_exp
nr_expd:
                set     NRF_DOUBLE,c
nr_exp:
                set     NRF_EXP,c
                inc     hl
                push    de                  ; [the point]
                ld      de,0
                call    nr_char
                cp      '+'
                jr      z,nr_expsign
                cp      '-'
                jr      nz,nr_expdigit
                set     NRF_MINUS,c
nr_expsign:
                inc     hl
nr_expdigit:
                call    nr_char
                sub     '0'
                cp      10
                jr      nc,nr_expdone
                inc     hl
                call    de_x10
                ld      a,d
                cp      4                   ; past 1023 it is out of range anyhow
                jr      c,nr_expdigit
                ld      d,4
                jr      nr_expdigit
nr_expdone:
                bit     NRF_MINUS,c
                call    nz,neg_de
                ex      (sp),hl
                add     hl,de
                ex      de,hl               ; DE = the point, moved
                pop     hl
                jr      nr_end              ; no type character behind an exponent
nr_type:
                cp      '%'
                jr      z,nr_int
                cp      '!'
                jr      z,nr_sng
                cp      '#'
                jr      nz,nr_end
                set     NRF_DOUBLE,c
                jr      nr_typed
nr_sng:
                set     NRF_SINGLE,c
                jr      nr_typed
nr_int:
                set     NRF_INTEGER,c
nr_typed:
                inc     hl
nr_end:
                dec     hl                  ; back over the blanks that turned out to be behind it
                ld      a,(hl)
                call    nr_blank
                jr      z,nr_end
                inc     hl
                push    hl                  ; [the end]
; Its type: as the character behind it says, else a whole number up to 32767 is an integer, seven digits or more are
; a double, and the rest is a single.
                ld      a,c
                and     2+4+8
                jr      nz,nr_go
                ld      a,b
                cp      7
                ld      a,8
                jr      nc,nr_go
                ld      a,c
                or      a
                jr      nz,nr_real
                ld      a,b
                cp      6
                ld      a,2
                jr      c,nr_go
nr_real:
                ld      a,4
nr_go:
                ld      (FACTYP),a
                cp      4
                jr      c,nr_scale
                jr      z,nr_single
                ld      a,(DACG)
                cp      $50
                ld      hl,DACG-1
                ld      b,7
                call    nc,bcd_up
                jr      nr_scale
nr_single:
                call    sng_round
                xor     a                   ; 999999.5 is 100000, a carry the VG-8020 loses
                ld      (DAC),a
nr_scale:
                ld      a,(DAC+1)
                or      a
                jr      z,nr_value          ; the number 0
                ld      a,(DAC)             ; 1 if a double's rounding made one digit more
                add     a,64
                ld      l,a
                ld      h,0
                add     hl,de
                ld      a,l
                ld      (DAC),a
                and     $80
                or      h
                jr      nz,nr_over
nr_value:
                pop     hl
                ld      a,(FACTYP)
                cp      2
                ret     nz                  ; (CF clear)
                push    hl
                push    bc
                ld      c,0
                call    domain_convert_core
                pop     bc
                pop     hl
                ret     nc
                ld      a,4                 ; 32768 to 99999
                ld      (FACTYP),a
                ld      a,c
                and     1<<NRF_INTEGER      ; (CF clear)
                ret     z
                push    hl
nr_over:
                pop     hl
                ld      a,6
                scf
                ret

; --- nr_char: HL to the next character that is not a blank; A = it, a capital. nr_blank: Z = A is a blank.
nr_skip:
                inc     hl
nr_char:
                ld      a,(hl)
                call    nr_blank
                jr      z,nr_skip
                jp      upcase
nr_blank:
                cp      ' '
                ret     z
                cp      9
                ret     z
                cp      10
                ret
