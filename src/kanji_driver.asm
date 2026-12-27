; C-BIOS kanji driver ROM: the CALL statements for Japanese text
;
; Copyright (c) 2026 Joost Yervante Damad.  All rights reserved.
;
; Redistribution and use in source and binary forms, with or without
; modification, are permitted provided that the following conditions
; are met:
; 1. Redistributions of source code must retain the above copyright
;    notice, this list of conditions and the following disclaimer.
; 2. Redistributions in binary form must reproduce the above copyright
;    notice, this list of conditions and the following disclaimer in the
;    documentation and/or other materials provided with the distribution.
;
; THIS SOFTWARE IS PROVIDED BY THE AUTHOR ``AS IS'' AND ANY EXPRESS OR
; IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE IMPLIED WARRANTIES
; OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE ARE DISCLAIMED.
; IN NO EVENT SHALL THE AUTHOR BE LIABLE FOR ANY DIRECT, INDIRECT,
; INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING, BUT
; NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES; LOSS OF USE,
; DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND ON ANY
; THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT
; (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE OF
; THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
;

; The MSX2+ and the turbo R have this ROM of 32 KB behind the sub-ROM, in the
; same slot. It has CALL KANJI and the statements that go with it, which an MSX2
; does not know. In the turbo R's DRAM mode page 1 runs from RAM and page 2 from
; the ROM.

                org     $4000

                db      "AB"
                dw      0               ; init
                dw      call_statement
                dw      0               ; device
                dw      0               ; basic text
                dw      0,0,0

; What the sub-ROM calls while the kanji mode is on (kanji_screen.asm)
                jp      kt_mode         ; $4010, the text screen is set
                jp      kt_cls          ; $4013, CLS
                jp      kt_width        ; $4016, WIDTH A; carry: not a width it has
                jp      kt_keys         ; $4019, the function key line
                jp      kt_palette_all  ; $401C, the standard colours

                include "hardware.asm"
VDP:            equ     V9958
MODEL_MSX:      equ     MODEL_MSX2P
                include "systemvars.asm"
                include "hooks.asm"
                include "romcall.asm"

; The CALL statements, for call_statement: the name with a 0 behind it, then the
; routine's address.
call_names:
                db      "AKCNV",0
                dw      kj_akcnv
                db      "ANK",0
                dw      kt_ank
                db      "CLS",0
                dw      kt_cls_stmt
                db      "JIS",0
                dw      kj_jis
                db      "KACNV",0
                dw      kj_kacnv
                db      "KANJI",0
                dw      kt_kanji0
                db      "KANJI0",0
                dw      kt_kanji0
                db      "KANJI1",0
                dw      kt_kanji1
                db      "KANJI2",0
                dw      kt_kanji2
                db      "KANJI3",0
                dw      kt_kanji3
                db      "KEXT",0
                dw      kj_kext
                db      "KINSTR",0
                dw      kj_kinstr
                db      "KLEN",0
                dw      kj_klen
                db      "KMID",0
                dw      kj_kmid
                db      "KNJ",0
                dw      kj_knj
                db      "KTYPE",0
                dw      kj_ktype
                db      "PALETTE",0
                dw      kt_palette
                db      "SJIS",0
                dw      kj_sjis
                db      0               ; the end

BAS_CONINT:     equ     $521F           ; the value in DAC: E = a byte
BAS_PTRGET:     equ     $5EA4           ; the variable at HL: DE = its value's address, and VALTYP
BAS_STRINI:     equ     $6627           ; room for a string of A bytes: its length and address in DSCTMP
BAS_FRESTR:     equ     $67D0           ; the string in DAC: a temporary one is free

; Text in these strings is Shift-JIS: a byte from $81 to $9F or from $E0 to $FC is
; the first of a character of two, whatever the second one is; any other byte is a
; character by itself. A first byte at the end of a string has no second one.
;
; The statements store their result before they look for the ")". An error in the
; text behind it leaves the variable with its new value.

;--------------------------------
; The statements with a string as their result. Each hands the string it reads to
; kj_build, with a routine that makes the result from it.

; CALL AKCNV(result$,string): one-byte characters become full-width ones
kj_akcnv:
                ld      ix,kj_wide
                jr      kj_simple
; CALL KACNV(result$,string): full-width characters become one-byte ones
kj_kacnv:
                ld      ix,kj_narrow
                jr      kj_simple
; CALL JIS(result$,string): the JIS code of the first character, in hexadecimal
kj_jis:
                ld      bc,1
                jr      kj_code
; CALL SJIS(result$,string): its Shift-JIS code
kj_sjis:
                ld      bc,0
kj_code:
                ld      ix,kj_digits
                jr      kj_simple
; CALL KNJ(result$,string): the character with the code of four hexadecimal digits
kj_knj:
                ld      ix,kj_undigits
kj_simple:
                push    ix
                push    bc
                call    kj_variable
                jp      nz,call_type
                pop     bc
                pop     ix
                push    de
                push    ix
                push    bc
                call    kj_string
                pop     bc
                pop     ix
                jr      kj_build

; CALL KEXT(result$,string,type): 0: its one-byte characters, 1: the others
kj_kext:
                call    kj_variable
                jp      nz,call_type
                push    de
                call    kj_string
                push    de
                call    kj_comma
                call    call_getbyt
                ld      a,e
                cp      2
                jp      nc,call_illegal
                ld      c,a
                ld      ix,kj_extract
                pop     de
                jr      kj_build

; CALL KMID(result$,string,first[,number]): a part of it, counted in characters
kj_kmid:
                call    kj_variable
                jp      nz,call_type
                push    de
                call    kj_string
                push    de
                call    kj_comma
                call    call_getbyt
                ld      a,e
                or      a
                jp      z,call_illegal
                ld      b,a
                ld      c,255           ; the rest
                call    call_look
                cp      ','
                jr      nz,kj_kmid_all
                inc     hl
                call    call_getbyt
                ld      c,e
kj_kmid_all:
                ld      ix,kj_middle
                pop     de

;--------------------------------
; Makes a string and stores it, up to the statement's end.
; Input    : HL - the text
;            DE - the descriptor of the string to read
;            IX - the routine that makes the result, see kj_run
;            BC - what it needs to know
;            [the variable] on the stack
; The routine runs twice: first to count the bytes, then to write them. In
; between, making room can move the strings, so the descriptor is read again.
kj_build:
                push    hl
                push    de
                push    ix
                push    bc
                ex      de,hl
                ld      de,0
                call    kj_run
                ld      a,e
                ld      ix,BAS_STRINI
                call    call_basic
                pop     bc
                pop     ix
                pop     hl
                push    hl
                ld      de,(DSCTMP + 1)
                call    kj_run
                pop     de
                call    kj_free
                pop     hl              ; the text
                pop     de              ; the variable
                push    hl
                ld      hl,DSCTMP
                ld      bc,3
                ldir
                pop     hl
kj_end:
                call    call_expect
                db      ')'
                or      a
                ret

; To the routine IX. It gets HL = the string's bytes, B = their number, the numbers
; for it in BC', and gives its result to kj_put. A, BC, HL and the other registers
; with an accent are free.
kj_run:
                push    bc
                exx
                pop     bc
                exx
                ld      b,(hl)
                inc     hl
                ld      a,(hl)
                inc     hl
                ld      h,(hl)
                ld      l,a
                jp      (ix)

; The character of kj_char to the result: A, and C with carry set.
kj_put_char:
                jr      nc,kj_put
kj_put_two:
                inc     d
                dec     d
                jr      z,kj_count_two
                ld      (de),a
                inc     de
                ld      a,c
                ld      (de),a
                inc     de
                ret
; A to the result: to DE, or it only counts in E as long as D is 0.
kj_put:
                inc     d
                dec     d
                jr      z,kj_count
                ld      (de),a
                inc     de
                ret
kj_count_two:
                inc     e
                jr      z,kj_too_long
kj_count:
                inc     e
                ret     nz
kj_too_long:
                ld      e,15            ; String too long
                jp      call_error

; KEXT: C' = the type
kj_extract:
                exx
                ld      a,c
                exx
                or      a
                jr      nz,kj_extract_two
kj_extract_one:
                inc     b
                dec     b
                ret     z
                ld      a,(hl)
                xor     $20             ; as kj_first
                sub     $A1
                cp      $3C
                ld      a,(hl)
                inc     hl
                dec     b
                jr      c,kj_extract_over
                call    kj_put
                jr      kj_extract_one
kj_extract_over:
                inc     b
                dec     b
                ret     z
                inc     hl
                dec     b
                jr      kj_extract_one
kj_extract_two:
                inc     b
                dec     b
                ret     z
                ld      a,(hl)
                xor     $20
                sub     $A1
                cp      $3C
                ld      a,(hl)
                inc     hl
                dec     b
                jr      nc,kj_extract_two
                inc     b
                dec     b
                jr      z,kj_put        ; half a character at the end
                ld      c,(hl)
                inc     hl
                dec     b
                call    kj_put_two
                jr      kj_extract_two

; KMID: B' = the first character, C' = the number of them
kj_middle:
                exx
                ld      a,b
                exx
                ld      c,a
kj_middle_skip:
                dec     c
                jr      z,kj_middle_take
                inc     b
                dec     b
                ret     z
                ld      a,(hl)
                inc     hl
                dec     b
                xor     $20
                sub     $A1
                cp      $3C
                jr      nc,kj_middle_skip
                inc     b
                dec     b
                ret     z
                inc     hl
                dec     b
                jr      kj_middle_skip
kj_middle_take:
                inc     b
                dec     b
                ret     z
                exx
                ld      a,c
                dec     c
                exx
                or      a
                ret     z
                call    kj_char
                call    kj_put_char
                jr      kj_middle_take

; JIS and SJIS: C' = 1 for JIS
kj_digits:
                inc     b
                dec     b
                jp      z,call_illegal
                call    kj_char
                jr      c,kj_digits_two
                ld      c,a
                call    kj_first
                jp      c,call_illegal
                ld      a,c
                jr      kj_hex
kj_digits_two:
                ld      b,a
                exx
                ld      a,c
                exx
                or      a
                call    nz,kj_to_jis
                ld      a,b
                call    kj_hex
                ld      a,c
kj_hex:
                push    af
                rrca
                rrca
                rrca
                rrca
                call    kj_hex_digit
                pop     af
kj_hex_digit:
                and     15
                cp      10
                sbc     a,$69
                daa
                jp      kj_put

; The Shift-JIS code BC to JIS
kj_to_jis:
                ld      a,b
                cp      $A0
                jr      c,kj_to_jis_low
                sub     $40
kj_to_jis_low:
                sub     $70
                add     a,a
                ld      b,a
                ld      a,c
                cp      $80
                jr      c,kj_to_jis_gap
                dec     a               ; there is no second byte $7F
kj_to_jis_gap:
                cp      $9E
                jr      c,kj_to_jis_odd
                sub     $7D
                ld      c,a
                ret
kj_to_jis_odd:
                dec     b
                sub     $1F
                ld      c,a
                ret

; KNJ
kj_undigits:
                ld      a,b
                cp      4
                jp      nz,call_illegal
                call    kj_byte
                ld      b,c
                call    kj_byte
                ld      a,b
                cp      $80
                jr      nc,kj_undigits_put  ; it is Shift-JIS as it is
                dec     a
                srl     a
                push    af              ; carry: an even row
                add     a,$71
                cp      $A0
                jr      c,kj_undigits_low
                add     a,$40
kj_undigits_low:
                ld      b,a
                pop     af
                ld      a,$1F
                jr      nc,kj_undigits_odd
                ld      a,$7D
kj_undigits_odd:
                add     a,c
                cp      $7F
                jr      c,kj_undigits_gap
                inc     a
kj_undigits_gap:
                ld      c,a
kj_undigits_put:
                ld      a,b
                jp      kj_put_two

; Two hexadecimal digits at HL to C
kj_byte:
                call    kj_nibble
                add     a,a
                add     a,a
                add     a,a
                add     a,a
                ld      c,a
                call    kj_nibble
                add     a,c
                ld      c,a
                ret
kj_nibble:
                ld      a,(hl)
                inc     hl
                sub     '0'
                cp      10
                ret     c
                add     a,'0'
                and     $DF             ; capitals
                sub     'A'
                cp      6
                jp      nc,call_illegal
                add     a,10
                ret

; AKCNV
kj_wide:
                inc     b
                dec     b
                ret     z
                call    kj_char
                jr      c,kj_wide_two
                cp      $20
                jr      c,kj_wide_one
                cp      $7F
                jr      nc,kj_wide_high
                push    hl
                ld      h,high kj_ascii_page
                add     a,a
                ld      l,a
                ld      c,(hl)
                inc     l
                ld      a,(hl)
                pop     hl
kj_wide_two:
                call    kj_put_two
                jr      kj_wide
kj_wide_one:
                call    kj_put
                jr      kj_wide
kj_wide_high:
                cp      $A1
                jr      c,kj_wide_one
                cp      $E0
                jr      nc,kj_wide_one
                push    hl
                push    af
                sub     $A1
                add     a,a
                ld      h,high kj_kana_page
                ld      l,a
                ld      c,(hl)
                inc     l
                ld      h,(hl)
                pop     af
                ex      (sp),hl         ; [the first byte in the high half]
                call    kj_wide_mark
                pop     af
                jr      kj_wide_two
; A = a half-width katakana, C = its full-width one. A mark that follows it at HL
; and can go with it is taken in.
kj_wide_mark:
                inc     b
                dec     b
                ret     z
                push    de
                ld      e,a             ; the katakana
                ld      a,(hl)
                sub     $DE
                cp      2
                jr      nc,kj_wide_unmarked
                ld      d,a             ; 0 or 1, the mark
                ld      a,e
                sub     $CA
                cp      5               ; from HA to HO: both marks
                jr      c,kj_wide_marked
                dec     d
                jr      z,kj_wide_unmarked
                inc     d
                ld      a,e
                cp      $B3             ; VU, from U
                jr      z,kj_wide_vu
                cp      $DD             ; and the references make it from N as well
                jr      z,kj_wide_vu
                sub     $B6
                cp      15              ; from KA to TO
                jr      nc,kj_wide_unmarked
kj_wide_marked:
                ld      a,c
                inc     a
                add     a,d
                ld      c,a
                jr      kj_wide_taken
kj_wide_vu:
                ld      c,$94
kj_wide_taken:
                inc     hl
                dec     b
kj_wide_unmarked:
                pop     de
                ret

; KACNV
kj_narrow:
                inc     b
                dec     b
                ret     z
                call    kj_char
                jr      nc,kj_narrow_put
                push    hl
                ld      l,a
                ld      a,c
                cp      $7F             ; not a second byte: taken for the next one
                jr      nz,kj_narrow_valid
                inc     c
kj_narrow_valid:
                ld      a,l
                sub     $81
                jr      z,kj_narrow_sign
                dec     a
                jr      z,kj_narrow_letter
                dec     a
                jr      nz,kj_narrow_same
                ld      a,c             ; $83: katakana
                sub     $40
                cp      $40
                jr      c,kj_narrow_kana
                dec     a
                jr      kj_narrow_kana
kj_narrow_letter:                       ; $82: digits, letters and hiragana
                ld      a,c
                sub     $9F
                jr      nc,kj_narrow_kana
                add     a,$9F - $20
                bit     7,c
                jr      nz,kj_narrow_one
                inc     a
                jr      kj_narrow_one
kj_narrow_kana:
                cp      86
                jr      nc,kj_narrow_same
                ld      h,high kj_kana_codes
                ld      l,a
                ld      a,(hl)
                set     7,l
                ld      c,(hl)
                pop     hl
                inc     c
                dec     c
                jr      nz,kj_narrow_put    ; carry is set
                call    kj_put
                jr      kj_narrow
kj_narrow_sign:
                ld      a,c
                sub     $40
                cp      $58
                jr      nc,kj_narrow_same
                add     a,low kj_sign_codes
                ld      h,high kj_sign_codes
                ld      l,a
                ld      a,(hl)
                or      a
                jr      nz,kj_narrow_done   ; carry is clear
                ld      a,$81
                scf
                jr      kj_narrow_done
kj_narrow_same:
                pop     hl
                dec     hl
                dec     hl
                ld      a,(hl)          ; the first byte again
                inc     hl
                inc     hl
                scf
                jr      kj_narrow_put
kj_narrow_one:
                or      a
kj_narrow_done:
                pop     hl
kj_narrow_put:
                call    kj_put_char
                jr      kj_narrow

;--------------------------------
; The statements with a number as their result.

; CALL KLEN(result,string[,type]): the number of characters. 0: all of them, 1: of
; one byte, 2: of two
kj_klen:
                call    kj_variable
                jp      z,call_type
                push    de
                push    af
                call    kj_string
                push    de
                ld      e,0
                call    call_look
                cp      ','
                jr      nz,kj_klen_all
                inc     hl
                call    call_getbyt
                ld      a,e
                cp      3
                jp      nc,call_illegal
kj_klen_all:
                ld      c,e
                pop     de
                push    hl
                push    de
                ex      de,hl
                ld      e,0
                ld      d,c
                call    kj_source
kj_klen_lp:
                inc     b
                dec     b
                jr      z,kj_klen_done
                call    kj_char
                ld      a,1
                adc     a,0             ; the character's type
                inc     d
                dec     d
                jr      z,kj_klen_count
                cp      d
                jr      nz,kj_klen_lp
kj_klen_count:
                inc     e
                jr      kj_klen_lp
kj_klen_done:
                ld      a,e
                pop     de
                jr      kj_number

; CALL KTYPE(result,string,number): the type of that character: 0: one byte, 1: two
kj_ktype:
                call    kj_variable
                jp      z,call_type
                push    de
                push    af
                call    kj_string
                push    de
                call    kj_comma
                call    call_getbyt
                ld      a,e
                or      a
                jp      z,call_illegal
                pop     de
                push    hl
                push    de
                ex      de,hl
                ld      e,a
                call    kj_source
kj_ktype_lp:
                inc     b
                dec     b
                jp      z,call_illegal  ; there is no such character
                call    kj_char
                dec     e
                jr      nz,kj_ktype_lp
                call    kj_first
                ld      a,0
                adc     a,a
                pop     de

; The result A to the variable, up to the statement's end. DE = a string that is
; done with; [the variable] [its type] [the text] on the stack.
kj_number:
                push    af
                call    kj_free
                pop     bc              ; B = the result
                pop     hl
                pop     af
                pop     de
                push    hl
                ld      l,b
                ld      h,0
                ex      de,hl
                cp      2
                jr      z,kj_number_int
                push    hl
                sub     3
                ld      c,a             ; the bytes behind the first four digits
                ld      de,0
                ld      a,b
                ld      b,8
kj_number_bcd:
                add     a,a
                push    af
                ld      a,e
                adc     a,a
                daa
                ld      e,a
                ld      a,d
                adc     a,a
                daa
                ld      d,a
                pop     af
                djnz    kj_number_bcd
                ex      de,hl           ; HL = four digits
                ld      a,h
                or      l
                jr      z,kj_number_put ; 0 has a 0 for its exponent
                ld      a,$44
kj_number_shift:
                ld      b,a
                ld      a,h
                cp      $10
                ld      a,b
                jr      nc,kj_number_put
                add     hl,hl
                add     hl,hl
                add     hl,hl
                add     hl,hl
                dec     a
                jr      kj_number_shift
kj_number_put:
                ex      de,hl
                pop     hl
                ld      (hl),a
                inc     hl
                ld      (hl),d
                inc     hl
                ld      (hl),e
                ld      b,c
                xor     a
kj_number_zero:
                inc     hl
                ld      (hl),a
                djnz    kj_number_zero
                jr      kj_number_end
kj_number_int:
                ld      (hl),e
                inc     hl
                ld      (hl),d
kj_number_end:
                pop     hl
                jp      kj_end

; CALL KINSTR(result,[first,]string,part): the character where that part starts, 0
; if there is none
kj_kinstr:
                call    kj_variable
                jp      z,call_type
                push    de
                push    af
                ld      ix,BAS_FRMEVL
                call    call_basic
                ld      a,(B_VALTYP)
                cp      3
                ld      e,1
                jr      z,kj_kinstr_first
                push    hl
                ld      ix,BAS_CONINT
                call    call_basic
                pop     hl
                ld      a,e
                or      a
                jp      z,call_illegal
                push    de
                call    kj_comma
                call    kj_string
                jr      kj_kinstr_part
kj_kinstr_first:
                push    de
                ld      de,(B_DAC + 2)
kj_kinstr_part:
                push    de              ; [the character to start at] [the string]
                call    kj_comma
                call    kj_string
                push    de
                call    kj_free_keep    ; the part keeps its bytes until the next string
                pop     ix
                pop     de
                pop     bc
                push    hl
                push    de
                ex      de,hl
                ld      d,c
                ld      e,1
                call    kj_source
kj_kinstr_skip:
                ld      a,e
                cp      d
                jr      z,kj_kinstr_there
                inc     b
                dec     b
                ld      a,b
                jr      z,kj_kinstr_done
                call    kj_char
                inc     e
                jr      kj_kinstr_skip
kj_kinstr_there:
                ld      a,(ix + 0)
                or      a
                jr      z,kj_kinstr_empty
                push    hl
                ld      l,(ix + 1)
                ld      h,(ix + 2)
                ld      d,(hl)          ; the part's first byte
                pop     hl
kj_kinstr_lp:
                inc     b
                dec     b
                ld      a,b
                jr      z,kj_kinstr_done
                ld      a,(hl)
                cp      d
                call    z,kj_match
                ld      a,e
                jr      z,kj_kinstr_done
                call    kj_char
                inc     e
                jr      kj_kinstr_lp
kj_kinstr_empty:                        ; it is wherever there is a character
                inc     b
                dec     b
                ld      a,b
                jr      z,kj_kinstr_done
                ld      a,e
kj_kinstr_done:
                pop     de
                jp      kj_number

; Z: the B bytes at HL start with the string whose descriptor is IX. A and C are lost.
kj_match:
                ld      c,(ix + 0)
                ld      a,b
                cp      c
                jr      c,kj_match_no
                push    hl
                push    de
                ld      e,(ix + 1)
                ld      d,(ix + 2)
                inc     c
kj_match_lp:
                dec     c
                jr      z,kj_match_end
                ld      a,(de)
                cp      (hl)
                inc     de
                inc     hl
                jr      z,kj_match_lp
kj_match_end:
                pop     de
                pop     hl
                ret
kj_match_no:
                or      1
                ret

;--------------------------------
; "(variable," at HL. Out: DE = the variable, A = its type, Z: a string; HL behind
; the comma.
kj_variable:
                call    call_expect
                db      '('
                ld      ix,BAS_PTRGET
                call    call_basic
                call    kj_comma
                ld      a,(B_VALTYP)
                cp      3
                ret
kj_comma:
                call    call_expect
                db      ','
                ret

; The string expression at HL. Out: DE = its descriptor. If it is a temporary string
; it stays one, so that it is still there when other strings are made.
kj_string:
                ld      ix,BAS_FRMEVL
                call    call_basic
                ld      a,(B_VALTYP)
                cp      3
                jp      nz,call_type
                ld      de,(B_DAC + 2)
                ret

; The string with the descriptor DE is done with. HL is kept by kj_free_keep.
kj_free_keep:
                push    hl
                call    kj_free
                pop     hl
                ret
kj_free:
                ld      (B_DAC + 2),de
                ld      a,3
                ld      (B_VALTYP),a
                ld      ix,BAS_FRESTR
                jp      call_basic

; HL = a descriptor. Out: HL = the string's bytes, B = their number.
kj_source:
                ld      b,(hl)
                inc     hl
                ld      a,(hl)
                inc     hl
                ld      h,(hl)
                ld      l,a
                ret

; The next character of the B bytes at HL, B not 0. Out: A = its first byte; carry
; set: C = its second one. HL and B behind it.
kj_char:
                ld      a,(hl)
                xor     $20             ; as kj_first
                sub     $A1
                cp      $3C
                ld      a,(hl)
                inc     hl
                dec     b
                ret     nc
                inc     b
                dec     b
                jr      z,kj_char_alone
                ld      c,(hl)
                inc     hl
                dec     b
                ret                     ; carry is still set
kj_char_alone:
                or      a
                ret

; Carry set: A is the first byte of two, $81 to $9F or $E0 to $FC. The xor puts the
; two ranges side by side. A is lost.
kj_first:
                xor     $20
                sub     $A1
                cp      $3C
                ret

;--------------------------------
; The tables for AKCNV and KACNV, each in a page where a byte of the address is the
; character or its number.

; The full-width characters, the first byte in the high half, of the ones from " " to "~"
                ds      -$ & $FF,$FF
kj_ascii_page:
                ds      2 * $20,$FF
                dw      $8140,$8149,$8168,$8194,$8190,$8193,$8195,$8166
                dw      $8169,$816A,$8196,$817B,$8143,$817C,$8144,$815E
                dw      $824F,$8250,$8251,$8252,$8253,$8254,$8255,$8256
                dw      $8257,$8258,$8146,$8147,$8183,$8181,$8184,$8148
                dw      $8197,$8260,$8261,$8262,$8263,$8264,$8265,$8266
                dw      $8267,$8268,$8269,$826A,$826B,$826C,$826D,$826E
                dw      $826F,$8270,$8271,$8272,$8273,$8274,$8275,$8276
                dw      $8277,$8278,$8279,$816D,$818F,$816E,$814F,$8151
                dw      $8165,$8281,$8282,$8283,$8284,$8285,$8286,$8287
                dw      $8288,$8289,$828A,$828B,$828C,$828D,$828E,$828F
                dw      $8290,$8291,$8292,$8293,$8294,$8295,$8296,$8297
                dw      $8298,$8299,$829A,$816F,$8162,$8170,$8160

; and of the half-width katakana from $A1 to $DF.
                ds      -$ & $FF,$FF
kj_kana_page:
                dw      $8142,$8175,$8176,$8141,$8145,$8392,$8340,$8342
                dw      $8344,$8346,$8348,$8383,$8385,$8387,$8362,$815B
                dw      $8341,$8343,$8345,$8347,$8349,$834A,$834C,$834E
                dw      $8350,$8352,$8354,$8356,$8358,$835A,$835C,$835E
                dw      $8360,$8363,$8365,$8367,$8369,$836A,$836B,$836C
                dw      $836D,$836E,$8371,$8374,$8377,$837A,$837D,$837E
                dw      $8380,$8381,$8382,$8384,$8386,$8388,$8389,$838A
                dw      $838B,$838C,$838D,$838F,$8393,$814A,$814B

; The one-byte character of the full-width ones from $8140 to $8197, or 0.
kj_sign_codes:
                db      $20,$A4,$A1,$2C,$2E,$A5,$3A,$3B,$3F,$21,$DE,$DF
                db      $00,$00,$00,$5E,$00,$5F,$00,$00,$00,$00,$00,$00
                db      $00,$00,$00,$B0,$2D,$00,$2F,$00,$7E,$00,$7C,$00
                db      $00,$60,$27,$00,$22,$28,$29,$00,$00,$5B,$5D,$7B
                db      $7D,$00,$00,$00,$00,$A2,$A3,$00,$00,$00,$00,$2B
                db      $2D,$00,$00,$00,$00,$3D,$00,$3C,$3E,$00,$00,$00
                db      $00,$00,$00,$00,$00,$00,$00,$5C,$24,$00,$00,$25
                db      $23,$26,$2A,$40

; The half-width katakana of the full-width ones from $8340 to $8396, without $837F,
; and $80 bytes behind each the mark that goes with it, or 0.
                ds      -$ & $FF,$FF
kj_kana_codes:
                db      $A7,$B1,$A8,$B2,$A9,$B3,$AA,$B4,$AB,$B5,$B6,$B6
                db      $B7,$B7,$B8,$B8,$B9,$B9,$BA,$BA,$BB,$BB,$BC,$BC
                db      $BD,$BD,$BE,$BE,$BF,$BF,$C0,$C0,$C1,$C1,$AF,$C2
                db      $C2,$C3,$C3,$C4,$C4,$C5,$C6,$C7,$C8,$C9,$CA,$CA
                db      $CA,$CB,$CB,$CB,$CC,$CC,$CC,$CD,$CD,$CD,$CE,$CE
                db      $CE,$CF,$D0,$D1,$D2,$D3,$AC,$D4,$AD,$D5,$AE,$D6
                db      $D7,$D8,$D9,$DA,$DB,$DC,$DC,$B2,$B4,$A6,$DD,$CD
                db      $B6,$B9
                ds      kj_kana_codes + $80 - $,$FF
                db      $00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$DE
                db      $00,$DE,$00,$DE,$00,$DE,$00,$DE,$00,$DE,$00,$DE
                db      $00,$DE,$00,$DE,$00,$DE,$00,$DE,$00,$DE,$00,$00
                db      $DE,$00,$DE,$00,$DE,$00,$00,$00,$00,$00,$00,$DE
                db      $DF,$00,$DE,$DF,$00,$DE,$DF,$00,$DE,$DF,$00,$DE
                db      $DF,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00
                db      $00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$DE
                db      $00,$00

                include "kanji_screen.asm"

                ds      $C000 - $,$FF
