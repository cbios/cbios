; What the ROMs with CALL statements share: finding a statement by its name in the
; ROM's table call_names, reading its text, and calling BASIC.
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

; BASIC is not in page 1 while these run: its routines there are called with
; CALSLT, and those in page 0, which can raise an error in page 1, not at all.

BAS_ERROR:      equ     $406F           ; E = the error
BAS_FRMEVL:     equ     $4C64           ; the expression at HL to DAC
BAS_GETBYT:     equ     $521C           ; the byte at HL to E
BAS_FRMQNT:     equ     $542F           ; the address at HL to DE
BIOS_CALSLT:    equ     $001C
B_DEFTBL:       equ     $F6CA           ; the type of the names from A to Z
B_ARYTAB:       equ     $F6C4           ; the arrays
B_STREND:       equ     $F6C6           ; and their end
B_VALTYP:       equ     $F663           ; 2: integer, 3: string, 4, 8: the others
B_DAC:          equ     $F7F6
B_INTFLG:       equ     $FC9B
B_PROCNM:       equ     $FD89           ; the statement's name

;--------------------------------
; The ROM header's statement entry.
; Input    : HL - the text after the name
; Output   : carry set: not one of these; else HL - the text after the statement
call_statement:
                push    hl
                ld      hl,call_names
call_name:
                ld      a,(hl)
                or      a
                jr      z,call_none
                ld      de,B_PROCNM
call_char:
                ld      a,(de)
                cp      (hl)
                jr      nz,call_other
                inc     hl
                inc     de
                or      a
                jr      nz,call_char
                ld      a,(hl)
                inc     hl
                ld      h,(hl)
                ld      l,a
                ex      (sp),hl         ; to the routine, HL the text
                ret

; Checks for the character that follows the call, after blanks. Out: HL after it.
call_expect:
                call    call_look
                ex      (sp),hl
                cp      (hl)
                inc     hl
                ex      (sp),hl
                inc     hl
                ret     z
call_syntax:
                ld      e,2
                jr      call_error
call_type:
                ld      e,13
                jr      call_error
call_illegal:
                ld      e,5
call_error:
                ld      ix,BAS_ERROR
                jr      call_basic
call_other:
                ld      a,(hl)          ; to the next name
                inc     hl
                or      a
                jr      nz,call_other
                inc     hl
                inc     hl
                jr      call_name
call_none:
                pop     hl
                scf
                ret

; HL to the next character that is no blank, A = it.
call_skip:
                inc     hl
call_look:
                ld      a,(hl)
                cp      ' '
                jr      z,call_skip
                ret

; The byte at HL to E. BC is kept.
call_getbyt:
                push    bc
                ld      ix,BAS_GETBYT
                call    call_basic
                pop     bc
                ret
call_basic:
                ld      iy,(EXPTBL - 1) ; IYH = BASIC's slot
                call    BIOS_CALSLT
                ei                      ; it comes back with interrupts off
                ret

;--------------------------------
; The array whose name is at HL, A its first character. Out: HL = the bytes its
; elements take, DE = where they are, the text behind the name on the stack.
; B = the type, E and D the name's first two characters on the way.
call_array:
                pop     iy
                ld      e,a
                sub     'A'
                cp      26
                jp      nc,call_syntax
                push    hl
                ld      c,a
                ld      b,0
                ld      hl,B_DEFTBL
                add     hl,bc
                ld      b,(hl)
                pop     hl
                ld      d,0
call_array_name:
                inc     hl
                ld      a,(hl)
                call    call_alnum
                jr      c,call_array_type
                inc     d
                dec     d
                jr      nz,call_array_name
                ld      d,a
                jr      call_array_name
call_array_type:
                call    call_look
                ld      c,2
                cp      '%'
                jr      z,call_array_typed
                inc     c
                cp      '$'
                jr      z,call_array_typed
                inc     c
                cp      '!'
                jr      z,call_array_typed
                ld      c,8
                cp      '#'
                jr      nz,call_array_find
call_array_typed:
                ld      b,c
                inc     hl
call_array_find:
                ld      a,b
                cp      3
                jp      z,call_illegal   ; not of strings
                push    hl
                ld      hl,(B_ARYTAB)
call_array_lp:
                push    de
                ld      de,(B_STREND)
                or      a
                sbc     hl,de
                add     hl,de
                pop     de
                jp      nc,call_illegal  ; no such array
                ld      a,(hl)
                xor     b
                ld      c,a
                inc     hl
                ld      a,(hl)
                xor     e
                or      c
                ld      c,a
                inc     hl
                ld      a,(hl)
                xor     d
                or      c
                inc     hl
                push    de
                ld      e,(hl)
                inc     hl
                ld      d,(hl)
                inc     hl
                jr      z,call_array_found
                add     hl,de
                pop     de
                jr      call_array_lp
call_array_found:                              ; HL on the number of dimensions, DE = the bytes from there
                ld      c,(hl)
                ld      b,0
                inc     hl
                add     hl,bc
                add     hl,bc
                ex      de,hl
                scf
                sbc     hl,bc
                or      a
                sbc     hl,bc           ; HL = the elements' bytes, DE = where they are
                pop     bc
                jp      (iy)

; Carry set: A is no letter and no digit.
call_alnum:
                cp      '0'
                ret     c
                cp      '9' + 1
                ccf
                ret     nc
                cp      'A'
                ret     c
                cp      'Z' + 1
                ccf
                ret
