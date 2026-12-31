; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; tapename.asm -- a tape's name and its speed.
; CLEAN-ROOM: own code; the sources are named in basic/tape.asm.

; cas_name -- CLOAD's and CSAVE's name, a string expression at HL, as typed: six characters in FILNAM. An empty one: Illegal function
; call. Out: HL = the text behind it.
cas_name:
                call    str_arg
                call    err_ill_0
                ld      c,a
cnm_fill:                                   ; C = the length, HL = the characters
                ld      de,FILNAM
                ld      b,6
cnm_char:
                ld      a,c
                or      a
                ld      a,' '
                jr      z,cnm_put
                dec     c
                ld      a,(hl)
                inc     hl
cnm_put:
                ld      (de),a
                inc     de
                djnz    cnm_char
                ld      hl,(TEMP2)
                ret

