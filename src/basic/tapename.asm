; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; tapename.asm -- a tape's name and its speed.
; CLEAN-ROOM: own code; the sources are named in basic/tape.asm.

; cas_name -- CLOAD's and CSAVE's name, a string expression at HL, as typed: six characters in FILNAM. An empty one: Illegal function
; call. Out: HL = the text behind it.
cas_name:
                call    str_arg
                or      a
                jp      z,err_illegal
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

; cas_sel -- A = 0 (1200) / 1 (2400) -> the five bytes of that speed into the active set at $F406, as both references do for SCREEN ,,,n
; and CSAVE ,n. The tables are seeded at boot. HL kept; A, F, BC, DE clobbered.
; Evidence: evidence/cstables.out.
cas_sel:
                push    hl
                ld      hl,CS240_LOW
                or      a
                jr      nz,css_cp
                ld      hl,CS120_LOW
css_cp:
                ld      de,ACT_LOW
                ld      bc,5
                ldir
                pop     hl
                ret
