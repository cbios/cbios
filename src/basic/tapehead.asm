; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; tapehead.asm -- what goes to the tape: a file's header and runs of bytes, through tap_write and tap_out (basic/field.asm).
; CLEAN-ROOM: own code; the sources are named in basic/tape.asm.

; cas_head -- a file's header: A = its type, its name in FILNAM. The motor is off behind it.
cas_head:
                ld      c,a
                call    tap_write           ; not 0: the long tone
                ld      b,10
chd_type:
                ld      a,c
                call    tap_out
                djnz    chd_type
                ld      hl,FILNAM
                ld      de,FILNAM+5
                call    tap_outto
                jp      TAPOOF

tap_outto:                                  ; the bytes from HL to DE, with the last
                ld      a,(hl)
                call    tap_out
                rst     $20
                inc     hl
                jr      nz,tap_outto
                ret
