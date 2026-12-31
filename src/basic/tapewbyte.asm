; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; tapewbyte.asm -- a character to a text file on tape.
; CLEAN-ROOM: own code; the sources are named in basic/tape.asm.

; cas_wbyte -- the byte in A to the tape's file whose block PTRFIL names; a full buffer goes out as a block. Out: Z = it did.
; cas_ascii_finish -- the end of such a file: Ctrl-Z up to the block's end.
cas_ascii_finish:
                ld      a,$1A
                call    cas_wbyte
                jr      nz,cas_ascii_finish
                ret
cas_wbyte:
                ld      c,a
cas_wbyte_c:                                ; the byte is in C
                ld      hl,(PTRFIL)
                ld      de,6
                add     hl,de
                ld      e,(hl)
                inc     (hl)                ; Z = full; nothing below touches it
                inc     hl
                inc     hl
                inc     hl                  ; the buffer
                push    hl
                add     hl,de
                ld      (hl),c
                ex      de,hl               ; DE = this place, the last when full
                pop     hl
                ret     nz
                xor     a                   ; the short tone
                call    tap_write
                call    tap_outto
                call    TAPOOF
                xor     a                   ; Z
                ret
