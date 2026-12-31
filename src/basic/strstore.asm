; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
;
; strstore.asm -- a string's bytes copied, its temporary dropped, a variable given it.
;
; CLEAN-ROOM: own code, on the published cells (see basic/strmake.asm).

; --- str_store: HL = a string, DE = a variable's descriptor: the variable gets it. The bytes of a
; temporary in the string space change owner and are charged once, as on the VG-8020; any other string
; is copied, also a constant of the typed line, whose bytes are in a buffer of the work area. CF: not copied. Clobbers everything.
str_store:
                push    de
                call    str_is_temp
                jr      nc,sst_copy
                inc     hl
                inc     hl
                ld      a,(hl)
                dec     hl
                dec     hl
                cp      high TOKBUF
                jr      nc,sst_copy
                ld      a,(hl)
                ld      (hl),0              ; the temporary keeps nothing
                inc     hl
                ld      e,(hl)
                inc     hl
                ld      d,(hl)
                pop     hl
sst_put:                                    ; the string A, DE into HL; HL behind it
                ld      (hl),a
                inc     hl
                ld      (hl),e
                inc     hl
                ld      (hl),d
                inc     hl
                ret
sst_copy:
                ld      a,(hl)
                push    hl
                call    str_room
                pop     hl
                push    af
                push    de
                call    str_copy
                pop     de
                pop     af
                or      a
                pop     hl
                jr      sst_put
