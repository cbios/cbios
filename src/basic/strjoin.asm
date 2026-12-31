; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
;
; strjoin.asm -- a new string made of others: a copy, a piece, two joined.
;
; CLEAN-ROOM: own code, on the published cells (see basic/strmake.asm).

; --- str_own: (STRPTR) -> HL = STRPTR = a temporary with its value: itself if it is
; one already, else a new one with a copy. Clobbers everything.
; --- str_own_ref: the same, but a text in the program itself is not copied.
; --- str_piece: HL = a string, D = where the piece starts (0 = the first character), E =
; its length, both inside the string -> HL = STRPTR = a new temporary.
; --- str_join: DE and HL = the left and the right string -> HL = STRPTR = both.
str_own_ref:
                ld      hl,(STRPTR)
                call    str_is_temp
                ret     c
                push    hl
                call    desc_in_text        ; DE = its bytes
                pop     hl
                ld      a,(hl)
                jp      z,str_push
str_own:
                ld      hl,(STRPTR)
                call    str_is_temp
                ret     c
                ld      a,(hl)
                or      a
                jp      z,str_push          ; an empty one, as a variable that is not set: nothing to copy, and no H.FRET
                ld      e,a
                ld      d,0
str_piece:
                push    hl
                push    de
                ld      a,e
                call    str_room
                pop     bc                  ; B = the start
                pop     hl
                push    af                  ; [length]
                push    de                  ; [length][bytes]
                push    hl                  ; [length][bytes][source]
                or      a
                jr      z,sjn_last
                ld      c,a
                inc     hl
                ld      a,(hl)
                inc     hl
                ld      h,(hl)
                ld      l,b
                ld      b,0
                add     a,l
                ld      l,a
                jr      nc,spc_copy
                inc     h
spc_copy:
                ldir
                jr      sjn_last
str_join:
                ld      a,(de)
                add     a,(hl)
                jr      c,sjn_long          ; the length comes first: it costs no room
                push    hl
                push    de
                call    str_room
                pop     hl
                pop     bc
                push    af                  ; [length]
                push    de                  ; [length][bytes]
                push    hl                  ; [length][bytes][left]
                push    bc                  ; [length][bytes][left][right]
                call    str_copy
                pop     hl
                push    hl
                call    str_copy
                pop     hl
                call    str_drop
sjn_last:
                pop     hl
                call    str_drop
                pop     de
                pop     af
                jp      str_push
sjn_long:
                ld      a,ERRNO_STRLONG
                jp      raise_now
