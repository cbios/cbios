; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; data.asm -- the next item for READ and INPUT; in front of the fixed address $542F (basic/usr.asm).
; CLEAN-ROOM: our own code; the behaviour is measured on the reference machines from the outside.
; Basis: basic/PROVENANCE.md.

; --- data_item: the next item for READ or INPUT ---------------------------------
; in:  HL = the end of the last item, which is a comma if another one follows: DATPTR (or the zero in front of the line where the
;      search starts: RUN, RESTORE), or a place in the typed line. (FACTYP) = the target's type.
; out: DE = the item's first byte, B = its length, HL = its end. (DATLIN) = the number of its DATA line.
;      Without another item READ is Out of DATA, and INPUT asks for more (`?? `). Clobbers A, C.
;
; The rule is measured and not symmetric (docs/spec-basic-readvar.md): leading spaces are
; skipped, then the bytes up to the next comma or the end of the statement are the item, so
; `DATA PAD  ,X` reads back as 'PAD  '. A leading '"' delimits instead, for a string target
; only: `DATA "5"` into a number is refused with its quote.
data_item:
                ld      a,(hl)
                cp      ','
                jr      z,di_item
                ld      a,(FLKINP)
                or      a
                jp      z,inp_more
                ld      c,DATA_TOKEN
di_seek:
                call    tok_skip_to
                or      a
                jr      nz,di_item
                inc     hl                  ; the next line's link
                ld      a,(hl)
                inc     hl
                or      (hl)
                ld      a,4                 ; Out of DATA: the program ends here
                jp      z,raise_error
                call    ev_f_word           ; DE = its number
                ld      (DATLIN),de
                jr      di_seek
di_item:
                call    di_stop
                rst     $10                 ; past the comma or DATA, and any spaces
                ld      b,0
                cp      '"'
                jr      nz,di_plain
                ld      a,(FACTYP)
                cp      DEFTBL_STR
                jr      nz,di_plain
                inc     hl
                ld      d,h
                ld      e,l
di_quoted:
                ld      a,(hl)
                or      a
                ret     z                   ; the line's end closes it too
                inc     hl
                cp      '"'
                jr      z,di_quote_end
                inc     b
                jr      di_quoted
di_quote_end:
                dec     hl                  ; `DATA "A" ,7` is fine, `DATA "A"X` is not: rdi_str looks after it has stored it
                rst     $10
                ret
di_stop:                                    ; C = what ends an item besides a comma and a 0
                ld      a,(FLKINP)
                or      a
                jr      z,di_input
                ld      a,COLON
di_input:
                ld      c,a
                ret
di_plain:
                ld      d,h
                ld      e,l
di_lp:
                call    di_ends
                ret     z
                inc     hl
                inc     b
                jr      di_lp
di_ends:                                    ; Z: HL is at the end of an item
                ld      a,(hl)
                or      a
                ret     z
                cp      ','
                ret     z
                cp      c
                ret
