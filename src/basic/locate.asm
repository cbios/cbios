; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; locate.asm -- LOCATE, included in front of the fixed address $6627 (basic/input.asm).
; Measured surface: docs/spec-basic-missing-class.md, docs/missing-vg8020-characterization.md.
; CLEAN-ROOM: our own code; the behaviour is measured on the reference machines from the outside.
; Basis: basic/PROVENANCE.md.

; --- ex_locate: LOCATE [col][,[row][,cursor]] -------------------------------
; Shaped like ex_color's three optional comma-separated arguments, with four
; measured differences (spec §3.2, characterization §3.2/§3.3):
;
;   * an omitted argument keeps the current value, so nothing is written for it;
;     LOCATE does not move that axis. `LOCATE 0` is a value, not an omission.
;   * a bare `LOCATE` is `Missing operand` (ERR 24), not a no-op and not a Syntax
;     error. So are `LOCATE ,`, `LOCATE ,,` and `LOCATE 5,3,`.
;   * each argument goes through eval + eval_byte_arg, the measured two-stage
;     domain rule: `Overflow` beyond int16, `Illegal function call` outside 0..255
;     within it.
;   * all three arguments are parsed and domain-checked, THEN applied, and only
;     then is a fourth rejected. Measured on the reference:
;
;       LOCATE 1,1,1,1   moves the cursor to (1,1), prints `Syntax error` there
;       CLS:LOCATE -1,0  message at row 0  (cursor never moved)
;       CLS:LOCATE 5,-1  message at row 0  (col 5 not applied)
;       CLS:LOCATE 0,-1  message at row 0  (col 0 not applied)
;
;     Applying as each argument is parsed would leave the cursor moved when a
;     later argument is rejected. Batching also makes an omitted axis free (see the
;     seeding below).
;
; The third argument is domain-checked over 0..255 (not restricted to 0/1) and
; stores a normalised value in CSRSW, as the references do (measured against a
; POKEd sentinel):  LOCATE ,,0 -> CSRSW 0   ,,1 -> 1   ,,2 -> 1
; Evidence: evidence/csrsw_probe.py.
ex_locate:
                ld      de,(CSRY)           ; E = the row, D = the column, from 1
                dec     d
                dec     e
                push    de                  ; [the place, from 0]
                call    loc_next
                jr      c,loc_row           ; `LOCATE ,row`
                pop     de
                ld      d,a
                push    de
                call    skip_comma
                jr      nz,loc_end
loc_row:
                call    loc_next
                jr      c,loc_cur           ; `LOCATE col,,cursor`
                pop     de
                ld      e,a
                push    de
                call    skip_comma
                jr      nz,loc_end
loc_cur:
                call    loc_next            ; the cursor argument
                jp      c,err_syntax        ; `LOCATE 1,1,,1`: nothing is applied
                cp      1
                ld      a,'y'               ; ESC y 5: the cursor on
                sbc     a,0                 ; ESC x 5: off, for a 0
                push    af
                ld      a,27
                rst     $18
                pop     af
                rst     $18
                ld      a,'5'
                rst     $18
                jr      loc_apply
loc_end:                                    ; `LOCATE 5,3X` moves nothing, but text after the
                call    stmt_must_end       ; third argument is met after the move, as on the VG-8020
loc_apply:
                ld      a,27                ; as on the references it is printed, so H.OUTD sees it: ESC Y, the row, the column
                rst     $18
                ld      a,'Y'
                rst     $18
                pop     de                  ; D = the column, E = the row; past an edge is on the edge
                ld      a,e
                add     a,' '
                rst     $18
                ld      a,d
                add     a,' '
                rst     $18
                ret
