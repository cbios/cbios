; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; onerror.asm -- ON ERROR GOTO, included in front of the fixed address $4EF8 (basic/expr.asm).
; CLEAN-ROOM: our own code; the behaviour is measured on the reference machines from the outside.
; Basis: basic/PROVENANCE.md.

; --- ex_on_error: ON ERROR GOTO <line> / GOTO 0 ---
; (docs/spec-basic-error-handling-s2b-packet.md §5.3.) HL enters on the ERROR token
; (ex_on has already peeked ON_TOKEN,ERROR_TOKEN).
; `GOTO 0` disables the handler (ONELIN:=0) and also clears an in-progress handler
; state (ON ERROR GOTO 0 re-enables normal aborts even from inside a handler). An
; undefined <line> aborts with "Undefined line number" at definition time. Success
; falls through to exec_stmt: ON ERROR GOTO is an ordinary non-branching statement,
; so `ON ERROR GOTO 100:PRINT"x"` still runs the rest of the line.
; Clobbers A, BC, DE, HL.
ex_on_error:
                rst     $10                 ; past ERROR_TOKEN
                rst     $08                 ; syntax: ON ERROR *GOTO* <line>
                db      GOTO_TOKEN
                ; The operand stage has three outcomes, measured on both references
                ; (docs/spec-basic-onerrgo.md):
                ;   * no operand (end of line, or `:`) is exactly `ON ERROR GOTO 0`: it disarms,
                ;     re-raises inside an active handler, and the rest of the line still runs. It
                ;     routes to oe_disable.
                ;   * an operand that is not a line number is not read: it disarms the same way, and
                ;     then the operand is where a statement should end, so outside a handler the
                ;     statement is a Syntax error, untrapped.
                ;   * a line number takes the usual path, undefined-line included (ERR 8, trapped).
                jr      z,oe_disable        ; `ON ERROR GOTO` <eol> or `:` == GOTO 0
                                            ; (rst $10's own Z: a 0 or a ':')
                call    is_lref
                jr      nz,oe_disable       ; present, not a line number
                call    lref_bc             ; $0E,lo,hi (is_lref said so): BC = the line,
                                            ; HL past the operand
                ld      a,b
                or      c
                jr      z,oe_disable        ; GOTO 0 -> disable
                push    hl                  ; [cursor] guard across find_line_bc (which
                                            ; clobbers HL, returning the match in it)
                call    goto_find
                ld      (ONELIN),hl         ; ONELIN := the handler line's LINK address
                                            ; (as go_line takes it)
                pop     hl
                ret
                                            ; not redirect flow -- continue the same line)
oe_disable:
                ld      de,0                ; (DE, not HL -- HL still holds the cursor
                ld      (ONELIN),de         ; to continue the line with)
                ; Inside an active handler this re-raises (docs/spec-basic-onerr0.md, both references;
                ; docs/onerr0-msx1-characterization.md): `ON ERROR
                ; GOTO 0` executed while ONEFLG is set puts the erroring statement's context back
                ; and re-raises the error that entered the handler, untrapped (ONELIN is 0 by the
                ; two instructions above, so raise_again can only abort). The test is on `GOTO 0`,
                ; not on `ON ERROR`: `ON ERROR GOTO <n>` inside a handler re-arms and runs on.
                ld      a,(ONEFLG)
                or      a
                ret     z                   ; ONEFLG is 0 here, so no store is needed
                ; res_ctx (basic/interp.asm) is RESUME's leave-the-handler restore: ONEFLG:=0,
                ; CURLIN := the erroring statement's line, HL := its place in the text. The re-raise wants
                ; that context and then an abort instead of a resume, so CONT goes on at the erroring statement
                ; (and re-raises), whatever the handler recorded since, and raise_again raises ERRFLG's code without re-recording ERRLIN.
                ; Not "disarm, then RESUME": the reference does not re-execute the statement it
                ; re-raises from (`PRINT"[X]";ASC("")` prints `[X]` once; docs/spec-basic-onerr0.md §4.1).
                call    res_ctx
                ld      (SAVTXT),hl
                call    cont_record
                jp      raise_again
