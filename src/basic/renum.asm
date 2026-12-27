; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; renum.asm -- RENUM [<new>][,[<old>][,<step>]].
;
; CLEAN-ROOM: original code. That the numbers behind GOTO and such become the addresses of their lines, then the lines get their new numbers
; and then the addresses become numbers again was observed from outside, by the writes to the program (evidence/linestore_probe.out); the
; errors are docs/editverb-msx1-characterization.md's. No disassembly.

ex_renum:
                ld      de,10
                call    prg_num
                push    de                  ; [new]
                ld      de,0
                call    prg_next
                push    de                  ; [old]
                ld      de,10
                call    prg_next
                call    prg_step
                pop     bc
                push    de                  ; [step]
                call    find_line_bc        ; the first line that gets a number
                pop     de
                pop     bc
                push    bc
                push    de
                push    hl
                call    find_line_bc        ; the new number may not come in front of it
                pop     de
                rst     $20
                jr      c,prg_illegal2
                ex      de,hl
                pop     de
                pop     bc
                xor     a
                call    rnm_lines           ; are they all possible?
                ld      a,LINENO_TOKEN
                call    prg_refs            ; a line that is not there is reported, and its number stays
                ld      a,h                 ; (not 0)
                call    rnm_lines
                call    ltn_all
                jp      repl
prg_illegal2:
                jp      err_illegal

; rnm_lines: the lines from HL on get the numbers BC, BC+DE, ...; with A = 0 they are only tried: one past 65529 is ERR 5. Keeps BC, DE, HL.
rnm_lines:
                push    hl
                push    bc
rnl_line:
                push    af                  ; [A]
                ld      a,(hl)
                inc     hl
                or      (hl)
                jr      z,rnl_done
                ld      a,c
                sub     low (LINENO_CEIL+1)
                ld      a,b
                sbc     a,high (LINENO_CEIL+1)
                jr      nc,prg_illegal2
                pop     af
                push    af
                push    de                  ; [step]
                ld      d,(hl)
                dec     hl
                ld      e,(hl)
                or      a
                jr      z,rnl_next
                inc     hl
                inc     hl
                ld      (hl),c
                inc     hl
                ld      (hl),b
rnl_next:
                ex      de,hl               ; the next line
                pop     de
                push    hl
                ld      h,b
                ld      l,c
                add     hl,de
                jr      nc,rnl_fits
                ld      hl,$FFFF
rnl_fits:
                ld      b,h
                ld      c,l
                pop     hl
                pop     af
                jr      rnl_line
rnl_done:
                pop     af
                pop     bc
                pop     hl
                ret
