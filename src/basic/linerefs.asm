; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; linerefs.asm -- the line numbers behind GOTO and such in the whole program, from number to address and back.
;
; CLEAN-ROOM: original code; the two forms are those observed in the program text (evidence/lineptr2_probe.out). No disassembly.

; --- lines_to_numbers: every line address in the program back to its line's number, if there is any (PTRFLG): before lines move or are written
; to a file. Keeps BC, DE, HL.
lines_to_numbers:
                ld      a,(PTRFLG)
                or      a
                ret     z
ltn_all:
                xor     a
                ld      (PTRFLG),a
                ld      a,LINEADDR_TOKEN
; prg_refs: A = LINEADDR_TOKEN: the addresses become numbers. A = LINENO_TOKEN: the numbers become addresses, the place before the line as
; GOTO leaves it; for a line that is not there `Undefined line N in M` is printed. Keeps BC, DE, HL.
prg_refs:
                push    hl
                push    de
                push    bc
                ld      c,a
                ld      hl,(TXTTAB)
                call    prf_line
                pop     bc
                pop     de
                pop     hl
                ret
prf_line:
                ld      a,(hl)
                inc     hl
                or      (hl)
                ret     z
                call    ev_f_word           ; DE = the line it is in
                ld      b,c                 ; B: the last word but GOTO; here just not ERROR
prf_text:
                ld      a,(hl)
                inc     hl
                cp      ' '
                jr      z,prf_text
                or      a
                jr      z,prf_line
                dec     hl
                bit     0,c                 ; only for RENUM: LINENO_TOKEN is even, LINEADDR_TOKEN odd
                jr      nz,prf_item
                call    H_SCNE              ; an extension that drops its return word ends the walk; with another A it is no line number
                ld      c,LINENO_TOKEN
prf_item:
                cp      c
                ld      a,(hl)
                inc     hl
                jr      nz,prf_over
                cp      c
                jr      z,prf_ref
prf_over:
                cp      GOTO_TOKEN
                jr      z,prf_low
                ld      b,a
prf_low:
                call    tsk_byte           ; past the bytes of a number
                jr      prf_text
prf_ref:
                push    bc
                ld      a,b
                sub     ERROR_TOKEN
                or      (hl)
                inc     hl
                or      (hl)
                jr      z,prf_next          ; ERROR GOTO 0 is no line
                ld      a,c
                ld      b,(hl)
                dec     hl
                ld      c,(hl)
                inc     hl
                push    hl                  ; [its high byte]
                push    de
                rrca                        ; LINEADDR_TOKEN is the odd one
                jr      c,prf_number
                call    find_line_bc
                jr      c,prf_address
                push    bc
                ld      hl,rn_undefined
                call    print_string
                pop     de
                call    list_num
                pop     hl
                push    hl
                call    print_in_hl
                pop     de
                pop     hl
                jr      prf_next
prf_address:
                dec     hl
                ld      b,h
                ld      c,l
                ld      a,LINEADDR_TOKEN
                jr      prf_put
prf_number:
                ld      h,b
                ld      l,c
                inc     hl
                inc     hl
                inc     hl
                ld      c,(hl)
                inc     hl
                ld      b,(hl)
                ld      a,LINENO_TOKEN
prf_put:
                pop     de
                pop     hl
                push    hl
                ld      (hl),b
                dec     hl
                ld      (hl),c
                dec     hl
                ld      (hl),a
                pop     hl
prf_next:
                inc     hl
                pop     bc
                jr      prf_text
