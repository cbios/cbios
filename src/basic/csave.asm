; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; csave.asm -- CSAVE.
; CLEAN-ROOM: own code; the sources are named in basic/tape.asm.

; ex_csave -- CSAVE name[,1|2]: the program as it is stored, with line numbers and no addresses.
; Evidence: evidence/tapetail_after.out.
ex_csave:
                jp      z,err_missop
                call    cas_name
                dec     hl
                rst     $10
                jr      z,csv_go
                rst     $08
                db      ','
                call    eval_byte_arg       ; the speed
                dec     a
                cp      2
                jp      nc,err_illegal
                call    cas_sel
                call    stmt_must_end
csv_go:
                push    hl
                call    lines_to_numbers
                ld      a,BASIC_ID
                call    cas_head
                xor     a                   ; the short tone
                call    tap_write
                ld      hl,(VARTAB)
                ld      (SAVEND),hl
                ex      de,hl
                dec     de
                ld      hl,(TXTTAB)
                call    tap_outto
                ld      b,7
csv_zero:
                xor     a
                call    tap_out
                djnz    csv_zero
tap_written:                                ; the motor off, the text from the stack
                call    TAPOOF
                pop     hl
                ret
