; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
; CLEAN-ROOM: original code. What the statements do is from the public MSX-BASIC language reference and what the VG-8020 answers
; (docs/keywords/); the BIOS calls are the published ones.
;
; key.asm -- KEY in all its forms but the trap's (basic/trapstmt.asm) and KEY LIST's printing (basic/screen.asm). Included once for
; each of its parts, with KEY_PART its number.

    IF KEY_PART = 1
; KEY ON, KEY OFF, KEY LIST, KEY n,"text" and KEY(n) ON|OFF|STOP.
; ERAFNK and DSPFNK set CNSDFG and draw or erase the line. Evidence: evidence/biossweep_fnk.out.
ex_key:
                jp      z,err_missop
                cp      '('
                jp      z,ex_key_stmt       ; the trap: basic/trapstmt.asm
                cp      LIST_TOKEN
                inc     hl
                jp      z,key_list
                push    hl
                cp      OFF_TOKEN
                jr      nz,key_on
                call    ERAFNK
                pop     hl
                ret
key_on:
                cp      ON_TOKEN
                jp      nz,key_text
                call    DSPFNK
                pop     hl
                ret
    ENDIF

    IF KEY_PART = 2
; KEY n,"text": at most 15 characters, and zeros behind them. A CHR$(0) in it is Illegal function call, with what is before it stored.
key_text:
                pop     hl
                dec     hl
                call    eval_byte_arg
                dec     a                   ; 0 becomes 255
                cp      10
                jp      nc,err_illegal
                push    af                  ; [n - 1]
                rst     $08
                db      ','
                call    eval_any            ; str_arg in its parts: FRE(0) in the text counts the stack
                call    str_arg_value       ; HL = the text, E = its length, TEMP2 = the statement's text
                pop     af
                add     a,a
                add     a,a
                add     a,a
                add     a,a
                add     a,low FNKSTR
                ld      c,a
                ld      a,high FNKSTR
                adc     a,0
                ld      b,a                 ; BC = the key's 16 bytes
                ld      d,15
key_char:
                ld      a,e
                or      a
                jr      z,key_put
                dec     e
                ld      a,(hl)
                inc     hl
                or      a
                jp      z,err_illegal
key_put:
                ld      (bc),a
                inc     bc
                dec     d
                jr      nz,key_char
                xor     a
                ld      (bc),a
                ld      hl,(TEMP2)
                push    hl
                call    FNKSB               ; the line, if it is on, shows the new text
                pop     hl
                ret
    ENDIF
