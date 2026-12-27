; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; errtext.asm -- the texts of the errors, one list, and the walk that finds one.
; The list, its order and the hook are as on the reference machines: a code past the list, 26 to 49 and 60 up, has
; the text of 23. The disk ROM's codes, 60 to 71, print through H.ERRP. Without a disk ROM the MSX2 has texts for six of them.
; CLEAN-ROOM: our own code. The texts were read off the reference's screen (`ERROR n`), the hook's registers
; measured at the hook. Evidence: evidence/errtext_probe.py, docs/msgexact-msx1-characterization.md.

; --- err_text: HL = the text of the error in ERRFLG, which ends in a 0 ---
; H.ERRP gets E = the code and HL = the 0 in front of the list. Its handler may change both: the text printed is
; then number E, from 1, behind the 0 it leaves HL at. Clobbers A, B, DE.
err_text:
                ld      a,(ERRFLG)
                ld      e,a
                ld      hl,err_texts
                call    H_ERRP
                ld      a,e
                cp      26
                jr      c,et_go
                cp      60
                jr      nc,et_none
                cp      50
                jr      nc,et_files
et_none:
    IF DEFINED MSX2_BASIC
                ld      ix,SUB_ERRTEXT      ; the RAM disk's texts are the sub-ROM's: CF = 1, it has printed one
                call    $015F               ; EXTROM; HL and E are kept, and HL is at a 0
                ret     c
    ENDIF
                ld      a,23 + 24
et_files:
                sub     24                  ; 50 follows 25
et_go:
                ld      b,a
et_skip:
                ld      a,(hl)
                inc     hl
                or      a
                jr      nz,et_skip
                djnz    et_skip
                ret

err_texts:      db      0
                db      "NEXT without FOR",0            ; 1
                db      "Syntax error",0                ; 2
                db      "RETURN without GOSUB",0        ; 3
                db      "Out of DATA",0                 ; 4
                db      "Illegal function call",0       ; 5
                db      "Overflow",0                    ; 6
                db      "Out of memory",0               ; 7
                db      "Undefined line number",0       ; 8
                db      "Subscript out of range",0      ; 9
                db      "Redimensioned array",0         ; 10
                db      "Division by zero",0            ; 11
                db      "Illegal direct",0              ; 12
                db      "Type mismatch",0               ; 13
                db      "Out of string space",0         ; 14
                db      "String too long",0             ; 15
                db      "String formula too complex",0  ; 16
                db      "Can't CONTINUE",0              ; 17
                db      "Undefined user function",0     ; 18
                db      "Device I/O error",0            ; 19
                db      "Verify error",0                ; 20
                db      "No RESUME",0                   ; 21
                db      "RESUME without error",0        ; 22
                db      "Unprintable error",0           ; 23
                db      "Missing operand",0             ; 24
                db      "Line buffer overflow",0        ; 25
                db      "FIELD overflow",0              ; 50
                db      "Internal error",0              ; 51
                db      "Bad file number",0             ; 52
                db      "File not found",0              ; 53
                db      "File already open",0           ; 54
                db      "Input past end",0              ; 55
                db      "Bad file name",0               ; 56
                db      "Direct statement in file",0    ; 57
                db      "Sequential I/O only",0         ; 58
                db      "File not OPEN",0               ; 59
