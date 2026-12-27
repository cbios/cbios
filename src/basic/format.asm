; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; format.asm -- the CALL statement's main-ROM side: the name goes to the extension ROMs.
;
;   CALL name            (or the abbreviation _name)
;
; As an MS-BASIC: the name, upper case, goes to PROCNM, 0-terminated (all there is up to a `(`, a `:` or the end, at most 15,
; the blanks behind it cut off: evidence/usrcall_probe.out), and each ROM with a STATEMENT word (bit 5
; of its SLTATR entry) is asked in slot order: its handler, the word at $4004 or $8004, is called in its slot with
; HL on the text after the name. CF = 0 back: it took the statement, HL past it. CF = 1: the next one. Nobody:
; Syntax error. The disk ROM's handler runs CALL FORMAT and CALL SYSTEM (disk/kernel-basent.asm stmt_hdl).
;
; Clean-room: original code. The CALL token ($CA) is oracle-locked to the VG-8020 crunch; PROCNM and the
; expansion-ROM header are the MSX2 Technical Handbook's. No disassembly. See basic/PROVENANCE.md §CALL FORMAT.

; --- ex_call / _<name> -- extended-statement dispatch -----------------------
; HL -> the CALL token (ex_call) or the '_' char (ex_call_us).
ex_call_us:                                 ; HL on the `_`
                rst     $10
ex_call:
                ld      de,PROCNM
                ld      b,15
exn_lp:                                     ; all there is up to a `(` or a `:`, blanks within too
                ld      a,(hl)
                or      a
                jr      z,exn_end
                cp      '('
                jr      z,exn_end
                cp      ':'
                jr      z,exn_end
                call    upcase
                ld      (de),a
                inc     de
                inc     hl
                djnz    exn_lp
exn_end:
                xor     a
                ld      (de),a
                dec     de
                ld      a,(de)
                cp      ' '
                jr      z,exn_end           ; the blanks behind the name go
                push    hl                  ; [text]
                ld      hl,SLTATR
exn_slot:                                   ; each ROM with a STATEMENT word, in slot order
                bit     5,(hl)
                jr      z,exn_next
                push    hl                  ; [entry] [text]
                ld      a,4                 ; the header's STATEMENT word
                call    slt_word
                pop     bc
                pop     hl
                push    hl
                push    bc
                ld      b,0                 ; as the references call it, and a cartridge can count on it: BC = the slot,
                ld      c,a                 ; DE = the routine, A and the flags = the character behind the name, as from
                dec     hl                  ; CHRGTR.
                                            ; Evidence: evidence/callregs_probe.out.
                rst     $10
                call    CALSLT
                ei
                pop     de
                jr      nc,exn_taken        ; HL = past the statement
                ex      de,hl               ; not its name: the next ROM
exn_next:
                inc     hl
                ld      a,l
                cp      low (SLTATR + 64)
                jr      nz,exn_slot
                jp      err_syntax
exn_taken:
                pop     de                  ; [text]
                ret

