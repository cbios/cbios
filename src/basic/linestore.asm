; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; linestore.asm -- the stored program changes: a line stored or taken out, and what follows every change.
;
; CLEAN-ROOM: original code. The order of the steps and the cells they leave were observed from outside, by the writes to the
; program and the work area on the VG-8020 and the NMS 8250 (evidence/linestore_probe.out). No disassembly.

; --- store_line: BC = the number, the text crunched in TOKBUF, DE behind its three zeros. The line of that number goes first;
; then, unless the text is empty, room is made and the new one written. An empty text for a line that is not there is ERR 8.
; Without room the old line is gone and the new one not there, as on the references.
; Evidence: evidence/storeedge_probe.py.
store_line:
                ld      (DOT),bc
                push    de                  ; [behind the text]
                call    find_line_bc        ; HL = the line, or the one it comes before
                pop     de
                ld      a,(TOKBUF)
                inc     a
                dec     a                   ; Z = no text, CF kept
                jr      nz,sl_there
                jp      nc,err_noline
sl_there:
                push    af                  ; [CF = the line is there, Z = no text]
                call    lines_to_numbers    ; lines are going to move
                pop     af
                push    af
                push    bc
                push    de
                ld      e,(hl)
                inc     hl
                ld      d,(hl)
                dec     hl
                call    c,prg_cut
                pop     de
                pop     bc
                pop     af
                jr      z,prg_changed
                dec     de
                dec     de                  ; one zero ends the line
                push    hl                  ; [the place]
                push    bc                  ; [the number]
                push    de                  ; [behind the text]
                ld      b,h
                ld      c,l
                ld      hl,4-TOKBUF
                add     hl,de
                ex      de,hl               ; DE = the line's length, with its link and number
                ld      hl,(VARTAB)
                push    hl                  ; [the old end]
                add     hl,de
                push    hl                  ; [the new end]
                ld      de,STK_STORE_RESERVE-2
                add     hl,de
                ld      de,(STKTOP)
                rst     $20
                jr      nc,sl_full
                pop     de
                ld      (VARTAB),de
                pop     hl
                push    hl
                or      a
                sbc     hl,bc               ; what moves up, at least the program's end mark
                ld      b,h
                ld      c,l
                pop     hl
                dec     hl
                dec     de
                lddr                        ; DE = the last byte of the room
                pop     hl
                push    hl
                ld      bc,-TOKBUF
                add     hl,bc
                ld      b,h
                ld      c,l                 ; the text's length
                pop     hl
                dec     hl
                lddr
                ex      de,hl
                pop     bc
                ld      (hl),b
                dec     hl
                ld      (hl),c
                pop     hl
                inc     hl
                ld      (hl),h              ; not 0: a line, whose link prg_changed puts right
                dec     hl
; --- prg_changed: the program was changed from the line at HL on. The links from there, and everything a run starts with: files closed,
; variables, DEFINT and its like, FOR, GOSUB, CONT and the traps gone.
prg_changed:
                xor     a
                push    hl
                call    H_FINI
                pop     hl
                call    relink_from
                call    hrunc
                call    run_reset
                ld      hl,(TXTTAB)
                jp      H_FINE
sl_full:                                    ; (the links are right again before the error)
                call    relink
                jp      out_of_memory

; prg_cut: the text from DE to the program's end moves down to HL. Keeps HL.
prg_cut:
                push    hl
                push    de
                ld      hl,(VARTAB)
                or      a
                sbc     hl,de
                ld      b,h
                ld      c,l
                pop     hl
                pop     de
                push    de
                ldir
                ld      (VARTAB),de
                pop     hl
                ret
