; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; keytrap.asm -- the KEY interrupt trap's event source lives in the BIOS.
; ===========================================================================
; In the reference the keyboard scan itself diverts a trapped function key, on the
; published cells: FNKFLG(n) non-zero and a program running -> not typed; its
; TRPTBL entry ON -> the event bit (bit 2), and not STOPped -> ONGSBF := 1
; (measured on the VG-8020: evidence/keytrapref_vg2.out ..
; keytrapref_vg5.out). C-BIOS does exactly that (cbios/src),
; so BASIC keeps only its own half: KEY(n) writes FNKFLG
; (basic/trapstmt.asm), the table is the reference's TRPTBL layout (ZTRAP, basic/
; sysvars.inc), TRAPPEND is ONGSBF, and check_traps scans it descending.
;
; CLEAN-ROOM: the rule is measured black-box on the VG-8020's work-area RAM (FNKFLG, TRPTBL, ONGSBF,
; KEYBUF, CURLIN -- published cells) with keys pressed on the matrix; no reference-ROM byte, no
; disassembly.
;
; The only code in this file is es_latch (below): the consumer of the CTRL-STOP / STOP
; latch (INTFLG) that runs before each statement.


; es_latch -- called with INTFLG not 0 and HL = the statement about to run, from
; exec_stmt (every statement: the VG-8020 broke at the USR's statement,
; `Break in 20`, one statement earlier than a line-start-only check --
; evidence/brkconsume_run.out). 4 -> stop_pause, then on (or 3 from it); 3 -> rp_break
; below. RETURNS when the program goes on (a pause ended, a STOP trap took the press); a
; break leaves through do_break, which ends the run. Returning paths clobber A and HL
; only (KILBUF / trap_pend / stop_pause touch nothing else): exec_stmt's dispatch keeps B / C.
; With a program from a cartridge (BASROM) neither key does anything, a STOP trap included, and INTFLG stays as it is.
es_latch:
                ld      a,(BASROM)
                or      a
                ret     nz
                ld      a,(INTFLG)
                cp      3
                jp      z,rp_break          ; page 1 (basic/program.asm)
                cp      4
                ret     nz                  ; no other value is latched (not measured)
                push    hl
                call    stop_pause          ; basic/input.asm: 4 resumed, 3 CTRL-STOP
                pop     hl
                cp      3
                ret     nz
                jp      rp_break            ; A = 3 from the pause
