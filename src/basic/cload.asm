; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; cload.asm -- RUN, and the line a disk ROM leaves for the start. RUN "name" is in basic/filestmt.asm, the tape in basic/tape.asm.
;
; CLEAN-ROOM: own code; see basic/PROVENANCE.md. No disassembly.

; --- do_run: RUN | RUN <lineno> | RUN <name expression> ---------------------
; in: HL -> the bytes after the RUN token.
; Dispatch on the first non-space byte:
;   end / ':'      -> bare RUN
;   LINENO_TOKEN   -> RUN <lineno> ($0E + 16-bit value): dr_lineno
;   anything else  -> RUN <name>: ex_run_file (basic/filestmt.asm), LOAD <name>,R
; Bare RUN and RUN <lineno> load nothing and stay here.
;
; The name is a string expression (docs/spec-basic-fnrun.md). The stored bytes after
; the token separate it from RUN <lineno>, identical on the VG-8020 and CF-3300:
;
;       1 RUN 30   ->  8a 20 0e 1e 00 00      RUN_TOKEN ' ' $0E + word 30
;       1 RUN A$   ->  8a 20 41 24 00         RUN_TOKEN ' ' "A$"
;
; basic/tokenise.asm emits LINENO_TOKEN ($0E) only for the number form, so a test for
; $0E separates them. A non-quote argument must not fall to `jp run_prog`: it would
; eat the argument and restart the program forever, where the CF-3300 answers
; `File not found in 30`.
; --- dr_lineno: RUN <lineno> -- restart, then begin at the named line --------
; in: HL -> the line reference (docs/spec-basic-runline.md).
;
; A bare RUN that starts elsewhere. The variables, the handler and the CONT point go before
; the line is looked for, so they are gone after `RUN 15` with no line 15 too.
ex_run:
                jp      z,run_prog
                call    is_lref
                jp      nz,ex_run_file      ; RUN <name> (basic/filestmt.asm)
                push    hl
                call    run_reset
                pop     hl
                call    jump_line
                jp      go_line

                include "basic/arrays.asm"

; A Disk BASIC handler frees its string argument's temporary through it (MSX2
; Technical Handbook ch.2). Body: zb_frestr (basic/files.asm).
; DRAW and PLAY's parts here
    IF NOT DEFINED MSX2_BASIC
MCL_PART        defl    5
                include "basic/mcl.asm"
MCL_PART        defl    17
                include "basic/mcl.asm"
    ELSE
MCL_PART        defl    4
                include "basic/mcl.asm"
    ENDIF
; exec_stmt's: a STOP or CTRL-STOP was pressed
es_bl:
                call    es_latch            ; basic/keytrap.asm
                jp      es_next             ; no trap test at this boundary
; out_scr without its hook
scr_plain:
                xor     a
                ld      (PRTFLG),a
; out_scr's end: PRINT goes to no file
out_nofile:
                xor     a
                ld      (PTRFIL),a
                ld      (PTRFIL+1),a
                ret
dski_hook:
                ld      a,DSKI_TOKEN        ; A = the token, as MS-BASIC's
                call    H_DSKI              ; a disk ROM leaves past our `call`; unclaimed (RETs) it returns:
                jp      err_illegal          ; no disk ROM -> Illegal function call
                ds      $67D0 - $, $00
frestr_ent:     jp      zb_frestr           ; $67D0

; --- autoexec_run: cold-start AUTOEXEC.BAS auto-run ---
; Called once from interp.asm's boot_run, before `jp repl`. A disk ROM's hand-over at the cold H.RUNC has written
; BUF+10 as every disk ROM does: RUN"AUTOEXEC.BAS when the file is there, RUN with the quote zeroed when not
; (docs/concepts/disk-rom-host.md, step 1); without one, boot_main zeroed the quote. Main runs the line as a typed
; line, only when the quote is there, so a cartridge's BASIC program does not run twice.
; Evidence: evidence/AE_autoexec_ref.out.
autoexec_run:
                call    ctl_reset           ; a disk ROM may have moved STKTOP since
                ld      a,(LINEBUF + 13)
                cp      '"'
                ret     nz                  ; no AUTOEXEC.BAS
                ld      hl,LINEBUF + 10
                ld      de,LINEBUF
                ld      bc,17               ; RUN"AUTOEXEC.BAS and its 0
                ldir
                jp      dispatch_line
