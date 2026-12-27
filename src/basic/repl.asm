; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; repl.asm -- the prompt loop, and print_string.
;
; `repl` prints the prompt and has the BIOS read a line (PINLIN, cbios/src/inlin.asm: the screen editor), as MS-BASIC does
; (evidence/linein_probe.out). `dispatch_line` stores a numbered line or tokenises and runs a direct one, and the loop
; repeats. repl_abort handles an abandoned line. txt_mode is the prompt's text-screen setup.
;
; The prompt starts on a line of its own (ms_crdonz, basic/field.asm): `PRINT "A";` reads `A` then `Ok` on two rows
; (docs/spec-basic-missing-class.md).
;
; Clean-room: original code on documented BIOS entry points. No disassembly.

repl:
                ; The stack starts under the newest FOR or GOSUB frame: a Break leaves the frames for CONT, and a typed
                ; FOR stays open for a typed NEXT. A run or a typed line ends here from any depth, by `jp`.
                ld      sp,(SAVSTK)
                ; --- flush a partial PRINTER line ---
                ; `LPRINT"A";` leaves a trailing CR/LF in the printer log, while
                ; `LPRINT"ABC";:PRINT LPOS(0)` reads 3, and LPOS from a separate
                ; command reads 0 (measured on the VG-8020). So the flush happens
                ; on the return to command level, not at the end of the statement,
                ; and this is the only place that is.
                ;
                ; The body is `lpt_flush` in the low region (basic/str-engine.asm);
                ; page 1 and the low region are co-mapped, so this is an in-slot call.
                ;
                ; The order against the prompt is not measured (the printer log and
                ; the screen are captured separately); flushing first is a choice.
                call    repl_out
                call    H_READ              ; before the prompt and its new line
                call    txt_mode            ; the prompt after a graphics program is
                                            ; read in a text mode on both references
repl_ok:
                call    ms_crdonz
                call    curlin_direct       ; back at the prompt is direct mode,
                                            ; CURLIN = $FFFF, as the reference shows
                                            ; (body: str-engine.asm)
    IF DEFINED MSX2_BASIC
                ld      ix,$0181            ; the sub-ROM's PROMPT: SET PROMPT's text, else "Ok"
                call    $015F
    ELSE
                ld      hl,prompt_text
                call    print_string
    ENDIF
repl_read:
                call    H_MAIN              ; a line is about to be read -- also
                                            ; after a stored line, which has no
                                            ; prompt (M alone)
                ld      hl,(PTRFIL)
                ld      a,h
                or      l
                jp      nz,file_line        ; LOAD, MERGE, RUN: the lines come from file 0
                ld      a,(AUTFLG)
                or      a
                call    nz,auto_num         ; AUTO: the line's number comes first
                call    PINLIN              ; the BIOS's screen editor: the line at BUF
                ld      a,0
                ld      (INTFLG),a          ; a press at the prompt is the prompt's: it must not break the next RUN
                jr      c,repl_abort        ; Ctrl-C, Ctrl-STOP: discarded
                call    dispatch_line       ; store / RUN / NEW / direct-execute: comes back only from a line that is
                                            ; stored, deleted or empty, and those have no prompt
repl_quiet:
                ld      sp,(SAVSTK)
                jr      repl_read
; a CLOAD has ended: the prompt without H.READ (evidence/linein_probe.out)
repl_tape:
                ld      sp,(SAVSTK)
                call    repl_out
                jr      repl_ok             ; the screen mode stays, on every generation: evidence/tapestart_probe.out
repl_out:
                call    lpt_flush
                call    file_close0         ; an error in SAVE or LOAD has left its file open
                jp      scr_plain           ; the prompt and any output go to the screen

; --- repl_abort: a typed line abandoned with Ctrl-C / Ctrl-STOP ------------
; No prompt: the BIOS's editor has moved to the next row, also from an empty line, as
; on the VG-8020, and nothing is printed.
; Evidence: evidence/stopinput_a.out.
; An AUTO ends with it.
repl_abort:
                xor     a
                ld      (AUTFLG),a
                jr      repl_read

; --- print_string: CHPUT a 0-terminated string at (HL) --------------------
print_string:
                ld      a,(hl)
                or      a
                ret     z
                rst     $18                 ; screen, printer or file; preserves HL
                inc     hl
                jr      print_string

; --- txt_mode: back to the last text mode if a graphics mode is up ------------
; Measured on both references (docs/spec-basic-screditor.md §7): the prompt after
; a graphics program and an INPUT inside one read their line in a text mode;
; staying in SCREEN 2, where C-BIOS's rows are 32 wide, garbles a wrapping line
; read back.
; The mode is the last text mode, not SCREEN 0: the VG-8020 keeps SCREEN 1 at the
; prompt, and after `SCREEN 1` then a SCREEN 2 program it comes back to SCREEN 1.
; The rule is the published TOTEXT's ($00D2): nothing in SCREEN 0/1, else the
; mode OLDSCR names -- which C-BIOS's INITXT/INIT32 maintain.
; The BIOS puts the function-key line back.
; Evidence: evidence/scr1prompt_probe.py.
txt_mode        equ     TOTEXT

; `Ok` sits alone on its row and the typed line starts at column 0 of the next, as on the reference, so a typed line
; wraps at the same column.
; Pure data, read only by absolute `ld`.
    IF NOT DEFINED MSX2_BASIC
prompt_text:
                db      "Ok",13,10,0
    ENDIF
