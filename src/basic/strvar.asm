; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; strvar.asm -- the evaluator's string operands: a literal, a string variable or element,
; INPUT$ (str_inputd) and DSKI$ (str_dski); also the two small
; routines relink and trace_line.
;
; A string value is a [length][pointer] descriptor: STRPTR points at it and FACTYP is 3.
; The variables are in basic/vars.asm, the string space in basic/strmake.asm and strspace.asm.
;
; Clean-room: original code. String *semantics* are from the public MSX-BASIC
; language reference; the store is zerobas' own design. No disassembly.

; --- the string operands of ev_f (basic/expr.asm) -----------------------------
; Each arm is entered with HL on its token and leaves through str_is with
; HL past the operand and STRPTR -> its descriptor. Clobbers A, BC, DE, HL. A literal's is str_eval_lit (str-engine.asm).
; a string name, keyed by ev_f_name: BC = key, HL past the name
ev_f_svar:
                ld      a,(hl)
                cp      '('
                jp      z,str_eval_arr      ; string array-element rvalue (basic/arrays.asm;
                                            ; docs/spec-basic-arrays-slice3-strings.md
                                            ; §5.2). Only a plain `$` name reaches
                                            ; here (function tokens dispatch earlier),
                                            ; so a `(` is unambiguously a subscript
                push    hl                  ; guard cursor across the lookup
                ; A FIELDed variable's own descriptor points into its channel's
                ; record (block+9+offset, written by FIELD as on the CF-3300), so
                ; this one read serves FIELDed and ordinary variables alike.
                call    str_get_key         ; HL -> [len][ptr] descriptor
                ld      (STRPTR),hl
                jp      sfi_done            ; pop the cursor, then str_is

; --- INPUT$(n[,[#]f]): read EXACTLY n raw bytes as a string ---------------------
; Reached from ev_f when the operand is the INPUT token ($85). "INPUT$" crunches
; to INPUT ($85) + '$' ($24), not a dedicated token (oracle: VG-8020 + zerobas both
; emit $85 $24). The form without a channel reads the keyboard.
; Unlike INPUT#/LINE INPUT#, INPUT$ does no delimiter handling -- it takes n bytes
; verbatim and the file cursor advances by n. The bytes go into a string-space
; TEMP allocated before the first is read. HL is the string-eval cursor; the numeric
; args use `eval`; fat_io_getbyte's CALSLT clobbers
; everything, so the count rides the Z80 stack from its eval to the read, then the
; temp's own length byte and B (pushed around each byte), and the cursor is guarded
; on the stack too. The count is not a RAM cell, because INPUT$ can nest inside its
; own channel expression (`INPUT$(3,#VAL(INPUT$(1)))`). CF-3300-validated.
str_eval_maybe_inputd:
                                            ; (both references accept `LEFT$ ("AB",1)`)
                ; The count is a BYTE argument, typed at the eval -- a string is 13,
                ; 70000 is 6, 256 / -1 are 5, all before the channel is looked at
                ; (`INPUT$(256,#1)` with #1 closed: 5 on the CF-3300, not 59). Only 0
                ; waits for the read, below.
                rst     $10                 ; past INPUT
                rst     $08
                db      '$'                      ; INPUT alone: Syntax error
                rst     $08
                db      '('
                call    eval_byte_arg
                push    af                  ; [n]: each INPUT$ keeps its own count,
                                            ; across the channel eval below
                call    skip_comma
                jr      z,sid_filef
                ; `)` here is the console form (`A$=INPUT$(1)` reads a key on both
                ; references). It reuses the file form's loop: with PTRFIL 0
                ; sid_byte takes a key. No file, so no fch_check.
                rst     $08
                db      ')'
                pop     af                  ; n
                ld      de,(PTRFIL)
                push    de                  ; [PTRFIL], as for a file
                push    hl                  ; [the eval cursor]
                ld      hl,0
                ld      (PTRFIL),hl
                jr      sid_read
sid_filef:
                ; The `#` is optional and spaces may follow the comma (the documented
                ; form is INPUT$(n[,[#]f])); the CF-3300 reads the file for
                ; `INPUT$(5,1)` and `INPUT$(5, #1)`.
                dec     hl
                rst     $10
                call    file_num
                rst     $08
                db      ')'
                call    fch_check              ; 5 / 59 / 52 for a bad channel
                push    hl                  ; guard the eval cursor
                ; Mode 1 reads, a disk's file or a tape's; RANDOM is ERR 61; every other mode is ERR 55.
                ; Evidence: evidence/casfch_probe.py.
                call    fch_mode_class      ; A = the mode, HL = the block; ERR 59 if not open
                cp      1
                jr      z,sid_ok
                cp      4
                jp      nz,gp_past_eof
                call    rnd_ext             ; 61, or a cartridge's file
sid_ok:
                ; PTRFIL names this file while it is read and what it named before after that: the INPUT$ of a
                ; PRINT#1,INPUT$(1,#2) leaves the PRINT# in file 1.
                ; Evidence: evidence/filecells_probe.out.
                pop     de                  ; the cursor
                pop     bc                  ; B = n
                push    hl
                ld      hl,(PTRFIL)
                ex      (sp),hl             ; [the PTRFIL before]
                push    de                  ; [the cursor]
                push    bc
                ld      (PTRFIL),hl
                pop     af
sid_read:                                   ; A = n; [PTRFIL] [the cursor]
                ; A count of 0 is ERR 5 on the CF-3300 and VG-8020 (`INPUT$(0)`, and
                ; `INPUT$(0,#1)` on an open channel). Raised here, at the read,
                ; because the reference checks the channel first for this one value:
                ; `INPUT$(0,#1)` with #1 not open is 59 on both.
                ; Evidence: probes/disk/disk_probe_inputdn.py.
                or      a
                jp      z,err_illegal        ; 5 (raise_error resets SP)
                ; The result is a TEMP in string space, allocated before a byte is
                ; taken (as INKEY$ does, and the reference): with no room it raises 14
                ; and leaves the typed keys queued (`CLEAR 10:A$=INPUT$(30)` on the
                ; VG-8020 answers 14 without consuming them).
                ; Evidence: evidence/inpoom_probe.out.
                call    str_temp_alloc      ; A = n -> HL = the temp, DE = its body
                ld      b,(hl)              ; B = n, the temp's [len]
                ex      de,hl               ; HL = the body
sidr_lp:
                push    bc
                push    hl
                call    sid_byte            ; (the keyboard, a CAS: or a
                pop     hl                  ; disk channel; CALSLT clobbers every
                pop     bc                  ; register)
                jp      c,gp_past_eof       ; the end before n bytes is 55, and the
                                            ; target keeps its old value (a raise:
                                            ; raise_error resets SP)
                ld      (hl),a
                inc     hl
                djnz    sidr_lp
                pop     hl                  ; the cursor
                ex      (sp),hl
                ld      (PTRFIL),hl
                jp      sfi_done            ; pop the cursor, then str_is
; print_strval (emit the descriptor at STRPTR via CHPUT) is in the low region
; (basic/str-engine.asm), as is pu_deref_body; print.asm reaches
; it by in-slot call.

; relink: every line's link anew, then the variables start behind the program (MS-BASIC's $4253 too). A line's end is found by its tokens, for
; a constant may hold a 0. relink_from: only from the line at HL on.
relink:
                ld      hl,(TXTTAB)
                call    relink_from
                jp      vars_reset
relink_from:
                ld      e,l
                ld      d,h                 ; DE = the line
                ld      a,(hl)
                inc     hl
                or      (hl)
                ret     z                   ; the program's end
                inc     hl
                inc     hl
                inc     hl
                ld      c,0
                call    tok_skip_to
                inc     hl
                ex      de,hl
                ld      (hl),e
                inc     hl
                ld      (hl),d
                ex      de,hl
                jr      relink_from
; trace_line is described where it is used: basic/program.asm.
trace_line:
                push    hl                  ; guard the token cursor
                ld      a,'['
                rst     $18
                ld      hl,(CURLIN)
                call    ln_div_entry
                ld      a,']'
                rst     $18
                pop     hl
                ret
