; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; print.asm — the PRINT statement.
;
;   PRINT [<item>] [ <sep> <item> ]...        sep = ';' or ','
;
; An <item> is a string literal ("...") or a numeric expression. ';' joins items
; with no spacing; ',' advances to the next 14-column tab zone. A trailing
; separator suppresses the closing newline; otherwise PRINT ends the line with
; CR/LF. A bare PRINT prints an empty line. (The `?` abbreviation crunches to the
; PRINT token in the tokeniser.)
;
; Numbers print in the MSX number format: a leading space for non-negative
; values (the sign position) or '-' for negative, the decimal digits with no
; leading zeros, and a trailing space (public MSX-BASIC language reference).
; Their text is num_text's (basic/numtext.asm), for all three types. String items may be literals, string variables
; or string expressions; temporaries are released after printing
; (print_strval).
;
; The file also holds the output path: pchar (one character to the current sink:
; screen, printer, or a file channel), print_crlf, the tab and zone helpers (exp_tab,
; exp_spc, print_comma_zone), and ex_lprint (LPRINT).
;
; Clean-room: original code. PRINT *semantics* + number format from the public
; MSX-BASIC language reference; CHPUT/CSRX from C-BIOS. No disassembly.
;
; Entry: ex_print, HL -> the PRINT token.

; --- ex_lprint: LPRINT — PRINT with the sink re-pointed at LPT: ---------------
; docs/spec-basic-lptverb.md §3.1. The whole item loop is ex_print's; only the two
; sink cells differ, as LLIST shares ex_list.
;
; PRTFLG sends the output to the printer, PTRFIL to the file whose block it names: MS-BASIC's own two cells, as the
; references set them. The end of the statement (exp_done) or an error (raise_error) clears both.
; Evidence: evidence/filecells_probe.out.
;
; Unlike LLIST, LPRINT does not end the line: the run goes on.
                ; The '#' test must be explicit: falling into the item loop with
                ; '#' in A does not give a Syntax error, the expression parser
                ; accepts it and loops printing ` 0` values.
ex_lprint:
                ld      a,1
                ld      (PRTFLG),a
                ld      a,(hl)
                cp      '#'
                jp      z,err_syntax        ; ERR 2, and nothing printed
                jr      exp_loop

                ; PRINT #n, … (file form): redirect the item loop to the channel.
                                            ; zero / Overflow) aborts the run, as INPUT#
                                            ; Syntax errors on the CF-3300, whatever the channel is. DE is kept
ex_print:
                cp      '#'
                jr      nz,exp_loop
                call    chan_use
                ; A trappable raise, as the CF-3300: PRINT# to a file open FOR INPUT is 52, a tape's too, to a
                ; RANDOM one 61.
                ; Evidence: evidence/chdir_run.out, probes/basic/basic_probe_casprdir.py.
                dec     a
                jp      z,err_badfnum_raise
                ; fall through into the shared item loop
exp_loop:
                dec     hl
                rst     $10
                jr      z,exp_nl_stmt
                cp      ';'
                jr      z,exp_semi
                cp      ','
                jr      z,exp_comma
                ; TAB( and SPC( are PRINT-item dispatch, not $FF factors: they appear
                ; here and nowhere in ev_f, so `X=TAB(5)` and `IF TAB(5)=0` are a
                ; Syntax error with no extra code (the token falls off the end of
                ; ev_f's chain, which raises it).
                ; USING "fmt"; values: first in the list or after other items, on the screen, the printer
                ; or a file (PTRFIL is set by now). It takes the rest of the statement.
                cp      USING_TOKEN
                jp      z,ex_print_using
                cp      TAB_TOKEN           ; $DB -> TAB(n): absolute column
                jp      z,exp_tab
                cp      SPC_TOKEN           ; $DF -> SPC(n): n spaces
                jp      z,exp_spc
                call    eval_any            ; the item, a number or a string
                push    hl                  ; the token cursor
                rst     $28
                jr      nz,exp_num
                call    print_strval
                pop     hl
                jr      exp_loop
exp_num:
                call    num_text
                call    H_PRTF
                call    pnum_fit            ; a new line first if it does not fit
                call    print_string
                ld      a,' '
                rst     $18
                pop     hl
                jr      exp_loop
                ; The item-list terminator both PRINT arms share: end of statement,
                ; `:` or another item.
exp_semi:
                inc     hl
exp_stmt_end:
                dec     hl
                rst     $10
                jr      z,exp_done          ; a trailing ';' -> no newline
                jr      exp_loop
exp_nl_stmt:
                call    print_crlf
exp_done:                                   ; HL on the ':' or the line's end
                jp      out_scr
exp_comma:
                push    hl
                call    H_COMP
                call    print_comma_zone    ; pad to the next 14-column zone
                pop     hl
                inc     hl
                jr      exp_stmt_end

pch_ext:
                call    ext_call            ; GRP:, CRT:, LPT: or a cartridge's; the byte in C
                jr      pch_done
pch_disk:
                ; An output file's byte goes through H.FILO as MS-BASIC sends it: HL =
                ; the block, and BASIC's HL, DE, BC and AF (the byte in A) pushed before
                ; the call. The handler writes the byte (66 itself on a full disk), drops
                ; its return word and the four words, and returns to the word under them:
                ; pch_filo's caller.
                ld      a,6
                call    blk_ext
                jr      c,pch_ext
                ld      a,c
                call    pch_filo
                ei                          ; a CALLF returns DI
pch_done:
                pop     af
                pop     bc
                pop     de
                pop     hl
                ret
; --- ex_tron / ex_troff: TRON | TROFF ---------------------------------------
; A one-byte flag and one hook. Neither takes an argument: `TRON 1` and `TROFF 1`
; are Syntax errors (measured) because the cursor is left on the argument and
; exec_stmt's no-entry path rejects it.
ex_tron:
                ld      a,175               ; TRCFLG's TRON value (measured, VG-8020)
                jr      tr_set
ex_troff:
                xor     a
tr_set:
                ld      (TRACEFLAG),a
                ret

tap_wordin:                                 ; HL = the next two bytes
                call    tap_in
                ld      l,a
                call    tap_in
                ld      h,a
                ret

; cas_say -- "Found:" or "Skip :", the text at HL, and the name of the file found on the tape, for a typed line only.
cas_say:
                ld      a,(CURLIN+1)
                inc     a
                ret     nz
                call    print_string
                ld      hl,FILNM2
                call    print_string
; --- print_crlf: CR + LF ---------------------------------------------------
print_crlf:
                call    H_CRDO
                ld      a,13
                rst     $18
                ld      a,10
                rst     $18
; --- cr_col: a CR was printed. ISFLIO, for its hook; and on the screen the column is 0, on a graphics screen too, where the
; BIOS leaves it alone. Clobbers AF. Evidence: probes/basic/answers/crcolumn.out.
cr_col:
                call    isflio
                ret     nz                  ; a file
                ld      a,(PRTFLG)
                or      a
                ret     nz                  ; the printer
                ld      (TTYPOS),a
                ret

; pchar -- OUTDO's byte in A, for the file whose block PTRFIL names. Every register is kept.
pchar:
                push    hl
                push    de
                push    bc
                push    af
                ld      c,a
                ld      hl,(PTRFIL)
                jr      pch_disk
                include "basic/pubent-coord.inc"
                include "basic/drawentry.asm"

