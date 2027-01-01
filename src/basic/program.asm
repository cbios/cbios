; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; program.asm -- the stored numbered-line program and everything that runs it.
;
; A *stored* program is numbered lines kept in the real MSX line-link format at the
; real text base ($8001). This file holds the editor logic that decides, per input
; line, whether to store it, run the program, or clear it (dispatch_line, dl_store),
; and the program run loop (run_prog, rp_*), which walks the stored lines
; top-to-bottom and feeds each line's token body to `exec`. Around the loop are
; the control statements and their bookkeeping:
;   * program control and interruption: NEW, STOP, CONT, the break handler
;     (do_break) and the message printer (print_in_line);
;   * GOSUB / RETURN and the FOR / NEXT frames (ex_gosub, ex_return, ex_next);
;   * READ / RESTORE, ON ... GOTO / GOSUB, and ON ERROR GOTO;
;   * the statement heads for the disk, screen and file verbs (ex_save, ex_load,
;     ex_screen, ex_open, ex_close, ...), most of which only forward to code in
;     the disk ROM, and ex_ff_stmt, the dispatch for statements that
;     start with the $FF prefix.
;
; Line-link format (one line):
;     [link:2 LE] [lineno:2 LE] [crunched tokens...] [00]
; The program ends with a link word of $0000. `link` is the absolute address of
; the next line's link field; it is recomputed (`relink`) after every edit, so
; the bytes are identical to a reference ROM's for the same program.
;
; CLEAN-ROOM: the leading line number is parsed as plain ASCII *before* crunch
; (no token involved), and RUN/NEW are recognised as editor commands before
; crunch. Control-flow keyword tokens and the $0E line-number-reference code come
; from the MSX2 Technical Handbook (Table 2.20 / Figure 2.12, an allowed source;
; see sysvars.inc and spec-controlflow.md). The line-link layout + text base are
; allowed-source / oracle-confirmed. No disassembly.

; runc_reset: H.RUNC first.
runc_reset:
                call    hrunc
; run_reset: what RUN does before the first line, and before RUN <lineno> looks for its line.
run_reset:
                ; RUN closes every open file first, as CLEAR, NEW, LOAD, DELETE, END and a typed line do;
                ; RENUM does not (evidence/devcart_probe.py). clear_vars closes them.
                call    clear_vars
oneflg_0:
                xor     a
                ld      (ONEFLG),a          ; not inside a handler
                ret

; --- ex_stop: STOP statement — break and record a CONT resume point ----------
; STOP halts the program and records where to continue, so a following CONT
; resumes at the statement after STOP. The run loop records a resume point at every
; run stop (STOP, Ctrl-STOP, END, an untrapped abort, running off the end) in RUN
; mode; in DIRECT mode it records nothing and invalidates nothing
; (docs/spec-basic-cont-record.md §1). Only the position each stop hands to
; cont_record differs.
; `STOP ON|OFF|STOP` arms the STOP interrupt trap's
; tri-state (spec-traps-t1-stop-reslice.md §5.2); a bare STOP (EOL / ':' / anything
; else) still halts.
; Evidence: tests/test_msgenc.py.
ex_stop:
                jp      z,do_break          ; bare STOP -> record + "Break in <line>"
                call    tt_onoff            ; `STOP 1` is a Syntax error, not a Break (as the VG-8020)
                ld      hl,ZTRAP+ZTI_STOP*ZTRAP_ENTSZ
                ; Deliberately no edge-shadow seed here, unlike `STRIG(n) ON`/`KEY(n)
                ; ON`; do not harmonise with ex_strig_set. STRIG seeds because a
                ; trigger already held when its trap is enabled must not manufacture a
                ; press. Ctrl-STOP does not behave that way: with the key held, a
                ; handler that re-arms itself (`102 STOP OFF:STOP ON`, one line, so the
                ; per-line poll never sees the OFF window) fires again on the
                ; VG-8020, over and over (122 fires with the key held for the whole
                ; run); with a seed zerobas gave exactly 1.
                ; The "held key predates the enable" case a seed would cover is
                ; unreachable for STOP anyway: OFF (00) and STOP (10) both clear bit 0,
                ; so a Ctrl-STOP held while the trap is not ON hits rp_real_break and
                ; stops the program at the line boundary before `STOP ON` can run.
; trap_state_done: HL = a trap's entry, A = its new state, DE = the cursor; the line goes on. The other trap statements end here too.
trap_state_done:
                push    de
                call    set_state
tsd_next:                                   ; [the cursor][the statement's return]: the line goes on, without H.NEWS and the look at the traps, as on the references
                ei
                pop     hl
                pop     bc
                jp      es_next
; --- find_line_bc: locate a stored line by number ----------------------------
; in: BC = line number. out: CF set + HL = the line's link-field address if
; found; CF clear otherwise. Clobbers A, DE, HL. A line with a higher number ends the search, as on the VG-8020.
find_line_bc:
                ld      hl,(TXTTAB)  ; the program start (a cartridge program sits at TEXT+1)
flb_lp:
                push    hl
                ld      e,(hl)              ; DE = link
                inc     hl
                ld      d,(hl)
                inc     hl
                ld      a,d
                or      e                   ; CF clear
                jr      z,flb_no            ; $0000 -> not found
                ld      a,(hl)
                inc     hl
                ld      h,(hl)
                ld      l,a
                sbc     hl,bc
                pop     hl
                jr      c,flb_next          ; a lower number
                ret     nz                  ; a higher one: not there
                scf
                ret
flb_next:
                ex      de,hl
                jr      flb_lp
flb_no:
                pop     hl
                ret

; AUTO is a state of the prompt, AUTFLG, as on the references: a line is typed, stored or refused with an error as any other.

; --- ex_gosub: GOSUB <line> --------------------------------------------------
ex_gosub:                                   ; ON ... GOSUB comes here too: HL on the line
                ; The line is looked for first: a GOSUB to a line that is not there leaves no frame.
                push    hl
                call    jump_line
                ex      (sp),hl
                inc     hl
                inc     hl
                inc     hl                  ; past the operand
                pop     bc                  ; BC = the line
                ld      de,0
                call    gosub_push          ; push frame; BC kept; CF set = full
                jp      c,out_of_memory
                dec     bc                  ; the end byte before the line
                ld      h,b
                ld      l,c
                jp      exec_stmt           ; the stack is new already

; --- var_store_val: the number in hand into the value field at HL, in type A (2, 4 or 8) ---
; The number: FACTYP, with DE for an integer, else FAC. An integer target cuts toward zero, a single rounds to 6
; digits; a number whose exponent byte is 0 keeps its digit bytes (vsf_float_coerce). Overflow is raised with nothing
; written. Clobbers everything.
var_store_val:
                push    hl                  ; [value] across the coercion
                cp      2
                jr      z,vsa_int
                push    af
                call    vsf_float_coerce    ; (basic/pubent-ptrget.inc)
                pop     af                  ; A = 4 / 8: the byte count
                pop     de                  ; DE = the value field
                ld      c,a                 ; C = the byte count
                ld      b,0
                ld      hl,FAC
                ldir                        ; FAC -> value field, verbatim
                ret
vsa_int:
                call    fac_to_int_strict   ; DE = the value (truncated); past int16 raises
                                            ; Overflow
                pop     hl                  ; HL = the value field
                ld      (hl),e
                inc     hl
                ld      (hl),d
                ret

; --- $7810, which programs made from BASIC call: the event a word names --------
; in: HL on the word behind ON, A = its token. out: NC: B = the first of its places in TRPTBL (KEY 0, STOP 10, SPRITE 11, STRIG
; 12, INTERVAL 17), C = how many it has, HL on the word's last byte; INTERVAL's period is read too and set. CF: no event, HL kept.
; Evidence: evidence/cartentry_probe.py.
                ds      $7810 - $, $00
ms_ongotp:
                call    H_ONGO              ; the token in A
                ld      bc,ZTI_STOP*256 + 1
                cp      STOP_TOKEN
                ret     z
                inc     b
                cp      SPRITE_TOKEN
                ret     z
                ld      bc,ZTI_KEY1*256 + 10
                cp      KEY_TOKEN
                ret     z
                cp      PEEK_PREFIX         ; STRIG and INTERVAL are words of two bytes and more; every other
                jr      nz,ogt_none         ; function begins an expression (`ON VAL(x$) GOTO ...`)
                rst     $10
                ld      bc,ZTI_STRIG0*256 + 5
                cp      STRIG_TOKEN
                ret     z
                inc     hl
                call    iv_match            ; INTERVAL is no word of its own
                jr      z,ogt_interval
                dec     hl
                dec     hl
ogt_none:
                ld      bc,ZTI_SPRITE*256 + 1
                scf
                ret
; ON INTERVAL = <expr> GOSUB [<line>]: HL on the byte before GOSUB.
ogt_interval:
                rst     $08
                db      EQ_TOKEN
                call    eval_addr
                ld      a,d
                or      e
                jp      z,err_illegal        ; ON INTERVAL=0 -> Illegal function call
                ld      (INTVAL),de         ; the period, and the interrupt's count
                ld      (INTCNT),de         ; starts over from it
                dec     hl
                ld      bc,ZTI_INTERVAL*256 + 1
                ret

; ms_open0 -- MS-BASIC's $6AFA, which a disk ROM calls (CALBAS) for BLOAD, BSAVE and COPY: file 0 opened by the name in
; FILNAM. in: D = the drive, E = NULO's mode (1 reads, 2 writes); PTRFIL = the block after it. HL and DE kept.
; Evidence: evidence/xdiskentries_regs.out.
ms_open0:
                push    de
                call    file_open0
                pop     de
                ret
fat_io_eof:                                 ; EOF of the disk file whose block is at HL (basic/mschan-len.inc)
                ld      a,4
                jp      din_len
                include "basic/filestmt.asm"
                include "basic/tokenise.asm"

                include "basic/auto.asm"

; ===========================================================================
; INTERVAL (docs/spec-traps-t5-interval.md).
;
; INTERVAL is not a keyword. It is a reserved-word compound: `INT` + the literal bytes
; "ER" + `VAL`, i.e. FF 85 45 52 FF 94 (the same shape as MAXFILES = MAX+FILES in
; kwtable.inc; byte-identical to the VG-8020's crunch). The crunch finds INT first and the statement layer
; matches the
; resulting byte sequence, so both entry points need more than a `cp`.

; --- iv_match: is this INTERVAL? --------------------------------------------
;   IN:  A = the byte behind the $FF prefix, HL behind that.
;   OUT: Z: yes, HL is past it and past blanks, A = the byte there. NZ: no, HL as it was.
; `INT` with an `E` behind it can be nothing else, so anything wrong after that is a Syntax error.
iv_match:
                cp      INT_TOKEN
                ret     nz
                ld      a,(hl)
                cp      'E'
                ret     nz
                rst     $08
                db      'E'
                rst     $08
                db      'R'
                rst     $08
                db      PEEK_PREFIX
                rst     $08
                db      VAL_TOKEN
                cp      a
                ret

; --- the event-trap statements, in main's low region --------------------------
; INTERVAL ON|OFF|STOP, STRIG(n) ON|OFF|STOP and KEY(n) ON|OFF|STOP live in basic/trapstmt.asm. The trap
; machinery (check_traps, set_state, the ISR side) is elsewhere.
; --- ex_motor: MOTOR | MOTOR ON | MOTOR OFF ---------------------------------
; Exactly three forms; everything else is a Syntax error (measured, spec §3.5):
; MOTOR 1, MOTOR 0, MOTOR "ON", MOTOR A, MOTOR ON,OFF, MOTOR ON, -- and, unlike
; every other ON/OFF statement, MOTOR STOP. So tt_onoff returns which
; sub-keyword it saw, and the 2-way policy is this caller's single `cp ZTS_STOP`.
;
; The body is the BIOS STMOTR ($00F3) with the MSX convention: A=0 stop, A=$FF
; toggle, otherwise start. ZTS_OFF/ZTS_ON are 0/1 (sysvars.inc), so tt_onoff's
; answer is the STMOTR argument as it stands.
ex_motor:
                ld      a,$FF               ; STMOTR: toggle
                jr      z,mot_go            ; MOTOR alone
                ld      a,(hl)
                call    tt_onoff            ; `MOTOR 1` and `MOTOR A` are Syntax errors
                cp      ZTS_STOP
                jp      z,err_syntax       ; so is MOTOR STOP; SPRITE, KEY and STRIG take it
                ex      de,hl
mot_go:
                push    hl                  ; guard the cursor across the BIOS call
                call    STMOTR
                pop     hl
                ret                         ; continue the line (a bare `ret` would swallow
                                            ; the rest of it)

                include "basic/line.asm"

; MS-BASIC's two boot locations an MSX1 disk ROM's H.RUNC handler uses (docs/archive/disk/disk-basic-hooks.md):
; the word at $7D2F, the start-up screen's routine (STARTUP_SCREEN, basic/sysvars.inc), and $7D31, the version line.
ext_eof2:                                   ; its next byte is read and given back, whatever the file was opened for
                call    cas_get
                call    nc,cas_hold
                sbc     a,a
                ld      d,a
                ld      e,a
                jp      zf_int              ; DAC = 0 or -1
                ds      $7D17 - $, $00
; boot_lay -- the start-up from H.RUNC on, at the fixed address $7D17: a disk ROM jumps there from its H.RUNC when it has laid out its memory. The memory is not laid out again, as on the references: a cartridge or a disk ROM that lowers
; HIMEM lays out what is below it too, or leaves BASIC's files where they are. The stack goes under STKTOP and the string space under
; MEMSIZ, wherever they are now. Evidence: evidence/runclayout_probe.out.
; HIMEM stays as the start-up left it: $F380 from C-BIOS, or lower. mem_layout (basic/main.asm) keeps BASIC below the disk ROM's cells
; when CLEAR raises HIMEM. Evidence: evidence/himem_probe.py@75c35e018.
boot_lay:
                call    boot_prog           ; once more, as an INIT may have raised BOTTOM
                ; The cold start's H.RUNC, after the scan. A cartridge's program is in place by then, and running it does not call the
                ; hook again, as on the references: a cartridge may put VARTAB elsewhere there. Evidence: evidence/cartrunc_probe.out.
                call    brom_set
                call    hrunc
                call    heap_reset
                ld      hl,(STKTOP)
                dec     hl
                dec     hl
                ld      sp,hl               ; 2 under STKTOP, for the zero word is there that ends the search for a frame
                call    ctl_reset
                jp      boot_main
                ds      $7D2F - $, $00
    IF DEFINED MSX2_BASIC
                dw      startup_screen      ; $7D2F
    ELSE
                dw      STARTUP_SCREEN      ; $7D2F
    ENDIF
                jp      init_ceil           ; $7D31 (basic/interp.asm)
; (err_syntax, the trappable ERR 2 of the trap statements, is an alias of err_syntax
; in basic/aliases-early.inc: its users sit above this file, and pasmo 0.5.3 reads such
; an alias as 0 there.)



