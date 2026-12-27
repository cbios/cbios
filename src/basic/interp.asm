; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; interp.asm -- the interpreter spine: cold-boot entry, the statement execution
; loop, and error handling.
;
; The main pieces are: `init` (where the BIOS's start-up jumps to); `tokenise` (basic/tokenise.asm); exec / exec_stmt (walk a line statement by
; statement, separated by ':', dispatching each through the statement table in
; basic/field.asm on its leading token); the error path (raise_error, error_ent,
; ex_error, ex_resume and the ON ERROR bookkeeping); and the
; statements that belong to the spine itself: REM, DATA, LET (ex_let, ex_letkw),
; GOTO and IF. The small argument helpers the other statements share (skip_comma,
; skip_eq, get_int16_checked, get_byte_arg and the like) are here too.
;
; Derived only from this project's own black-box oracle observations
; (basic-spec/docs/spec-tokenise.md, spec-tokens-statements.md) and the public
; MSX-BASIC language reference. No disassembly.

; --- init: the BIOS's start-up comes here -----------------------------------
init:
                ei                          ; keyboard ISR must run for CHGET
    IF DEFINED MSX2_BASIC
                ; The sub-ROM has statements and a device too (cbios/src/basic_ramdisk.asm). Its entry is there before a
                ; cartridge starts, as on the references. Evidence: evidence/ramdiskplace_probe.out.
                ld      a,(EXBRSA)
                ld      c,$60               ; DEVICE and STATEMENT
                ld      h,0                 ; page 0
                call    search_roms_init_variables
    ENDIF
                ; A disk that starts by itself reads this byte of the BASIC ROM and does not start when it
                ; is below $90. A `call` ($CD) satisfies it.
                ; Evidence: evidence/byte401c.out.
                ; MS-BASIC's layout below HIMEM is in place when a cartridge's INIT
                ; runs, and the scan runs on a stack under STKTOP, below the RAM a disk
                ; ROM claims. `init` never returns, so dropping the boot stack loses
                ; nothing live.
                ; Stack position as on the VG-8020 (measured there).
                ds      $401C - $, $00              ; run through
                call    mem_boot
                call    clear_vars          ; deterministic variable table; writes a zero word below STKTOP
                ld      sp,(SAVSTK)         ; under it, as on the references: a cartridge's INIT has SP = $F08E
                ; C-BIOS has just cleared the work area and set the tape's timing, MAXFIL, LINL40 (37 columns, as the VG-8020),
                ; CLMLST, CLIKSW and ATRBYT, so nothing of that is done again here. ERR, ERL, `.`, DRAW's angle and scale keep their 0
                ; until something sets them: NEW, CLEAR and RUN leave them alone, as on the references.
                ld      a,','
                ld      (LINEBUF - 1),a     ; BUFMIN, the comma in front of the input line
                ; The USR vectors point at $475A, the "Illegal function call" entry, as the VG-8020 has them: an unset USR is
                ; ERR 5. Evidence: probes/basic/basic_probe_usr.py, evidence/usrdef_run.out.
                ld      hl,USRTAB
                ld      b,10
init_usr:
                ld      (hl),low usr_fcerr
                inc     hl
                ld      (hl),high usr_fcerr
                inc     hl
                djnz    init_usr
                ; The keyboard answers from here on: C-BIOS leaves the key-scan
                ; countdown SCNCNT so that the interrupt wraps it before it scans,
                ; and no key would be read for the first ~5 s. sub_first (below)
                ; stores SCNCNT := 1. This is before the cartridge scan, so a
                ; cartridge waiting for a key in its INIT (CHGET) gets one at once,
                ; as on the VG-8020; not earlier, since the VG-8020 drops keys typed
                ; during the first second of boot.
                ld      hl,ZB_HOST_SIG*256  ; marks zerobas BASIC as the host, for the disk ROM
                ld      (ZB_HOST-1),hl      ; (before the scan runs its INIT), and there is no RAM disk yet
                ld      a,':'
                ld      (KBFMIN),a          ; the `:` SAVTXT names when a typed line begins, as MS-BASIC keeps it
                ld      (ENDPRG),a          ; and four zeros: a line with nothing on it
                call    sub_first           ; SCNCNT := 1
                ; The scan for other ROMs, C-BIOS's: the ROMs at $4000 and $8000 in slots 1 to 3, their INIT and their
                ; entries in SLTATR; from MSX2+ on those in the rest of slot 0 first, where the music ROM is.
                ; A cartridge's INIT finds the cursor on row 15, as on the VG-8020 and the CF-3300.
                ld      a,15
                ld      (CSRY),a
    IF VDP = V9958
                call    search_roms_rest
    ELSE
                ld      hl,EXPTBL + 1
                ld      a,1
                call    search_roms_lp
    ENDIF
                call    trap_init           ; what an INIT or the RAM left must not look like an armed trap
                ei
                ; The program starts above BOTTOM, which a cartridge's INIT raises to keep RAM for itself.
                ; Evidence: probes/basic/basic_probe_cartclaim.py.
                ld      hl,(BOTTOM)
                ld      (hl),b              ; the 0 before the first line (trap_init leaves B = 0)
                inc     hl
                jr      ie_go               ; (over ERROR's pinned entry)
                ; ERROR, MS-BASIC's published error entry: E = the code, page 1 =
                ; BASIC. A Disk BASIC handler raises its errors through it.
                ; Evidence: MSX2 Technical Handbook ch. 2; measured on the VG-8020.
                ; zerobas's raise_error takes A: zb_error (basic/files.asm) moves it.
                ; Evidence: evidence/AE_fbkill_err.out.
; DRAW and PLAY's parts here
    IF NOT DEFINED MSX2_BASIC
MCL_PART        defl    23
                include "basic/mcl.asm"
    ELSE
MCL_PART        defl    18
                include "basic/mcl.asm"
    ENDIF
                ds      $406F - $, $00
error_ent:      jp      zb_error            ; $406F
ie_go:
                ld      (TXTTAB),hl         ; new_prog keeps the base it finds
                call    new_prog_quiet      ; empty stored program; no H.STKE yet -- it
                                            ; comes after the banner
                call    hrunc               ; the cold start's H.RUNC, after the scan (as the VG-8020)
                jp      boot_lay            ; no disk ROM took the hand-over: main's own start (basic/basicrom.asm)
                ; READYR, MS-BASIC's published warm start: back to the prompt from
                ; anywhere, the stack rebuilt. A disk ROM's ^C under Disk BASIC
                ; leaves a program through it, and so does ours (disk/kernel.asm).
                ; Evidence: MSX2 Technical Handbook ch. 2; a disk ROM's ^C, measured on the CF-3300.
                ; Evidence: evidence/AE_f37dbufin_fix1.out.
; DRAW and PLAY's parts here
    IF NOT DEFINED MSX2_BASIC
MCL_PART        defl    33
                include "basic/mcl.asm"
    ELSE
    IF MODEL_MSX != MODEL_MSXTR
MCL_PART        defl    40
                include "basic/mcl.asm"
    ENDIF
    ENDIF
; pch_grp: C = the byte. SCREEN 0 and 1 are Illegal function call here, at PRINT #, not at the OPEN. Everything else is the
; BIOS's GRPPRT, as on the references, the CHR$(1) before a graphic character too.
pch_grp:
                ld      a,(SCRMOD)
                cp      2
                jp      c,err_illegal
                ld      a,c
                jp      $008D               ; GRPPRT
                ds      $409B - $, $00
readyr:         jp      repl                ; $409B
; init_ceil -- the start-up's second half, $7D31's routine: MS-BASIC's version line and the function-key line, which a disk
; ROM's hand-over calls (CALBAS) before its own banner. HIMEM stays as it is, $F380 or what a disk ROM or a cartridge left.
init_ceil:
                call    mem_boot            ; the layout below it
    IF DEFINED MSX2_BASIC
                ld      ix,$0189            ; SETSCR: the screen as SET SCREEN keeps it, the key line, the version
                call    $015F               ; EXTROM
                jp      show_free
startup_screen:
                ld      ix,$0185            ; SDFSCR: the screen as SET SCREEN keeps it
                jp      $015F
    ELSE
                ld      hl,banner_text
                call    show_title          ; startup header lines
                jp      DSPFNK
    ENDIF
; boot_main -- the start-up when H.RUNC returned (no disk ROM, or one that leaves the hand-over to BASIC because
; there is a cartridge with a BASIC program): that program, on the screen as it is, and only without one H.STKE,
; the title and the prompt.
; Evidence: evidence/bootorder_probe.out.
boot_main:
    IF DEFINED MSX2_BASIC
                ld      a,12                ; an MSX2 starts the program on an empty screen
                rst     $18                 ; OUTDO
    ENDIF
                call    brom_run            ; RUN a cartridge's BASIC program (does not return)
    IF DEFINED TURBOR_BASIC
                ld      a,$82               ; that runs on the Z80, and all else on the R800, in DRAM mode
                call    $0180               ; CHGCPU. Evidence: evidence/trbasiccpu.out
    ENDIF
                call    hstke
    IF NOT DEFINED MSX2_BASIC
                call    STARTUP_SCREEN
    ENDIF
                call    init_ceil
                jp      repl
; boot_run -- $4173's routine, where a disk ROM's hand-over jumps after its banner (page 1 = main, the line it
; wrote at BUF+10): the stack from STKTOP, H.STKE (MemMan's message lands there), then the hand-over line
; (AUTOEXEC.BAS) and the prompt.
; Evidence: docs/archive/disk/disk-basic-hooks.md "The hand-over at boot", evidence/AE_zbnms_boot.out.
boot_run:
                ld      sp,(SAVSTK)
                call    hstke
                call    autoexec_run        ; the hand-over's RUN"AUTOEXEC.BAS (cload.asm)
                jp      repl                ; read/eval loop (never returns)

; --- is_letter: CF set if A is 'A'..'Z' or 'a'..'z' (A preserved) ----------
is_letter:
                cp      'A'
                ccf
                ret     nc
                cp      'Z'+1
                ret     c
                cp      'a'
                ccf
                ret     nc
                cp      'z'+1
                ret

; --- req_letter: skip spaces, then demand an identifier-start letter --------
; Shared by DIM, ERASE, DEF FN, FIELD, the disk string-variable parse, INPUT,
; SWAP's two operands, FOR and READ.
;   in:  HL = cursor.  out: A = the letter, HL on it, CF set. Does not return
;        when the byte is not a letter: err_syntax owns that exit.
; `ret c / jp err_syntax` keeps the caller's flags exactly as an open-coded
; `jp nc,err_syntax / ret` would: CF set, A the letter, HL the cursor. The extra
; return address costs nothing on the failing path: err_syntax never returns, and
; both its arms reset SP (the trap arm in raise_error_hl, the abort arm through
; fre_abort_low).
; Evidence: docs/spec-ngram.md.
req_letter:
                call    skip_spaces
                call    is_letter
                ret     c                   ; a letter: hand it back untouched
                jp      err_syntax          ; not a letter: the statement aborts


; --- req_lineno: a line number is required at the cursor --------------------
; Shared by RESUME <line> (ex_resume, below), GOTO, GOSUB (ex_gosub,
; program.asm) and ON ERROR GOTO (ex_on_error, program.asm).
;   in:  A = the token at HL. Every caller already has it -- three from their own
;        `call skip_spaces`, and RESUME from the `cp NEXT_TOKEN` above its site.
;   out: BC = the line number (LE), HL past the whole $0E operand.
; The bail never returns: err_syntax falls into raise_error, which resets SP from
; SAVSTK, so no `ret` depth can change behind the `call`.
req_lineno:
                call    is_lref             ; $0E or $0D (below)
                jp      nz,err_syntax
                ; falls into lref_bc
; --- lref_bc: the line number a line reference names ------------------------
; in: HL -> a $0E or $0D token (is_lref said so). out: BC = the line number, HL
; past the 3-byte reference, A = the token.
; $0D is the reference's own post-run form: the VG-8020 rewrites `$0E <number>`
; into `$0D <pointer>` in place the first time a jump runs (GOTO 10's operand
; reads 14 / 10 before RUN, 13 / $8000 after; the pointer is the byte before the
; target line). A BASIC ROM cartridge can carry them too. The line number sits at
; pointer + 3 (the target's link is pointer + 1, its number + 3). jump_line, below,
; writes them.
lref_bc:
                ld      a,(hl)
                inc     hl
                ld      c,(hl)
                inc     hl
                ld      b,(hl)
                inc     hl
                cp      LINEADDR_TOKEN
                ret     nz                  ; $0E: BC is the number
                push    hl
                ld      h,b
                ld      l,c
                inc     hl
                inc     hl
                inc     hl                  ; HL = pointer + 3: the target's number
                ld      c,(hl)
                inc     hl
                ld      b,(hl)
                pop     hl
                ret
; --- is_lref: Z iff A is a line reference token, $0E (a number) or $0D (a
; pointer); A preserved.
is_lref:
                cp      LINENO_TOKEN
                ret     z
                cp      LINEADDR_TOKEN
                ret

; --- req_operand: a value is required at the cursor -------------------------
; PLAY's strings, PRINT USING's format and values, and SCREEN's arguments ask with it.
;   in:  HL = cursor.
;   out: A = the token, HL on it, so every caller's following `cp ','` reads the
;        same byte and re-sets its own flags. Does not return when the slot is
;        empty: err_missop owns that exit (ERR 24).
; Evidence: tools/ngram_sweep.py.
req_operand:
                dec     hl
                rst     $10
                ret     nz
                jp      err_missop

STMT_TABLE_ROWS equ     LOCATE_TOKEN - END_TOKEN + 1   ; the dense keyword-token range $81..$D8, one dw row each

; --- skip_comma: Z when a comma is next, and HL goes behind it --------------
; Blanks in front of it are skipped, comma or not. NZ: A = the character there. Clobbers A.
skip_comma:
                dec     hl
                rst     $10
                cp      ','
                ret     nz
                inc     hl
                ret

; --- upcase: fold A to uppercase if it is 'a'..'z' -------------------------
; Preserves BC/DE/HL. Entered only by `call`, leaves only by `ret`, emits no data
; and no `jr` or `djnz` crosses its boundary, so it is position-independent.
upcase:
                cp      'a'
                ret     c                   ; below 'a'
                cp      'z'+1
                ret     nc                  ; above 'z'
                sub     $20
                ret
; --- record_errline: ERRLIN := the line, ERRTXT := the statement, for ERL and RESUME -------
; ERRLIN is $FFFF for a typed line, as CURLIN is. A stored line is also `.` (DOT) from here on, for a trapped
; error too, and the place CONT goes on at; a typed one leaves both alone (docs/spec-basic-dotline.md §2
; R-DOT3c). Clobbers A, DE, HL.
; seterr_rec = set_errflg (A = the code), then falls in.
; Evidence: evidence/runcells_probe.out.
seterr_rec:
                call    set_errflg
record_errline:
                ld      hl,(CURLIN)
                ld      (ERRLIN),hl
                ld      a,h
                and     l
                inc     a
                jr      z,rel_txt
                ld      (DOT),hl
rel_txt:
                ld      hl,(SAVTXT)
                ld      (ERRTXT),hl
                jp      cont_record
; is_direct: Z = the running line was typed (CURLIN = $FFFF). Clobbers A.
is_direct:
                push    hl
                ld      hl,(CURLIN)
                ld      a,h
                and     l
                inc     a
                pop     hl
                ret
                include "basic/tapehead.asm"
; MS-BASIC's run-the-hand-over-line location, a disk ROM's H.RUNC handler's last jump (interp.asm boot_run).
; DRAW and PLAY's parts here
    IF NOT DEFINED MSX2_BASIC
MCL_PART        defl    44
                include "basic/mcl.asm"
    ELSE
MCL_PART        defl    35
                include "basic/mcl.asm"
    ENDIF
                ds      $4173 - $, $00
                jp      boot_run            ; $4173
; --- pop_exec: the end of a statement whose cursor is on the stack. stmt_ret: the end of any other.
pop_exec:
                pop     hl
stmt_ret:
                ret

; --- exec_stmt: walk the line, dispatching each statement -----------------------
; in: HL = token buffer (0x00-terminated). Statements are separated by ':'.
; Entered by a jump, with the stack at SAVSTK: a line's end goes on at rp_ran (basic/program.asm).
; A handler ends with a `ret`, HL on the `:` or the line's end: the word on the stack is exec_stmt. The references
; have NEWSTT there (evidence/progflow_probe.out, H.GONE).
exec_stmt:
                call    H_NEWS
es_typed:                                   ; a typed line's first statement: no H.NEWS, as on the references
                ; HL is where the statement ended, or on a `:` or a line's end byte. The STOP / CTRL-STOP latch and the
                ; traps are looked at here, between two statements, as on the references. Each is reached by a `call`, so it
                ; sees the stack exec_stmt was called with ; a break drops that one frame. A press that goes to a STOP trap
                ; fires at the next boundary.
                ; Evidence: docs/decision-missing-class-slicing.md §4, evidence/trapstmt_run.out.
                ld      a,(INTFLG)
                or      a
                jp      nz,es_bl            ; basic/cload.asm
                ld      a,(TRAPPEND)
                or      a
                call    nz,es_trap          ; basic/traps.asm; may not return
es_next:
                ; A statement does its work and returns ; whether it ended there is looked at once, here. `A=1 B=2` sets A
                ; and is then a Syntax error. Evidence: evidence/stmtend_probe.out.
                dec     hl
                rst     $10
                jp      nz,err_syntax
                ; SAVTXT is the boundary in front of the statement, where RESUME goes back to. A THEN or ELSE clause keeps
                ; the IF's. Evidence: docs/spec-basic-stmtpend.md.
                ld      (SAVTXT),hl
                or      a
                jr      nz,es_stmt
                inc     hl                  ; a line's end: the next line's link. 0 is the program's end, or a typed line's
                ld      a,(hl)
                inc     hl
                or      (hl)
                jp      z,rp_end
                inc     hl
                ld      e,(hl)
                inc     hl
                ld      d,(hl)
                ld      (CURLIN),de
                ld      a,(TRACEFLAG)
                or      a
                call    nz,trace_line       ; TRON prints every line that is entered, a RESUME to its start too
es_stmt:                                    ; HL is in front of a statement: on a `:`, a line's number, THEN or ELSE
                rst     $10
                ld      de,TEMPPOOL         ; no temporary string lives past its statement
                ld      (TEMPPT),de
                ld      de,exec_stmt        ; where a statement's `ret` goes
                push    de
                ret     z                   ; an empty statement: no hook
                call    H_GONE              ; HL on the statement's first character, A = it. The A that comes back is
                                            ; the word that is done, whatever its flags: a handler may turn a
                                            ; character into a token. Evidence: evidence/goneword_probe.out.
                ; A statement is entered with HL on the first character behind its word, A = that character, CHRGTR's
                ; flags (Z: the statement ends there, C: a digit) and C = its token. An assignment has no word: HL is on
                ; its first letter. Evidence: evidence/subentry_probe.out.
                ld      c,a
                sub     END_TOKEN
                jr      c,es_noword
                cp      STMT_TABLE_ROWS
                jp      nc,ex_ff_stmt
                ; The rows never cross a page (basic/field.asm asserts it), so the row's address needs no 16-bit add.
                add     a,a
                add     a,low stmt_table
                ex      de,hl               ; DE = the text
                ld      l,a
                ld      h,high stmt_table
                ld      a,(hl)
                inc     l
                ld      h,(hl)
                ld      l,a                 ; HL = the statement's address
                ld      a,h
                cp      high $FD9A
                jr      c,es_go
                ld      bc,err_illegal       ; a hook: a disk ROM drops this word and does the statement. No disk ROM:
                push    bc                  ; Illegal function call
es_go:
                push    hl
                ex      de,hl
                rst     $10
                ret
es_noword:
                ld      a,c
                cp      '_'
                jp      z,ex_call_us        ; _name is CALL name
; --- ex_let: variable assignment  <var> = <expr> --------------------------
; The name may be multi-character (significant to 2 chars; see vars.asm). A
; `$`-suffixed name (A$) is a string variable: the RHS is a string operand (a
; "literal" or another string variable) -- see ex_let_str. Numeric vars keep the
; integer path.
; The target is created before the right side is evaluated, as on the VG-8020
; (`X=FRE(0)` with X new sees the entry already allocated). The one lookup,
; var_alloc_or_find (find-or-create), runs here before eval, and its entry
; pointer rides the stack across the right side, so the store is var_store_at's
; direct write and never looks again.
; The pointer stays valid across the right side: a scalar entry's address moves
; only if something is inserted below it or the region's base moves.
; var_alloc_or_find inserts only at ARYTAB, the scalar region's end;
; entries are never deleted; the base is VARTAB, which no expression moves.
; Nothing in an expression creates a scalar (VARPTR and variable reads find, an
; FN call's formals live in PARM1); only statements do (LET, FOR, READ/INPUT
; targets, SWAP, DEF FN). An auto-DIM grows the array region above ARYTAB, and
; the string GC moves bodies, never entries. (ex_let_arr's element sits above
; ARYTAB and keeps its own offset correction.)
; Nothing undoes the early create: an error raised by the right side leaves the
; target standing with its zero value, as on the reference.
; Evidence: evidence/letnew_probe.py, evidence/letnew_run.out.
ex_let:                                     ; LET, or no word at all
                call    req_letter          ; `LET TIME=5` and `LET VDP(0)=2` are Syntax errors, as on the references
                call    ptr_get
; let_val: `=` and the value into the target at DE, of type A. HL = the cursor, in and out. FOR's start value too.
let_val:
                push    de                  ; [the target]
                push    af                  ; [the target][its type]
                rst     $08
                db      EQ_TOKEN
                call    eval_any
                pop     af
                ex      (sp),hl             ; HL = the target, [cursor]
                cp      DEFTBL_STR
                jr      z,elt_str
                ld      b,a
                rst     $28
                jp      z,err_type
                ld      a,b
                call    var_store_val       ; in the target's own type; Overflow is raised with nothing written
                pop     hl
                ret

ex_end:
                ; END is a run stop, so it records a CONT resume point like every
                ; other one. The position is the token right after END, i.e.
                ; mid-line: `10 END:PRINT"[9]"` + RUN + CONT prints [9] and then
                ; falls through to the next line (docs/spec-basic-cont-record.md
                ; §2.1, §3.2).
                ; Evidence: `END 1` is ERR 2 on the VG-8020.
                ; `END 1` is a syntax error, so the statement must end here; HL
                ; then sits on the ':' / end, the same resume position.
                jp      nz,err_syntax
                call    cont_record         ; (basic/program.asm; run mode only)
                ; END terminates the run, so the handler context dies with it: after
                ; a handler ENDs the run, the next error traps afresh and a direct
                ; RESUME answers "RESUME without error" (docs/spec-basic-oneflg-
                ; reset-scope.md §2, §4). STOP does not come through here (it
                ; dispatches to ex_stop) and keeps the flag, so CONT can resume
                ; inside the handler after a Break.
                xor     a
                ld      (ONEFLG),a
                call    fch_close_all       ; END closes the files; running off the program's end does not
                jp      repl        ; the run stops
; --- REM, ' and DATA: on to the line's end byte, or to DATA's `:` outside quotes. Run or skipped (tok_skip), it is the same text.
; The bytes decide, as on the VG-8020: a 0 inside a REM ends the line there. BC and DE kept.
ex_rem:
                push    bc
                xor     a
                ld      b,a
                ld      c,a
                cpir
                dec     hl
                pop     bc
                ret
dat_str:
                call    tsk_str
ex_data:
                ld      a,(hl)
                or      a
                ret     z
                cp      COLON
                ret     z
                inc     hl
                cp      '"'
                jr      z,dat_str
                jr      ex_data
elt_str:
                call    str_only            ; a number: Type mismatch
                call    let_ref_at          ; by reference when the bytes are in the program, else a copy
                pop     hl
                ret
; MS-BASIC's relink location: a disk ROM's BINL calls it (CALBAS) once the program is loaded and VARTAB (the
; program's end) set; every line's link is rebuilt.
; DRAW and PLAY's parts here
    IF NOT DEFINED MSX2_BASIC
MCL_PART        defl    50
                include "basic/mcl.asm"
    ELSE
MCL_PART        defl    47
                include "basic/mcl.asm"
    ENDIF
                ds      $4253 - $, $00
ms_linker:                                  ; $4253
                jp      relink

; --- skip_spaces: advance HL past spaces, TABs and LFs ---------------------
; The VG-8020 skips all three between the words of a program: a listing written in an
; editor may be indented with TABs. A = the byte there, with `cp ' '`'s flags.
; Evidence: evidence/rst_scout.py, evidence/tabs.out.
skip_spaces:
                ld      a,(hl)
                cp      10+1
                jr      c,sks_low
sks_cp:
                cp      ' '
                ret     nz
sks_inc:
                inc     hl
                jr      skip_spaces
sks_low:
                cp      9
                jr      nc,sks_inc
                jr      sks_cp

; --- stmt_bare_end: "did this statement end right here?" --------------------
; in:  HL on the statement's own token.  out: Z iff the statement ends (end of
;      line or ':'), HL past the token and past any spaces, A = the byte there.
; The caller keeps its own branch on Z.
; Evidence: docs/spec-basic-error-handling.md §S1.
; --- fre_abort_low -------------------------------------------------------------
; The abort funnel (basic/arrays.asm) ends the run and emits the fresh-line and
; prints; the shared error sites in interp.asm/program.asm jump to it.

; --- raise_error_forced: like raise_error but always aborts, never traps ---
; Used where there is no error context to resume from, so re-entering ONELIN's
; handler would be wrong even if one is armed: "RESUME without error" (ERR 22).
; raise_error's ONEFLG==0 trap decision would re-trap here (ONELIN can be
; non-zero, a handler armed but not active, while ONEFLG is 0).
; in: A = MSX ERR code. Clobbers A, DE, HL.
; Evidence: docs/spec-basic-error-handling-s2b-packet.md §5.4.
ex_resume_noerr:                    ; ERR 22 entry, falls through into raise_error_forced
                ld      a,22
raise_error_forced:                          ; reached only via ex_resume_noerr, A=22
                call    seterr_rec          ; set ERR and record ERL
ra_abort:
                ; An untrapped abort is a run stop too; record_errline has recorded the failing statement
                ; for CONT: `10 PRINT"[7]":B=ASC("")` + RUN + CONT re-raises `Illegal function call in 10`
                ; and does not reprint [7] (docs/spec-basic-cont-record.md §2.1, §3.4).
                ; Back to text mode before the message: an untrapped error in
                ; SCREEN 2 would otherwise print into the bitmap, and only the
                ; prompt would return to text. txt_mode is the prompt's own rule
                ; (nothing in SCREEN 0/1); a trapped error never reaches this
                ; label, so a handler keeps its graphics mode.
                ; Evidence: the VG-8020 shows the message on the text screen.
                call    txt_mode
                call    hstke                ; an untrapped error, once
                jp      fre_abort_low
                                             ; fre_abort_low) so the forced abort records a
                                             ; resume point too: `10 RESUME`, RUN, CONT
                                             ; re-raises `RESUME without error in 10`


; --- ex_error: ERROR n statement ----------------------------------------------
; The argument's domain is 1..255 (as the VG-8020): 0, >255 and negative values all
; raise ERR 5, so the full evaluated value is tested, not just its low byte:
; D<>0 (>= 256 or negative) OR E==0 -> A=5. In range -> A=E. The code's text: basic/errtext.asm.
; Clobbers A, DE, HL.
; The order is three shared helpers, as the VG-8020: the expression's own fault
; first (`ERROR "A"` 13, bare `ERROR` 24, `ERROR 70000` 6), then the byte range
; (`ERROR 300,1` / `ERROR -1,1` 5), then the statement end (`ERROR 1,1` 2), and only
; then value 0 -> 5. eval_byte_arg + stmt_must_end are the first three stages.
; Evidence: docs/spec-basic-error-handling-s2a-packet.md §3/(g).
; Evidence: evidence/errorarg_run.out.
ex_error:
                call    eval_byte_arg   ; E = 0..255: 13 / 24 / 6 / 5 raised here
                call    stmt_must_end       ; anything after it -> ERR 2 (DE survives)
                ld      a,e
                or      a
                jp      z,err_illegal
; --- raise_error: the dispatcher (docs/spec-basic-error-handling-s2b-packet.md §5.1) ---
; in: A = MSX ERR code (1..23). Never returns to its caller.
; Records ERR/ERL (ERRFLG/ERRLIN, sysvars.inc), then decides trap vs abort:
; ONELIN==0 (no handler) or ONEFLG!=0 (already inside a handler with no RESUME
; yet -> forced abort with the inner message) fall to ra_abort, the abort body
; (fre_abort_low, basic/arrays.asm: the text, the screen, fresh-line
; if mid-line, print the message, and in run mode " in <line>"). Otherwise the
; trap is taken: reset SP to the run-loop-clean SAVSTK anchor (the trap fires from
; arbitrary call depth; this must precede the jump), capture the erroring
; statement's context (record_errline: ERRLIN and ERRTXT) for a later
; RESUME, then go on (go_line) at ONELIN's line.
; ONELIN stores the handler line's LINK address (as find_line_bc returns it).
; Clobbers A, DE, HL (and SP, on the trap path only).
raise_error:
                ei                          ; from the low region an error comes through CALLF, which turns them off
                call    set_errflg          ; the hook, then ERR
                ; Evidence: `LPRINT "A[";1/0` measured on the VG-8020.
                ; An error ends a partial printer line, trapped or not:
                ; `LPRINT "A[";1/0` puts CR/LF on the printer before the handler's
                ; own output. A is reloaded below.
                ; Evidence: evidence/lpterrnl_run.out.
                call    lpt_flush
                call    scr_plain           ; a message or a handler's PRINT goes to the screen, not on in the file
                ; A fault inside an FN body must not leave the shadow frame
                ; standing. Nothing unwinds fn_leave here (SP is reset outright),
                ; so a stale PRMLEN would leave later references to a formal's
                ; name reading a dead slot. Free of register cost: record_errline
                ; clobbers A anyway and rerr_msg below reloads it from (ERRFLG).
                ; Evidence: evidence/deffn_knives.py.
                call    fn_none             ; (the saved ones went with the stack)
                call    record_errline
; --- raise_again: the trap decision, ERRFLG and ERRLIN already set. `ON ERROR GOTO 0` inside a handler
; raises the error that entered it again and enters here: ERR and ERL stay the original ones. The trap is taken
; if a handler is armed (ONELIN <> 0) and none is running (ONEFLG = 0).
raise_again:
                ld      de,(ONELIN)          ; DE = handler line LINK addr (kept to the end)
                ld      a,d
                or      e
                jr      z,ra_abort           ; no handler armed
                ld      a,(ONEFLG)           ; tested SECOND: the trap arm leaves with
                or      a                    ;
                jr      nz,ra_abort          ; inside a handler, no RESUME -> forced abort
                ex      de,hl                ; HL = the handler's line
                ld      a,$FF                ; as the references store here
                ld      (ONEFLG),a           ; inside a handler now
                jp      go_line

; --- ex_resume: RESUME / RESUME 0 / RESUME NEXT / RESUME <line> ------------
; ONEFLG=0 (no active trap) -> "RESUME without error"
; (ERR 22) via raise_error_forced, not raise_error (see its header).
; Otherwise clears ONEFLG and goes on at go_stmt, or for RESUME <line> at go_line, as GOTO does.
; Clobbers A, BC, DE, HL.
ex_resume:
                ld      a,(ONEFLG)
                or      a
                jr      z,ex_resume_noerr   ; if pasmo says "Relative jump out of
                                            ; range" here, use `jp`
                xor     a                   ; RESUME resets ERR to 0 (ERL is kept, as
                ld      (ERRFLG),a         ; the VG-8020, all four forms). Only on the
                                            ; trap-active path, so ex_resume_noerr is
                                            ; untouched; a malformed RESUME still aborts
                                            ; with ONEFLG intact (raise_error re-sets its
                                            ; own code)
                ; RESUME does not write `.` (DOT): an ordinary RESUME leaves `.` on
                ; the erroring line.
                ; Evidence: `.` after RESUME measured on both references.
                dec     hl
                rst     $10                 ; Z iff the statement ends here
                jr      z,res_same
                cp      NEXT_TOKEN          ; RESUME NEXT
                jr      z,res_next
                push    hl
                call    req_lineno          ; RESUME <line> / RESUME 0 -- BC = the line
                pop     hl
                ld      a,b
                or      c
                jr      z,res_same          ; RESUME 0 == RESUME
                ; Look the line up first, then leave the handler: a missing line must
                ; raise ERR 8 from inside the active handler, untrapped (as the
                ; VG-8020), otherwise the still-armed trap would catch it and loop
                ; for ever.
                call    jump_line
                xor     a
                ld      (ONEFLG),a
                jp      go_line
; res_next: RESUME NEXT -> the end of the erroring statement: its `:` or the line's end byte, from where the
; run loop goes on by itself, the program's end and a typed line included.
; Evidence: evidence/resnextlast_measure.out, probes/basic/basic_probe_resnext.py.
res_next:
                call    res_ctx             ; HL = the separator before the statement: a `:`, or the end byte
                ld      a,(hl)              ; before the line, with the link and the number behind it
                inc     hl
                or      a
                jr      nz,rsn_scan
                inc     hl
                inc     hl
                inc     hl
                inc     hl
rsn_scan:
                call    skip_stmt_tail
                jr      res_setptr
; --- res_ctx: leave the handler and restore the erroring statement's context -
; ONEFLG := 0, CURLIN := ERRLIN, HL := ERRTXT, the separator before the statement. Clobbers A, HL.
; Shared with `ON ERROR GOTO 0` inside an active handler, which needs the identical
; restore before it re-raises: the erroring line is reported, not the handler's, and
; a later CONT resumes at the erroring statement.
; Evidence: docs/spec-basic-onerr0.md §4.2; docs/onerr0-msx1-characterization.md (rows r.line, k.cont).
res_ctx:
                xor     a
                ld      (ONEFLG),a
                ld      hl,(ERRLIN)
                ld      (CURLIN),hl
                ld      hl,(ERRTXT)
                ret
res_same:                                   ; RESUME / RESUME 0 -> re-run the erroring
                call    res_ctx             ; statement; falls through to res_setptr
res_setptr:
                jp      go_stmt

; --- ex_goto: GOTO <line> --------------------------------------------------
; The target is the line-number reference $0E,<lineno LE> (the tokeniser emits
; this for a number after GOTO/THEN); IF ... THEN <line>, RETURN <line> and ON ... GOTO come here too.
; HL on it.
ex_goto:
                call    jump_line
                jp      go_line
; --- jump_line: the line a jump goes to ------------------------------------
; in: HL on the line reference. out: HL = the line (its link field). No reference is
; ERR 2, a line that is not there ERR 8.
; The first time, the number in the program becomes the address of the byte before the
; line, so that the jump needs no search from then on; PTRFLG says that there are such
; addresses. The line editor turns them all back before it moves a line, RENUM before
; it starts and a tokenised SAVE before it writes (lines_to_numbers, basic/linerefs.asm). Only a jump that is
; taken does this: RESTORE and the ON ... GOSUB of a trap look their line up.
; Evidence: evidence/lineptr2_probe.out.
jump_line:
                ld      a,(hl)
                call    is_lref
                jp      nz,err_syntax
                cp      LINEADDR_TOKEN
                inc     hl
                ld      c,(hl)
                inc     hl
                ld      b,(hl)
                jr      z,jl_addr
                push    hl                  ; [the operand's high byte]
                call    goto_find
                ld      b,h
                ld      c,l
                dec     bc
                pop     hl
                ld      (hl),b
                dec     hl
                ld      (hl),c
                dec     hl
                ld      a,LINEADDR_TOKEN
                ld      (hl),a
                ld      (PTRFLG),a
jl_addr:
                ld      h,b
                ld      l,c
                inc     hl
                ret
; goto_find: BC = a line number -> HL = that line; a line that is not there is ERR 8.
goto_find:
                call    find_line_bc
                ret     c
err_noline:
                ld      a,8                 ; Undefined line number
                jp      raise_error

; raise_error, which sets ERRFLG.

; --- ex_if: IF <expr> THEN <clause> [ELSE <clause>] ------------------------
; A clause is either a line number (implicit GOTO) or statements. The condition is
; true when the expression is non-zero.
ex_if:
                call    eval                ; DE = condition, HL after expr
                ; Float truthiness: any nonzero float is true (`IF .5 THEN` takes the
                ; true branch), so a float condition must not be judged by the
                ; truncated DE (.5 -> 0). For a real number DE := FAC's lead byte
                ; twice, which is 0 only for the value 0.
                rst     $28
                jp      m,exif_truth_ok
                ld      a,(FAC)
                ld      d,a
                ld      e,a
exif_truth_ok:
                ld      a,(hl)
                cp      GOTO_TOKEN          ; `IF <expr> GOTO ...` is `IF <expr> THEN ...`:
                jr      z,if_then           ; a line number after GOTO jumps, anything
                                            ; else runs as THEN's statements (`IF 1 GOTO
                                            ; PRINT"X"` prints X; `IF 1 GOTO` alone is
                                            ; fine); a bare GOTO statement is still ERR 2
                                            ; Evidence: `IF <expr> GOTO` measured on the VG-8020.
                                            ; Evidence: evidence/ifgoto_run.out.
                cp      THEN_TOKEN
                jp      nz,err_syntax
if_then:
                ld      a,d                 ; condition true?
                or      e
                jr      z,if_false
if_clause:                                  ; HL on THEN, GOTO or ELSE
                rst     $10
                call    is_lref
                jr      z,ex_goto           ; a line number: GOTO
                dec     hl
                pop     de                  ; the IF's exec_stmt
                jp      es_stmt             ; a clause: the boundary was the IF's
; A false IF: on to its ELSE, over quotes, REM, DATA and numbers. Every IF on the way takes one ELSE for itself:
;   B=9 : IF 0 THEN IF 1 THEN B=1 ELSE B=2                gives 9
;   B=9 : IF 0 THEN IF 1 THEN B=1 ELSE B=2 ELSE B=3       gives 3
; Without one the line is done. Evidence: nested-IF rows measured on both references.
if_false:
                ld      b,0                 ; the IFs on the way
ifs_lp:
                ld      a,(hl)
                or      a
                ret     z
                cp      ELSE_TOKEN
                jr      nz,ifs_if
                dec     b
                jp      m,if_clause         ; ELSE <line> is GOTO, else <statements>
                jr      ifs_step
ifs_if:
                cp      IF_TOKEN
                jr      nz,ifs_step
                inc     b
ifs_step:
                call    tok_skip
                jr      ifs_lp
ex_else:                                    ; an ELSE behind a THEN clause that ran: skip the rest of the line
                ld      c,0
tok_skip_to:                                ; C = the terminator token
                ld      a,(hl)
                or      a
                ret     z                   ; end of line
                cp      c
                ret     z                   ; terminator found
                call    tok_skip
                jr      tok_skip_to

; --- skip_stmt_tail: advance HL to this statement's ':' or EOL --------------
; `GOSUB <line> ZZ` is accepted and the tail is never executed; the resume point is
; after the statement (not after the line): `GOSUB 100 ZZ:A=A+10` still runs the
; `:` statement.
; It preserves BC because BC is the branch target (req_lineno returns
; the target line there), and tok_skip_to takes its terminator in C.
;   in:  HL -> the rest of the statement.   out: HL on ':' or the 0 terminator.
;   clobbers A (tok_skip's own; HL is the point).
; Evidence: `GOSUB <line> ZZ` is accepted on both references.
skip_stmt_tail:
                push    bc
                ld      c,COLON
                call    tok_skip_to
                pop     bc
                ret


; --- tok_skip: advance HL past one token, including its operand bytes ------
; Keeps BC and DE.
tok_skip:
                ld      a,(hl)
                inc     hl
                cp      ' '
                jr      c,tsk_low
                cp      '"'
                jr      z,tsk_str
                cp      REM_TOKEN
                jp      z,ex_rem
                cp      DATA_TOKEN
                jp      z,ex_data
                inc     a                   ; $FF: a function's token behind it
                ret     nz
tsk1:
                inc     hl
                ret
; The numbers: $0B to $0E two bytes behind the token, $0F one, $1C two, $1D four, $1F eight; the digits $11 to $1A none.
tsk_low:
    IF OCT_TOKEN != $0B || HEX_TOKEN != $0C || LINEADDR_TOKEN != $0D || LINENO_TOKEN != $0E || INT1_TOKEN != $0F || INT2_TOKEN != $1C || SNG_TOKEN != $1D || DBL_TOKEN != $1F
                db      TOK_SKIP_COUNTS_BY_THE_NUMBER_TOKENS_VALUES
    ENDIF
                cp      OCT_TOKEN
                ret     c
                cp      INT1_TOKEN
                jr      z,tsk1
                jr      c,tsk2
                sub     INT2_TOKEN-1
                ret     c
                add     a,a
                jr      tsk_n
tsk2:
                ld      a,2
tsk_n:
                inc     hl
                dec     a
                jr      nz,tsk_n
                ret
tsk_str:                                    ; behind a quote: past the next one, or to the line's end
                ld      a,(hl)
                or      a
                ret     z
                inc     hl
                cp      '"'
                jr      nz,tsk_str
                ret

; get_vram_arg: FAC -> DE = a VRAM address 0..16383, else abort (ERR 6 if >int16,
; ERR 5 if in-int16 but outside 0..16383 -- top two address bits set, incl. any
; negative). Serves VPOKE (statement) and VPEEK (function; see expr.asm). A/HL kept.
get_vram_arg:
                call    get_int16_checked
                ld      a,d
                and     $C0                 ; 0..16383 iff $0000..$3FFF (top 2 bits clear)
                ret     z
                jp      err_illegal
; --- the checked arguments: eval and the conversion ------------------------------
; An error in the argument itself comes before the conversion's: `WIDTH 70000+0*(1/0)` is error 11, not 6 (VG-8020
; and CF-3300). HL is on the character behind the argument, the value in DE; A is lost.
; Evidence: docs/spec-basic-str-domain.md §4, docs/spec-basic-evalchk.md §2.
eval_int16_checked:
                call    eval
; --- the shared Group-B checked-coercion leaves ------------------------------
; The int-argument statements/functions (STRING$/SPACE$/ON/WIDTH byte 0..255;
; VPOKE/VPEEK VRAM 0..16383) must raise the reference's Overflow (ERR 6, arg > int16)
; or Illegal function call (ERR 5, in int16 but out of the per-site range), not
; silently take a wrong low byte. A real number arrives in FAC and is
; converted here (fac_to_int_strict). They sit at the end of the file so
; they do not land between page 1's dense forward `jr`s and their targets
; (goto_resolve/ex_if).
;
; get_int16_checked: FAC -> DE = int16 (-32768..32767), raising ERR 6 past it. HL (the
; caller's token cursor) is guarded across the conversion. Clobbers A.
get_int16_checked:
                push    hl
                call    fac_to_int_strict   ; DE = int16, or raises Overflow
                pop     hl
                ret
; ms_posint -- MS-BASIC's $4756, the number at HL as 0..32767: DE = it, HL past it. A disk ROM's OPEN ,LEN= calls it.
; Negative: Illegal function call.
ms_posint:
                call    eval_int16_checked
                bit     7,d
                ret     z
                jp      err_illegal
; eval_pos_arg: eval + a 1..255 POSITION. MID$'s p and INSTR's p are 1-based, so 0 is
; rejected on top of get_byte_arg's rule (MID$("abc",0) raises).
eval_pos_arg:
                call    eval_byte_arg       ; A = E = 0..255 (or aborts)
                or      a
                ret     nz
                jp      err_illegal          ; p = 0 -> Illegal function call
; eval_byte_arg: eval + get_byte_arg's plain 0..255, the byte argument of every statement.
eval_byte_arg:
                call    eval
; get_byte_arg: FAC -> A = E = a byte 0..255, else abort (ERR 6 if >int16, ERR 5
; if in-int16 but >255 or negative -- high byte non-zero). Serves STRING$ (count
; and char code), SPACE$, ON n, WIDTH n, and the string engine via the leaves above.
; DE = the byte. Clobbers A.
;
; Its int16 stage accepts -32768..32767, not the |x| <= 32767 that
; fac_to_int_strict's header suggests: CHR$(-32768) raises Illegal function call and
; CHR$(-32769) raises Overflow on the VG-8020.
get_byte_arg:
                call    get_int16_checked
                ld      a,d
                or      a                   ; high byte set -> >255 or negative
                jp      nz,err_illegal
                ld      a,e
                ret
; conint_body -- CONINT ($521F) for code outside BASIC: the integer sits at DAC+2 (MS-BASIC's shape),
; where get_byte_arg reads DE; a float is converted by get_byte_arg and DE is overwritten.
conint_body:
                ld      de,(DAC+2)
                call    get_byte_arg
                jr      ms_byt_end
; ms_getbyt -- GETBYT ($521C)
ms_getbyt:
                call    eval_byte_arg
ms_byt_end:
                dec     hl
                rst     $10                 ; Z = the statement ends here
                ld      a,e
                ret
