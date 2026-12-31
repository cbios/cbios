; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; field.asm -- the main-ROM heads of the random-access record statements (FIELD,
; LSET, RSET, GET, PUT), and some code that shares this stretch of main page 1:
;   * ex_field, ex_lset / ex_rset, and the GET / PUT heads ex_get / ex_put (gp_common); each
;     calls its MS-BASIC hook, and the disk ROM's handler does the work;
;   * stmt_table, the statement dispatch table: one handler word per statement token,
;     in token order, indexed by exec_stmt;
;   * the code at the pinned addresses $72D4, $72E9 and $73AC
;     (tap_in, tap_read, basicint_run), with `ds` pads in front of each.
;
; MSX random-access files partition a channel's fixed record buffer into named
; string "fields"; GET reads a record into that buffer and PUT writes it back.
; FIELD declares the partitioning; LSET/RSET store a value into a field
; left/right-justified and space-padded; reading a fielded variable yields its
; current slice of the buffer.
;
; A string variable is a [len:1][ptr:2] descriptor in the unified variable chain
; (an array element slot has the identical 3-byte shape). FIELD writes each
; variable's own descriptor, [w][block+9+offset]: the channel's record lives at its
; block's +9 (FCH_HDRSZ), where disk.rom's record engine addresses it. The string GC
; leaves a descriptor whose pointer is outside the heap alone (basic/strspace.asm
; sg_inrange). The CF-3300 does the same (measured): after
; `FIELD #1,2 AS A$,3 AS B$`, A$ is [2][VARPTR(#1)+9] and B$ [3][VARPTR(#1)+11],
; 0 B of FRE spent. So:
;   * a READ of a fielded variable is an ordinary variable read;
;   * LSET / RSET are the non-FIELDed in-place store (docs/spec-basic-lrvar.md):
;     the target's own body at its own length, which is the record slice;
;   * MID$ writes the record, SWAP exchanges descriptors, `C$=A$` copies into the
;     heap and a plain `A$="Z"` moves A$ there.
;
; Clean-room: original code. Verb semantics (FIELD partitions a buffer; LSET left-
; justifies + space-pads, RSET right-justifies; a too-long value truncates from the
; right) follow the public MSX-BASIC language reference. Tokens are oracle-locked
; to the VG-8020 crunch (FIELD $B1, LSET $B8, RSET $B9). No disassembly. See
; basic/PROVENANCE.md §random-access records.
;
; The record I/O runs in the disk ROM (H.DGET's handler); what is here is GET / PUT's head. The record length
; is per file -- 256 by default (oracle: a CF-3300 PUT of one record makes a 256-byte file), or OPEN's
; `AS #n LEN=r`, which the disk ROM's H.NOFO parses. r is any length in 1..256; a record split across two sectors is
; read / written in two passes. Record N (1-based) occupies file bytes
; [(N-1)*reclen, N*reclen).
;
; Scope / documented divergences (PROVENANCE.md):
;   * LSET/RSET do not require a FIELDed target: a non-fielded one is overwritten
;     IN PLACE at its current length, space-padded and left/right-justified, a
;     longer source keeping its first len(target) bytes -- measured on the CF-3300,
;     docs/spec-basic-lrvar.md §1.
;   * assigning a fielded name with plain LET repoints its descriptor into the heap,
;     as the CF-3300 does (`A$="Z"` moves it to string space).
;   * field widths are 0..255: the CF-3300 accepts `FIELD#1,0 AS A$` and reports
;     LEN(A$) = 0 (docs/spec-basic-fldwidth.md §1). The domain is the disk ROM's
;     (GETBYT: ERR 5 outside 0..255).
;   * FIELD overflow past the RECORD LENGTH raises ERR 50. The bound is
;     the file's LEN and not a constant 256: the CF-3300 refuses a width of 200
;     FIELDed into a LEN=64 record (docs/spec-basic-fldwidth.md §6.5).
;   * record numbers: the disk ROM's (disk/fat.asm rnd_parse); a bare GET/PUT (no record number)
;     takes the NEXT record -- the channel's last one (LOC, the FCB row's +33) + 1.
;   * sparse / out-of-order PUT (writing record M before some earlier record exists)
;     leaves the skipped records' bytes undefined; in-order writes are well-defined.

; ===========================================================================
; An ARRAY ELEMENT as a FIELD / LSET / RSET target
; (docs/spec-basic-fldary.md §4.1/§4.2)
; ===========================================================================
; Both go through PTRGET (zb_ptrget below), which gives the address of the variable's or the element's value. FIELD writes the
; element's own descriptor, so an element needs no identity beyond its slot: an ARYTAB move carries the slot (and the pointer in
; it) along, an ERASE of a sibling slides it down with the rest (ary_erase), and a string GC leaves its out-of-heap pointer
; alone. A failed array resolve does not return (spec §5.3).

; ===========================================================================
; FIELD #f, w1 AS v1$, w2 AS v2$, ...
; ===========================================================================
; The body is the disk ROM's H.FIEL handler, which finds the statement from SAVTXT and leaves through NEWSTT,
; as KILL's does. Unclaimed, the cell's `ret` comes back here: Illegal function call, which the diskless
; VG-8020 answers to `FIELD` and to `FIELD#1,2 AS A$` alike (measured), before any parse.
; Evidence: evidence/fieldram_run.out.

; The code from here to the $73AC pin is laid out by tools/pin_plan.py with no pad.

; Code in front of a pin is placed to fill the gap to the pinned address exactly.

; ===========================================================================
; GET [#]f [, recno]   /   PUT [#]f [, recno]
; ===========================================================================
; The record I/O, `, recno` parse included, runs in the disk ROM's H.DGET handler, the reference's split as measured on the CF-3300: its main ROM raises
; "File not OPEN" with no hook entered, then enters $FE80 (H.DGET) with the record
; number not yet evaluated -- record 0 (5), 300 and -1 (55) all enter the hook
; first, so the disk side raises them. So main keeps what comes before that cell
; (the PUT SPRITE split, `#n`, the channel number's 5 / 59 / 52 and the mode class's
; 59 / 58 / 61) and crosses. `GET #1,0` on a CLOSED channel is therefore 59, the
; reference's order (its check is main's and comes first).
; The diskless answer is structural: no hook is reached without an OPEN disk channel
; of mode 4, which a machine without disk.rom cannot create, so the VG-8020-shaped
; 59 comes from fch_mode_class, before the cell.
;   H.DGET, as BASIC calls it: HL = PTRFIL = the block, the text at `,r` pushed twice over the address it
;   comes back to, with HL past the record number; BC = $0091 GET, $0006 PUT, the values the VG-8020 enters
;   it with (evidence/AE_dget_verb.out).
GP_VERB_GET     equ     $91
GP_VERB_PUT     equ     $06
                ; `PUT SPRITE ...` is a graphics statement, not a record write: PUT
                ; and SPRITE are told apart at run time on the token that follows
                ; (basic/graphics.asm ex_put_sprite).
ex_put:
                cp      SPRITE_TOKEN
                jp      z,ex_put_sprite
                ld      a,GP_VERB_PUT
                jr      gp_common
    IF DEFINED MSX2_BASIC
gp_done:
                pop     af
                ret
    ENDIF
ex_get:
                ld      a,GP_VERB_GET
gp_common:
                push    af
    IF DEFINED MSX2_BASIC
                ld      ix,$01B1            ; the sub-ROM's GET DATE, GET TIME and PUT KANJI: A tells which verb
                call    $015F               ; EXTROM
                jr      nc,gp_done
    ENDIF
                ld      a,(hl)
                call    file_num
                call    fch_check
                ; the file must be open RANDOM: not open is 59, open but not RANDOM 61, a built-in device's 58.
                push    hl                  ; the text at `,r` or the statement's end
                call    fch_use             ; PTRFIL = HL = the block, A = the mode
                ld      c,a
                call    blk_ext
                jp      c,gp_ext
                ld      a,c
                cp      4
                jr      nz,gp_bfm           ; a disk channel must be RANDOM -> ERR 61
                pop     de
                pop     af
                ld      bc,gp_back
                push    bc                  ; H.DGET comes back here, HL past the record number
                ld      c,a
                ld      b,0                 ; BC = the verb, as MSX1 BASIC enters the hook
                cpl
                and     $80
                push    af                  ; A = $80 for PUT, 0 for GET: the disk ROM of an MSX2 or later goes by this word
                push    de                  ; the text, which it reads. Evidence: evidence/dgetverb_probe.out
                call    H_DGET
gp_back:
                ei                          ; a CALLF returns DI
                jp      exp_done
; Each code's load is followed by an `ld bc,nn` opcode that steps over the next code's 2-byte load
; (BC is dead: raise_error resets the stack).
; Bad file number: OPEN's, and a file used the wrong way by PRINT # or INPUT #.
oo_fail_bfn:
err_badfnum_raise:
                ld      a,52
                db      $01
; Bad file name: a structurally malformed 8.3 name (KILL, LOAD, SAVE, OPEN, FILES).
pdf_badname:
                ld      a,56
                db      $01
; File not OPEN.
err_notopen_raise:
                ld      a,59
                db      $01
gp_dev:
                ld      a,58                ; sequential i/o only (LPT:/CRT:)
                db      $01
; gp_past_eof -- `Input past end` (55), RAISED. Used by INPUT$ (strvar.asm
; sid_read) and the sequential reader's end (files.asm).
gp_past_eof:
                ld      a,55
                db      $01
gp_bfm:
                ld      a,61                ; bad file mode (disk, not RANDOM)
gp_raise:
                jp      raise_error         ; no `pop` -- raise_error resets SP
                include "basic/math-log.asm"

                include "basic/filename.asm"
                include "basic/swap.asm"
; tap_in ($72D4), tap_read ($72E9), tap_out, tap_write -- a byte from the tape in A, the start of a block to read; the byte in A to the tape,
; the start of a block to write (A = 0 the short tone, else the long one). BC, DE and HL are kept; a failure and Ctrl-STOP are Device
; I/O error. The first two stand where the references have them: Demonia calls both, with its own pointer in HL.
; Evidence: evidence/basicint_tape_probe.py and .out.
                ds      $72D4 - $, $00
tap_in:
                push    bc
                push    de
                push    hl
                call    TAPIN
tap_end:
                pop     hl
                pop     de
                pop     bc
                jp      c,dpl_dio           ; basic/tape.asm
                ret
; what RND adds (basic/math-rnd.asm), MSD first
RND_C:          db      $14,$38,$98,$20,$42,$08,$21
                ds      $72E9 - $, $00
tap_read:
                push    bc
                push    de
                push    hl
                call    TAPION
                jr      tap_end
tap_out:
                push    bc
                push    de
                push    hl
                call    TAPOUT
                jr      tap_end
tap_write:
                push    bc
                push    de
                push    hl
                call    TAPOON
                jr      tap_end
; FIELD's channel handling (`#`, the channel, its mode class) is the disk ROM's H.FIEL handler: a disk
; channel not RANDOM is 61.
; ===========================================================================
; LSET / RSET v$ = s$
; ===========================================================================
; Each verb calls its own hook cell with HL past the token; the handler leaves through NEWSTT. Unclaimed:
; Illegal function call. Measured diskless: the VG-8020 answers ERR 5 to `LSET A$="X"` and `RSET A$="X"`.

; MS-BASIC's two newline locations, which a disk ROM's FILES calls (CALBAS) to end its rows: $7323 a new line
; unless output is at the line's start (TTYPOS 0; the cursor does not count), $7328 always one (CR LF). The prompt, an error
; and a break start with it here too. Evidence: evidence/freshline_probe.out.
; The empty program above BOTTOM, which a cartridge's INIT raises to keep RAM for itself. No H.STKE yet: it comes after the banner.
; Evidence: probes/basic/basic_probe_cartclaim.py.
boot_prog:
                ld      hl,(BOTTOM)
                ld      (hl),0              ; the 0 before the first line
                inc     hl
                ld      (TXTTAB),hl         ; new_prog_quiet keeps the base it finds
new_prog_quiet:
                xor     a
                ld      h,a                 ; A = 0
                ld      l,a
                ld      (OLDTXT),hl         ; NEW wipes the program -> no CONT resume
                ld      (TRACEFLAG),a       ; NEW is the only thing that clears TRON
                ld      (PTRFLG),a          ; no line addresses in an empty program
                ; The base is TXTTAB as it stands: a program may have moved it
                ; (`POKE &HF677,&HC0:POKE &HC000,0:NEW` puts the program at $C001).
                ; The cold start seeds $8001.
                ld      hl,(TXTTAB)
                ld      (hl),a              ; $0000 end marker at the base (A = 0)
                inc     hl
                ld      (hl),a
                inc     hl
                ld      (VARTAB),hl
                jp      vars_reset          ; rebase the scalar and array regions

                ds      $7323 - $, $00
ms_crdonz:                                  ; $7323
                ld      a,(TTYPOS)
                or      a
                ret     z
ms_crdo:                                    ; $7328
                jp      print_crlf
; Pin $73AC: the reference's RUN-without-argument, which tape games (Loopy
; Laundry, Punch & Judy) jump to after loading a BASIC program and setting VARTAB
; ($F6C2) to its end themselves. Black-box on the VG-8020: variables cleared, DATA
; restored, the variables start AT VARTAB AS GIVEN, HL ignored, the rest of the
; calling statement dropped -- a bare RUN in every way but where the program ends.
; RUN starts at the top level (run_prog resets SP, dropping BLOAD,R's
; frames). The program is RELINKED first, like every
; load: the VG-8020 runs a program whose first line
; link was garbled.
; Evidence: evidence/basicint_pins.out, evidence/basicint_probe.out.

; zb_ptrget -- PTRGET ($5EA4) for code outside BASIC: HL = a variable's name (an array element with its
; subscripts); out: DE = the address of its value (a string's [len][address] descriptor), VALTYP ($F663) its
; type (2, 3, 4, 8), HL past the reference. A variable not yet set is made, as BASIC's own assignment makes it.
; Not a name: Syntax error. A disk ROM's FIELD and LSET / RSET write a descriptor through DE.
; Placed in the pad in front of the $73AC pin, behind ex_rset's `jp`.
zb_ptrget:
                ld      a,(SUBFLG)
                dec     a
                jp      z,ptrget_array
; ptr_named -- ptr_get for a statement: a name must stand at HL, or Syntax error.
ptr_named:
                call    req_letter
                jp      ptr_get
                include "basic/mschan-in.inc"
                include "basic/tapewbyte.asm"
lg_imp:         cpl
                or      e                   ; IMP = (NOT a) OR b
                ret

; DRAW and PLAY's parts here
    IF NOT DEFINED MSX2_BASIC
MCL_PART        defl    50
                include "basic/mcl.asm"
    ELSE
MCL_PART        defl    15
                include "basic/mcl.asm"
    ENDIF
; The tokeniser (basic/tokenise.asm) at a character up to the blank: TAB and LF stay and end a name, the others become a
; blank, which does not.
; Evidence: evidence/tokraw_probe.out.
tk_control:
                dec     a
                jp      z,tk_pair           ; basic/island-0b18.asm
                sub     9-1
                cp      10-9+1
                jp      c,tk_plain
                jp      tk_blank
                ds      $739A - $, $00
; Pin $739A: a real disk ROM returns here from H.BINL when the loaded program is to run (`,R`, RUN "name"),
; with VARTAB at the program's end.
binl_run:
                xor     a                   ; file 0, the loaded program's, is closed first
                call    ms_close_a
                jr      basicint_run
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

                ds      $73AC - $, $00
basicint_run:
                call    ms_linker           ; the links of the game's program rebuilt (basic/interp.asm)
                jp      run_prog

                include "basic/mschan-len.inc"
; Pin $73E5: the reference's PLAY body, which A View to a Kill CALLs with HL at
; its own "..." arguments.
; Evidence: evidence/basicint_73e5_probe.py@75c35e018.
; --- brom_find: the slot of a cartridge with a BASIC program at $8000 ---------
; The boot scan (C-BIOS's search_roms) marks it in SLTATR, the published table: a byte for each
; page of each slot, bit 7 = a TEXT word. MS-BASIC's table is the same (measured:
; probes/basic/basic_probe_basicrom.py). The table stays valid, so BASIC can start a second time: a disk ROM
; does that when a program restarts it.
; out: Z = none; NZ, A = the slot id. Clobbers BC, DE, HL.
brom_find:
                ld      hl,SLTATR + 2       ; page 2 of slot 0
brf_lp:
                bit     7,(hl)
                jp      nz,slt_slot
                ld      de,4
                add     hl,de
                ld      a,l
                cp      low (SLTATR + 66)
                jr      nz,brf_lp
                ret                         ; Z

; A statement handler: page 1 is always BASIC's when it runs, and ex_on / ex_ff_stmt reach it by `jp`.
; --- STRIG(n) ON | OFF | STOP -----------------------------------------------------
ex_strig_stmt:
                rst     $08
                db      '('
                call    eval_byte_arg
                cp      5                   ; triggers 0..4
                jp      nc,err_illegal       ; STRIG(5..255) -> ERR 5
                add     a,ZTI_STRIG0
                push    af
                rst     $08
                db      ')'
                pop     af
                call    tt_entry_paren      ; HL = the entry, DE = the cursor, A = the state
                jp      trap_state_done     ; set_state, then the rest of the line

; --- INTERVAL ON | OFF | STOP ---------------------------------------------------
ex_interval:                                    ; A = (HL)
                call    tt_onoff            ; A = the ZTS_ state, DE = past the sub-keyword
                ld      hl,ZTRAP+ZTI_INTERVAL*ZTRAP_ENTSZ
                jp      trap_state_done     ; set_state, then the rest of the line

                ds      $73E5 - $, $00
basicint_73e5:
                jp      ex_play             ; basic/mcl.asm
                jp      ex_play             ; $73E8, past the hook's call: some tapes and cartridges
                                            ; Evidence: evidence/cartentry_probe.out.


; cl_leaf -- the evaluator's leaf for each operator on integers alone, by id (token - GT_TOKEN, 8..14), read only by
; basic/expr.asm's climber (`ld hl,cl_leaf-16`). Pure data: nothing falls into it, no `jr` reaches it.
cl_leaf:
                dw      lg_and              ; AND (lg_apply's byte cores)
                dw      lg_or
                dw      lg_xor
                dw      lg_eqv
                dw      lg_imp
                dw      signed_mod          ; MOD (DE = dividend, HL = divisor)
                dw      signed_div          ; \ (integer division)
    IF (PLUS_TOKEN-GT_TOKEN != 3) || (AND_TOKEN-GT_TOKEN != 8) || (MOD_TOKEN-GT_TOKEN != 13) || (IDIV_TOKEN-GT_TOKEN != 14) || (EQ_TOKEN != GT_TOKEN+1) || (LT_TOKEN != GT_TOKEN+2) || (POW_TOKEN != PLUS_TOKEN+4) || (IMP_TOKEN != AND_TOKEN+4)
                db      CL_TOKEN_ORDER_CHANGED  ; cl_lvtab / cl_leaf / the id tests assume it
    ENDIF



