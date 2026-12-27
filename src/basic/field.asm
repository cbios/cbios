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
;     FCH_RECLENS[ch] and not a constant 256: the CF-3300 refuses a width of 200
;     FIELDed into a LEN=64 record (docs/spec-basic-fldwidth.md §6.5).
;   * record numbers: truncated, 1..65535, -32767..-1 wrapping to n + 65536
;     (disk/kernel.asm rnd_parse); the CF-3300 also takes 65536 and up, which a
;     16-bit record cell cannot -- Overflow here; a bare GET/PUT (no record number)
;     takes the NEXT record -- the channel's last one (LOC, the FCB row's +33) + 1.
;   * sparse / out-of-order PUT (writing record M before some earlier record exists)
;     leaves the skipped records' bytes undefined; in-order writes are well-defined.

; ===========================================================================
; An ARRAY ELEMENT as a FIELD / LSET / RSET target
; (docs/spec-basic-fldary.md §4.1/§4.2)
; ===========================================================================
; Both parse sites call tgt_parse directly: (TGT_ADDR) = the variable's or the
; element's value, which is what tgt_store_desc (FIELD) and LSET / RSET take. FIELD writes the element's own descriptor, so an element needs no identity
; beyond its slot: an ARYTAB move carries the slot (and the pointer in it) along, an
; ERASE of a sibling slides it down with the rest (ary_erase), and
; a string GC leaves its out-of-heap pointer alone. A failed array resolve does not
; return: tgt_parse raises it (spec §5.3).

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
                call    fch_mode_class      ; HL = the block, A = the mode; CF = a device
                ld      c,a
                call    blk_ext
                jp      c,gp_ext
                call    blk_dev
                jr      c,gp_dev            ; a tape
                ld      a,c
                cp      4
                jr      nz,gp_bfm           ; a disk channel must be RANDOM -> ERR 61
                ld      (PTRFIL),hl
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

; --- stmt_table: statement token -> handler, indexed ---
; One `dw <handler>` per keyword statement token, IN TOKEN ORDER, $81 (END) to
; $D8 (LOCATE). The range is dense (88 tokens, no holes), so exec_stmt computes the
; row from the token: es_idx forms the row's address as H = the table's page,
; L = low byte + 2 x row. The three non-keyword statement bytes -- ':' (COLON),
; '_' (the CALL abbreviation, a literal character) and PEEK_PREFIX ($FF, the prefix
; of a two-byte function token that can START a statement: MID$/STRIG) -- sit far
; outside the range and are tested in code.
; Row order is the dispatch: a row at the wrong index silently runs the wrong
; handler. tests/test_stmt_dispatch.py resolves every row by name and executes it,
; and the count assert below refuses a table that is not exactly STMT_TABLE_ROWS
; words (on `$`, not an end label: a 0 B label that no code names reads as an orphan
; span to tools/check_dead_code.py). A switched-off feature KEEPS its slot
; (`dw err_syntax`), so no later row moves with a switch.
; The rows must not cross a page (es_idx's L = low + 2 x row): this pad skips to
; the page when the table would start past low byte 80 (= 256 - 2 x STMT_TABLE_ROWS);
; the assert after the table re-proves it.
    IF (low $) > 80
                ds      256 - (low $), $00
    ENDIF
stmt_table:
                dw      ex_end            ; $81 END_TOKEN
                dw      ex_for            ; $82 FOR_TOKEN
                dw      ex_next           ; $83 NEXT_TOKEN
                dw      ex_data           ; $84 DATA_TOKEN
                dw      ex_input          ; $85 INPUT_TOKEN
                dw      ex_dim            ; $86 DIM_TOKEN
                dw      ex_read           ; $87 READ_TOKEN
                dw      ex_let
                dw      ex_goto           ; $89 GOTO_TOKEN
                dw      ex_run            ; $8A RUN_TOKEN
                dw      ex_if             ; $8B IF_TOKEN
                dw      ex_restore        ; $8C RESTORE_TOKEN
                dw      ex_gosub          ; $8D GOSUB_TOKEN
                dw      ex_return         ; $8E RETURN_TOKEN
                dw      ex_rem            ; $8F REM_TOKEN
                dw      ex_stop           ; $90 STOP_TOKEN
                dw      ex_print          ; $91 PRINT_TOKEN
                dw      ex_clear          ; $92 CLEAR_TOKEN
                dw      ex_list           ; $93 LIST_TOKEN
                dw      ex_new            ; $94 NEW_TOKEN
                dw      ex_on             ; $95 ON_TOKEN
                dw      ex_wait           ; $96 WAIT_TOKEN
                dw      ex_def            ; $97 DEF_TOKEN
                dw      ex_poke           ; $98 POKE_TOKEN
                dw      ex_cont           ; $99 CONT_TOKEN
    IF DEFINED TURBOR_BASIC                     ; no cassette port: these words have no statement
                dw      err_syntax        ; $9A CSAVE_TOKEN
                dw      err_syntax        ; $9B CLOAD_TOKEN
    ELSE
                dw      ex_csave          ; $9A CSAVE_TOKEN
                dw      ex_cload          ; $9B CLOAD_TOKEN
    ENDIF
                dw      ex_out            ; $9C OUT_TOKEN
                dw      ex_lprint         ; $9D LPRINT_TOKEN
                dw      ex_llist          ; $9E LLIST_TOKEN
                dw      ex_cls            ; $9F CLS_TOKEN
                dw      ex_width          ; $A0 WIDTH_TOKEN
                dw      ex_else           ; $A1 ELSE_TOKEN
                dw      ex_tron           ; $A2 TRON_TOKEN
                dw      ex_troff          ; $A3 TROFF_TOKEN
                dw      ex_swap           ; $A4 SWAP_TOKEN
                dw      ex_erase          ; $A5 ERASE_TOKEN
                dw      ex_error          ; $A6 ERROR_TOKEN
                dw      ex_resume         ; $A7 RESUME_TOKEN
                dw      ex_delete         ; $A8 DELETE_TOKEN
                dw      ex_auto           ; $A9 AUTO_TOKEN
                dw      ex_renum          ; $AA RENUM_TOKEN
                dw      ex_deftype        ; $AB DEFSTR_TOKEN
                dw      ex_deftype        ; $AC DEFINT_TOKEN
                dw      ex_deftype        ; $AD DEFSNG_TOKEN
                dw      ex_deftype        ; $AE DEFDBL_TOKEN
                dw      ex_line           ; $AF LINE_TOKEN
                dw      ex_open           ; $B0 OPEN_TOKEN
                dw      ex_field          ; $B1 FIELD_TOKEN
                dw      ex_get            ; $B2 GET_TOKEN
                dw      ex_put            ; $B3 PUT_TOKEN
                dw      ex_close          ; $B4 CLOSE_TOKEN
                dw      ex_load           ; $B5 LOAD_TOKEN
                dw      ex_merge          ; $B6 MERGE_TOKEN
                dw      ex_files          ; $B7 FILES_TOKEN
                dw      ex_lset           ; $B8 LSET_TOKEN
                dw      ex_rset           ; $B9 RSET_TOKEN
                dw      ex_save           ; $BA SAVE_TOKEN
                dw      ex_lfiles         ; $BB LFILES_TOKEN
                dw      ex_circle         ; $BC CIRCLE_TOKEN
                dw      ex_color          ; $BD COLOR_TOKEN
                dw      ex_draw           ; $BE DRAW_TOKEN
                dw      ex_paint          ; $BF PAINT_TOKEN
                dw      ex_beep           ; $C0 BEEP_TOKEN
                dw      ex_play           ; $C1 PLAY_TOKEN
                dw      ex_pset           ; $C2 PSET_TOKEN
                dw      ex_preset         ; $C3 PRESET_TOKEN
                dw      ex_sound          ; $C4 SOUND_TOKEN
                dw      ex_screen         ; $C5 SCREEN_TOKEN
                dw      ex_vpoke          ; $C6 VPOKE_TOKEN
                dw      ex_sprite         ; $C7 SPRITE_TOKEN
                dw      ex_vdp_assign     ; $C8 VDP_TOKEN
                dw      ex_base_assign    ; $C9 BASE_TOKEN
                dw      ex_call           ; $CA CALL_TOKEN
                dw      ex_time_assign    ; $CB TIME_TOKEN
                dw      ex_key            ; $CC KEY_TOKEN
                dw      ex_maxfiles       ; $CD MAX_TOKEN
    IF DEFINED TURBOR_BASIC
                dw      err_syntax        ; $CE MOTOR_TOKEN
    ELSE
                dw      ex_motor          ; $CE MOTOR_TOKEN
    ENDIF
                dw      ex_bload          ; $CF BLOAD_TOKEN
                dw      ex_bsave          ; $D0 BSAVE_TOKEN
                dw      ex_dsko           ; $D1 DSKO_TOKEN
                dw      ex_set            ; $D2 SET_TOKEN
                dw      ex_name           ; $D3 NAME_TOKEN
                dw      ex_kill           ; $D4 KILL_TOKEN
                dw      ex_ipl            ; $D5 IPL_TOKEN
                dw      ex_copy           ; $D6 COPY_TOKEN
                dw      ex_cmd            ; $D7 CMD_TOKEN
                dw      ex_locate         ; $D8 LOCATE_TOKEN
    IF ($ - stmt_table) != 2 * STMT_TABLE_ROWS
                db      STMT_TABLE_IS_NOT_ONE_ROW_PER_TOKEN_81_TO_D8__A_ROW_IS_MISSING_OR_DOUBLED
    ENDIF
    IF (low stmt_table) + 2 * STMT_TABLE_ROWS - 2 > 255
                db      STMT_TABLE_ROWS_CROSS_A_PAGE__ES_IDX_WOULD_CARRY
    ENDIF
                include "basic/filename.asm"
                include "basic/swap.asm"
; tap_in ($72D4), tap_read ($72E9), tap_out, tap_write -- a byte from the tape in A, the start of a block to read; the byte in A to the tape,
; the start of a block to write (A = 0 the short tone, else the long one). BC, DE and HL are kept; a failure and Ctrl-STOP are Device
; I/O error. The first two stand where the references have them: Demonia calls both, with its own pointer in HL.
; Evidence: evidence/basicint_tape_probe.py and .out.
; DRAW and PLAY's parts here
MCL_PART        defl    38
                include "basic/mcl.asm"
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
; DRAW and PLAY's parts here
    IF NOT DEFINED MSX2_BASIC
MCL_PART        defl    11
                include "basic/mcl.asm"
    ELSE
MCL_PART        defl    44
                include "basic/mcl.asm"
    ENDIF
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
                call    req_letter
                call    ptr_get
                ld      (FACTYP),a
                ret
                include "basic/mschan-in.inc"
                include "basic/tapewbyte.asm"
; DRAW and PLAY's parts here
    IF NOT DEFINED MSX2_BASIC
MCL_PART        defl    21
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
; DRAW and PLAY's parts here
    IF NOT DEFINED MSX2_BASIC
MCL_PART        defl    36
                include "basic/mcl.asm"
    ELSE
MCL_PART        defl    16
                include "basic/mcl.asm"
    ENDIF
                ds      $73AC - $, $00
basicint_run:
                call    ms_linker           ; the links of the game's program rebuilt (basic/interp.asm)
                jp      run_prog

                include "basic/mschan-len.inc"
; Pin $73E5: the reference's PLAY body, which A View to a Kill CALLs with HL at
; its own "..." arguments.
; Evidence: evidence/basicint_73e5_probe.py.
; DRAW and PLAY's parts here
MCL_PART        defl    41
                include "basic/mcl.asm"
                ds      $73E5 - $, $00
basicint_73e5:
                jp      ex_play             ; basic/mcl.asm
    IF NOT DEFINED MSX2_BASIC
                jp      ex_play             ; $73E8, past the hook's call: Buck Rogers and Congo Bongo
    ENDIF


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



