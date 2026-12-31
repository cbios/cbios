; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
;
; strspace.asm -- collecting the string space: every string in use moves up against the top, the free bytes end up below them.
;
; A string's bytes carry no length or owner: its descriptor, [length][address], is the only thing that knows them. So the strings
; are moved one at a time, the highest first, and each time all descriptors are read to find the next one down. That is quadratic, as
; it is on the VG-8020, and takes no memory. Evidence: evidence/gcwalk_probe.out.
; A descriptor counts when its bytes lie above STKTOP: a literal, a DATA item and a FIELDed variable have theirs elsewhere.
;
; CLEAN-ROOM: own code; the times are measured, and the cells are published: ARYTA2, where a walk ends, and TEMP9, the FN call it is at.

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
; It stands where the reference has its table: programs fetch a statement's address from it, for the token they want, and call it
; through CALBAS (PLAY at $39AE, CALL at $39C0). The rows are in one page, which es_idx counts on.
; Evidence: docs/game-internal-addresses.md.
                ds      $392E - $, $00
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
                dw      ms_wait           ; $96 WAIT_TOKEN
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
                dw      basicint_73e5     ; $C1 PLAY_TOKEN: programs fetch this word and call it through CALBAS, so it must be in page 1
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
    IF $2E + 2 * STMT_TABLE_ROWS - 2 > 255     ; from $392E
                db      STMT_TABLE_ROWS_CROSS_A_PAGE__ES_IDX_WOULD_CARRY
    ENDIF
