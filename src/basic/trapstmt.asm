; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
; trapstmt.asm -- main's low region: the event-trap statements but ON's: INTERVAL ON|OFF|STOP, STRIG(n) ON|OFF|STOP,
; KEY(n) ON|OFF|STOP. The trap machinery (the per-statement poll check_traps, the
; ISR side, ZTRAP's helpers) lives elsewhere; only the statements that arm it are here.
;
; ENTRY. ex_ff_stmt (basic/program.asm) reaches ex_strig_stmt / ex_interval, with
; HL as those stubs pass it and the stack as the statement entered (exec_stmt's
; contract). ex_key (basic/key.asm) jumps to ex_key_stmt with HL on the `(`.
;
; CLEAN-ROOM: own-design (basic/PROVENANCE.md); the statement forms and their
; errors are the black-box measurements the trap specs cite (docs/spec-traps-*.md).

; tt_entry_paren and ON's on_event (basic/program.asm) compute &ZTRAP[i] in 8 bits (ZTRAP + 3*i):
; the 18-entry table must not cross a 256-byte page.
    IF (ZTRAP & $FF) + 3*17 + 2 > $FF
                db      TT_ZTRAP_CROSSES_A_PAGE
    ENDIF
    IF ZTRAP_ENTSZ - 3
                db      TT_ZTRAP_ENTSZ_IS_NOT_3
    ENDIF

; --- INTERVAL ON | OFF | STOP ---------------------------------------------------
ex_interval:                                    ; A = (HL)
                call    tt_onoff            ; A = the ZTS_ state, DE = past the sub-keyword
                ld      hl,ZTRAP+ZTI_INTERVAL*ZTRAP_ENTSZ
                jp      trap_state_done     ; set_state, then the rest of the line


; --- KEY(n) ON | OFF | STOP -------------------------------------------------------
; ex_key (basic/key.asm) comes here with HL on the `(`.
ex_key_stmt:
                call    inc_eval            ; DE = n; HL past the expression
                call    get_byte_arg        ; A = E = n
                dec     a                   ; 1..10 -> slot 0..9; KEY(0) wraps to 255
                cp      10
                jp      nc,err_illegal       ; KEY(0) and KEY(11..255) -> ERR 5
                push    af                  ; [slot] -- A is also the entry index (ZTI_KEY1 = 0)
                call    tt_entry_paren      ; HL = the entry, DE = the cursor, A = the state
                pop     bc                  ; B = the slot
                push    de                  ; the exec-continue cursor
                ld      e,b                 ; E = the slot: set_state clobbers B, keeps DE
                call    set_state           ; C = the new byte; HL, DE kept
                ; FNKFLG(n) := 1 for ON, 0 for OFF and STOP, as the VG-8020. The BIOS scan diverts the
                ; key on this cell alone, so a key pressed under STOP is typed as an ordinary key, as on the reference.
                ; Evidence: evidence/keytrapref_vg2.out.
                ld      hl,FNKFLG
                ld      a,l
                add     a,e
                ld      l,a                 ; FNKFLG..FNKFLG+9 on one page (guard below)
                ld      (hl),0
                ld      a,c
                and     ZTS_STATE_MASK
                cp      ZTS_ON
                jr      nz,eks_flag
                inc     (hl)
eks_flag:
                pop     hl
                ret
    IF (high FNKFLG) != (high (FNKFLG+9))
                db      EX_KEY_STMT_ASSUMES_FNKFLG_ON_ONE_PAGE
    ENDIF

; tt_entry_paren -- STRIG(n) / KEY(n)'s shared middle: A = the ZTRAP index ->
; `)` required, then ON | OFF | STOP. Out: HL = the entry pointer, DE = the cursor
; past the sub-keyword, A = the state. One copy for both arms.
tt_entry_paren:
                ld      e,a                 ; &ZTRAP[A] = ZTRAP + 3A, in 8 bits (the
                add     a,a                 ; assert above), into DE; HL untouched
                add     a,e
                add     a,low ZTRAP
                ld      e,a
                ld      d,high ZTRAP        ; DE = the entry pointer, kept to the end
                rst     $08
                db      ')'
; tt_onoff: A = the word at HL: ON, OFF or STOP -> A = the state (ZTS_ON, ZTS_OFF, ZTS_STOP), DE = the cursor behind it,
; HL = DE as it was. Anything else is a Syntax error. Clobbers B. STOP, SPRITE, INTERVAL and MOTOR come in here.
tt_onoff:
                ld      b,ZTS_OFF
                cp      OFF_TOKEN
                jr      z,tto_got
                inc     b
                cp      ON_TOKEN
                jr      z,tto_got
                inc     b
                cp      STOP_TOKEN
                jp      nz,err_syntax
tto_got:
                ld      a,b
                inc     hl
                ex      de,hl
                ret
    IF ZTS_ON != ZTS_OFF+1 || ZTS_STOP != ZTS_ON+1
                db      TT_ONOFF_COUNTS_THE_STATES
    ENDIF
