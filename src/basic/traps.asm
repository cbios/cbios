; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; traps.asm -- the interrupt-trap machinery in main page 1.
; ===========================================================================
; docs/spec-basic-interrupt-traps.md. The events come from the BIOS: C-BIOS's timer
; interrupt raises SPRITE, INTERVAL (INTCNT / INTVAL) and STRIG, and its keyboard
; scan KEY, each on its TRPTBL entry (ZTRAP here) by the reference's rule: an entry
; with bit 0 set gets bit 2 (the event), and ONGSBF (TRAPPEND) counts it when bit 1 is
; clear. STOP is BASIC's: rp_break (basic/program.asm) turns the interrupt's
; INTFLG = 3 into the STOP entry's event. No hook is used.
;
; This file is the BASIC side, in the EI run loop, RAM only: trap_init (cold-boot /
; RUN reset of the table), set_state (the ON / OFF / STOP
; statements' states), es_trap, ct_find, check_traps (fire the first
; pending trap that is ON) and trap_return_check (the RETURN re-enable).
; check_traps is called only when TRAPPEND is non-zero, so the per-statement cost
; is one RAM load. The byte is a count, as on the references: the events of traps that are ON. An event, ON and
; RETURN add one, the handler's start, OFF and STOP take one off, and one without a handler stays in it until
; ON ... GOSUB gives it one. Evidence: probes/basic/answers/trap_count.out.
;
; INTERVAL is an MSX1 statement (it works on the VG-8020); it is not a keyword
; but a reserved-word compound INT+"ER"+VAL (docs/spec-basic-interrupt-traps.md
; §0).
;
; CLEAN-ROOM: own-design dispatch (docs §3, quarantined in PROVENANCE.md). The
; entry bits and which side raises each event are measured on the VG-8020's
; work-area RAM (evidence/AE_trapref.out .. AE_trapref3.out); the TRAPPEND /
; service-stack mechanism is own-design. No ROM bytes lifted.



; es_trap: exec_stmt's statement-boundary trap test.
;   IN:  TRAPPEND != 0, HL = the statement about to run (spaces not yet skipped;
;        exec_stmt skips them next anyway, so HL may come back past them).
;   OUT: returns -- nothing fired (BC, DE kept: a handler's entry contract; A, F
;        free: exec_stmt reloads A); or does NOT return: a trap fired, its GOSUB
;        frame resumes at HL, and the run loop goes on at the handler's line.
;   HL ends on a separator, the frame's resume place. A line's end byte is a boundary like a `:`: the
;   trap fires there, before the next line is entered (and traced). Neither boundary is tested again at
;   the statement behind it. Direct mode never dispatches.
es_trap:
                call    skip_spaces
                call    is_direct
                ret     z
                push    bc
                push    de
                call    check_traps         ; if one fires, what is pushed here goes with the statement's stack
                pop     de
                pop     bc
                ret

; ===========================================================================
; The dispatch half (docs/spec-traps-t1-stop-reslice.md). Resident page-1, EI run
; loop, RAM-only. Reached from the run-loop TRAPPEND gate (check_traps) and the
; RETURN of a trap's frame (trap_return_check). The shared state helper set_state
; also arms STOP ON/OFF/STOP.
; ===========================================================================

; set_state: a trap statement's ON / OFF / STOP on a ZTRAP entry, in the reference's
; bits (bit 0 on, bit 1 stopped or in the handler, bit 2 the event):
;   OFF  -> 00: the event is forgotten.
;   ON   -> 01, the event kept, and counted again. A trap statement ends behind the look at the traps
;           (tsd_next), so the handler runs one statement on: `INTERVAL ON:C=C+1:C=C+1` -> it sees C=1.
;   STOP -> bit 1 added, bit 0 and the event kept: from ON that is 03, so the
;           interrupt still records an event (07) and the next ON runs the handler.
;   IN: HL -> entry state byte;  A = ZTS_OFF / ZTS_ON / ZTS_STOP.
;   OUT: C = the new byte, interrupts off. Clobbers A, B. Preserves HL, DE.
; Evidence: evidence/AE_trapref2.out (INTERVAL STOP / OFF then ON),
; evidence/traplatchwhen_run.out (the statement of grace).
set_state:
                di                          ; the state and the count change together; tsd_next has the EI
                ld      b,(hl)              ; B = the old byte
                or      a
                jr      z,ss_put            ; OFF: 00
                cp      ZTS_STOP
                ld      a,b
                jr      z,ss_stop
                and     ZTS_PENDING         ; ON: the event kept, bit 1 dropped
                or      ZTS_ON
                ld      (hl),a
                ld      c,a
                ld      a,b
                cp      ZTS_SERVICING | ZTS_PENDING
                ret     nz
                jp      trap_pend           ; an event kept across STOP
ss_stop:        or      ZTS_STOP            ; STOP: bit 1 added
ss_put:         ld      (hl),a
                ld      c,a
                ld      a,b
                cp      ZTS_ON | ZTS_PENDING
                ret     nz
; trap_served: one event fewer that waits. Changes AF.
trap_served:
                push    hl
                ld      hl,TRAPPEND
                ld      a,(hl)
                or      a
                jr      z,ts_none
                dec     (hl)
ts_none:
                pop     hl
                ret

; ct_find: scan ZTRAP for the first firable entry.
;   OUT: NZ -> HL = &entry state byte, DE = handler link;
;        Z -> none firable.  Firable == state==ON && PENDING && handler!=0.
;   Clobbers A, B, C, DE, HL.
; It goes up the table, as on the references: KEY 1 to 10, STOP, SPRITE, STRIG 0 to 4, INTERVAL.
; Evidence: evidence/traporder_probe.out.
ct_find:
                ld      hl,ZTRAP
                ld      b,ZTRAP_NENT
ctf_lp:
                ld      a,(hl)
                bit     2,a                 ; PENDING (ZTS_PENDING)?
                jr      z,ctf_next
                and     ZTS_STATE_MASK
                cp      ZTS_ON              ; state exactly ON?
                jr      nz,ctf_next
                inc     hl
                ld      e,(hl)
                inc     hl
                ld      d,(hl)              ; DE = handler link
                dec     hl
                dec     hl                  ; HL -> state byte
                ld      a,d
                or      e
                ret     nz                  ; handler != 0 -> found
ctf_next:
                inc     hl
                inc     hl
                inc     hl                  ; the next entry (3 B)
                djnz    ctf_lp
                xor     a                   ; Z: none firable
                ret

; check_traps: fire the first armed+pending trap, if any.
;   IN:  HL = the statement pointer about to run (the RETURN resume point).
;   OUT: does not return if one fired: a GOSUB frame that names the entry was
;        pushed, the entry is SERVICING, and the run loop goes on at the handler's
;        line. Returns if nothing fired: HL/CURLIN unchanged.
;   Called from es_trap only when TRAPPEND!=0. Clobbers A, BC, DE.
check_traps:
                ld      a,(ONEFLG)          ; an error handler runs: the traps wait for its RESUME, as on the original machines
                or      a
                ret     nz
                push    hl                  ; [S] = resume stmt ptr
                call    ct_find
                jr      z,ts_none           ; nothing to do: HL is the resume place again
                ld      (hl),ZTS_SERVICING  ; the event taken, the handler running (03)
                call    trap_served
                ld      b,d
                ld      c,e                 ; BC = the handler's line
                ex      de,hl               ; DE = the entry: RETURN knows the trap by it
                pop     hl                  ; HL = resume ptr
                call    gosub_push
                jp      c,out_of_memory    ; ERR 7
                ld      h,b
                ld      l,c
                jp      go_first            ; basic/interp.asm: its first statement runs, and only then may another trap interrupt it

; trap_return_check: RETURN from a trap's handler: HL = the entry its GOSUB frame names. If the entry is still 03 it is
; set back to ON (and counted in TRAPPEND if an event came in during the handler). The handler's own OFF or ON stands; its
; STOP is the same 03, so RETURN clears it, as the bits leave no other reading. Clobbers A.
trap_return_check:
                ld      a,(hl)
                cpl                         ; state bits 11 (SERVICING) -> 00
                and     ZTS_STATE_MASK
                ret     nz                  ; handler changed the state -> leave it
                di                          ; an event now counts itself, one from before is counted here
                res     1,(hl)              ; SERVICING (3) -> ON (1); PENDING kept
    IF ZTS_SERVICING != 3 || ZTS_ON != 1
                db      TRAP_RETURN_CHECK_NEEDS_SERVICING_3_ON_1
    ENDIF
                bit     2,(hl)              ; an event while the handler ran?
                ei
                ret     z
                jp      trap_pend
                ; No grace after RETURN, as on the VG-8020: a handler that outlasts
                ; a frame under ON INTERVAL=1 livelocks both.
                ; Evidence: evidence/trapstmt_slow.out.
