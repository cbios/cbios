; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; time.asm — the `TIME` software-clock pseudo-variable (read and write).
; ===========================================================================
;   PRINT TIME        -> the 16-bit UNSIGNED word at JIFFY ($FC9E), as a float
;   TIME = <expr>     -> stores into JIFFY through the ADDRESS domain
;
; docs/spec-basic-time.md. `TIME` is standard MSX1 BASIC; it must be a keyword,
; since otherwise a program writing `TIME` gets the variable `TI` and reads 0
; forever (an `IF TIME-T<400` loop never terminates).
;
; The read is a FACTOR (expr.asm's ev_f dispatch, `ev_f_time`); the write is a
; statement with no statement token of its own: a statement that starts with
; the `TIME` token is the assignment, like `VDP(n)=` / `BASE(n)=`
; (interp.asm exec_stmt). `LET TIME=5` is ERR 2 on the reference and needs an
; explicit guard in `ex_letkw`; without it `ex_let` takes the token for a
; variable name and silently assigns to nothing.
;
; The conversion is the house address domain: `eval_addr` (eval +
; fac_to_int_addr -> domain_convert_core in address mode), the same one POKE
; and VPOKE call. Domain -32768..65535; values >= 32768 wrap by -65536 first,
; then truncate toward zero; outside -> Overflow (ERR 6). Measured
; against the VG-8020 in spec §1.3, including `65534.6` -> 65535 and
; `65535.4` -> 0, which only wrap-then-truncate explains.
;
; Interrupt-traps T5 needs the same conversion for `ON INTERVAL=n` (measured,
; docs/spec-traps-t5-interval.md §1.2: `-65531` raises ERR 6, which
; a raw mod-65536 reading would accept as a legal 5-frame period).
;
; CLEAN-ROOM: black-box VG-8020 characterization only (probes/basic/
; basic_probe_time.py, 45/45) + the public MSX-BASIC language reference for the
; JIFFY work-area address. No disassembly. See basic/PROVENANCE.md.
; ===========================================================================


; --- ex_time_assign: `TIME = <expr>` ---------------------------------------
; Entry: HL -> the TIME token (exec_stmt dispatched on it without consuming it,
; the VDP/BASE convention). Same shape as g8_assign minus the parenthesised
; index, with both error checks: the explicit end-of-statement test that
; yields ERR 24, and eval's ERR 13 on a string operand.
;
; ERR 24 ("Missing operand") is raised here on purpose: a bare `A=` or
; `POKE 100,` is accepted elsewhere where the reference says "Missing
; operand", but `TIME=` must be correct where it stands.
ex_time_assign:
                rst     $08
                db      EQ_TOKEN
                jp      z,err_missop       ; `TIME=`: Missing operand
                call    eval_addr
                ; --- the store, guarded --------------------------------------
                ; `ld (JIFFY),de` is two byte writes and the timer ISR ticks
                ; between them, so an unguarded store can tear mid-word (same idiom as sound.asm
                ; against play_service).
                ; BASIC always runs with interrupts enabled, so the
                ; unconditional `ei` is safe.
                di
                ld      (JIFFY),de
                ei
                ret

                                            ; ld bc,nn: steps over the next 2-byte load

