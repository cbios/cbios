; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; poke.asm — the POKE statement handler.
;
;   POKE addr,value
;
; Writes `value` to memory address `addr`. The address is evaluated by eval_addr
; (the address domain, which wraps), and the value by eval_byte_arg: it must be
; 0..255 or the statement raises Illegal function call and writes nothing. PEEK is
; the read counterpart and lives in the evaluator, not here.
;
; Clean-room: original code. POKE *semantics* (write one byte to an address)
; from the public MSX-BASIC language reference. No disassembly.
;
; Entry: do_poke, HL -> the bytes after the POKE token. On success continues the
; statement loop (`ret`), so `poke ...:poke ...` chains on one line.

                                            ; resets SP, so the pushed address is moot)
                                            ; The value is a byte, not an address: the wrapping
                                            ; address domain would let `,256` write 0 and `,-1`
                                            ; write 255, where both references raise ERR 5 and
                                            ; write nothing. A bad address is raised before it:
                                            ; `POKE 99999,256` is ERR 6 (measured).
ex_poke:
                call    eval_addr
                push    de
                rst     $08
                db      ','
                call    eval_byte_arg       ; not vdp_comma_byte: FRE(0) in it counts the stack
                pop     de
                ld      (de),a
                ret
