; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; vdpio.asm -- the VPOKE, OUT and WAIT statement handlers.
;
;   VPOKE addr,value   write one byte to VDP VRAM address `addr`
;   OUT   port,value   write one byte to Z80 I/O `port`
;   WAIT  port,mask[,xor]   wait until the port read, xor-ed and masked, is non-zero
;
; VPOKE and OUT take two integer expressions and write `value`, which must be a byte.
; VPOKE addresses the VDP's video RAM through the BIOS (so the VRAM access
; protocol stays the BIOS's job); OUT issues a raw Z80 port write. The read
; counterparts VPEEK / INP live in the expression evaluator (expr.asm).
;
; Clean-room: original code, modelled on poke.asm's arg-parse. VPOKE / OUT
; *semantics* (write one byte to VRAM / to a port) from the public MSX-BASIC
; language reference; WRTVRM ($004D) is from the MSX Assembly Page / MSX2
; Technical Handbook (see sysvars.inc, PROVENANCE.md). No disassembly.
;
; Entry: do_vpoke / do_out, HL -> the bytes after the statement token. On success
; continue the statement loop (`ret`) so the verbs chain on one line.

; --- do_vpoke: VPOKE addr,value -------------------------------------------
; addr = VRAM address (full 16-bit, 0..&H3FFF used on TMS9918); value low byte.
    IF NOT DEFINED MSX2_BASIC               ; (graphics.asm has the MSX2's)
ex_vpoke:
                call    eval
                call    get_vram_arg        ; >int16 is ERR 6, 16384.. is ERR 5
                call    vdp_comma_byte      ; BC = the address, DE = the byte value
                                            ; (checked inside; see vdp_comma_byte)
                ld      a,e                 ; A = low byte of value
                push    hl                  ; save the executor's cursor
                ld      h,b
                ld      l,c                 ; HL = VRAM address (WRTVRM wants it here)
                call    WRTVRM              ; write A to VRAM[HL]
                pop     hl
                ret                         ; run the next statement
    ENDIF

; --- do_out: OUT port,value -----------------------------------------------
; port = Z80 I/O port (BC = port for `out (c),a`), value low byte.
                ; The port keeps the ADDRESS domain on purpose (measured): `OUT 256,0` and
                ; `OUT -1,0` are both accepted (ERR 0) on the VG-8020 and the
                ; CF-3300, the port wrapping where the VALUE raises ERR 5.
                ; Applying the byte domain to both arguments would be a regression
                ; on the port.
ex_out:
                call    eval_addr
                call    vdp_comma_byte      ; BC = the port, DE = the byte value. No HL
                                            ; guard around `out (c),a` (out preserves HL).
                ld      a,e                 ; A = low byte of value
                out     (c),a               ; raw Z80 port write
                ret                         ; HL still the cursor (out preserves it)

; --- vdp_comma_byte: `,<byte>` after a first argument -----
; in: DE = the first argument (already checked by the caller's own domain),
; HL = the cursor on the comma. out: BC = the first argument, DE = the byte
; (eval_byte_arg: ERR 5 outside 0..255, ERR 6 outside int16), HL past it.
; The VALUE is a byte, not an address: the address domain wraps by design, so
; `,256` would write 0 and `,-1` would write 255 with no error, where both
; references raise ERR 5 and write nothing. A bad address with a bad value
; (`POKE 99999,256`) is ERR 6 (measured): the caller's address domain has raised it
; before this runs. A missing comma is raised inside req_comma.
vdp_comma_byte:
                push    de
                rst     $08
                db      ','
                call    eval_byte_arg
                pop     bc
                ret
