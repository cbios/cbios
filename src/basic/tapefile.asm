; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; tapefile.asm -- BSAVE and BLOAD on tape, and the characters of a text file there. The rest of the tape is in basic/tape.asm.
; CLEAN-ROOM: own code; the sources are named there.

; tap_bsave -- BSAVE "CAS:name",first,last[,entry], from the text behind the name.
tap_bsave:
                call    comma_addr
                push    de
                ld      (SAVENT),de         ; the entry, when none is given
                call    comma_addr
                ld      (SAVEND),de
                dec     hl
                rst     $10
                jr      z,tbs_go
                call    comma_addr
                ld      (SAVENT),de
tbs_go:
                ex      (sp),hl
                push    hl
                ld      a,BINARY_ID
                call    cas_head
                xor     a                   ; the short tone
                call    tap_write
                pop     hl
                call    tap_wordout         ; the first address
                ex      de,hl
                ld      hl,(SAVEND)
                call    tap_wordout
                push    hl
                ld      hl,(SAVENT)
                call    tap_wordout
                pop     hl
                ex      de,hl
                call    tap_outto
                jp      tap_written
comma_addr:
                rst     $08
                db      ','
                jp      eval_addr

; tap_bload -- BLOAD "CAS:name"[,R][,offset], from the text behind the name. The offset moves the bytes and not the entry, on tape:
; both references start the address in the file.
; Evidence: evidence/tapecells2_probe.out.
tap_bload:
                xor     a
                ld      (RUNBNF),a
                ld      d,a
                ld      e,a
                dec     hl
                rst     $10
                jr      z,tbl_go
                rst     $08
                db      ','
                cp      'R'
                jr      nz,tbl_offset
                ld      (RUNBNF),a         ; RUNBNF holds the letter
                rst     $10
                jr      z,tbl_go
                rst     $08
                db      ','
tbl_offset:
                call    eval_addr
                call    stmt_must_end
tbl_go:
                push    hl
                ld      c,BINARY_ID
                call    cas_find            ; keeps DE
                call    tap_read
                call    tap_wordin
                add     hl,de
                push    hl
                call    tap_wordin
                add     hl,de
                ex      de,hl               ; DE = the last address
                call    tap_wordin
                ld      (SAVENT),hl
                pop     hl
tbl_byte:
                call    tap_in
                ld      (hl),a
                rst     $20
                inc     hl
                jr      nz,tbl_byte
                call    TAPIOF
                ; falls into load_handoff
; load_handoff -- a BLOAD's end, a disk ROM's too (ms_bload_end): the text on the stack. ,R calls the entry, which may come back.
load_handoff:
                ld      hl,(SAVENT)
                ld      a,(RUNBNF)
                or      a
                call    nz,lh_jphl
lh_back:                                    ; $6CF3's target: a game that pops our return address jumps there
                pop     hl
                jp      lh_adopt            ; the rest of the line runs, ,R or not

; cas_get -- the next byte of the tape's file whose block is at HL: A, CF clear; CF set = the end, a Ctrl-Z, which
; stays the next byte. As MS-BASIC keeps it: +6 = the position in the 256-byte buffer behind the header, 0 = the next
; block has to be read first; CASPRV = a byte that was read and given back, 0 = none (so a zero byte given back is
; lost). Clobbers BC, DE, HL.
; Evidence: evidence/tapecells_probe.out.
cas_get:
                ex      de,hl
                ld      hl,CASPRV
                ld      a,(hl)
                ld      (hl),0
                or      a
                jr      nz,cg_got
                ld      hl,6
                add     hl,de               ; HL = the position's address
                push    hl
                ld      a,(hl)
                or      a
                jr      nz,cg_buffered
                inc     hl
                inc     hl
                inc     hl                  ; the buffer
                call    tap_read            ; the next block
                ld      b,0                 ; 256
                call    tap_ins
                call    TAPIOF
cg_buffered:
                pop     hl
                ld      e,(hl)
                inc     (hl)
                ld      d,0
                inc     hl
                inc     hl
                inc     hl
                add     hl,de
                ld      a,(hl)
cg_got:
                cp      $1A
                scf
                jr      z,cas_hold
                or      a                   ; CF clear
                ret
; cas_hold -- A = the byte to read again. Flags and A kept.
cas_hold:
                ld      (CASPRV),a
                ret

; tap_ins -- B bytes (0 = 256) from the tape to HL. HL is behind them.
tap_ins:
                call    tap_in
                ld      (hl),a
                inc     hl
                djnz    tap_ins
                ret
tap_wordin:                                 ; HL = the next two bytes
                call    tap_in
                ld      l,a
                call    tap_in
                ld      h,a
                ret
tap_wordout:                                ; the two bytes of HL
                ld      a,l
                call    tap_out
                ld      a,h
                jp      tap_out

; dpl_dio -- the tape has failed or Ctrl-STOP was pressed: the motor off, Device I/O error, as on the VG-8020.
; Evidence: probes/basic/basic_probe_casbrk.py.
dpl_dio:
                call    TAPIOF
err_device:
                ld      a,19
                jp      raise_error

