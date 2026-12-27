; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; read.asm -- READ and what INPUT does the same, included in front of the fixed address $4601 (basic/vars.asm).
; CLEAN-ROOM: our own code; the behaviour is measured on the reference machines from the outside.
; Basis: basic/PROVENANCE.md.

; --- ex_read: READ <var> [, <var> ...] ---
; Each variable takes the next item, read where it stands: in the program's DATA for READ, in the typed line for INPUT (basic/input.asm),
; which lies in BUF behind the comma that BUFMIN always holds. FLKINP tells them apart: 0 = INPUT, else a `:`, which ends a DATA
; item. The variable's type decides: a number goes through VAL's parse, a string of DATA is taken by reference.
; The variable comes before the item: a wrong subscript is an error before INPUT asks for more.
; Evidence: evidence/inputbuf_probe.out, docs/spec-basic-readvar.md, docs/spec-basic-arylv.md.
ex_read:
                ld      de,(DATPTR)
                ld      a,COLON
rdi_start:                                  ; HL = the first variable, DE = where reading goes on, A = FLKINP
                ld      (FLKINP),a
rdi_lp:
                push    de
                call    req_letter
                call    tgt_parse
                ex      (sp),hl             ; [the text cursor]
                call    data_item
                push    hl                  ; [the item's end]
                ex      de,hl               ; HL = the item, B = its length
                ld      a,(VARTYPE)
                cp      DEFTBL_STR
                jr      z,rdi_str
                call    val_read            ; the item as VAL reads it (`1.5`, `2E3`, `&H10`, 40000)
                jr      c,rdi_nan
                push    hl                  ; [where the number ended]
                call    inp_store           ; coerced as LET does (`99999` into A% is Overflow)
                pop     hl
                call    nr_char
                pop     de                  ; the item's end
                push    de
                or      a
                sbc     hl,de
                jr      nz,rdi_bad          ; `12X` stores 12 first, as on the VG-8020 (evidence/readamp_run.out)
                jr      rdi_next
rdi_str:
                ld      a,b
                call    buf_store
rdi_next:
                pop     de
                pop     hl
                call    skip_comma          ; more variables to fill?
                jr      z,rdi_lp
                ld      a,(FLKINP)
                or      a
                jp      z,inp_end
                ld      (DATPTR),de         ; only now: an error leaves the position where the
                ret                         ; statement found it, as on the VG-8020
; An item that is no number, or has something behind it. INPUT: `?Redo from start`, and the whole statement again. READ: a
; Syntax error in the DATA line, which is the current line from here on, as on the VG-8020 (evidence/data_error_line.out).
rdi_bad:
                ld      a,(FLKINP)
                or      a
                jp      z,inp_redo
                ld      hl,(DATLIN)
                ld      (CURLIN),hl
                ld      a,2
rdi_nan:                                    ; `1E99` is Overflow, `&` a Syntax error
                jp      raise_error
