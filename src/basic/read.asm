; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; read.asm -- READ and what INPUT does the same, included in front of the fixed address $4601 (basic/vars.asm).
; CLEAN-ROOM: our own code; the behaviour is measured on the reference machines from the outside.
; Basis: basic/PROVENANCE.md.

; --- ex_read: READ <var> [, <var> ...] ---
; Each variable takes the next item, read where it stands: in the program's DATA for READ, in the typed line for INPUT (basic/input.asm),
; which lies in BUF behind the comma that BUFMIN always holds. FLKINP tells them apart: 0 = INPUT, $EF = READ, whose items a `:` ends
; too. The variable's type decides: a number goes through VAL's parse, a string of DATA is taken by reference.
; The variable comes before the item: a wrong subscript is an error before INPUT asks for more.
; Evidence: evidence/inputbuf_probe.out, docs/spec-basic-readvar.md, docs/spec-basic-arylv.md.
ex_read:
                ld      de,(DATPTR)
                ld      a,$EF
rdi_start:                                  ; HL = the first variable, DE = where reading goes on, A = FLKINP
                ld      (FLKINP),a
rdi_lp:
                push    de
                call    ptr_named
                ex      (sp),hl             ; [the text cursor]
                push    de                  ; [the target]
                call    data_item
                call    isflio              ; its hook, as on the references
                ex      (sp),hl             ; [the item's end]
                ex      de,hl               ; HL = the item, B = its length, DE = the target
                ld      a,(FACTYP)
                cp      DEFTBL_STR
                jr      z,rdi_str
                push    de
                push    af                  ; [the target][its type]
                call    val_read            ; the item as VAL reads it (`1.5`, `2E3`, `&H10`, 40000)
                jp      c,raise_error       ; `1E99` is Overflow, `&` a Syntax error
                pop     af
                ex      (sp),hl             ; [where the number ended]
                call    var_store_val       ; coerced as LET does (`99999` into A% is Overflow)
                pop     hl
                call    nr_char
                pop     de                  ; the item's end
                push    de
                rst     $20
                jr      z,rdi_next          ; `12X` stores 12 first, as on the VG-8020 (evidence/readamp_run.out)
; An item that is no number, or has something behind it. INPUT: `?Redo from start`, and the whole statement again. READ: a
; Syntax error in the DATA line, which is the current line from here on, as on the VG-8020 (evidence/data_error_line.out).
rdi_bad:
                call    H_TRMN
                ld      a,(FLKINP)
                or      a
                jp      z,inp_redo
                ld      hl,(DATLIN)
                ld      (CURLIN),hl
                jp      err_syntax
rdi_str:
                ld      a,b
                call    buf_store
                pop     hl                  ; the item's end
                push    hl
                call    di_stop
                call    di_ends
                jr      nz,rdi_bad
rdi_next:
                pop     de
                pop     hl
                call    list_next           ; more variables to fill?
                jr      z,rdi_lp
                ld      a,(FLKINP)
                or      a
                jp      z,inp_end
                ld      (DATPTR),de         ; only now: an error leaves the position where the
                ret                         ; statement found it, as on the VG-8020
