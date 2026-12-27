; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; swap.asm -- SWAP, included in front of the fixed address $72D4 (basic/field.asm).
; Measured surface: docs/spec-basic-missing-class.md, docs/missing-vg8020-characterization.md.
; CLEAN-ROOM: our own code; the behaviour is measured on the reference machines from the outside.
; Basis: basic/PROVENANCE.md.

; --- ex_swap: SWAP a,b -----------------------------------------------------
; The only statement that writes two lvalues. The measured surface is the
; asymmetry between them (spec §3.3):
;
;   B=1:SWAP A,B   creates A            -- the first operand may be created
;   A=1:SWAP A,B   Illegal function call -- the second must already exist
;   SWAP A,Q(0)    accepted on an undimensioned Q -- the rule is about scalar
;                  creation order, not creation as such
;
; This comes from using var_alloc_or_find for the first and var_find_typed (never
; allocates) for the second. The reference's cause is probably that allocating the
; second can shift the variable table under the pointer already taken for the
; first; the behaviour is reproduced, not the mechanism.
;
; Type rule: exact equality. `%` != `!` != `#` all raise Type mismatch, as does
; `A%` against a bare (`!`) name. DEFINT changes what a bare name means, and the
; same rule applies.
;
; Strings move descriptors, not bodies (measured: LEN follows the value across the
; swap, and an aliased body (B$=A$) is undisturbed), so the exchange is a
; fixed-width byte swap of the value field and the string heap is never touched.
; The width is the type for 2/4/8 and 3 for a string descriptor.
;
; Both operands must start with a letter; the check is here, not in sw_operand,
; because sw_operand would feed a literal or function token to var_name_key, which
; manufactures a key from anything. Measured rows (ref / this build before the
; check):
;   SWAP A,1         Syntax error   Illegal function call, plus trailing output
;   SWAP 1,A         Syntax error   type mismatch
;   SWAP A,LEN("x")  Syntax error   Illegal function call, plus trailing output
; `SWAP A,1` is Syntax error because 1 is not a variable. skip_spaces leaves A =
; the current character, so the guard is two instructions.
ex_swap:
                call    req_letter          ; operand 1 not a name -> Syntax error
                call    ptr_get
                push    de                  ; [value 1]
                push    af                  ; [value 1][type 1]
                rst     $08
                db      ','
                call    req_letter          ; operand 2 not a name -> Syntax error
                ld      de,(ARYTAB)         ; the scalars' end, to see whether operand 2 is new
                push    de
                call    ptr_get
                pop     ix
                pop     bc                  ; B = type 1
                cp      b
                jp      nz,err_type
                ex      (sp),hl             ; HL = value 1, [cursor]
                push    hl
                ; A new operand 2 is Illegal function call, as on the VG-8020: it has been created
                ; by then, holding 0 or "", so the same SWAP works the second time. The arrays moved for it.
                ; Evidence: evidence/swapnew_probe.py.
                push    ix
                pop     hl
                ld      bc,(ARYTAB)
                or      a
                sbc     hl,bc
                jp      nz,err_illegal
                pop     hl
                ld      b,a                 ; a type is also its size: 2, 3 (a string's descriptor), 4 or 8
                ; What follows the two operands is the next statement's: `SWAP A,B,C` exchanges A and B, then is a Syntax
                ; error, as on both references (docs/spec-basic-swap3.md).
                call    mem_swap
                pop     hl
                ret
