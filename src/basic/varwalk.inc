; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
;
; varwalk.inc -- the search over the simple variables (basic/varfind.asm). The entry layout is in docs/concepts/variables.md:
;   type, name (2 bytes), value
; where the type is the value's size: 2 integer, 3 string descriptor, 4 single, 8 double. An entry is thus
; type + 3 bytes long. The formals of a running FN call have the same layout in PARM1.
; CLEAN-ROOM: own-design; the layout is measured by PEEKing a variable table (evidence/vartab_run.out).

; vt_find: HL = the first entry, DE = the end, BC = the name (B first letter), (VARTYPE) = the type.
; Callers fall into it. out: CF and HL = its value, or no carry and HL = the end. Keeps BC, DE. Clobbers A.
vt_find:
                ld      a,l
                cp      e
                jr      nz,vt_try
                ld      a,h
                cp      d
                ret     z                   ; the end: not found (carry clear)
vt_try:
                ld      a,(VARTYPE)
                cp      (hl)
                jr      nz,vt_step
                inc     hl
                ld      a,(hl)
                cp      b
                jr      nz,vt_back
                inc     hl
                ld      a,(hl)
                inc     hl
                cp      c
                scf
                ret     z
                dec     hl
                dec     hl
vt_back:
                dec     hl
vt_step:
                ld      a,(hl)
                add     a,3
                add     a,l
                ld      l,a
                jr      nc,vt_find
                inc     h
                jr      vt_find
