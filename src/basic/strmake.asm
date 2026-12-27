; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; strmake.asm -- making a string: the space for it, its temporary, its bytes.
;
; CLEAN-ROOM: own design, on the published cells: FRETOP (the last free byte: the string
; space is used downward from there), STKTOP (its floor, the byte below the space) and the
; temporaries at TEMPPT. Checked black-box against the VG-8020 by
; probes/basic/basic_probe_strpeak.py and basic_probe_strtop.py.
;
; Every operation makes one new string from its operands where they are; then the operands
; leave the temporaries, the newer first, and the result goes on. A full string space
; is collected first (basic/strspace.asm). A descriptor stays put during that, a body does
; not: a body's address is read after str_room, never before.
; What is made of other strings is in basic/strjoin.asm, copying and storing in basic/strstore.asm.

; --- str_room: A = a length -> DE = that many bytes of string space (0 for length 0).
; Keeps A; clobbers BC, HL, IX. Out of string space is raised.
str_room:
                or      a
                ld      de,0
                ret     z
                ld      c,a
                call    srm_try
                jr      nc,srm_ok
                push    bc
                call    str_gc
                pop     bc
                call    srm_try
                ld      a,ERRNO_STROOM
                jp      c,raise_now
srm_ok:
                ld      a,c
                ret
srm_try:                                    ; C = the length -> DE; CF: no room
                ld      hl,(FRETOP)
                ld      b,0
                or      a
                sbc     hl,bc
                ld      de,(STKTOP)
                rst     $20
                ret     c
                ld      (FRETOP),hl
                ex      de,hl
                inc     de                  ; (no string ends at $FFFF: CF stays clear)
                ret

; --- str_temp_alloc: A = a length -> HL = a new temporary, DE = its bytes, to fill (0 for
; length 0). --- str_push: A = a length, DE = its bytes -> HL = a new temporary for them.
; It is the value in hand (STRPTR). Both keep A and DE; clobber BC. No free one is String formula too complex.
str_temp_alloc:
                call    str_room
str_push:
                ld      hl,(TEMPPT)
                ld      bc,-(TEMPBASE-2)
                add     hl,bc
                ld      hl,(TEMPPT)
                jp      c,err_formula
                push    hl
                call    sst_put
                ld      (TEMPPT),hl
                pop     hl
                ld      (STRPTR),hl
                ret
