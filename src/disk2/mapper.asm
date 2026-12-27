; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
;
; mapper.asm -- ALL_SEG and FRE_SEG: which segment of which mapper is in use. Interrupts are off, on the caller's stack.
; The counts are in the variable table, in page 3, 8 bytes per mapper: +0 slot, +1 segments, +2 free, +3 system, +4 user.

; IX = the first mapper's counts, HL = its segments' states.
segtab: ld ix,(vartab)
        ld hl,segstat
        ret

; A = 0: a user segment, the lowest free one; otherwise a system segment, the highest. B = 0: in the primary mapper; else its slot in
; bits 0-3 and 7, and in bits 4-6 where to look: 0 there, 1 anywhere else, 2 there first, 3 anywhere else first.
; Out: carry: none. Else A = the segment, B = its slot (0 when called with 0). C is lost; the stub keeps DE, HL and IX.
allseg_k:
        ld e,a
        ld a,b
        or a
        jr nz,as_any
        call segtab
        call as_try
        ld b,0
        ret
as_any: and 8Fh
        ld c,a
        ld a,b
        and 70h
        jr z,as_here
        cp 10h
        jr z,as_other
        cp 20h
        jr nz,as_3
        push de
        call as_here
        pop de
        ret nc
        jr as_other
as_3:   cp 30h
        scf
        ret nz
        push de
        call as_other
        pop de
        ret nc
as_here:
        call findmap            ; the mapper in slot C
        ret c
        call as_try
        ld b,(ix+0)
        ret
as_other:
        call segtab
ao_lp:  ld a,(ix+0)
        or a
        scf
        ret z
        cp c
        jr z,ao_next
        call as_try
        ld b,(ix+0)
        ret nc
ao_next:
        ld l,0
        inc h
        push bc
        ld bc,8
        add ix,bc
        pop bc
        jr ao_lp

; A free segment of the mapper at IX, its states at HL; E = the kind. Changes A, B, L.
as_try: ld b,(ix+1)
        ld a,(ix+2)
        or a
        scf
        ret z
        ld a,e
        or a
        jr nz,at_sys
        ld l,0
at_u:   ld a,(hl)
        or a
        jr z,at_uok
        inc l
        djnz at_u
        scf
        ret
at_uok: ld a,(level)            ; whose it is: "join" frees it
        add a,SEG_USER
        ld (hl),a
        inc (ix+4)
        jr at_ok
at_sys: ld l,b
at_s:   dec l
        ld a,(hl)
        or a
        jr z,at_sok
        djnz at_s
        scf
        ret
at_sok: ld (hl),SEG_SYS
        inc (ix+3)
at_ok:  dec (ix+2)
        ld a,l
        or a
        ret

; IX = the entry of the mapper in slot C, HL = its states. Carry: there is none.
findmap:
        call segtab
fm_lp:  ld a,(ix+0)
        or a
        scf
        ret z
        cp c
        ret z
        inc h
        push bc
        ld bc,8
        add ix,bc
        pop bc
        jr fm_lp

; A = the segment, B = the mapper's slot or 0. Carry: it is not there, or free already.
freseg_k:
        ld e,a
        call segtab
        ld a,b
        or a
        jr z,fs_1
        and 8Fh
        ld c,a
        call findmap
        ret c
fs_1:   ld a,e
        cp (ix+1)
        ccf
        ret c
        ld l,e
        ld a,(hl)
        or a
        scf
        ret z
        ld (hl),SEG_FREE
        inc (ix+2)
        dec a
        jr z,fs_sys
        dec (ix+4)
        or a
        ret
fs_sys: dec (ix+3)
        xor a
        ret
