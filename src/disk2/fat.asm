; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
;
; fat.asm -- clusters and their chains, in a FAT of 12-bit entries (ECMA-107). IY = the drive's record.

; HL = the byte HL of the FAT, in a buffer. Keeps BC and DE.
fatbyte:
        push de
        ld a,h
        push hl
        srl a                   ; 512 bytes in a sector
        ld l,(iy+D_FAT)
        ld h,(iy+D_FAT + 1)
        ld e,a
        ld d,0
        add hl,de
        ex de,hl
        call getbuf
        push ix
        ld ix,(curbuf)
        ld (ix+B_FAT),3
        pop ix
        pop de
        ld a,d
        and 1
        ld d,a
        add hl,de
        pop de
        ret

; HL = HL * 3 / 2, carry: HL was odd. Keeps BC and DE.
fatoff: push de
        ld d,h
        ld e,l
        srl d
        rr e
        push af
        add hl,de
        pop af
        pop de
        ret

; Carry: cluster HL is above the highest. Keeps A, BC and HL.
pastmax:
        ld e,(iy+D_MAXC)
        ld d,(iy+D_MAXC + 1)
        ex de,hl
        or a
        sbc hl,de
        ex de,hl
        ret

; HL = the cluster after HL; carry: it was the last. Keeps BC and DE.
fatnext:
        push de
        call fatget
        call pastmax
        pop de
        ret c
        ld a,h
        or a
        ret nz
        ld a,l
        cp 2
        ret

; HL = the entry of cluster HL. Keeps BC and DE.
fatget: push de
        call fatoff
        push af
        ld d,h
        ld e,l
        call fatbyte
        ld a,(hl)
        inc e
        jr nz,fg_same
        inc d
        bit 0,d
        jr nz,fg_same
        push af                 ; the second byte is in the next sector
        ex de,hl
        call fatbyte
        pop af
        jr fg_got
fg_same:
        inc hl
fg_got: ld h,(hl)
        ld l,a
        pop af
        jr nc,fg_1
        ld a,4                  ; an odd one: the upper 12 bits
fg_2:   srl h
        rr l
        dec a
        jr nz,fg_2
fg_1:   ld a,h
        and 0Fh
        ld h,a
        pop de
        ret

; The entry of cluster HL := DE. Keeps BC, DE and HL.
fatput: push hl
        push de
        push bc
        call fatoff
        jr c,fp_odd
        push hl
        call fatbyte
        ld (hl),e
        call setdirty
        pop hl
        inc hl
        call fatbyte
        ld a,(hl)
        and 0F0h
        or d
        ld (hl),a
        jr fp_end
fp_odd: ex de,hl
        add hl,hl
        add hl,hl
        add hl,hl
        add hl,hl
        ex de,hl
        push hl
        call fatbyte
        ld a,(hl)
        and 0Fh
        or e
        ld (hl),a
        call setdirty
        pop hl
        inc hl
        call fatbyte
        ld (hl),d
fp_end: call setdirty
        pop bc
        pop de
        pop hl
        ret

; As getbuf, for the sector DE of a directory: 2.20 looks at the FAT first when it is a subdirectory's. Keeps BC, DE, IX, IY.
dirbuf: push bc
        push de
        ld l,(iy+D_DATA)
        ld h,(iy+D_DATA + 1)
        ex de,hl
        or a
        sbc hl,de
        jr c,db_2
        ld b,(iy+D_CSH)
        inc b
        jr db_1
db_0:   srl h
        rr l
db_1:   djnz db_0
        inc hl
        inc hl
        call fatnext
db_2:   pop de
        pop bc
        jp getbuf

; Frees the chain from cluster HL on.
freechain:
        ld a,h
        or a
        jr nz,fc_1
        ld a,l
        cp 2
        ret c
fc_1:   push hl
        ld e,(iy+D_HINT)
        ld d,(iy+D_HINT + 1)
        or a
        sbc hl,de
        pop hl
        jr nc,fc_2
        ld (iy+D_HINT),l
        ld (iy+D_HINT + 1),h
fc_2:   push hl
        call fatnext
        ex (sp),hl
        push af
        ld de,0
        call fatput
        pop af
        pop hl
        jr nc,fc_1
        ret

; Every sector of the FAT read, and when the second FAT holds no deleted files, to be written again.
fatsame:
        ld b,(iy+D_SPF)
        ld e,(iy+D_FAT)
        ld d,(iy+D_FAT + 1)
ue_1:   call getbuf
        push ix
        ld ix,(curbuf)
        ld (ix+B_FAT),3
        pop ix
        ld a,(iy+D_UNDEL)
        or a
        call z,setdirty
        inc de
        djnz ue_1
        ret

; HL = a free cluster, the lowest, now the end of a chain. Carry, and A = the error: the disk is full.
newclus:
        ; Clusters are about to be allocated: both FATs are the same again.
        ld a,(iy+D_UNDEL)
        or a
        jr z,undelend_x
        call fatsame            ; first with the mark still there: a sector that cannot be read does not come from the second FAT (fat2nd)
        call flushdrv           ; after it: when that fails, a new file's entry has not been written
        xor a
        call undelput
        call fatsame
undelend_x:
        ld l,(iy+D_HINT)
        ld h,(iy+D_HINT + 1)
nc_1:   call pastmax
        ld a,E_DKFUL
        ret c
        push hl
        call fatget
        ld a,h
        or l
        pop hl
        jr z,nc_2
        inc hl
        jr nc_1
nc_2:   ld (iy+D_HINT),l
        ld (iy+D_HINT + 1),h
        ld de,0FFFh
        call fatput
        or a
        ret


; HL = the first sector of cluster HL. Keeps BC and DE.
clussec:
        push de
        push bc
        dec hl
        dec hl
        ld b,(iy+D_CSH)
        inc b
        jr cs_2
cs_1:   add hl,hl
cs_2:   djnz cs_1
        ld e,(iy+D_DATA)
        ld d,(iy+D_DATA + 1)
        add hl,de
        pop bc
        pop de
        ret
