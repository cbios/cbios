; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
;
; handles.asm -- file handles, and the functions that act on a handle. files.asm has what they do for a disk file.

; IX = the record of handle B. Carry, and A = the error: there is none. Keeps BC, DE and HL.
gethnd: ld a,b
        cp HANDLES
        ld a,E_IHAND
        ccf
        ret c
        push hl
        call hndslot
        ld a,(hl)
        inc hl
        ld h,(hl)
        ld l,a
        or h
        push hl
        pop ix
        pop hl
        ret nz                  ; carry is clear from the OR
        ld a,E_NOPEN
        scf
        ret
hndslot:                        ; HL = the place of handle B in the table. Changes AF.
        ld a,b
        add a,a
        ld l,a
        ld h,handles / 256
        ret

; B = the lowest free handle, HL = its place in the table. Carry, and A = the error: all are in use.
newhnd: ld b,0
nh_lp:  call hndslot
        ld a,(hl)
        inc hl
        or (hl)
        dec hl
        ret z
        inc b
        ld a,b
        cp HANDLES
        jr nz,nh_lp
        ld a,E_NHAND
        scf
        ret

; Opens device A. Out: A = the error, B = the handle.
opendev:
        ld c,a
        call newhnd
        ret c
        ex de,hl
        ld ix,records
        push de
        ld de,RECSIZE
od_lp:  ld a,(ix+R_REFS)
        or a
        jr z,od_got
        ld a,(ix+R_NUM)
        add ix,de
        cp HANDLES              ; the last record: they are all in use, by the processes that wait too
        jr nz,od_lp
        pop hl
        ld a,E_NORAM
        scf
        ret
od_got: pop hl
        push ix
        pop de
        ld (hl),e
        inc hl
        ld (hl),d
        ld (ix+R_DEV),c
        ld a,(o_mode)
        ld (ix+R_MODE),a
        xor a                   ; the standard handles may be others now
        ld (rd_set),a
        inc (ix+R_REFS)
        xor a
        ld (ix+R_POS),a
        ld (ix+R_POS + 1),a
        ld (ix+R_POS + 2),a
        ld (ix+R_POS + 3),a
        ld a,c
        rlca
        ccf
        ret nc                  ; a file
        ld a,c
        or a
        ld a,0A3h               ; a device, in ASCII mode, the console
        jr z,od_1
        ld a,0A0h
od_1:   ld (ix+R_STAT),a
        xor a
        ret

; Opens the file at e_sec in d_dir, with the mode o_mode. Out: A = the error, B = the handle.
openfile:
        ld a,DEV_FILE
        call opendev
        ret c
        push bc
        ld a,(iy+D_NUM)
        ld (ix+R_DRV),a
        dec a
        ld (ix+R_STAT),a
        ld a,(o_mode)
        ld (ix+R_MODE),a
        call setplace
        ld (ix+R_FLAG),a
        ld (ix+R_CLUS),a
        ld (ix+R_CLUS + 1),a
        ld a,(hl)
        ld (ix+R_ATTR),a
        ld de,26 - 11
        add hl,de
        push ix
        pop de
        ex de,hl
        ld bc,R_FIRST
        add hl,bc
        ex de,hl
        ld c,6
        ldir
        inc de                  ; R_VOLID
        push iy
        pop hl
        ld c,D_VOLID
        add hl,bc
        ld c,4
        ldir
        pop bc
        xor a
        ret

; As gethnd, for a function that a file which was deleted under its handle cannot do. NZ: it is a disk file.
livehnd:
        call gethnd
        ret c
        ld a,(ix+R_DEV)
        and DEV_FILE
        ret z
        bit F_DEAD,(ix+R_FLAG)
        jr nz,lh_dead
        or a
        ret
lh_dead:
        ld a,E_HDEAD
        scf
        ret

f_open:                         ; 43h: DE = the name or block, A = the mode. A device pays no heed to the mode.
        ld (o_mode),a
        call locate
        ret c
        jr z,op_1
op_dev: ld a,(p_dev)
        jp opendev
op_1:   ld de,11
        add hl,de
        bit 4,(hl)
        ld a,E_DIRX
        ret nz
        bit 3,(hl)
        ld a,E_IATTR
        ret nz
        jr openfile

f_create:                       ; 44h: DE = the name, A = the mode, B = the attributes
        ld (o_mode),a
        ld a,b
        ld (c_attr),a
        bit 3,a                 ; no volume name, whatever the string is
        ld a,E_IATTR
        ret nz
        call getpath
        call walk
        ret c
        ld hl,c_attr
        ld a,(p_dev)
        inc a
        jr z,ct_1
        bit 4,(hl)              ; a directory with a device's name
        ld a,E_IDEV
        ret nz
        jr op_dev
ct_1:   push hl
        call rootdots
        pop hl
        ret c
        ld a,(p_flags)          ; also one that was cut off the extension
        bit 5,a
        jp nz,rn_bad
        bit 4,(hl)
        jr nz,ct_2
        call newhnd
        ret c
ct_2:   call creatfree
        ret c
        ld a,(c_attr)
        bit 4,a
        jp z,openfile
        ld b,0FFh
        xor a
        ret

f_close:                        ; 45h
        call gethnd
        ret c
        push bc
        ld a,b
        inc a
        ld (u_cls),a
        bit 7,(ix+R_DEV)
        call nz,ensure
        jr nc,cl_ok
        cp E_IDRV               ; the RAM disk that it was on is gone
        jr z,cl_ok
        scf
cl_ok:
        ld b,a
        ld a,0
        ld (u_cls),a
        ld a,b
        pop bc
        ret c
drophnd:                        ; handle B goes; IX = its record. A = 0.
        dec (ix+R_REFS)
        call hndslot
        xor a
        ld (rd_set),a
        ld (hl),a
        inc hl
        ld (hl),a
        ret

f_hdelete:                      ; 52h: of a device no more than its handle goes; a file's goes also when the file cannot be deleted
        call livehnd
        ret c
        jr z,drophnd
        push bc
        ld a,b
        inc a
        ld (u_cls),a            ; the handle goes at a disk error too
        call ensbuf             ; its clusters have to be in its entry
        call nc,recent
        call nc,delete
        pop bc
        push af
        ld a,0
        ld (u_cls),a
        jr c,hd_1
        ld (ix+R_FLAG),1 << F_DEAD      ; and nothing to write any more
hd_1:
        call drophnd
        pop af
        ret

f_dup:                          ; 47h
        call gethnd
        ret c
        push ix
        pop de
        call newhnd
        ret c
        ld (hl),e
        inc hl
        ld (hl),d
        inc (ix+R_REFS)
        xor a
        ld (rd_set),a
        ret

f_ensure:                       ; 46h
        call gethnd
        ret c
        bit 7,(ix+R_DEV)
        ld a,0
        jp nz,ensure
        ret

f_hrename:                      ; 53h: HL = the new name
        ld a,1
        call hready
        ret c
        ret z
        call rename
        ret c
        jr setplace
f_hmove:                        ; 54h: HL = the new directory
        ld a,1
        call hready
        ret c
        ret z
        call move
        ret c
; Record IX gets the place of the entry that was found or made, and its name's tag. A = 0, HL = behind the name. Changes B and DE.
setplace:
        ld hl,(e_sec)
        ld (ix+R_SEC),l
        ld (ix+R_SEC + 1),h
        ld a,(e_off)
        ld (ix+R_OFF),a
        ld hl,(d_dir)
        ld (ix+R_DIR),l
        ld (ix+R_DIR + 1),h
        call entry
        call nametag
        ld (ix+R_DEV),a
        xor a
        ret
; For a change to handle B's directory entry: it has what was written, and its place is known. Z, A = 0: it is a device.
hready: ld (c_attr),a
        ld (u_new),hl
        call livehnd
        ret c
        ret z
        ld a,(c_attr)           ; 0: a question. The answer is without what was written since, as on 2.20
        or a
        call nz,ensbuf
        ret c
        call recent
        ret c
        or 1
        ret

f_seek:                         ; 4Ah: DE:HL = the offset, A = 0 from the start, 1 from here, else from the end; a device's end is 0
        push af
        call livehnd
        jr nc,sk_1
        pop hl
        ret
sk_1:   jr z,sk_dev
        pop af
        dec a
        jr z,sk_here
        inc a
        jr z,sk_2
        push de
        push hl
        call getsize
        pop hl
        pop de
        ld bc,(x_size)
        add hl,bc
        ex de,hl
        ld bc,(x_size + 2)
        adc hl,bc
        ex de,hl
        jr sk_2
sk_dev: pop af
        dec a
        jr nz,sk_2
sk_here:
        ld c,(ix+R_POS)
        ld b,(ix+R_POS + 1)
        add hl,bc
        ex de,hl
        ld c,(ix+R_POS + 2)
        ld b,(ix+R_POS + 3)
        adc hl,bc
        ex de,hl
sk_2:   ld (ix+R_POS),l
        ld (ix+R_POS + 1),h
        ld (ix+R_POS + 2),e
        ld (ix+R_POS + 3),d
        xor a
        ret

f_htest:                        ; 4Ch: DE = a name or block. A device is never "the same file"; its handle is not even looked at
        ld a,b
        ld (c_attr),a
        call locate
        ret c
        ld b,0
        ld a,b
        ret nz
        ld a,(c_attr)
        ld b,a
        call livehnd
        ret c
        ld b,0
        jr z,ht_1
        call samefile
        jr nz,ht_1
        dec b
ht_1:   xor a
        ret

f_hattr:                        ; 55h: A = 1: set them to L; bit 7 is a device's
        call hready
        ret c
        ld l,80h
        ret z
        ld bc,(u_new)
        ld a,(c_attr)
        call attr
        or a
        ret nz
        ld (ix+R_ATTR),l
        ret

f_hftime:                       ; 56h: a device's time (DE) and date (HL) are the clock's; setting them does nothing
        call hready
        ret c
        ld a,(c_attr)
        jp nz,ftime
        jp ft_dev
