; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
;
; files.asm -- disk files behind a handle, and the functions that work on sectors.
;
; The handle's record keeps the file pointer, the first cluster and the size. The directory entry gets the last two, with the date, when
; the handle is ensured or closed: until then neither a search nor another handle that was opened on the file sees the change, as on 2.20.

; The entry of record IX: HL, e_..., IY = the drive. Carry, and A = the error.
; IY = the drive of record IX, with the disk that the file is on. Carry, and A = the error.
filedrv:
        ld a,(ix+R_DRV)
        call drvrec
        ret c
        call seliy
        ret c
        call samevol
        ret z
        push ix
        ld a,E_WFILE
        call wrong
        jr z,fdv_1               ; "ignore": on this disk then
        ld (iy+D_OK),2
        call mount
        pop ix
        jr filedrv
fdv_1:   pop ix
        ret
; Z: record IX's file is on the disk in drive IY, as far as the volume ids say.
samevol:
        push hl
        push de
        push bc
        push ix
        pop hl
        ld de,R_VOLID
        add hl,de
        push iy
        pop de
        ex de,hl
        ld bc,D_VOLID
        add hl,bc
        ld b,4
sv_1:   ld a,(de)
        cp (hl)
        jr nz,sv_2
        inc hl
        inc de
        djnz sv_1
sv_2:   pop bc
        pop de
        pop hl
        ret

recent: bit F_DEAD,(ix+R_FLAG)
        ld a,E_HDEAD
        scf
        ret nz
recent1:
        call recplace
        ret c
        push hl
        call nametag
        pop hl
        sub (ix+R_DEV)
        ret z
        ld a,E_NOFIL            ; its creation or its new name was lost: an error answered with "abort"
        scf
        ret
; HL = the entry at the place that record IX names. Carry, and A = the error.
recplace: call filedrv
        ret c
        ld l,(ix+R_SEC)
        ld h,(ix+R_SEC + 1)
        ld (e_sec),hl
        ld a,(ix+R_OFF)
        ld (e_off),a
        ld l,(ix+R_DIR)
        ld h,(ix+R_DIR + 1)
        ld (d_dir),hl
        ld (u_own),ix
        jp entry

; Writes what is still in memory of record IX's file, and marks it: archive bit, date and time. Carry, and A = the error.
; What else waits for its drive goes too, also when the file has not changed, as on 2.20.
ensure: call ensbuf
        ret c
        ld a,(ix+R_DRV)
        call drvrec
es_out: call flushdrv           ; the calls with a file control block do this each time, those on a handle do not, as on 2.20
        xor a
        ret
; The same, but it stays in the buffers.
ensbuf: bit F_MOD,(ix+R_FLAG)
        ret z                   ; no carry: gethnd gave none, and BIT keeps it
        call recent1
        jr nc,ensent
        cp E_NOFIL              ; there is no entry to write: no error, as on 2.20
        jr z,es_1
        scf
        ret
ensent: push hl                 ; HL = its entry, for one who has looked at the disk already
        call readclock
        ld b,h
        ld c,l
        pop hl
        push de
        ld de,11
        add hl,de
        set 5,(hl)
        add hl,de
        pop de
        ld (hl),e
        inc hl
        ld (hl),d
        inc hl
        ld (hl),c
        inc hl
        ld (hl),b
        inc hl
        push hl
        call getsize
        pop de
        ld hl,x_first
        ld c,6
        ldir
        call setdirty
        push ix                 ; the other handles on the file learn it now, but not from a file control block, as on 2.20
        ld a,(ix+R_NUM)
        or a
        jr z,es_4
        ld ix,records
        ld b,RECORDS
es_2:   ld a,(ix+R_REFS)
        or a
        jr z,es_3
        bit 7,(ix+R_DEV)
        jr z,es_3
        ld a,(ix+R_FLAG)
        or a
        jr nz,es_3
        call samefile
        jr nz,es_3
        push bc
        call putsize
        pop bc
es_3:   ld de,RECSIZE
        add ix,de
        djnz es_2
es_4:   pop ix
es_1:   res F_MOD,(ix+R_FLAG)   ; before the writing: what an error stops is not tried again, as on 2.20
        xor a
        ret

; x_first, x_size from record IX. Keeps the flags.
getsize:
        push ix
        pop hl
        ld de,x_first
        ld bc,R_FIRST
        push af
        add hl,bc
        pop af
        ld c,6
        ldir
        ret
; And back.
putsize:
        push ix
        pop hl
        ld bc,R_FIRST
        add hl,bc
        ex de,hl
        ld hl,x_first
        ld c,6
        ldir
        ret
; x_end = the position behind x_count bytes. Carry, and A = the error: no sector number goes that far.
getend: ld de,(x_count)
        ld l,(ix+R_POS)
        ld h,(ix+R_POS + 1)
        add hl,de
        ld (x_end),hl
        ld l,(ix+R_POS + 2)
        ld h,(ix+R_POS + 3)
        ld bc,0
        adc hl,bc
        ld (x_end + 2),hl
        ld a,E_FILAL
        ret c
        ld a,h
        cp 2
        ccf
        ld a,E_FILAL
        ret

; Reads x_count bytes to x_ptr. Out: HL = the number, A = the error.
fileread:
        call filedrv
        jr c,fr_err
        bit 1,(ix+R_MODE)
        ld a,E_ACCV
        jr nz,fr_err
        call getsize
        call getend
        jr c,fr_err
        ld hl,(x_count)
        ld a,h
        or l
        jr z,x_end0
        ld hl,(x_size)          ; what is left in the file
        ld e,(ix+R_POS)
        ld d,(ix+R_POS + 1)
        or a
        sbc hl,de
        ex de,hl
        ld hl,(x_size + 2)
        ld c,(ix+R_POS + 2)
        ld b,(ix+R_POS + 3)
        sbc hl,bc
        jr c,fr_eof
        ld a,h
        or l
        jr nz,fr_1              ; 64 KB or more
        ld a,d
        or e
        jr z,fr_eof
        ld hl,(x_count)
        or a
        sbc hl,de
        jr c,fr_1
        ld (x_count),de
fr_1:   xor a
        ld (x_wr),a
        call xfile
        ld hl,(x_done)          ; also when the rest cannot be read
        ret c
x_end0: ld hl,(x_done)
        xor a
        ret
fr_eof: ld a,E_EOF
fr_err: ld hl,0
        ret

; Writes x_count bytes from x_ptr. Out: HL = the number, A = the error.
filewrite:
        call filedrv
        jr c,fr_err
        bit 0,(ix+R_MODE)
        ld a,E_ACCV
        jr nz,fr_err
        bit 0,(ix+R_ATTR)
        ld a,E_FILRO
        jr nz,fr_err
        call getsize
        ld hl,(x_count)
        ld a,h
        or l
        jr z,x_end0
        call getend
        jr c,fr_err
        call grow
        jr c,fr_err
        jr fw_go
; Clusters for x_end bytes; x_first and x_size as getsize gives them. Carry, and A = the error: the disk is full.
grow:   ld hl,(x_end)
        ld de,(x_end + 2)
        call cluscnt            ; the clusters for that, against those it has
        jr c,fw_full
        push hl
        ld hl,(x_size)
        ld de,(x_size + 2)
        call cluscnt
        ex de,hl
        pop hl
        or a
        sbc hl,de
        jr c,fw_enuf
        ret z
        ld (x_need),hl
        push de
        call enough
        pop de
        jr c,fw_full
        ld hl,0
        ld a,d
        or e
        jr z,fw_1
        ex de,hl
        dec hl
        call cluat
        ret c
fw_1:   ld (x_tail),hl
fw_2:   call newclus
        ret c
        push hl
        ex de,hl
        ld hl,(x_tail)
        ld a,h
        or l
        jr z,fw_3
        call fatput
        jr fw_4
fw_3:   ld (x_first),de
fw_4:   pop hl
        ld (x_tail),hl
        ld hl,(x_need)
        dec hl
        ld (x_need),hl
        ld a,h
        or l
        jr nz,fw_2
fw_enuf:
        or a
        ret
fw_full:
        ld a,E_DKFUL
        scf
        ret
fw_go:  ld a,1
fw_goa: ld (x_wr),a             ; 2: zeros instead of the caller's bytes
        set F_MOD,(ix+R_FLAG)   ; also when it goes wrong, as on 2.20
        call xfile
        jp c,fr_err
        call grown
        jr nc,fw_5
        ld hl,(x_end)
        ld (x_size),hl
        ld (x_size + 2),de
fw_5:   call putsize
        jp x_end0

; Carry: the end x_end is behind the size x_size. DE = the high half of x_end.
grown:  ld hl,(x_size)
        ld de,(x_end)
        or a
        sbc hl,de
        ld hl,(x_size + 2)
        ld de,(x_end + 2)
        sbc hl,de
        ret

; HL = the number of clusters for DE:HL bytes. Carry: too many for any disk.
cluscnt:
        ld a,d
        or e
        or h
        or l
        ret z
        ld a,h                  ; (size - 1) / 512
        or l
        dec hl
        jr nz,cl_1
        dec de
cl_1:   ld l,h
        ld h,e
        srl d
        rr h
        rr l
        ld a,d
        or a
        scf
        ret nz
        call toclus
        inc hl
        or a
        ret
; HL = the cluster's place in the chain for sector HL of the file, A = the sector in the cluster.
toclus: ld a,(iy+D_SPC)
        dec a
        and l
        ld b,(iy+D_CSH)
        inc b
        jr tc_2
tc_1:   srl h
        rr l
tc_2:   djnz tc_1
        ret

; Carry: there are no x_need free clusters.
enough: ld bc,(x_need)
        ld l,(iy+D_HINT)
        ld h,(iy+D_HINT + 1)
eg_1:   call pastmax
        ret c
        push hl
        call fatget
        ld a,h
        or l
        pop hl
        jr nz,eg_2
        dec bc
        ld a,b
        or c
        ret z
eg_2:   inc hl
        jr eg_1

; HL = cluster number HL of record IX's file, counted from 0. Carry, and A = the error: the chain is shorter.
cluat:  ex de,hl
        ld c,(ix+R_CLUS)
        ld b,(ix+R_CLUS + 1)
        ld a,b
        or c
        jr z,ca_1st
        ld l,e
        ld h,d
        ld a,l                  ; HL = the steps from the one we know
        sub (ix+R_CNUM)
        ld l,a
        ld a,h
        sbc a,(ix+R_CNUM + 1)
        ld h,a
        jr nc,ca_go
ca_1st: ld l,e
        ld h,d
        ld bc,(x_first)
ca_go:  push de
        ex de,hl
        ld h,b
        ld l,c
ca_1:   ld a,d
        or e
        jr z,ca_ok
        call fatnext
        jr c,ca_no
        dec de
        jr ca_1
ca_ok:  pop de
        ld (ix+R_CNUM),e
        ld (ix+R_CNUM + 1),d
        ld (ix+R_CLUS),l
        ld (ix+R_CLUS + 1),h
        or a
        ret
ca_no:  pop de                  ; the chain is shorter than the size
        ld a,h                  ; at its end; or it goes to where there is no cluster
        cp 0Fh
        jr nz,ca_brk
        ld a,l
        cp 0F8h
        jr nc,ca_end
ca_brk: xor a
        ld (io_wr),a
        ld a,4                  ; an abort is recommended, and there is no sector to tell
        ld (io_flg),a
ca_bad: ld a,E_BADFAT
        call derror
        jr nz,ca_bad
ca_end: ld a,E_FILAL
        scf
        ret

; x_count bytes between the caller, x_ptr, and record IX's file, from its pointer on, which moves along. The clusters are there.
; Carry, and A = the error: the pointer stays, as after an abort.
; The file pointer moves when all is done.
xfile:  ld l,(ix+R_POS)
        ld h,(ix+R_POS + 1)
        ld (x_pos),hl
        ld l,(ix+R_POS + 2)
        ld h,(ix+R_POS + 3)
        ld (x_pos + 2),hl
        call xfer
        ret c
        ld hl,(x_pos)
        ld (ix+R_POS),l
        ld (ix+R_POS + 1),h
        ld hl,(x_pos + 2)
        ld (ix+R_POS + 2),l
        ld (ix+R_POS + 3),h
        ret
; x_pos = x_pos + HL.
posup:  ld bc,(x_pos)
        add hl,bc
        ld (x_pos),hl
        ret nc
        ld hl,(x_pos + 2)
        inc hl
        ld (x_pos + 2),hl
        ret
xfer:   ld hl,(x_count)
        ld a,h
        or l
        ret z
        ld de,(x_pos)           ; the bytes in this sector
        ld a,d
        and 1
        ld d,a
        ld (x_off),de
        push hl
        ld hl,512
        or a
        sbc hl,de
        pop de                  ; the count
        or a
        sbc hl,de
        add hl,de
        jr c,xf_1               ; the sector's rest is less
        ex de,hl
xf_1:   ld (x_n),hl
        ld hl,(x_pos + 1)       ; the file's sector
        ld a,(x_pos + 3)
        rra
        rr h
        rr l
        call toclus
        push af
        call cluat
        pop de                  ; D = the sector in the cluster
        ret c
        call xdirect
        jr nc,xfer
        call clussec
        ld e,d
        ld d,0
        add hl,de
        ex de,hl
        call xsector
        ld hl,(x_n)
        call posup
        call xcopy
        ld hl,(x_pos)           ; at the end of a sector it is written, as on 2.20
        ld a,h
        and 1
        or l
        jr nz,xfer
        push ix
        ld ix,(curbuf)
        call flush1
        ld a,(bufclk)           ; and its buffer is the next to go
        sub 128
        ld (ix+B_AGE),a
        pop ix
        jr xfer

; x_buf = byte x_off of sector DE, in a buffer; x_n bytes there will be written when x_wr is not 0.
xsector:
        ld a,(x_wr)
        or a
        jr z,xs_get
        ld hl,(x_n)
        ld a,h
        cp 2
        jr nz,xs_part
        call getnew             ; all of it
        jr xs_1
xs_part:                        ; a sector behind the file's end: what is not written in it is 0, as on 2.20
        ld hl,(x_pos)
        ld a,h
        and 0FEh
        ld h,a
        ld l,0
        ld bc,(x_size)
        or a
        sbc hl,bc
        ld hl,(x_pos + 2)
        ld bc,(x_size + 2)
        sbc hl,bc
        jr c,xs_get
        call getnew
        push hl
        push de
        ld d,h
        ld e,l
        inc de
        ld (hl),0
        ld bc,511
        ldir
        pop de
        pop hl
        jr xs_1
xs_get: call getbuf
xs_1:   ld de,(x_off)
        add hl,de
        ld (x_buf),hl
        ld a,(x_wr)
        or a
        ret z
        jp setdirty

; x_n bytes between x_buf and the caller, x_ptr.
xcopy:  ld hl,(x_n)
        ld a,h
        or l
        ret z
        ld bc,BNCLEN
        or a
        sbc hl,bc
        jr nc,xc_1
        add hl,bc
        ld b,h
        ld c,l
        ld hl,0
xc_1:   ld (x_n),hl
        ld a,(x_wr)
        or a
        jr nz,xc_wr
        push bc
        ld hl,(x_buf)
        ld de,BOUNCE
        ldir
        ld (x_buf),hl
        pop bc
        call give
        jr xcopy
xc_wr:  dec a
        jr z,xc_w1
        call zbounce
        push bc
        jr xc_w2
xc_w1:  push bc
        ld hl,(x_ptr)
        ld de,BOUNCE
        call umove
        ld (x_ptr),hl
        pop bc
        push bc
xc_w2:  ld hl,BOUNCE
        ld de,(x_buf)
        ldir
        ld (x_buf),de
        pop bc
        call advance
        jr xcopy

f_rdabs:                        ; 2Fh: DE = the sector, L = the drive, 0 = A:, H = the number, to the transfer address
        xor a
        jr ab_1
f_wrabs:                        ; 30h
        ld a,1
ab_1:   ld (x_wr),a
        ld (x_sec),de
        push de
        push hl
        ld a,l
        inc a
        call drvlog
        jr c,ab_bad
        call guess
        ld (x_seen),a           ; a disk that has never been seen stays one, as on 2.20
        IF KERNEL = 0220h
        or a
        call z,mount            ; 2.20 looks at such a disk first, 2.31 reads it as one of 720 KB (evidence/dos231_probe.out)
        ENDIF
        call flushdrv
        pop hl
        pop de
        ld a,h
        ld (x_run),a
        ld hl,(dtaptr)
        ld (x_ptr),hl
        or a
        call nz,xdrive
        call forget             ; it may have been the boot sector
        ld a,(x_seen)
        or a
        jr nz,ab_2
        ld (iy+D_OK),a
ab_2:
        xor a
        ret
ab_bad: pop hl
        pop hl
        ret

f_alloc:                        ; 1Bh: E = the drive
        ld a,e
        call seldrv
        jr nc,al_1
        ld a,0FFh
        ret
al_1:   call flushall           ; what waits for the other drives too, as on 2.20
        ld e,(iy+D_FAT)
        ld d,(iy+D_FAT + 1)
        call getbuf             ; the FAT's first sector goes where the caller can see it
        ld de,(SSECBUF)
        ld (r_iy),de
        ld bc,512
        ldir
        push de                 ; the address behind it
        call dpbadr
        pop hl
        ld a,d
        or e
        jr nz,al_2
        ex de,hl                ; the RAM disk has a block with the FAT's address only, as on 2.20
al_2:   ld (r_ix),de
        ; HL = the number of free clusters
        ld bc,0
        ld hl,2
cf_1:   call pastmax
        jr c,cf_3
        push hl
        call fatget
        ld a,h
        or l
        pop hl
        jr nz,cf_2
        inc bc
cf_2:   inc hl
        jr cf_1
cf_3:   ld h,b
        ld l,c
        ld e,(iy+D_MAXC)
        ld d,(iy+D_MAXC + 1)
        dec de
        ld bc,512
        ld a,(iy+D_SPC)
        ret

f_dparm:                        ; 31h: L = the drive, DE = 32 bytes
        push de
        ld a,l
        call seldrv
        pop de
        ret c
        push de
        call zbounce
        push iy
        pop hl
        ld de,D_FAT             ; what lies in the record as it is wanted here
        add hl,de
        ld de,BOUNCE + 4
        ld bc,3
        ldir
        ld a,(iy+D_NUM)
        ld (BOUNCE),a
        ld a,2
        ld (BOUNCE + 2),a
        ld a,(iy+D_SPC)
        ld (BOUNCE + 3),a
        ld l,(iy+D_RENT)
        ld h,(iy+D_RENT + 1)
        ld (BOUNCE + 7),hl
        ld l,(iy+D_TOTAL)
        ld h,(iy+D_TOTAL + 1)
        ld (BOUNCE + 9),hl
        ld a,(iy+D_MEDIA)
        ld (BOUNCE + 11),a
        ld a,(iy+D_SPF)
        ld (BOUNCE + 12),a
        ld l,(iy+D_ROOT)
        ld h,(iy+D_ROOT + 1)
        ld (BOUNCE + 13),hl
        ld l,(iy+D_DATA)
        ld h,(iy+D_DATA + 1)
        ld (BOUNCE + 15),hl
        ld l,(iy+D_MAXC)
        ld h,(iy+D_MAXC + 1)
        inc hl                  ; one more than the highest that is used, as on 2.20
        ld (BOUNCE + 17),hl
        push iy
        pop hl
        ld de,D_VOLID
        add hl,de
        ld de,BOUNCE + 20
        ld bc,4
        ldir
        ld a,(iy+D_UNDEL)
        ld (BOUNCE + 19),a
        pop de
        push de
        ld hl,BOUNCE
        ld bc,32
        call umove
        pop de
        xor a
        ret

f_flush:                        ; 5Fh: B = the drive, 0 the current one, FFh all; D = FFh: forget what is in the buffers
        ld a,b
        inc a
        jr nz,fu_one
        push de
        call flushall
        pop de
        inc d
        jr nz,fu_ok
        ld a,MAXDRV
fu_all: push af
        call drvrec
        call nc,forget
        pop af
        dec a
        jr nz,fu_all
fu_ok:  xor a
        ret
fu_one: dec a
        call drvsel
        ret c
        push de
        call flushdrv
        pop de
        inc d
        call z,forget
        jr fu_ok
; Nothing of drive IY is kept, and its disk is looked at before it is used again.
forget: call dropdrv
        ld a,(iy+D_OK)
        or a
        ret z
        ld (iy+D_OK),2
        ret
