; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
;
; fcb.asm -- the functions with a file control block: 0Fh-17h, 21h-24h, 26h-28h. The block's published fields: Program Interface Specification,
; chapter 3; what the calls do with them: kernel 2.20 as measured (evidence/dos2k_fcb_220.out, dos2k_fcbsys_220.out).
;
; A call copies the block, makes a handle's record of it (fcbrec), which files.asm reads and writes with, and puts the results back.
; At $F37D A and L are CP/M's code: 0, 1 or FFh. At $F37A A is the error, L the code, and a block transfer's count is in DE.

FC_EX   equ 12                  ; the extent, its low byte
FC_AT   equ 13                  ; the attributes
FC_RS   equ 14                  ; the record size; for the calls with records of 128 bytes the extent's high byte,
FC_RC   equ 15                  ; and the records in this extent
FC_SZ   equ 16
FC_VOL  equ 20
FC_IN   equ 24                  ; ours, 8 bytes: bit 7 = written to, bits 4-6 = the drive, 0-3 = the entry in its sector; or a device's number
FC_SEC  equ 25                  ; the entry's sector
FC_1ST  equ 27                  ; the first cluster, 12 bits; above it bits 8-11 of the place of the one below
FC_CLU  equ 29                  ; a cluster of the file, 12 bits; bit 12 = read only, bit 13 = a device, bit 14 = was opened
FC_CNUM equ 31                  ; its place in the chain, bits 0-7
FC_CR   equ 32                  ; the record in the extent
FC_RR   equ 33                  ; the random record
FC_LEN  equ 37

fcbget: ld (fcbptr),de
        ex de,hl
        ld de,BOUNCE
        ld bc,FC_LEN
        call umove
        ld hl,BOUNCE
        ld de,fcb
        ld c,FC_LEN
        ldir
        ret
fcbput: ld hl,fcb
        ld de,BOUNCE
        ld bc,FC_LEN
        ldir
        ld hl,BOUNCE
        ld de,(fcbptr)
        ld c,FC_LEN
        jp umove

; The ends: A = the error, L = the code.
fc_put: call fcbput
fc_ok:  xor a
        ld l,a
        jr fc_end
fc_one: ld l,1
        jr fc_end
fc_none:
        ld a,E_NOFIL
fc_ff:  ld l,0FFh
fc_end: ld h,0
fc_way: ld c,a
        ld a,(r_via)
        or a
        ld a,c
        ret nz
        ld a,l
        ret

; pathbuf = drive and name of the block at HL, as a string. A space in a name is left out, as 2.20 does.
fcname: ld a,(hl)
        inc hl
        and 1Fh
        jr nz,fn_drv
        ld a,(curdrv)
fn_drv: ld (p_def),a
        ld de,pathbuf
        ld bc,8 * 256
        call fn_part
        ld a,'.'
        ld (de),a
        inc de
        ld bc,3 * 256
        push de
        call fn_part
        pop hl
        or a
        sbc hl,de
        jr nz,fn_ext
        dec de                  ; no extension
fn_ext: xor a
        ld (de),a
        ret
fn_part:
        ld a,(hl)
        inc hl
        call dbl
        jr nz,fn_ch
        cp ' '
        jr z,fn_sp
fn_ch:  ld (de),a
        inc de
fn_sp:  djnz fn_part
        ret

; Looks for that name, with the attributes A allowed. Out: HL = the entry, d_..., e_...; NZ: it is a device, p_dev. Carry, and A = the error.
fclook: push af
        call walk
        jr c,fk_err
        ld a,(p_dev)
        inc a
        jr z,fk_file
        pop af
        or 1
        ret
fk_file:
        ld a,(p_flags)
        and 0F8h
        ld a,E_NOFIL
        scf
        jr z,fk_err
        call rootdots
        jr c,fk_err
        pop af
        call findfirst
        jp c,lo_no
        xor a
        ret
fk_err: pop bc
        ret

; --- open, create, close ---

f_fopen:                        ; 0Fh: a hidden file is found, one of the system is not
        call fcbget
fo_1:   ld hl,fcb
        call fcname
        ld a,2
        call fclook
        jp c,fc_ff
fo_got: jr nz,fo_dev
        ld de,fcb + 1
        ld bc,11
        ldir
        ld a,(hl)
        ld (fcb + FC_AT),a
        and 1
        rlca
        rlca
        rlca
        rlca
        or 40h                  ; the block is one that was opened
        ld (fcb + FC_CLU + 1),a
        ld de,26 - 11
        add hl,de
        ld de,fcb + FC_1ST
        ld bc,2
        ldir
        ld de,fcb + FC_SZ
        ld c,4
        ldir
        push iy
        pop hl
        ld c,D_VOLID
        add hl,bc
        ld de,fcb + FC_VOL
        ld c,4
        ldir
        ld hl,(e_sec)
        ld (fcb + FC_SEC),hl
        ld a,(iy+D_NUM)
        dec a
        rlca
        rlca
        rlca
        rlca
        ld hl,e_off
        or (hl)
fo_set: ld (fcb + FC_IN),a
        xor a
        ld (fcb + FC_CLU),a
        ld (fcb + FC_CNUM),a
        ld (fcb + FC_RS),a
        call fcrc
        ld (fcb + FC_RC),a
        ld a,(fcb + FC_CR)
        push af
        xor a
        ld (fcb + FC_CR),a
        call seqrec
        pop af
        ld (fcb + FC_CR),a
        call sysrr
        jp fc_put
fo_dev: ld hl,fcb + 9           ; the device's name, without what followed it
        ld b,3
fo_d1:  ld (hl),' '
        inc hl
        djnz fo_d1
        ld hl,pat
        ld de,fcb + 1
        ld bc,8
        ldir
        ld a,80h
        ld (fcb + FC_AT),a
        ld hl,0
        ld (fcb + FC_SZ),hl
        ld (fcb + FC_SZ + 2),hl
        ld (fcb + FC_1ST),hl
        dec hl
        ld (fcb + FC_VOL),hl
        ld (fcb + FC_VOL + 2),hl
        ld a,20h
        ld (fcb + FC_CLU + 1),a
        ld a,(p_dev)
        jr fo_set

f_fmake:                        ; 16h: with an extent it only opens the file
        call fcbget
        ld hl,fcb
        call fcname
        ld a,(fcb + FC_EX)
        or a
        jr z,fm_1
        ld a,2
        call fclook
        ld a,E_IDRV             ; as 2.20
        jp c,fc_ff
        jp fo_got
fm_1:   call walk
        jp c,fc_ff
        ld a,(p_dev)
        inc a
        jp nz,fo_got
        call rootdots
        jp c,fc_ff
        xor a
        ld (c_attr),a
        ld h,a
        ld l,a
        ld (u_own),hl
        call create
        call nc,fcflush
        jp c,fc_ff
        call entry
        xor a
        jp fo_got

; To the disk at once, unlike a handle's calls, as on 2.20.
fcflush:
        call flushall
        xor a
        ret

f_fclose:                       ; 10h: the entry gets what was written; when nothing was, the disk is not looked at
        call fcbget
        call fcload
        jp nz,fc_ok
        bit F_MOD,(ix+R_FLAG)
        jp z,fc_ok
        call recent1
        jp c,fc_ff
        ld de,fcb + 1           ; is it still the entry of this file?
        ld b,11
fx_1:   ld a,(de)
        cp (hl)
        jp nz,fc_none
        inc hl
        inc de
        djnz fx_1
        call entry
        call nc,ensent          ; not ensure: a program that ignored "wrong disk" would be asked again
        jp c,fc_ff
        call fcstore
        jp fc_put

; IX = fcbrec, the file of the block as a handle's record. NZ: it is a device's.
fcload: ld ix,fcbrec
        ld hl,fcbrec
        ld b,RECSIZE
fl_1x:  ld (hl),0
        inc hl
        djnz fl_1x
        ld a,(fcb + FC_IN)
        ld c,a
        ld a,(fcb + FC_CLU + 1)
        bit 5,a
        jr z,fl_file
        ld (ix+R_DEV),c
        ld (ix+R_STAT),0A0h
        ret
fl_file:
        ld b,a
        rlca
        rlca
        rlca
        rlca
        and 1
        ld (ix+R_ATTR),a
        ld a,b
        and 0Fh
        ld h,a
        ld a,(fcb + FC_CLU)
        ld l,a
        ld (fcbrec + R_CLUS),hl
        ld (ix+R_DEV),DEV_FILE
        ld a,c
        rlca
        and 1                   ; F_MOD
        ld (ix+R_FLAG),a
        ld a,c
        and 0Fh
        ld (ix+R_OFF),a
        ld a,c
        rrca
        rrca
        rrca
        rrca
        and 7
        inc a
        bit 6,b
        jr nz,fl_drv
        ld a,(fcb)              ; it was never opened
        or a
        jr nz,fl_drv
        ld a,(curdrv)
fl_drv: ld (ix+R_DRV),a
        ld hl,(fcb + FC_SEC)
        ld (fcbrec + R_SEC),hl
        ld hl,(fcb + FC_1ST)
        ld a,h
        and 0Fh
        ld b,a
        ld a,h
        ld h,b
        ld (fcbrec + R_FIRST),hl
        rrca
        rrca
        rrca
        rrca
        and 0Fh
        ld h,a
        ld a,(fcb + FC_CNUM)
        ld l,a
        ld (fcbrec + R_CNUM),hl
        ld hl,fcb + FC_SZ
        ld de,fcbrec + R_SIZE
        ld bc,4
        ldir
        ld de,fcbrec + R_VOLID
        ld c,4
        ldir
        xor a
        ret

; The block again, from fcbrec.
fcstore:
        ld a,(ix+R_DEV)
        cp DEV_FILE
        ret nz
        ld hl,fcbrec + R_SIZE
        ld de,fcb + FC_SZ
        ld bc,4
        ldir
        ld hl,fcb + FC_IN
        res 7,(hl)
        bit F_MOD,(ix+R_FLAG)
        jr z,fcb_fe_1
        set 7,(hl)
fcb_fe_1:
        ld hl,(fcbrec + R_CNUM)
        ld a,l
        ld (fcb + FC_CNUM),a
        ld a,h
        rlca
        rlca
        rlca
        rlca
        ld hl,(fcbrec + R_FIRST)
        or h
        ld h,a
        ld (fcb + FC_1ST),hl
        ld hl,(fcbrec + R_CLUS)
        ld a,(fcb + FC_CLU + 1)
        and 0F0h
        or h
        ld h,a
        ld (fcb + FC_CLU),hl
        ret

; --- records of 128 bytes ---

; A = the records of 128 bytes in the block's extent, 0 to 80h, by the block's size.
fcrc:   ld hl,(fcb + FC_SZ + 1)
        ld a,(fcb + FC_SZ + 3)
        add hl,hl
        rla
        add hl,hl
        rla
        ld l,h
        ld h,a                  ; the extent that the size ends in
        ld a,(fcb + FC_EX)
        ld e,a
        ld a,(fcb + FC_RS)
        ld d,a
        or a
        sbc hl,de
        ld a,80h
        jr z,rc_1
        ret nc
        xor a
        ret
rc_1:   ld hl,(fcb + FC_SZ)
        ld a,h
        and 3Fh
        ld h,a
        ld de,127
        add hl,de
        add hl,hl
        ld a,h
        ret

; fc_rec = the record that the extent and the current record tell.
seqrec: ld a,(fcb + FC_EX)
        ld l,a
        ld a,(fcb + FC_RS)
        ld h,a
        srl h
        rr l
        ld (fc_rec + 1),hl
        ld a,0
        rra
        ld b,a
        ld a,(fcb + FC_CR)
        and 7Fh
        or b
        ld (fc_rec),a
        xor a
        ld (fc_rec + 3),a
        ret
; At $F37A the block's random record follows, as on 2.20.
sysrr:  ld a,(r_via)
        or a
        ret z
setrr:  ld hl,fc_rec
        ld de,fcb + FC_RR
        ld bc,3
        ldir
        ret

f_setrnd:                       ; 24h
        call fcbget
        call seqrec
        call setrr
        jp fc_put

f_wrseq:                        ; 15h
        ld a,1
        jr sq_1
f_rdseq:                        ; 14h
        xor a
sq_1:   ld (fc_wr),a
        call fcbget
        call seqrec
        call sysrr
        call rec128
        jr z,sq_got
        ld b,a                  ; at the end of the file 2.20 has 1 for the error of a sequential read
        ld a,(fc_wr)
        or a
        ld a,b
        jr nz,rn_err
        cp E_EOF
        jr z,sq_eof
        cp E_IDRV               ; a block that was never opened
        jr z,sq_eof
        cp E_FILAL
        jr nz,rn_err
sq_eof: ld a,(fcbrec + R_DEV)
        cp DEV_FILE
        ld a,b
        jr nz,rn_err
        ld a,1
        jr rn_err
sq_got: ld a,(fcb + FC_CR)
        inc a
        ld (fcb + FC_CR),a
        jp p,sq_same
        xor a
        ld (fcb + FC_CR),a
        ld hl,fcb + FC_EX
        inc (hl)
        jr nz,sq_2
        ld hl,fcb + FC_RS
        inc (hl)
sq_2:   ld a,(fc_wr)            ; the count belongs to the extent before after a read, as on 2.20
        or a
        jr z,sq_end
        call fcrc
        jr sq_set
sq_same:
        ld b,a
        ld a,(fc_wr)
        or a
        jr z,sq_end
        ld a,(fcb + FC_RC)
        cp b
        jr nc,sq_end
        ld a,b
sq_set: ld (fcb + FC_RC),a
sq_end: jp fc_put
rn_err: push af
        call fcbput
        pop af
        jp fc_one

f_wrzer:                        ; 28h: what comes between the file's end and the record gets zeros
        ld a,2
        jr rn_1
f_wrrnd:                        ; 22h
        ld a,1
        jr rn_1
f_rdrnd:                        ; 21h
        xor a
rn_1:   ld (fc_wr),a
        call fcbget
        ld hl,(fcb + FC_RR)
        ld (fc_rec),hl
        ld a,(fcb + FC_RR + 2)
        ld (fc_rec + 2),a
        ld a,l                  ; the extent and the record for it
        and 7Fh
        ld (fcb + FC_CR),a
        ld a,(fc_rec + 2)
        add hl,hl
        rla
        ld (fcb + FC_RS),a
        ld a,h
        ld (fcb + FC_EX),a
        call rec128
        jr nz,rn_err
        call fcrc
        jr sq_set

; Record fc_rec, 128 bytes, between the file and the transfer address, in the direction fc_wr; 2 = a write that fills up with zeros.
; NZ, and A = the error.
rec128: call fcload
        ld hl,(fc_rec)
        ld a,(fc_rec + 2)
        srl a
        rr h
        rr l
        ld (ix+R_POS + 3),a
        ld (ix+R_POS + 2),h
        ld (ix+R_POS + 1),l
        ld a,0
        rra
        ld (ix+R_POS),a
        xor a
        ld (zg_any),a
        ld a,(fc_wr)
        cp 2
        jr nz,r1_go
        call zerogap
        ld hl,0
        jr c,r1_end
r1_go:  ld hl,128
        call fcmove
r1_end: push af
        push hl
        ld a,(zg_any)
        or a
        jr z,r1_fit
        ld hl,(fcbrec + R_POS)
        ld (fcbrec + R_SIZE),hl
        ld hl,(fcbrec + R_POS + 2)
        ld (fcbrec + R_SIZE + 2),hl
r1_fit:
        call fcstore
        pop de
        pop af
        or a
        ret nz
        ld a,(fc_wr)
        or a
        jr nz,r1_ok
        bit S_EOF,(ix+R_STAT)   ; a sequential read keeps the Ctrl-Z from CON and what is behind it
        jr z,r1_zer
        ld a,(fn)
        cp 14h
        jr z,r1_ok
r1_zer:
        ld hl,128
        sbc hl,de
        call zeros
r1_ok:  xor a
        ret

; HL bytes between the file of fcbrec and the transfer address, in the direction fc_wr. Out: HL = the number done, A = the error.
fcmove: ld de,(dtaptr)
        call xstart
        ld a,(ix+R_DEV)
        cp DEV_FILE
        ld a,(fc_wr)
        jr z,fv_file
        or a
        jp nz,wr_lp
fv_dev: call rd_dev
        or a
        jr nz,fv_eof
        call chunk              ; from CON line after line, until one starts with Ctrl-Z, as on 2.20 (evidence/dos2k_entries_220.out)
        jr nz,fv_dev
        jp x_ret
fv_eof: ld hl,(x_ptr)           ; the Ctrl-Z does not count
        dec hl
        ld (x_ptr),hl
        ld hl,(x_done)
        dec hl
        ld (x_done),hl
        ld b,a
        ld a,h
        or l
        ld a,b
        ret z
        xor a
        ret
fv_file:
        or a
        jp nz,filewrite
        jp fileread

; HL zeros to x_ptr.
zeros:  ld (x_count),hl
        ld a,h
        or l
        ret z
        call zbounce
zo_1:   call chunk
        ret z
        call give
        jr zo_1
zbounce:                        ; BOUNCE := zeros. Keeps BC, DE.
        xor a
fillb:  push bc                 ; := the byte A
        ld hl,BOUNCE
        ld b,BNCLEN
zb_1:   ld (hl),a
        inc hl
        djnz zb_1
        pop bc
        ret

; The clusters that a record of 128 bytes at the pointer of fcbrec needs are added, and filled with zeros; the rest of the cluster that the file
; ends in stays as it is, as on 2.20. Carry, and A = the error.
zerogap:
        ld a,(ix+R_DEV)
        cp DEV_FILE
        jp nz,zg_no
        call writable
        ret c
        ld hl,128
        ld (x_count),hl
        call getend
        ret c
        call getsize
        ld hl,(x_size)
        ld de,(x_size + 2)
        call cluscnt
        push hl
        ld hl,(x_end)
        ld de,(x_end + 2)
        call cluscnt
        pop de
        jr c,zg_no              ; more than the disk has: the write tells it
        sbc hl,de
        jr c,zg_no
        ret z
        ld (zg_n),de            ; the first new cluster's place, and their number
        ld (zg_n + 2),hl
        call grow
        ret c
        call putsize
        set F_MOD,(ix+R_FLAG)
        ld hl,(fcbrec + R_POS)
        ld de,(fcbrec + R_POS + 2)
        push hl
        push de
zg_2:   ld hl,(zg_n + 2)
        ld a,h
        or l
        jr z,zg_3
        dec hl
        ld (zg_n + 2),hl
        ld de,(zg_n)
        inc de
        ld (zg_n),de
        dec de
        ld a,(iy+D_SPC)
        add a,a
        ld b,a                  ; BC = a cluster's bytes
        ld c,0
        push bc
        ld hl,0
        ex de,hl
        call mul
        ld (fcbrec + R_POS),hl
        ld (fcbrec + R_POS + 2),de
        pop hl
        call xstart
        call getsize
        call getend
        ld a,2
        call fw_goa
        ld iy,(u_ptr)
        or a
        jr z,zg_2
        scf
zg_3:   ld hl,zg_any            ; the file's size is that of its clusters now, till the record is written
        ld (hl),1
        pop de
        pop hl
        ld (fcbrec + R_POS),hl
        ld (fcbrec + R_POS + 2),de
        ret
zg_no:  or a
        ret

; --- records of any size ---

f_wrblk:                        ; 26h: HL = the number
        ld a,1
        jr bk_1
f_rdblk:                        ; 27h
        xor a
bk_1:   ld (fc_wr),a
        ld (bk_cnt),hl
        call fcbget
        call fcload
        ld hl,(fcb + FC_RR)
        ld de,(fcb + FC_RR + 2)
        ld bc,(fcb + FC_RS)
        call bigrec
        jr c,bk_2
        ld d,0
bk_2:   call mul
        jr c,bk_far
        ld (fcbrec + R_POS),hl
        ld (fcbrec + R_POS + 2),de
        ld hl,(bk_cnt)
        ld a,h
        or l
        jr nz,bk_3
        ld a,(fc_wr)
        or a
        jr z,bk_3
        call setsize            ; no records to write: the file ends here. An error is not told, as on 2.20
        call fcstore
        call fcbput
        ld hl,0
        jp bk_all
bk_far: ld hl,(bk_cnt)          ; but "no records to write" never fails
        ld a,h
        or l
        jp z,bk_all
        ld a,E_FILAL
        jp bk_err
bk_3:   ld de,0
        ld bc,(fcb + FC_RS)
        call mul
        jr c,bk_ovf
        ld a,d
        or e
        jr nz,bk_ovf
        ld (bk_want),hl
        call fcmove
        or a
        jr nz,bk_bad
        ld de,(bk_want)
        push hl
        or a
        sbc hl,de
        pop hl
        ld hl,(bk_cnt)
        jr z,bk_add
        ld hl,(x_done)          ; less: the last record is filled up with zeros
        ld bc,(fcb + FC_RS)
        call div
        ld a,h
        or l
        jr z,bk_4
        inc de
        push de
        ld a,(fc_wr)
        or a
        push hl
        ld h,b
        ld l,c
        pop bc
        sbc hl,bc
        or a
        call z,zeros
        pop de
bk_4:   ex de,hl
bk_add: push hl                 ; HL = the records done
        ld de,(fcb + FC_RR)
        add hl,de
        ld (fcb + FC_RR),hl
        jr nc,bk_5
        ld hl,fcb + FC_RR + 2
        inc (hl)
        jr nz,bk_5
        ld bc,(fcb + FC_RS)
        call bigrec
        jr nc,bk_5
        inc hl
        inc (hl)
bk_5:   call fcstore
        call fcbput
        pop hl
        ld de,(bk_cnt)
        or a
        sbc hl,de
        add hl,de
        jr z,bk_all
        xor a
        ld e,1
        jr bk_end
bk_ovf: ld a,E_OVFL
        jr bk_err
bk_bad: push af
        call fcstore
        call fcbput
        pop af
bk_err: ld hl,0
        ld e,1
        jr bk_end
bk_all: xor a
        ld e,a
bk_end: ld c,a                  ; A = the error, E = the code, HL = the records
        ld a,(r_via)
        or a
        ld a,e
        ld d,0
        ret z
        ex de,hl
        ld a,c
        ret
; Carry: a record of BC bytes is less than 64, and the random record has 4 bytes.
bigrec: ld a,b
        or a
        ret nz
        ld a,c
        cp 64
        ret

; DE:HL = DE:HL * BC. Carry: it does not fit.
mul:    ld (mu_n),hl
        ld (mu_n + 2),de
        ld hl,0
        ld d,h
        ld e,l
        ld a,16
mu_1:   add hl,hl
        rl e
        rl d
        ret c
        sla c
        rl b
        jr nc,mu_2
        push bc
        ld bc,(mu_n)
        add hl,bc
        ex de,hl
        ld bc,(mu_n + 2)
        adc hl,bc
        ex de,hl
        pop bc
        ret c
mu_2:   dec a
        jr nz,mu_1
        or a
        ret
; DE = HL / BC, HL = the rest. Keeps BC.
div:    ex de,hl
        ld hl,0
        ld a,16
dq_1:   ex de,hl
        add hl,hl
        ex de,hl
        adc hl,hl
        or a
        sbc hl,bc
        jr nc,dq_2
        add hl,bc
        jr dq_3
dq_2:   inc de
dq_3:   dec a
        jr nz,dq_1
        ret

; The file of fcbrec ends at its pointer from now on. Carry, and A = the error.
setsize:
        ld a,(ix+R_DEV)
        cp DEV_FILE
        ret nz
        call writable
        ret c
        ld hl,0
        ld (x_count),hl
        call getend
        ret c
        call getsize
        call grown
        jr nc,sz_less
        call grow
        ret c
        jr sz_end
sz_less:
        ld hl,(x_end)
        call cluscnt
        ld a,h
        or l
        jr nz,sz_1
        ld hl,(x_first)
        call freechain
        ld hl,0
        ld (x_first),hl
        ld (fcbrec + R_CLUS),hl
        jr sz_end
sz_1:   dec hl
        call cluat
        ret c
        push hl
        call fatnext
        jr c,sz_2
        ex (sp),hl
        ld de,0FFFh
        call fatput
        pop hl
        call freechain
        jr sz_end
sz_2:   pop hl
sz_end: set F_MOD,(ix+R_FLAG)
        ld hl,(x_end)
        ld (x_size),hl
        ld hl,(x_end + 2)
        ld (x_size + 2),hl
        jp putsize

; Carry, and A = the error: the file of record IX cannot be written to.
writable:
        call filedrv
        ret c
        bit 0,(ix+R_ATTR)
        ret z
        ld a,E_FILRO
        scf
        ret

; --- by name: search, delete, rename, size ---

f_sfirst:                       ; 11h: the entry goes to the transfer address, behind the drive
        call fcbget
        xor a
        ld (sn_drv),a
        ld hl,fcb
        call fcname
        ld a,(fcb + FC_EX)      ; only files that have this extent
        ld (sn_ext),a
        xor a
        call fclook
        jp c,fc_ff
        jr z,sf_1
        call devent
        ld a,(p_drive)
        ld c,0
        jr sf_out
sf_1:   call entcopy
        ld hl,(t_ent + 28)
        ld (fcb + FC_SZ),hl
        ld hl,(t_ent + 30)
        ld (fcb + FC_SZ + 2),hl
        ld a,(sn_ext)
        ld (fcb + FC_EX),a
        xor a
        ld (fcb + FC_RS),a
        call fcrc
        ld c,a
        or a
        jr nz,sf_got
        ld a,(sn_ext)
        or a
        jr nz,sf_next
sf_got: push bc
        ld hl,sn_pl
        call plsave
        pop bc
        ld a,(u_log)
        ld (sn_drv),a
sf_out: push af                 ; A = the drive, C = the records in the extent
        push bc
        call zbounce
        ld hl,t_ent
        ld de,BOUNCE + 1
        ld bc,11
        ldir
        ld a,(sn_ext)
        ld (de),a
        inc de
        ld a,(hl)
        ld (de),a
        pop bc
        ld a,c
        ld (BOUNCE + 15),a
        pop af
        ld (BOUNCE),a
        ld hl,t_ent + 22
        ld de,BOUNCE + 23
        ld bc,10
        ldir
        ld hl,BOUNCE
        ld de,(dtaptr)
        ld c,33
        call umove
        jp fc_ok
f_snext:                        ; 12h: goes on with the last search, whatever the block
        ld hl,sn_drv
        ld a,(hl)
        ld (hl),0
        or a
        jp z,fc_none
        call seldrvh
        jp c,fc_ff
        ld hl,sn_pl
        call plload
sf_next:
        call dirnext
        call nc,find
        jp nc,sf_1
        jp fc_none

; A place in a directory with its pattern, 17 bytes, to HL. plload: from HL.
plsave: ex de,hl
        ld hl,pat
        ld bc,11
        ldir
        ld hl,d_dir
        ld c,6
        ldir
        ret
plload: ld de,pat
        ld bc,11
        ldir
        ld de,d_dir
        ld c,6
        ldir
        xor a
        ld (s_attr),a
        ret

f_fdel: call fcbget             ; 13h: stops at the first file that cannot go; one that is read only is passed over
        call fd_look
        ret nz
fd_1x:  ld de,11
        add hl,de
        bit 0,(hl)
        jr nz,fd_2
        ld hl,0
        ld (u_own),hl
        call delete
        call nc,fcflush
        jr c,fd_stop
        ld (fc_any),a           ; 0
fd_2:   call dirnext
        call nc,find
        jr nc,fd_1x
fd_last:
        ld a,E_NOFIL
fd_stop:
        ld b,a
        ld a,(fc_any)           ; one that was done is enough
        or a
        jp z,fc_ok
        ld a,b
        jp fc_ff
; The first file for the block. NZ: there is nothing to do, and the call's results are ready.
fd_look:
        ld a,1
        ld (fc_any),a
        ld hl,fcb
        call fcname
        xor a
        call fclook
        jr c,fd_l1
        ret z
        call fc_ok
        jr fd_l2
fd_l1:  call fc_ff
fd_l2:  ld b,a
        ld a,1
        or a
        ld a,b
        ret

f_fren: call fcbget             ; 17h: the new name is in the block from 11h on
        call fd_look
        ret nz
fr_1x:  ld hl,fr_pl
        call plsave
        ld hl,fcb + 16
        call fcname
        ld hl,0
        ld (u_new),hl
        ld (u_own),hl
        call rename
        call nc,fcflush
        push af
        ld hl,fr_pl
        call plload
        pop af
        jr c,fd_stop
        ld (fc_any),a
        call dirnext
        call nc,find
        jr nc,fr_1x
        jr fd_last

f_fsize:                        ; 23h: the random record becomes the size in records of 128 bytes
        call fcbget
        ld hl,fcb
        call fcname
        ld a,2
        call fclook
        jp c,fc_ff
        ld bc,0
        ld d,b
        ld e,c
        jr nz,fz_1
        ld de,28
        add hl,de
        ld c,(hl)
        inc hl
        ld b,(hl)
        inc hl
        ld e,(hl)
        inc hl
        ld d,(hl)
fz_1:   ld hl,127
        add hl,bc
        jr nc,fz_2
        inc de
fz_2:   add hl,hl
        rl e
        rl d
        ld a,h
        ld hl,fcb + FC_RR
        ld (hl),a
        inc hl
        ld (hl),e
        inc hl
        ld (hl),d
        jp fc_put
