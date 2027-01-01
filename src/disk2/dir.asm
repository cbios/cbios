; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
;
; dir.asm -- directories: looking up, creating, deleting, renaming and moving their entries. IY = the drive's record.
;
; d_dir, d_idx and d_clus are the place in a directory; e_sec and e_off tell where on the disk the entry found is.

ANYFILE equ 16h                 ; every entry but a volume name
ENT229  equ 05h                 ; the first character of an entry: this for a name that begins with 0E5h
FREEENT equ 0E5h

dirstart:
        ld hl,(d_dir)
        ld (d_clus),hl
        ld hl,0
        ld (d_idx),hl
        ret

; HL = the entry at the place, in a buffer. Carry: the root directory ends before it.
dirget: ld hl,(d_idx)
        ld a,l
        and 15
        ld (d_off),a
        call div16
        ld de,(d_dir)
        ld a,d
        or e
        jr nz,dg_sub
        ex de,hl
        ld hl,(d_idx)
        ld c,(iy+D_RENT)
        ld b,(iy+D_RENT + 1)
        or a
        sbc hl,bc
        ccf
        ret c
        ld l,(iy+D_ROOT)
        ld h,(iy+D_ROOT + 1)
        jr dg_1
dg_sub: ld a,(iy+D_SPC)
        dec a
        and l
        ld e,a
        ld d,0
        ld a,(d_off)
        or e
        ld hl,(d_clus)
        push hl
        call z,fatnext          ; 2.20 looks at the FAT before a cluster of a directory: this decides what is written first
        pop hl
        call clussec
dg_1:   add hl,de
        ld (d_sec),hl
        ex de,hl
        ld a,2
        ld (io_sys),a
        call getbuf
        xor a
        ld (io_sys),a
        ld a,(d_off)
; HL = HL + 32 * A. Carry is clear.
entat:  ex de,hl
        ld l,a
        ld h,0
        add hl,hl
        add hl,hl
        add hl,hl
        add hl,hl
        add hl,hl
        add hl,de
        ret
div16:  srl h
        rr l
        srl h
        rr l
        srl h
        rr l
        srl h
        rr l
        ret

; The next place. Carry: the subdirectory has no more; d_clus stays its last cluster.
dirnext:
        ld hl,(d_idx)
        inc hl
        ld (d_idx),hl
        ld de,(d_dir)
        ld a,d
        or e
        ret z
        ld a,l
        and 15
        ret nz
        call div16
        ld a,(iy+D_SPC)
        dec a
        and l
        ret nz
        ld hl,(d_clus)
        call fatnext
        ret c
        ld (d_clus),hl
        ret

; Looks for pat in d_dir, from its beginning or from the place on, among entries with the attributes A or s_attr.
; Out: HL = the entry, e_sec and e_off. Carry: none; d_free is the first free place met, or FFFFh.
findfirst:
        ld (s_attr),a
        ld hl,pat               ; from here on as an entry has it
        ld a,(hl)
        cp FREEENT
        jr nz,ff_1
        ld (hl),ENT229
ff_1:
        call dirstart
        ld hl,0FFFFh
        ld (d_free),hl
find:   call dirget
        ret c
        ld a,(hl)
        or a
        jr z,fi_end
        cp FREEENT
        jr z,fi_free
        push hl
        ld de,11
        add hl,de
        ld c,(hl)
        pop hl
        ld a,(s_attr)
        bit 3,a
        jr z,fi_1
        bit 3,c                 ; the volume name, whatever it is
        jr z,fi_next
        jr fi_got
fi_1:   bit 3,c
        jr nz,fi_next
        cpl
        and c
        and ANYFILE
        jr nz,fi_next
        push hl                 ; do the 11 characters there match pat?
        ld de,pat
        ld bc,11 * 256
ma_1:   ld a,(de)
        call dbl
        jr nz,ma_3
        cp '?'
        jr z,ma_2
ma_3:   cp (hl)
        jr nz,ma_no
ma_2:   inc hl
        inc de
        djnz ma_1
        xor a
ma_no:  pop hl
        jr nz,fi_next
fi_got: ld de,(d_sec)
        ld (e_sec),de
        ld a,(d_off)
        ld (e_off),a
        or a
        ret
fi_free:
        call notefree
fi_next:
        call dirnext
        jr nc,find
        ret
fi_end: call notefree
        scf
        ret
notefree:
        ld hl,(d_free)
        inc hl
        ld a,h
        or l
        ret nz
        ld hl,(d_idx)
        ld (d_free),hl
        ld hl,(d_clus)
        ld (d_fclus),hl
        ret

; The name of the entry at HL to DE, 11 characters: on to what follows both.
entname:
        ld a,(hl)
        cp ENT229
        jr nz,en_nm
        ld a,FREEENT
en_nm:  ld (de),a
        inc hl
        inc de
        ld bc,10
        ldir
        ret

; Z: the 11 characters at DE are the name of the entry at HL; then HL = its attributes.
samename:
        ld a,(de)
        cp FREEENT
        jr nz,sn_1
        ld a,ENT229
sn_1:   ld b,11
sn_2:   cp (hl)
        ret nz
        inc hl
        inc de
        ld a,(de)
        djnz sn_2
        cp a
        ret

; HL = the entry at e_sec and e_off.
entry:  ld de,(e_sec)
        call dirbuf
        ld a,(e_off)
        jp entat

; A = R_DEV of a record for the file whose entry is at HL: DEV_FILE and 7 bits made of the name. HL = behind the name. Changes B.
nametag:
        ld b,11
        xor a
nt_1:   add a,(hl)
        rlca
        inc hl
        djnz nt_1
        or DEV_FILE
        ret

; t_ent = that entry; A = its attributes.
entcopy:
        call entry
        ld de,t_ent
        ld bc,32
        ldir
        ld a,(t_ent + 11)
        ret

; What the caller names in DE, by a string or a file info block. Out: HL = the entry, d_..., e_...; NZ: it is a device, p_dev.
; Carry, and A = the error.
locate: call getpath
        ld a,(pathbuf)
        inc a
        jr nz,lo_str
        ld a,(pathbuf + 14)
        bit 3,a
        ld a,E_IATTR            ; a volume name
        scf
        ret nz
        ld a,(pathbuf + 14)
        rlca
        ld a,(pathbuf + FIB_IDX)
        jr c,lo_dev
        ld a,0FFh
        ld (p_dev),a
        ld a,(pathbuf + FIB_DRV)
        call seldrvh
        ret c
        call fibplace
        call dirget
        jr c,lo_no
        ld a,(hl)
        or a
        jr z,lo_no
        cp FREEENT
        jr z,lo_no
        call fi_got
        xor a
        ret
lo_dev: ld (p_dev),a
        or 1
        ret
lo_str: call walk
        ret c
        ld a,(p_dev)
        inc a
        jr z,lo_1
        or 1
        ret
lo_1:   ld a,(p_flags)
        bit 5,a
        jr nz,lo_bad
        and 0F8h
        jr z,lo_no
        call rootdots
        ret c
        ld a,ANYFILE
        call findfirst
        jr c,lo_no
        xor a
        ret
lo_no:  ld a,E_NOFIL
        scf
        ret
lo_bad: ld a,E_IFNM
        scf
        ret

; Carry, and A = the error: pat is "..", and d_dir the root, which has none.
rootdots:
        ld hl,(d_dir)
        ld a,h
        or l
        ret nz
        ld hl,(pat)
        ld de,'.' * 256 + '.'
        sbc hl,de
        jr z,rd_no
        or a
        ret
rd_no:  ld a,E_IPATH
        scf
        ret

; A file info block: 26 published bytes, and what we keep behind them.
FIB_DRV equ 25
FIB_IDX equ 26                  ; d_idx, d_clus
FIB_ATR equ 30                  ; s_attr
FIB_PAT equ 32                  ; pat: ASCII's UNDEL takes the name from here (evidence/dos2k_undel_fib.out)
FIB_DIR equ 53                  ; d_dir, FFFFh for the root directory: UNDEL takes it from here

; Writes the entry at e_sec to the caller's file info block at IX.
putfib: call entcopy
        ld a,(u_log)
; The same for t_ent, with the drive A.
fibout: ld c,a
        call zbounce
        ld hl,BOUNCE
        ld (hl),0FFh
        inc hl
        ex de,hl
        ld hl,t_ent
        ld a,(t_ent + 11)
        ld (BOUNCE + 14),a
        push bc
        bit 3,a
        jr nz,pf_vol
        call namestr
        jr pf_2
pf_vol: call entname            ; a volume name is not a file name: with its spaces
pf_2:   pop bc
        ld a,c
        ld hl,t_ent + 22        ; time, date, cluster, size
        ld de,BOUNCE + 15
        ld bc,10
        ldir
        call fibpriv
        ld hl,BOUNCE
        ld de,(r_ix)
        ld bc,64
        jp umove

; The bytes from 25 on in BOUNCE, for drive A.
fibpriv:
        ld (BOUNCE + FIB_DRV),a
        ld hl,d_idx
        ld de,BOUNCE + FIB_IDX
        ld bc,4
        ldir
        ld a,(s_attr)
        ld (de),a
        ld hl,pat
        ld de,BOUNCE + FIB_PAT
        ld c,11
        ldir
        ld hl,(d_dir)
        ld a,h
        or l
        jr nz,fv_done
        dec hl
fv_done:
        ld (BOUNCE + FIB_DIR),hl
        ret
; d_dir, d_idx and d_clus from the block in pathbuf. HL = FIB_ATR there.
fibplace:
        ld hl,(pathbuf + FIB_DIR)
        ld a,h
        and l
        inc a
        jr nz,fibpl_1
        ld h,a
        ld l,a
fibpl_1:   ld (d_dir),hl
        ld hl,pathbuf + FIB_IDX
        ld de,d_idx
        ld bc,4
        ldir
        ret

; The name of 11 characters at HL as a string to DE. DE = its 0.
namestr:
        push hl
        ld bc,8 * 256
        call ns_part
        pop hl
        ld bc,8
        add hl,bc
        ld a,(hl)
        cp ' '
        jr z,ns_end
        ld a,'.'
        ld (de),a
        inc de
        ld bc,3 * 256
        call ns_part
ns_end: xor a
        ld (de),a
        ret
ns_part:
        ld a,(hl)
        cp ENT229
        jr nz,ns_2
        ld a,FREEENT
ns_2:   call dbl
        jr nz,ns_1
        cp ' '
        ret z
ns_1:        ld (de),a
        inc hl
        inc de
        djnz ns_part
        ret

; Carry: no file can have the name at HL.
legal:  push hl
        push de
        ld a,(hl)
        cp ' '
        scf
        jr z,lg_ret
        ld b,8
        call lg_part
        ld b,3
        call nc,lg_part
lg_ret: pop de
        pop hl
        ret
lg_part:                        ; B characters: no ?, and nothing behind a space
        ld c,0
        ld d,c
lp_1:   ld a,(hl)
        inc hl
        call dbl
        jr nz,lp_2
        cp '?'
        scf
        ret z
        cp ' '
        jr nz,lp_2
        inc d
        jr lp_3
lp_2:   inc d
        dec d
        scf
        ret nz
lp_3:   djnz lp_1
        or a
        ret

; Carry, NZ and A = the error: the file at e_sec is open. Else NC and Z. Keeps BC, HL, IX and IY.
notopen:
        ; NZ: the file at e_sec is open, not counting record u_own. Keeps BC, HL, IX and IY.
        push ix
        push hl
        push bc
        ld ix,records
        ld b,RECORDS
io_1:   ld a,(ix+R_REFS)
        or a
        jr z,io_no1
        bit 7,(ix+R_DEV)
        jr z,io_no1
        bit F_DEAD,(ix+R_FLAG)
        jr nz,io_no1
        call samefile
        jr nz,io_no1
        push ix
        pop hl
        ld de,(u_own)
        or a
        sbc hl,de
        jr nz,io_yes1
io_no1: ld de,RECSIZE
        add ix,de
        djnz io_1
        xor a
io_yes1:
        pop bc
        pop hl
        pop ix
        ld a,E_FOPEN
        ret z
        scf
        ret


; Z: record IX is of the file at e_sec on drive IY. Changes AF and DE.
samefile:
        ld a,(ix+R_DRV)
        cp (iy+D_NUM)
        ret nz
        call samevol
        ret nz
        ld de,(e_sec)
        ld a,(ix+R_SEC)
        cp e
        ret nz
        ld a,(ix+R_SEC + 1)
        cp d
        ret nz
        ld a,(e_off)
        cp (ix+R_OFF)
        ret

; Creates pat in d_dir, with the attributes c_attr (bit 7: it must be new). Out: e_..., the place, NC.
; Carry, and A = the error; e_... is then the entry that is in the way, for E_FILEX, E_DIRX, E_SYSX, E_FILRO and E_FOPEN.
; creatfree: the caller has no open file of its own.
creatfree:
        ld hl,0
        ld (u_own),hl
create: ld hl,c_attr
        bit 3,(hl)
        jr z,cr_1
        ld hl,0                 ; a volume name goes into the root directory
        ld (d_dir),hl
        ld a,8
        jr cr_2
cr_1:   ld hl,pat
        ld a,(hl)
        cp '.'
        jr z,cr_11
        call legal
        ld a,E_IFNM
        ret c
cr_11:  ld a,ANYFILE
cr_2:   call findfirst
        jr c,cr_new
        ld de,11
        add hl,de
        ld c,(hl)
        ld a,(c_attr)
        ld b,a
        ld a,E_FILEX
        bit 7,b
        scf
        ret nz
        bit 4,c
        ld a,E_DIRX
        scf
        ret nz
        bit 4,b
        ld a,E_FILEX
        scf
        ret nz
        bit 2,c
        ld a,E_SYSX
        scf
        ret nz
        call notopen            ; that counts before read only
        ret c
        bit 0,c
        ld a,E_FILRO
        scf
        ret nz
        call entcopy
        ld hl,(t_ent + 26)
        call freechain
        jr cr_make
cr_dot: ld a,E_DOT
        scf
        ret
cr_new: ld a,(c_attr)
        bit 3,a
        jr nz,cr_n1
        ld a,(pat)
        cp '.'
        jr z,cr_dot
cr_n1:  call place
        ret c
cr_make:
        ld hl,t_ent             ; the entry
        ld b,32
        call zfill
        ld hl,pat
        ld de,t_ent
        ld bc,11
        ldir
        ld a,(c_attr)
        bit 3,a
        ld b,28h
        jr nz,cr_4
        bit 4,a
        jr nz,cr_dir
        and 7
        or 20h
        ld b,a
cr_4:   ld a,b
        ld (t_ent + 11),a
        call readclock
        ld (t_ent + 22),de
        ld (t_ent + 24),hl
cr_put: call entry
        ex de,hl
        ld hl,t_ent
        ld bc,32
        ldir
        call setdirty
        or a
        ret
cr_dir: and 2
        or 10h
        ld (t_ent + 11),a
        call newclus
        ret c
        ld (t_ent + 26),hl
        call zeroclus
        call readclock
        ld (t_ent + 22),de
        ld (t_ent + 24),hl
        ld hl,(t_ent + 26)
        call clussec
        ex de,hl
        call getbuf
        ; "." and the beginning of "..": the directory's own entry with another name
        push hl
        call cr_dt1
        call cr_dt1
        pop hl
        push hl
        ld de,32 + 1
        add hl,de
        ld (hl),'.'
        ld de,26 - 1
        add hl,de
        ld de,(d_dir)
        ld (hl),e
        inc hl
        ld (hl),d
        pop hl
        call setdirty
        jr cr_put
cr_dt1: push hl
        ex de,hl
        ld hl,t_ent
        ld bc,32
        ldir
        pop hl
        ld (hl),'.'
        inc hl
        ld b,10
cr_d2:  ld (hl),' '
        inc hl
        djnz cr_d2
        ld de,32 - 11
        add hl,de
        ret

; A free place in d_dir, after a findfirst that found nothing: d_..., e_.... Carry, and A = the error.
place:  ld hl,(d_free)
        ld a,h
        and l
        inc a
        jr z,pl_more
        ld (d_idx),hl
        ld hl,(d_fclus)
        ld (d_clus),hl
        jr pl_ok
pl_more:
        ld hl,(d_dir)
        ld a,h
        or l
        ld a,E_DRFUL
        scf
        ret z
        call newclus
        ret c
        push hl
        ex de,hl
        ld hl,(d_clus)
        call fatput
        pop hl
        ld (d_clus),hl
        call zeroclus
pl_ok:  call dirget
        jp fi_got

; Cluster HL := zeroes. Keeps HL.
zeroclus:
        push hl
        call clussec
        ex de,hl
        call getnew
        push ix
        ld ix,(curbuf)
        ld (ix+B_FAT),2         ; of a directory
        pop ix
        push de
        ld (io_adr),hl
        ld d,h
        ld e,l
        inc de
        ld bc,511
        ld (hl),0
        ldir
        pop de
        call setdirty
        ld b,(iy+D_SPC)         ; the first sector waits in its buffer, the others go to the disk at once, as on 2.20
        jr zc_2
zc_1:   inc de
        ld (io_sec),de
        push bc
        push de
        push ix
        ld a,1
        ld (x_run),a
        ld (x_wr),a
        call xv_buf             ; a buffer may still have it, of a deleted file
        ld a,1
        ld (io_wr),a
        ld a,2 | 8
        ld (io_flg),a
        call dskio
        pop ix
        pop de
        pop bc
zc_2:   djnz zc_1
        pop hl
        ret

; Deletes the entry at e_sec, and frees its clusters. u_own = the handle's record, or 0. Carry, and A = the error.
delete: call entcopy
        call fixed
        ret c
        ld a,(t_ent + 11)
        ld b,a
        bit 4,b
        jr nz,dl_dir
        call notopen            ; that counts before read only
        ret c
        bit 0,b
        ld a,E_FILRO
        scf
        ret nz
        jr dl_go
dl_dir: ld hl,(d_dir)           ; is it empty?
        push hl
        ld hl,(t_ent + 26)
        ld (d_dir),hl
        call dirstart
dl_1:   call dirget
        ld a,(hl)
        or a
        jr z,dl_2
        cp FREEENT
        jr z,dl_3
        cp '.'
        jr z,dl_3
        pop hl
        ld a,E_DIRNE
        scf
        ret
dl_3:   call dirnext
        jr nc,dl_1
dl_2:   pop hl
        ld (d_dir),hl
        call cwdgone
dl_go:                          ; with a volume id a deleted file's clusters stay readable in the second FAT until some are allocated
        ld a,(iy+D_VOLID + 3)
        inc a
        jr z,dl_und
        ld a,(iy+D_UNDEL)
        or a
        jr nz,dl_und
        call flushdrv           ; what belongs in both
        ld a,1
        call undelput
        push ix                 ; the mark is on the disk before the FATs differ; it counts when it has been written
        ld (iy+D_UNDEL),0
        ld ix,(curbuf)
        call flush1
        ld (iy+D_UNDEL),1
        pop ix
dl_und: ld hl,(t_ent + 26)
        call freechain
        call entry
        ld a,(hl)
        ld (hl),FREEENT
        push hl
        ld de,12                ; for undeleting: the letter that is lost
        add hl,de
        ld (hl),a
        dec hl
        bit 4,(hl)
        jr nz,dl_4
        set 5,(hl)              ; a file's change, as on 2.20
dl_4:   pop hl
        call setdirty
dl_end: xor a                   ; written with the buffers, as on 2.20
        ret

; Carry, and A = the error: the entry in t_ent is one that stays: "." or "..", or a volume name.
fixed:  ld a,(t_ent + 11)
        bit 3,a
        ld a,E_IATTR
        scf
        ret nz
        ld a,(t_ent)
        cp '.'
        ld a,E_DOT
        scf
        ret z
        or a
        ret

; The directory in t_ent is no longer where it was: when the current directory is it, or below it, that becomes the root.
cwdgone:
        ld a,(t_ent + 11)
        bit 4,a
        ret z
        ld l,(iy+D_CWD)
        ld h,(iy+D_CWD + 1)
cg_1:   ld a,h
        or l
        ret z
        ld de,(t_ent + 26)
        or a
        sbc hl,de
        jr z,cg_2
        add hl,de
        call parent
        jr cg_1
cg_2:   ld (iy+D_CWD),l
        ld (iy+D_CWD + 1),h
        call cwdadr
        ld (hl),0
        ret

; The entry at e_sec, which is in d_dir, gets the name in the caller's string at u_new. Carry, and A = the error.
rename: call entcopy
        call fixed
        ret c
        call notopen
        ret c
        ld hl,(u_new)           ; 0: it is in pathbuf already
        ld a,h
        or l
        call nz,getstr
        ld hl,pathbuf
        ld de,pat
        call pname
        ld a,(hl)
        or a
        jr nz,rn_bad            ; a drive, a path, or characters that cannot be
        ld hl,t_ent
        call blend
        call isdev              ; also a name that a ? made: NAL to ?UL
        ld a,E_IDEV
        ccf
        ret c
        ld hl,pat
        ld a,(hl)
        cp '.'
        jr z,rn_bad
        call legal
        jr c,rn_bad
        ld a,ANYFILE
        call findfirst
        ld a,E_DUPF
        ccf
        ret c
        call entry
        ex de,hl
        ld hl,pat
        ld bc,11
        ldir
        ex de,hl
        call archive
        call setdirty
        call cwdgone
        jp dl_end
rn_bad: ld a,E_IFNM
        scf
        ret

; Every ? in pat becomes the character at that place of the name at HL.
blend:  ld de,pat
        ld bc,11 * 256
bl_1:   ld a,(de)
        call dbl
        jr nz,bl_2
        cp '?'
        jr nz,bl_2
        ld a,(hl)
        ld (de),a
bl_2:   inc hl
        inc de
        djnz bl_1
        ret

; The entry at e_sec goes to the directory in the caller's string at u_new. Out: e_..., d_dir. Carry, and A = the error.
move:   call entcopy
        call fixed
        ret c
        call notopen
        ret c
        ld hl,(e_sec)
        ld (m_sec),hl
        ld a,(e_off)
        ld (m_off),a
        ld hl,(u_new)
        call getstr
        xor a                   ; the file's own drive
        ld (p_def),a
        call parse
        ld a,(p_drive)
        or a
        jr z,mv_3
        push iy
        pop de
        call drvlog
        ret c
        push iy
        pop hl
        sbc hl,de
        ld a,E_IDRV
        scf
        ret nz
mv_3:
        call walkdir
        ret c
        ld a,(t_ent + 11)
        bit 4,a
        jr z,mv_2
        ld hl,(d_dir)           ; not into itself, nor below itself
mv_1:   ld a,h
        or l
        jr z,mv_2
        ld de,(t_ent + 26)
        or a
        sbc hl,de
        ld a,E_DIRE
        scf
        ret z
        add hl,de
        call parent
        jr mv_1
mv_2:   ld hl,t_ent
        ld de,pat
        ld bc,11
        ldir
        call archive
        ld a,ANYFILE
        call findfirst
        ld a,E_DUPF
        ccf
        ret c
        call place
        ret c
        ld de,(m_sec)
        call dirbuf
        ld a,(m_off)
        call entat
        ld (hl),FREEENT
        call setdirty
        call cr_put
        ld a,(t_ent + 11)
        bit 4,a
        jp z,dl_end
        call cwdgone
        ld hl,(t_ent + 26)      ; its ".." has moved with it
        call parentptr
        ld de,(d_dir)
        ld (hl),d
        dec hl
        ld (hl),e
        call setdirty
        jp dl_end

; The attributes at HL of an entry that changes: a file gets its archive bit.
archive:
        ld a,(hl)
        and 18h                 ; a directory, the volume name
        ret nz
        set 5,(hl)
        ret

; HL = the parent of directory HL, 0: the root.
parent: call parentptr
        ld a,(hl)
        dec hl
        ld l,(hl)
        ld h,a
        ret
parentptr:                      ; HL = the last byte of the cluster number in its ".."
        call clussec
        ex de,hl
        call getbuf
        ld de,32 + 27
        add hl,de
        ret
