; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
;
; names.asm -- the functions that take a name: find, delete, rename, move, attributes, date, current directory, and those that only parse.

f_ffirst:                       ; 40h: DE = a path or a file info block, HL = the name for the latter, B = the attributes, IX = the new block
        ld a,b
        ld (c_attr),a
        call where
        jr c,fibbad
        jr nz,devfib
        ld a,(c_attr)
        call findfirst
ff_end: ld a,E_NOFIL
        jr nc,ff_fib
        ld hl,(d_idx)           ; the next "find next" comes to the end again
        dec hl
        ld (d_idx),hl
        jr fibnone
ff_fib: call putfib
        xor a
        ret

; The path is no good: a "find next" with this block is to find nothing.
fibbad: push af
        ld hl,pat
        ld b,11
fb_1:   ld (hl),0
        inc hl
        djnz fb_1
        ld h,b
        ld l,b
        ld (d_dir),hl
        ld (d_idx),hl
        pop af
; Nothing was found: the block gets its first byte, the drive and what we keep behind it. The rest stays as it was. Keeps A and carry.
fibnone:
        push af
        ld hl,BOUNCE + FIB_DRV
        ld b,64 - FIB_DRV
fb_2:   ld (hl),0
        inc hl
        djnz fb_2
        ld a,(p_drive)
        call fibpriv
        ld a,0FFh
        ld (BOUNCE),a
        ld hl,BOUNCE
        ld de,(r_ix)
        ld bc,1
        call umove
        ld hl,(r_ix)
        ld de,FIB_DRV
        add hl,de
        ex de,hl
        ld hl,BOUNCE + FIB_DRV
        ld bc,64 - FIB_DRV
        call umove
        pop af
        ret

; The file info block of a device.
devfib: call devent
        ld a,(p_dev)
        ld (d_idx),a
        ld a,(p_drive)
        call fibout
        xor a
        ret
; t_ent = the directory entry that a device would have.
devent: ld hl,t_ent
        push hl
        ld b,32
dv_1:   ld (hl),0
        inc hl
        djnz dv_1
        pop de
        ld hl,pat
        ld bc,8
        ldir
        ex de,hl
        ld b,3
dv_2:   ld (hl),' '
        inc hl
        djnz dv_2
        ld (hl),80h
        call readclock
        ld (t_ent + 22),de
        ld (t_ent + 24),hl
        ret

; For "find": d_dir and pat from DE, and from HL when DE is a file info block. No name is every name. NZ: it is a device.
; Carry, and A = the error.
where:  ld (u_new),hl
        call getpath
        ld a,(c_attr)
        bit 3,a
        jr nz,wh_vol
        ld a,(pathbuf)
        inc a
        jr nz,wh_str
        ld a,(pathbuf + 14)
        bit 4,a
        ld a,E_IATTR
        scf
        ret z
        ld a,(pathbuf + FIB_DRV)
        ld (p_drive),a
        call seldrvh
        ret c
        ld hl,(pathbuf + 19)
        ld (d_dir),hl
        call w_in               ; whatever the path was, and never an error: as on 2.20
        ld hl,(u_new)
        call getstr
        ld hl,pathbuf
        ld de,pat
        call pname
        ld a,(hl)
        or a
        ld a,E_IFNM
        scf
        ret nz
        ld a,c
        call wh_1
        call savepath
        xor a
        ret
wh_str: call walk
        ret c
        ld a,(p_dev)
        inc a
        jr z,wh_0
        or 1
        ret
wh_0:   call rootdots
        ret c
        ld a,(p_flags)
        call wh_1
wh_sav: call savepath
        ret c
        xor a
        ret
wh_1:   and 0F8h
        ret nz
        ld hl,pat
        ld b,11
wh_2:   ld (hl),'?'
        inc hl
        djnz wh_2
        ret
wh_vol: ld hl,0                 ; the volume name: in the root directory; only the drive and the name count, as they are
        ld (d_dir),hl
        ld a,l
        ld (w_text),a
        ld a,(pathbuf)
        inc a
        ld a,(pathbuf + FIB_DRV)
        ld hl,(u_new)
        push af
        call z,getstr
        call parse
        pop af
        jr z,wh_v1
        ld a,(p_drive)
wh_v1:  ld (p_drive),a
        call seldrv
        ret c
        call volname
        jr nc,wh_sav
        ret
; pat = the volume name in pathbuf, behind the drive. Carry, and A = the error.
volname:
        ld a,9
        ld (chst),a
        ld hl,(p_first)
        ld de,pat
        ld b,11
wh_v2:  ld a,(hl)
        call chk
        jr c,wh_v3
        ld (de),a
        inc hl
        inc de
        djnz wh_v2
        or a
        ret
wh_v3:  or a
        ld a,E_IPATH
        scf
        ret nz
        ld a,' '
wh_v4:  ld (de),a
        inc de
        djnz wh_v4
        xor a
        ret

; What "get whole path string" gives: the directory in w_text and the name pat. Carry, and A = the error: together they are too long.
savepath:
        ld a,(c_attr)
        and 8
        ld (w_vol),a
        ld a,(pat)
        cp '.'
        jr z,w_dots
        call savename
; w_text and w_pat as one string in BOUNCE. Out: HL = the last item in it, DE = its 0. Carry, and A = the error: more than 63 characters.
wholepath:
        ld hl,w_text
        ld de,BOUNCE
        push de                 ; the last item's place
        ld c,0
wp_1:   ld a,(hl)
        ld (de),a
        or a
        jr z,wp_name
        inc hl
        inc de
        call dbl
        jr nz,wp_1
        cp '\'
        jr nz,wp_1
        pop af
        push de
        jr wp_1
wp_name:
        ld hl,w_pat
        ld a,(hl)
        cp ' '                  ; only directories
        jr z,wp_3
        ld a,(BOUNCE)
        or a
        jr z,wp_4
        ld a,'\'
        ld (de),a
        inc de
wp_4:   pop af
        push de
        ld a,(w_vol)
        or a
        jr z,wp_2
        ld bc,11                ; a volume name with its spaces
        ldir
        xor a
        ld (de),a
        jr wp_3
wp_2:   call namestr
wp_3:   ld hl,BOUNCE + 63
        or a
        sbc hl,de
        pop hl
        ld a,E_PLONG
        ret
; The directory pat goes behind w_text. Carry, and A = the error: too long.
w_down: ld a,(pat)
        cp '.'
        jr z,w_dots
        call savename
w_in:   call wholepath          ; the name in w_pat goes behind w_text
        ret c
        ld hl,BOUNCE
        call w_set
w_none: ld a,' '
        ld (w_pat),a
        ret
w_dots: ld a,(pat + 1)          ; ".." takes the last item away, "." changes nothing
        cp '.'
        scf
        ccf
        ret nz
        call wholepath
        ld de,BOUNCE
        or a
        sbc hl,de
        ld a,l
        or a
        jr z,wt_1
        dec l                   ; the \ before it
wt_1:   ld de,w_text
        add hl,de
        ld (hl),0
        or a
        ret
w_cwd:  call cwdadr             ; w_text = drive IY's current directory
w_set: ld de,w_text
; The string at HL to DE. DE = its 0. A = 0, NC.
copystr:
        ld a,(hl)
        ld (de),a
        or a
        ret z
        inc hl
        inc de
        jr copystr
savename:
        ld hl,pat
        ld de,w_pat
        ld bc,11
        ldir
        ret

f_fnext:                        ; 41h: IX = the block
        call getfib
        ld a,(pathbuf + 14)
        rlca
        ld a,E_NOFIL
        ret c                   ; there is one device of a name
        ld a,(pathbuf + FIB_DRV)
        ld (p_drive),a
        call seldrvh
        ret c
        call fibplace
        ld a,(hl)
        ld (s_attr),a
        ld hl,pathbuf + FIB_PAT
        ld de,pat
        ld c,11
        ldir
        call dirnext
        call nc,find
        jp ff_end

getfib: ld hl,(r_ix)            ; the caller's block at IX to pathbuf
        jp getstr

f_fnew:                         ; 42h: as 40h, but creates it. A ? is filled in from the name in the block at IX.
        ld a,b
        ld (c_attr),a
        call where
        jp c,fibnone
        jr z,fn_1
        ld a,(c_attr)
        bit 4,a
        ld a,E_IDEV
        ret nz
        jp devfib
fn_1:   ld a,(c_attr)
        bit 3,a
        jr nz,fn_2
        call getfib
        ld hl,pathbuf + 1
        ld de,name2
        call pname
        ld hl,name2
        call blend
fn_2:
        call creatfree
        jr c,fn_err
        call putfib
        jp dl_end
fn_err: cp E_FOPEN              ; these tell what is in the way
        jr c,fn_no
        cp E_SYSX + 1
        jr c,fn_fib
        cp E_FILRO
        jr nz,fn_no
fn_fib: push af
        call putfib
        pop af
fn_no:  scf
        ret

f_delete:                       ; 4Dh: DE = the path or block
        call locown
        ret c
        jp z,delete
        xor a                   ; a device: no error, and nothing done
        ret
locown: ld (u_new),hl
        ld hl,0
        ld (u_own),hl
        jp locate

f_rename:                       ; 4Eh: HL = the new name
        call locown
        ret c
        jp z,rename
        xor a
        ret
f_move: call locown             ; 4Fh: HL = the new directory
        ret c
        jp z,move
        xor a
        ret

f_attr: ld (c_attr),a           ; 50h: A = 1: set them to L
        call locown
        ret c
        ld a,(c_attr)
        ld bc,(u_new)
        jr z,attr
        ld l,80h                ; a device
        xor a
        ret
; Of the entry at e_sec: A = 1: set the attributes to C. Out: L = the attributes, A = the error.
attr:   dec a
        push af
        call entry
        ld de,11
        add hl,de
        pop af
        bit 3,(hl)
        jr z,at_0
        ld a,E_IATTR
        ret
at_0:   dec a
        inc a
        ld a,(hl)
        jr nz,at_get
        ld b,1 + 2 + 4 + 20h    ; those which may change
        bit 4,a
        jr z,at_1
        ld b,2
at_1:   xor c
        cpl
        or b
        inc a
        ld a,E_IATTR
        ret nz
        call notopen
        ret c
        ld (hl),c
        call setdirty
        ld a,c
at_get:  ld l,a
        xor a
        ret

f_ftime:                        ; 51h: A = 1: set them, IX = the time, HL = the date. Out: DE = the time, HL = the date
        ld (c_attr),a
        call locown
        ret c
        ld a,(c_attr)
        jr z,ftime
        dec a
        jp nz,readclock
        ld de,(r_ix)
        ld hl,(u_new)
        ret
; The same for the entry at e_sec.
ftime:  dec a
        push af
        call entry
        ld de,22
        add hl,de
        pop af
        jr nz,ft_get
        call notopen
        ret c
        push hl
        ld de,11 - 22
        add hl,de
        call archive
        pop hl
        ld de,(r_ix)
        ld (hl),e
        inc hl
        ld (hl),d
        inc hl
        ld de,(u_new)
        ld (hl),e
        inc hl
        ld (hl),d
        call setdirty
        ld de,(r_ix)
        ld hl,(u_new)
        xor a
        ret
ft_get: ld e,(hl)
        inc hl
        ld d,(hl)
        inc hl
        ld a,(hl)
        inc hl
        ld h,(hl)
        ld l,a
        xor a
        ret

f_getcd:                        ; 59h: B = the drive, DE = the buffer
        ld (u_new),de
        ld a,b
        call seldrv
        ret c
        call w_cwd
        call w_none
        call wholepath
gc_out: ld hl,BOUNCE
        ex de,hl
        or a
        sbc hl,de
        ld b,h
        ld c,l
        inc bc                  ; with its 0
        ex de,hl
        ld de,(u_new)
        call umove
        ld de,(u_new)
        xor a
        ret

f_chdir:                        ; 5Ah: DE = the path
        call getpath
        call walkdir
        ret c
        ld hl,(d_dir)
        ld (iy+D_CWD),l
        ld (iy+D_CWD + 1),h
        call cwdadr
        ex de,hl
        ld hl,w_text
        jp copystr

f_wpath:                        ; 5Eh: DE = the buffer. Out: HL = the last item in it
        ld (u_new),de
        call wholepath
        ret c
        push hl
        call gc_out
        pop hl
        push de
        ld de,BOUNCE
        or a
        sbc hl,de
        pop de
        add hl,de
        xor a
        ret

f_parse:                        ; 5Bh: DE = the string
        push de
        call getpath
        call parse
        ld a,(r_bc + 1)
        bit 3,a                 ; not bit 4, whatever the specification says
        call nz,volparse
        pop bc                  ; from our copy to the caller's
        push hl
        ld hl,-pathbuf
        add hl,bc
        ld b,h
        ld c,l
        pop hl
        add hl,bc
        ex de,hl
        add hl,bc
        ex de,hl
        ld a,(p_flags)
        ld b,a
        ld a,(p_drive)
        ld c,a
        xor a
        ret

; The string is a volume name, all of it behind the drive, but it cannot begin with a space. Out: DE = its end, HL = its start, p_flags.
volparse:
        ld hl,(p_first)
        ld d,h
        ld e,l
        ld a,(de)
        cp ' '
        jr z,vp_2
        ld a,9
        ld (chst),a
vp_1:   ld a,(de)
        call chk
        jr c,vp_2
        inc de
        jr vp_1
vp_2:   ld a,(p_flags)
        and 4
        ld b,a
        ld a,e
        cp l
        ld a,b
        jr z,vp_3
        or 9
vp_3:   ld (p_flags),a
        ret

f_pfile:                        ; 5Ch: DE = the string, HL = 11 bytes for the name
        ld (u_new),hl
        push de
        call getpath
        ld hl,pathbuf
        ld de,pat
        call pname
        ld de,-pathbuf
        add hl,de
        pop de
        add hl,de
        push hl
        ld a,c
        push af
        ld hl,pat
        ld de,BOUNCE
        ld bc,11
        ldir
        ld hl,BOUNCE
        ld de,(u_new)
        ld c,11
        call umove
        pop bc
        pop de
        ld hl,(u_new)
        xor a
        ret

f_chkchr:                       ; 5Dh: D = the flags, E = the character
        ld a,d
        ld (chst),a
        ld a,e
        call chk
        ld e,a
        ld a,(chst)
        ld d,a
        xor a
        ret

; Carry: A ends a volume name. Keeps the registers.
isvolend:
        cp 20h
        ret c
        push hl
        push bc
        ld hl,volends
        ld bc,VOLENDS
        cpir
        pop bc
        pop hl
        scf
        ret z
        or a
        ret
