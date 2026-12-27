; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
;
; basbin.asm -- file names in BASIC's own statements, and BSAVE and BLOAD. Part of bank 2.

; H.PARD: BASIC looks for a device in the file name at HL, E its length. A name of ours goes to (SECBUF) as it is, for BASIC's own place holds
; 8 and 3 characters only. BASIC goes on with the name behind the drive: the pictures of COPY use it, by the old calls of the kernel. For one with
; a directory it gets a \, which no file is called. In BSAVE and BLOAD, which BASIC knows for the cassette alone, it goes on in bsl.
h_pard: push af
        push bc
        push hl
        ld a,e
        or a
        jr z,pa_no
        ld b,e
        ld c,0
pa_1:   ld a,(hl)
        cp ':'
        jr z,pa_2
        inc hl
        inc c
        djnz pa_1
        jr pa_ours
pa_2:   dec c                   ; one letter before it: a drive; else a device of BASIC's
        jr z,pa_ours
pa_no:  pop hl
        pop bc
        pop af
        ret
pa_ours:
        pop hl
        pop bc
        pop af
        ei
        ld iy,0
        call chtop
        push bc
        push hl
        push de
        push ix
        ld a,e
        ex de,hl
        or a
        call setname
        pop ix
        ld a,(ix+7)             ; where the name's evaluation returns to
        cp R_BSAVE / 256
        jr nz,pa_x
        ld a,(ix+6)
        ld l,80h
        cp R_BSAVE mod 256
        jr z,pa_bin
        ld l,0
        cp R_BLOAD mod 256
        jr nz,pa_x
pa_bin: ld iy,(SECBUF)
        ld (iy-NV_FL),l
        ld (iy-NV_STUB),0F7h
        ld a,(MASTER)
        ld (iy-NV_STUB1),a
        ld hl,hkent + 3 * H_BIN
        ld (iy-NV_STUB2),l
        ld (iy-NV_STUB3),h
        ld (iy-NV_STUB4),0C9h
        ld hl,(SECBUF)
        ld de,CV_STUB
        add hl,de
        ld (ix+6),l
        ld (ix+7),h
pa_x:   pop de
        pop hl
        ld c,0                  ; C = the drive
        push hl
        inc hl
        ld a,(hl)
        pop hl
        cp ':'
        jr nz,pa_3
        ld a,(hl)
        and 0DFh
        sub 'A' - 1
        cp 9
        jr nc,pa_8              ; the kernel will say that there is no such drive
        ld c,a
pa_8:
        inc hl
        inc hl
        dec e
        dec e
pa_3:   push hl
        ld b,e
        inc b
        jr pa_5
pa_4:   ld a,(hl)
        inc hl
        cp '\'
        jr z,pa_6
pa_5:   djnz pa_4
        pop hl
        jr pa_7
pa_6:   pop hl
        push de
        ld hl,(SECBUF)
        ld de,CV_X
        add hl,de
        pop de
        ld e,1
pa_7:   ld a,c
        pop bc
        ld iy,2
        jp chret

; H.NODE: a name without a drive is one of drive 0.
h_node: xor a
        ret

; BSAVE name,start,end[,start of the program][,S] and BLOAD name[,R][,S][,offset], behind the name. S: the video memory. An R or S is told from
; an address by its letter alone, as elsewhere in Disk BASIC. The addresses go on the stack.
bsl:    ei
        ld b,0
bs_1:   call blanks
        cp ','
        jr nz,bs_3
        inc hl
        call blanks
        and 0DFh
        ld c,1
        cp 'R'
        jr z,bs_2
        inc c
        cp 'S'
        jr z,bs_2
        push bc
        call frmqnt
        pop bc
        push de
        inc b
        ld a,b
        cp 4
        jr c,bs_1
        jp synerr
bs_2:   inc hl
        ld iy,(SECBUF)
        ld a,(iy-NV_FL)
        or c
        ld (iy-NV_FL),a
        jr bs_1
bs_3:   call endstmt
        ld iy,(SECBUF)
        bit 7,(iy-NV_FL)
        jp z,bload
        ld a,b
        cp 2
        jp c,synerr
        ld de,0
        push af
        jr z,bs_4
        pop af
        pop de                  ; the program's start
        push af
bs_4:   pop af
        pop bc                  ; the end
        ex (sp),hl              ; HL = the start; [the text]
        jr nz,bs_5
        ld d,h
        ld e,l
bs_5:   push de                 ; the file's first 7 bytes, in order
        push bc
        push hl
        ld a,0FEh
        push af
        inc sp
        ex de,hl
        ld h,b
        ld l,c
        or a
        sbc hl,de
        jp c,fcerr
        bit 1,(iy-NV_FL)
        jr nz,bs_6
        bit 7,d
        jp z,fcerr
bs_6:   inc hl
        ex de,hl
        push hl
        push de                 ; [the length] [the start] [the head]
        call openchk
        ld de,(SECBUF)
        ld bc,0044h
        xor a
        call dos
        ld de,CV_H1
        call keephandle
        ld hl,4
        add hl,sp
        ex de,hl
        ld hl,7
        ld c,49h
        call dos
        pop hl
        pop de
        ld a,CV_H1
        ld iy,(SECBUF)
        bit 1,(iy-NV_FL)
        jr nz,bs_vram
        call handle
        ld c,49h
        call dos
bs_7:   ld de,CV_H1
        call closehandle
        ld hl,7
        add hl,sp
        ld sp,hl
        pop hl
        jp stmtend
bs_vram:
        ld a,h                  ; 256 bytes at a time, through the buffer of file 0
        or l
        jr z,bs_7
        call piece256
        push hl
        push de
        push bc
        ex de,hl
        ld de,(NULBUF)
        call LDIRMV
        ei
        pop hl
        push hl
        ld de,(NULBUF)
        ld a,CV_H1
        call handle
        ld c,49h
        call dos
        call advance
        jr bs_vram

; BC = the smaller of HL and 256. Keeps DE, HL.
piece256:
        ld bc,256
        ld a,h
        or a
        ret nz
        ld b,a
        ld c,l
        ret
; Below the return address: BC the bytes done, DE the address, HL the bytes left. They go; DE and HL are moved on.
advance:
        pop ix
        pop bc
        pop hl
        add hl,bc
        ex de,hl
        pop hl
        or a
        sbc hl,bc
        jp (ix)

bload:  ld a,b
        cp 2
        jp nc,synerr
        ld de,0
        or a
        jr z,bl_1
        pop de
bl_1:   push hl                 ; [the text]
        push de                 ; [the offset]
        ld de,(SECBUF)
        ld a,1
        ld c,43h
        call dos
        ld de,CV_H1
        call keephandle
        ld hl,-8
        add hl,sp
        ld sp,hl
        push hl
        ex de,hl
        ld hl,7
        ld c,48h
        call dos
        pop ix
        ld a,X_MODE
        ld c,(ix+0)
        inc c
        inc c
        jp nz,raise
        ld l,(ix+8)
        ld h,(ix+9)
        push hl
        ld e,(ix+5)
        ld d,(ix+6)
        add hl,de
        ld (SAVENT),hl
        ld e,(ix+1)
        ld d,(ix+2)
        ld l,(ix+3)
        ld h,(ix+4)
        or a
        sbc hl,de
        inc hl                  ; the length
        ex (sp),hl
        add hl,de
        ex de,hl                ; DE = where to
        pop hl
        ld iy,(SECBUF)
        bit 1,(iy-NV_FL)
        jr nz,bl_vram
        ld a,h
        or l
        jr z,bl_end
        ld a,CV_H1
        call handle
        ld c,48h
        call dosq
        jr z,bl_end
        cp E_EOF
        jp nz,raise1
bl_end: ld de,CV_H1
        call closehandle
        ld hl,10
        add hl,sp
        ld sp,hl
        pop hl
        ld iy,(SECBUF)
        bit 0,(iy-NV_FL)
        jp z,stmtend
        ld (iy-NV_STUB),0E1h    ; R: the program runs with BASIC in page 1; then POP HL, RET go on with the next statement
        ld (iy-NV_STUB1),0C9h
        ld sp,(SAVSTK)
        ld de,B_NEWSTT
        push de
        push hl
        ld hl,(SECBUF)
        ld de,CV_STUB
        add hl,de
        push hl
        ld hl,(SAVENT)
        push hl
        jp tobasic
bl_vram:
        ld a,h
        or l
        jr z,bl_end
        call piece256
        push hl
        push de
        ld h,b
        ld l,c
        ld de,(NULBUF)
        ld a,CV_H1
        call handle
        ld c,48h
        call dosq
        jr nz,bl_v1
        ld b,h
        ld c,l
        pop de
        push de
        push bc
        ld hl,(NULBUF)
        call LDIRVM
        ei
        call advance
        jr bl_vram
bl_v1:  pop de
        pop de
        cp E_EOF
        jp nz,raise1
        jr bl_end

; The file at (SECBUF) must not be one that BASIC has open. Keeps IX.
openchk:
        push ix
        ld a,(MAXFIL)
        ld b,a
        inc b
        ld hl,(FILTAB)
oc_1:   ld e,(hl)
        inc hl
        ld d,(hl)
        inc hl
        push de
        pop ix
        ld a,(ix+0)
        or a
        jr z,oc_2
        ld a,(ix+4)
        cp 9
        jr nc,oc_2
        push bc
        push hl
        ld b,(ix+1)
        ld de,(SECBUF)
        ld c,4Ch
        call SYSTEM
        or a
        ld a,b
        pop hl
        pop bc
        jr nz,oc_2
        or a
        ld a,X_OPEN
        jp nz,raise
oc_2:   djnz oc_1
        pop ix
        ret
