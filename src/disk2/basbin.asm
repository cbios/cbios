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
        cp ' '
        jr z,pa_ours            ; what is behind a blank is no device
        inc hl
        inc c
        djnz pa_1
        jr pa_ours
pa_2:   ld a,c                  ; one letter before it: a drive; none: no name, which setname finds; else a device of BASIC's
        cp 2
        jr c,pa_ours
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
        sub 'A'
        cp 26
        jp nc,nameerr
        inc a
        ld c,a
        cp 9
        ld a,X_DRIVE            ; a drive that is not there is refused here, before the statement's other mistakes
        jp nc,raise
        push hl
        push de
        push bc
        ld c,18h                ; L = a bit for each drive, A: the lowest
        call bsys
        pop bc
        ld b,c
        ld a,l
pa_8:   rrca
        djnz pa_8
        ld a,X_DRIVE
        jp nc,raise
        pop de
        pop hl
        inc hl
        inc hl
        dec e
        dec e
pa_3:   push hl
        ld b,e
        inc b
        ld a,e
        or a
        jr z,pa_5
        ld a,(hl)
        cp '.'                  ; . and .. too
        jr z,pa_6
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

; BSAVE name,start,end[,S or the start of the program] and BLOAD name[,R or S][,offset], behind the name. S: the video memory. An R or S is told
; from an address by its letter alone, but only in that one place: BSAVE "A",R,S has two variables (evidence: probes/basic/answers/bsaveletters.bas,
; bloadletters.msx2.bas). The addresses go on the stack, B = how many.
bsl:    ei
        ld b,0
bs_1:   call blanks
        cp ','
        jr nz,bs_3
        inc hl
        call blanks
        and 0DFh
        ld c,a
        ld iy,(SECBUF)
        ld a,(iy-NV_FL)
        or b
        ld a,c
        ld c,1
        jr nz,bs_2
        cp 'R'                  ; BLOAD's first
        jr z,bs_5b
        jr bs_s
bs_2:   push af
        ld a,(iy-NV_FL)
        or b
        cp 82h                  ; BSAVE's third
        jr z,bs_2b
        pop af
        jr bs_adr
bs_2b:  pop af
bs_s:   inc c
        cp 'S'
        jr nz,bs_adr
bs_5b:  inc hl
        ld a,(iy-NV_FL)
        or c
        ld (iy-NV_FL),a
        rla
        jr nc,bs_1
        jr bs_3
bs_adr: push bc
        call frmqnt
        pop bc
        push de
        inc b
        ld iy,(SECBUF)
        bit 7,(iy-NV_FL)
        jr z,bs_3
        ld a,b
        cp 3
        jr c,bs_1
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
        ld e,2
        call bopen
        ld hl,4
        add hl,sp
        ex de,hl
        ld hl,7
        call bs_wr
        pop hl
        pop de
        ld iy,(SECBUF)
        bit 1,(iy-NV_FL)
        jr nz,bs_vram
        call bs_wr
bs_7:   call bclose
        ld hl,7
        add hl,sp
        ld sp,hl
        pop hl
        call finprt
        jp binend
; From VRAM, HL bytes from DE, as much at a time as the buffer holds.
bs_vram:
        ld a,h
        or l
        jr z,bs_7
        call piece
        push hl
        push de
        push bc
        push ix
        ex de,hl
        push ix
        pop de
        call LDIRMV
        ei
        pop de
        pop hl
        push hl
        call bs_wr
        call advance
        jr bs_vram

; Writes HL bytes from DE to the file of CV_H1. bs_wq: NZ and A = the error. bs_wr: an error ends the statement; the file then ends with a 1Ah
; where this write began.
bs_wr:  call bs_wq
        ret z
bs_err: push af
        ld de,(NULBUF)
        ld a,EOFCHR
        ld (de),a
        ld hl,1
        call bs_wq
        pop af
        jp dos_e
bs_wq:  ld a,CV_H1
        call handle
        ld c,49h
        jp dosq
; The buffer between VRAM and the disk: the free memory behind the arrays but for 512 bytes of FRE(0), which are for the stack; where that is less than
; 256 bytes, the 256 of file 0. Out: IX = where it is, BC = the smaller of HL and its size. Keeps DE, HL.
SPARE   equ 512 + 12            ; from SAVSTK, where the stack of a statement begins; FRE(0) begins 12 bytes below it
piece:  push hl
        push de
        ld hl,(SAVSTK)
        ld de,(STREND)
        or a
        sbc hl,de
        ld bc,SPARE
        sbc hl,bc
        push de
        pop ix
        jr c,pi_1
        ld a,h
        or a
        jr nz,pi_2
pi_1:   ld ix,(NULBUF)
        ld hl,256
pi_2:   ld b,h
        ld c,l
        pop de
        pop hl
        or a
        sbc hl,bc
        add hl,bc
        ret nc
        ld b,h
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

bload:  ld de,0
        ld a,b
        or a
        jr z,bl_1
        pop de
bl_1:   push hl                 ; [the text]
        push de                 ; [the offset]
        ld e,1
        call bopen
        xor a                   ; back to the start: the first bytes are in the buffer already
        ld h,a
        ld l,a
        ld d,a
        ld e,a
        call seek
        ld hl,-8
        add hl,sp
        ld sp,hl
        push hl
        ex de,hl
        ld hl,7
        ld c,48h
        call dos
        pop ix
        ld a,(ix+0)
        cp 0FEh
        ld a,X_MODE
        jp nz,raise
        ld a,l
        cp 7                    ; the header must be whole
        ld a,E_EOF
        jp c,dos_e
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
        jp nz,dos_e            ; also when there is not one byte behind the header
bl_end: call finprt
        call bclose
        ld hl,10
        add hl,sp
        ld sp,hl
        pop hl
        ld iy,(SECBUF)
        bit 0,(iy-NV_FL)
        jp z,binend
        ld (iy-NV_STUB),0E1h    ; R: the program runs with BASIC in page 1; then POP HL, RET go back to the statement's caller
        ld (iy-NV_STUB1),0C9h
        push hl
        pop ix                  ; the text
        push hl                 ; room for two words above the inter-slot call's own
        push hl
        ei
        call frame
        sub 2
        ld c,a
        ld b,0
        ld hl,4
        add hl,sp
        ld d,h
        ld e,l
        dec de
        dec de
        dec de
        dec de
        ldir
        ex de,hl
        ld de,(SAVENT)          ; the call returns to the program,
        call bl_word
        ex de,hl
        ld hl,(SECBUF)
        ld bc,CV_STUB
        add hl,bc
        ex de,hl
        call bl_word            ; the program to POP HL, RET,
        push ix
        pop de                  ; with the text for HL
bl_word:
        ld (hl),e
        inc hl
        ld (hl),d
        inc hl
        ret
bl_vram:
        ld a,h
        or l
        jr z,bl_end
        call piece
        push hl
        push de
        push ix
        ld h,b
        ld l,c
        push ix
        pop de
        ld a,CV_H1
        call handle
        ld c,48h
        call dosq
        pop de
        jr nz,bl_v1
        ld b,h
        ld c,l
        ex de,hl
        pop de
        push de
        push bc
        call LDIRVM
        ei
        call advance
        jr bl_vram
bl_v1:  pop de
        pop de
        cp E_EOF
        jp nz,dos_e
        jp bl_end

; The file at (SECBUF) must not be one that BASIC has open. With * or ? in the name the first file that it finds counts. Keeps IX.
openchk:
        push ix
        call newfib
        ld de,(SECBUF)
        ld bc,0640h             ; hidden and system files too
        call dosq
        cp 0F0h                 ; a disk error, also one from what still had to be written: OPEN's
        jp nc,dos_e
        or a
        jr nz,oc_x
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
        ld hl,4                 ; the FIB, below the two words
        add hl,sp
        ex de,hl
        ld c,4Ch
        call bsys
        or a
        ld a,b
        pop hl
        pop bc
        jr nz,oc_2
        or a
        ld a,X_OPEN
        jp nz,raise
oc_2:   djnz oc_1
oc_x:   ld hl,FIBLEN
        add hl,sp
        ld sp,hl
        pop ix
        ret
