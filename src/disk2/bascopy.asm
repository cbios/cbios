; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
;
; bascopy.asm -- COPY source [TO destination] with file names. Part of bank 2. The forms with a picture never come here.

T_TO    equ 0D9h                ; the word TO in a program's text

; The source is looked up before the rest is read. Without TO: to the same name in the current directory.
h_copy: ei
        call nameexp
        push hl                 ; [the text, above the source's FIB]
        call newfib
        ld de,(SECBUF)
        ld bc,0040h
        call dos
        ld l,(ix+FIBLEN)
        ld h,(ix+FIBLEN + 1)
        call blanks
        cp T_TO
        jr z,cp_to
        push hl
        ld hl,(SECBUF)
        ld de,CV_ZERO
        add hl,de
        ex de,hl
        pop hl
        jr cp_1
cp_to:  inc hl
        push ix
        call nameexp            ; it takes the source's place
        pop ix
        ld de,(SECBUF)
cp_1:   call isend
        jr z,cp_3
        ex de,hl                ; text behind the name: nothing is done, and BASIC finds it
        ld hl,FIBLEN + 2
        add hl,sp
        ld sp,hl
        ex de,hl
        jp stmtret
cp_3:
        ld (ix+FIBLEN),l
        ld (ix+FIBLEN + 1),h
        push de                 ; [the destination's name, between the FIBs]
        push ix
        pop iy                  ; IY = the source
        call newfib             ; IX = the destination
cp_file:
        push iy
        pop de
        ld a,1
        ld c,43h
        call dos
        ld de,CV_H1
        call keephandle
        call room
        ld a,h
        cp 2
        jr nc,cp_2
        ld de,(NULBUF)          ; hardly any memory: the buffer of file 0
        ld hl,256
cp_2:   push hl                 ; [the memory's length] [its address]
        push de
        call cp_read            ; before the destination is made: with one drive, fewer changes of the diskette
        push hl                 ; [the bytes read]
        push iy                 ; the destination starts as the source: a name with * or ? takes its letters from there
        pop hl
        push ix
        pop de
        ld bc,FIBLEN
        ldir
        ld e,(iy-2)
        ld d,(iy-1)
        ld bc,0042h
        call dos
        push ix
        pop de
        ld a,2
        ld c,43h
        call dos
        ld de,CV_H2
        call keephandle
cp_lp:  pop hl
        pop de
        push de
        ld a,h
        or l
        jr z,cp_end
        push hl
        ld a,CV_H2
        call handle
        ld c,49h
        call dos
        pop bc                  ; less than was asked for: that was all
        pop de
        pop hl
        push hl
        push de
        or a
        sbc hl,bc
        jr nz,cp_end
        ld h,b
        ld l,c
        call cp_read
        push hl
        jr cp_lp
cp_end: pop de
        pop hl
        ld de,CV_H2
        call closehandle
        ld de,CV_H1
        call closehandle
        push ix
        push iy
        pop ix
        ld c,41h
        call dosq
        pop ix
        jp z,cp_file
        ld hl,FIBLEN + 2        ; the destination goes, the source's FIB is dropped as in KILL
        add hl,sp
        ld sp,hl
        jp fibdone

; Reads up to HL bytes of the source to DE. HL = how many, 0 at the end.
cp_read:
        ld a,CV_H1
        call handle
        jp rd_48

; The cell DE of Disk BASIC's own takes the handle B: an error closes it.
keephandle:
        ld hl,(SECBUF)
        add hl,de
        ld (hl),b
        ret
; B = the handle in the cell A. Keeps DE, HL.
handle: push hl
        push de
        ld hl,(SECBUF)
        ld e,a
        ld d,0FFh
        add hl,de
        ld b,(hl)
        pop de
        pop hl
        ret
; Closes the handle in the cell DE.
closehandle:
        ld hl,(SECBUF)
        add hl,de
        ld b,(hl)
        ld (hl),0FFh
        ld c,45h
        jp dos
