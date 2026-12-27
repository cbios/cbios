; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
;
; baserr.asm -- H.ERRP: the texts of the errors 60 to 75, which BASIC does not have. Part of bank 2.
; E = the error. One of ours is printed here; BASIC then prints a text of its own, and gets an empty one: E = 1, HL at zeros in page 3.
h_errp: ld a,e
        sub 60
        cp 16
        ret nc
        ld b,a
        inc b
        push bc
        call TOTEXT
        pop bc
        ld hl,errtxt
        xor a
        jr ep_2
ep_1:   cp (hl)
        inc hl
        jr nz,ep_1
ep_2:   djnz ep_1
        call print
        ld hl,(SECBUF)
        ld de,CV_ZERO
        add hl,de
        ld (hl),0
        inc hl
        ld (hl),0
        dec hl
        ld e,1
        ret
errtxt: db "Bad FAT",0
        db "Bad file mode",0
        db "Bad drive name",0
        db "Bad sector number",0
        db "File still open",0
        db "File already exists",0
        db "Disk full",0
        db "Too many files",0
        db "Disk write protected",0
        db "Disk I/O error",0
        db "Disk offline",0
        db "Rename across disk",0
        db "File write protected",0
        db "Directory already exists",0
        db "Directory not found",0
        db "RAM disk already exists",0
