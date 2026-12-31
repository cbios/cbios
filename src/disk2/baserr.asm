; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
;
; baserr.asm -- H.ERRP: the texts of the errors 60 to 75, which BASIC does not have. Part of bank 2.
; E = the error. One of ours is put in the end of BASIC's line buffer, where the original has it, and BASIC prints it: E = 1, HL at the
; zero in front of it.
h_errp: ld a,e
        sub 60
        cp 16
        ret nc
        ld b,a
        inc b
        ld hl,errtxt
        xor a
        jr ep_2
ep_1:   cp (hl)
        inc hl
        jr nz,ep_1
ep_2:   djnz ep_1
        ld de,BUF + 0A6h
        ld (de),a
ep_3:   ld a,(hl)
        inc hl
        inc de
        ld (de),a
        or a
        jr nz,ep_3
        ld hl,BUF + 0A6h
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
