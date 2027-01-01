; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
;
; basstart.asm -- Disk BASIC's start, and CALL SYSTEM, the way back to MSX-DOS. Part of bank 2.

; A = 1: by the machine itself, and AUTOEXEC.BAS runs when it is there; 2: no program is looked for; 0: from MSX-DOS, or after a CALL SYSTEM that
; found no system: (SECBUF) holds the length and the text of what came behind the word BASIC, a program to run. BASIC's memory is laid out from
; nothing: MSX-DOS has used it. The stack is somewhere below HIMEM.
dbasic: ei
        push af
        call absinit
        call layout
        ld hl,BUF + 9
        ld (hl),0
        ld de,BUF + 10
        ld hl,runtxt
        ld bc,RUNLEN
        ldir                    ; RUN"AUTOEXEC.BAS
        pop af
        dec a
        jr z,db_auto
        dec a
        jr z,db_plain
        ld hl,(SECBUF)
        ld a,(hl)
        inc hl
        and 7Fh
        ld b,a
        jr z,db_plain
db_1:   ld a,(hl)
        cp ' '
        jr nz,db_2
        inc hl
        djnz db_1
        jr db_plain
db_2:   ld c,b
        ld b,0
        ld de,BUF + 14
        ldir
        xor a
        ld (de),a
        jr db_go
db_auto:
        ld a,(DRIVES)
        or a
        jr z,db_plain
        ld ix,-64
        add ix,sp
        ld sp,ix
        ld de,autoname
        ld bc,0040h
        call dosq
        jr z,db_go
db_plain:
        xor a
        ld (BUF + 13),a
db_go:  ld a,0FFh
        ld (CNSDFG),a
        ld l,a
        ld h,a
        ld (CURLIN),hl
        ld sp,(STKTOP)
        ld ix,B_VERSION
        call calb
        ld hl,banner
        call print
        ld hl,db_tram
        ld de,BUF + 200
        ld bc,TRAMLEN
        push de
        ldir
        ret                     ; to the copy of what follows
db_tram:
        ld a,(EXPTBL)
        ld h,40h
        call ENASLT
        ld hl,BUF + 9
        ld de,000Ch
        ld bc,00F3h
        xor a
        jp B_RUNLINE
TRAMLEN equ $ - db_tram
runtxt: db "RUN",'"'
autoname:
        db "AUTOEXEC.BAS",0
RUNLEN  equ $ - runtxt
banner: db 13,10,"Disk BASIC version 2.01",13,10,0

; Prints the text at HL, to its 0. Changes AF, HL.
print:  ld a,(hl)
        or a
        ret z
        call CHPUT
        inc hl
        jr print

; HIMEM and what BASIC has below it: one file, 200 bytes of string space, no program.
layout: ld hl,(RESV_TOP)
        ld de,-DBMEM
        add hl,de
        ld (HIMEM),hl
        ld de,-265
        add hl,de
        ld (hl),0
        push hl                 ; file 1
        add hl,de
        ld (hl),0
        push hl                 ; file 0
        ld de,9
        add hl,de
        ld (NULBUF),hl
        pop de
        ld h,d
        ld l,e
        dec hl
        dec hl
        dec hl
        dec hl
        ld (FILTAB),hl
        ld (hl),e
        inc hl
        ld (hl),d
        inc hl
        pop de
        ld (hl),e
        inc hl
        ld (hl),d
        ld hl,(FILTAB)
        dec hl
        dec hl
        ld (MEMSIZ),hl
        ld de,-200
        add hl,de
        ld (STKTOP),hl
        ld hl,0
        ld (PTRFIL),hl
        ld a,1
        ld (MAXFIL),a
        ld hl,(TXTTAB)
        dec hl
        xor a
        ld (hl),a
        inc hl
        ld (hl),a
        inc hl
        ld (hl),a
        inc hl
        ld (VARTAB),hl
        ld (ARYTAB),hl
        ld (STREND),hl
        ret

; CALL SYSTEM or CALL SYSTEM("command"): MSX-DOS starts. It takes the memory; there is no way back but its BASIC command.
c_system:
        call blanks
        cp '('
        jr nz,sy_none
        inc hl
        call strexp
        push af
        push de
        call closeparen
        pop hl
        pop af
        ld de,(SECBUF)
        ld (de),a
        jr z,sy_go
        inc de
        cp 128
        jr c,sy_1
        ld a,127                ; MSXDOS2.SYS sees by the length that it is too long
sy_1:   ld c,a
        ld b,0
        ldir
        jr sy_go
sy_none:
        call endstmt
        ld hl,(SECBUF)
        ld (hl),0
sy_go:  ld ix,B_CLSALL
        call calb
        ld a,24                 ; the row of the function keys goes
        ld (CRTCNT),a
        call ERAFNK
        jp e_boot
