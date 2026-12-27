; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
;
; system.asm -- small functions: disk reset, drives, buffers, disk checking.

f_dskrst:                       ; 0Dh
        call flushall
        ld a,1
        ld (curdrv),a
        ld hl,80h
        ld (dtaptr),hl
        xor a
        ret

f_buffer:                       ; 69h: B = how many sector buffers, from 2 on; less: only ask. As many as there is room for. Out: B = the number
        ld a,b
        cp 2                    ; one is not enough: nothing changes
        jr c,bf_x
        cp MAXBUF
        jr c,bf_2
        ld a,MAXBUF
bf_2:   push af
        call flushall
        call lowend
        ex de,hl
        ld hl,DATA + 4000h
        or a
        sbc hl,de
        srl h                   ; H = 512s
        pop af
        cp h
        jr c,bf_3
        ld a,h
bf_3:   call setbufs
bf_x:   ld a,(nbuf)
        ld b,a
        xor a
        ret

f_assign:                       ; 6Ah: B = a drive, D = the drive to use for it, 0: itself again, FFh: only ask. B = 0: all are themselves
        ld a,b
        or a
        jr z,sg_all
        dec a
        cp MAXDRV
        ld a,E_IDRV
        ret nc
        ld a,b
        add a,(asgtab & 255) - 1
        ld l,a
        ld h,asgtab / 256
        ld a,d
        inc a
        jr z,sg_ask
        dec a
        jr nz,sg_1
        ld a,b
sg_1:   cp MAXDRV + 1
        ld c,a
        ld a,E_IDRV
        ret nc
        ld (hl),c
sg_ask: ld d,(hl)
        xor a
        ret
sg_all: inc d
        ld d,a
        ret z
asg_all:                        ; every drive is itself. Out: A = 0
        ld hl,asgtab + MAXDRV
        ld b,MAXDRV
ag_1:   dec hl
        ld (hl),b
        djnz ag_1
        xor a
        ret

f_dskchk:                       ; 6Eh: A = 1: B = 0: a changed disk is looked for, FFh: it is not
        dec a
        ld hl,dskchk
        jr nz,sc_get
        ld a,b
        or a
        jr z,sc_set
        ld a,0FFh
sc_set: ld (hl),a
sc_get: ld b,(hl)
        xor a
        ret
