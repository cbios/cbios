; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
;
; direct.asm -- whole sectors that follow each other on the disk go between the disk and the caller's memory in one call of the driver. One at
; a time, each of them would take a turn of the disk.

; For xfer: IX = the file's record, HL = a cluster, D = the sector in it. Out: NC: as many sectors as follow each other are done, and the
; pointers moved. Carry: nothing is done, HL and D are kept; the sector buffers are the way.
xdirect:
        ld bc,(x_off)
        ld a,b
        or c
        jr nz,xd_no
        ld a,(x_wr)             ; zeros are not in the caller's memory
        cp 2
        jr z,xd_no
        ld a,(x_count + 1)
        srl a
        jr z,xd_no
        ld (x_left),a           ; the whole sectors wanted
        push hl
        push de
        ld a,(iy+D_SPC)
        sub d
xd_1:   ld (x_run),a
        ld c,a
        ld a,(x_left)
        cp c
        jr c,xd_lim
        jr z,xd_go
        ld d,h
        ld e,l
        inc de
        call fatnext
        jr c,xd_go
        or a
        sbc hl,de               ; the next cluster on the disk?
        jr nz,xd_go
        ex de,hl
        ld a,(x_run)
        add a,(iy+D_SPC)
        jr xd_1
xd_lim: ld (x_run),a
xd_go:  pop de
        pop hl
        push hl
        push de
        call clussec
        ld e,d
        ld d,0
        add hl,de
        ex de,hl
        call xdrive
        pop de
        pop hl
        ld a,(x_run)
        add a,a
        ld h,a
        ld l,0
        push hl
        call posup
        pop bc
        ld hl,(x_ptr)
        add hl,bc
        ld (x_ptr),hl
        call advance
        or a
        ret
xd_no:  scf
        ret

; x_run sectors from DE on between drive IY and x_ptr, in the direction x_wr. Comes back when they are done, or their errors ignored.
; The driver gets those of one page of 16 KB at a time, with that memory in page 2, as on 2.20: a driver lies in page 1 itself, and one that has
; to copy each sector there misses a turn of the disk for each (evidence/dos2pages_probe.out). Keeps x_run, x_ptr, IX, IY.
xdrive: ld hl,(x_ptr)
        push hl
        ld a,(x_run)
        push af
        call xv_go
        pop af
        ld (x_run),a
        pop hl
        ld (x_ptr),hl
        ret
xv_go:  ld (x_sec),de
        push ix
        call xv_buf
        jr xv_0
xv_buf: call eachbuf            ; what the buffers have of them. Changes AF, B, HL, IX.
xv_1:   ld a,(ix+B_DRV)
        cp (iy+D_NUM)
        jr nz,xv_3
        ld l,(ix+B_SEC)
        ld h,(ix+B_SEC + 1)
        or a
        sbc hl,de
        ld a,h
        or a
        jr nz,xv_3
        ld a,(x_run)
        dec a
        cp l
        jr c,xv_3
        ld a,(x_wr)
        or a
        jr nz,xv_2
        push bc                 ; a read: the disk gets it first
        push de
        call flush1
        pop de
        pop bc
        jr xv_3
xv_2:   ld (ix+B_DRV),0         ; a write: it is old
        ld (ix+B_DIRTY),0
xv_3:   call bufnext
        djnz xv_1
        ret
xv_0:
        ld a,(iy+D_SLOT)
        or a
        jr nz,xv_5
        call rdxfer
        pop ix
        jp nc,io_don
        push af
        jr xv_4
xv_5:
        ld a,(x_wr)
        rrca                    ; the carry: write
        ld a,(iy+D_UNIT)
        push af
        pop hl
        ld (BOUNCE),hl          ; the driver's registers go to page 3, where dio finds them
        ld (BOUNCE + 4),de
        ld hl,(x_ptr)
        ld a,l
        add a,0FFh              ; carry: L <> 0
        ld a,h
        res 7,a
        res 6,a
        adc a,1
        rra                     ; the sectors of the page that begin before HL
        ld bc,0102h             ; one that goes on in the next page: alone, and at its own address
        sub 20h
        jr z,xv_6
        neg
        ld b,a                  ; the whole ones from HL on
        call page2hl
        ld c,a
xv_6:   ld (BOUNCE + 6),hl
        ld a,(x_run)
        cp b
        jr nc,xv_7
        ld b,a
xv_7:   push bc
        ld a,c
        ld c,(iy+D_MEDIA)
        ld (BOUNCE + 2),bc
        ld b,a
        ld hl,DSKIO
        call drvpage
        pop bc
        pop ix
        jr c,xv_8
        ld a,b
        call xv_skip
        call io_don
        jr xv_9
xv_8:   push af                 ; the driver tells how many are left: the first of them went wrong
        ld a,b
        ld hl,BOUNCE + 3
        sub (hl)
        jr c,xv_4
        call nz,xv_skip
xv_4:   ld hl,(x_sec)
        ld (io_sec),hl
        ld a,(x_wr)
        ld (io_wr),a
        ld a,8
        ld (io_flg),a
        pop af
        call ioerr
        ld a,1
        call z,xv_skip          ; ignored
xv_9:   ld a,(x_run)
        or a
        ret z
        ld de,(x_sec)
        jp xv_go
; The first A of the sectors are done.
xv_skip:
        ld c,a
        ld a,(x_run)
        sub c
        ld (x_run),a
        ld b,0
        ld hl,(x_sec)
        add hl,bc
        ld (x_sec),hl
        ld hl,(x_ptr)
        ld a,c
        add a,a
        add a,h
        ld h,a
        ld (x_ptr),hl
        ret
