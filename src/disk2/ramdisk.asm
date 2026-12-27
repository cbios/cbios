; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
;
; ramdisk.asm -- drive H: in segments of the memory mappers (68h). As kernel 2.20 makes it: evidence/dos2k_ramdisk_220.out.
;
; Which segments it has is told by their states alone, SEG_RAMD: the disk's sector 1 + 32 n is the first one of the n-th of them. Sector 0
; takes no room in them: it holds the layout and the volume id only, and those are kept for every drive, at bootsav.
; Its drive record has slot 0, where no disk ROM can be.

RAMDRV  equ 8                   ; H:
rdrec   equ drvtab + (RAMDRV - 1) * 32

f_ramd:                         ; B = 0: it goes; FFh: ask; else make one of B segments. Out: B = its segments
        ld a,b
        or a
        jr z,rm_del
        inc a
        jr z,rm_ask
        ld a,(DRIVES)           ; with eight drives H: is one of them: 2.20 answers that there is a RAM disk already
        and 8                   ; (evidence/dos2k_eight_220.out)
        ld hl,rd_n
        or (hl)
        ld a,E_RAMDX
        ret nz
        call segtab          ; as many as there are, the primary mapper's first
rm_1:   ld a,(ix+0)
        or a
        jr z,rm_got
rm_2:   push bc
        ld e,1                  ; a system segment
        call as_try
        pop bc
        jr c,rm_3
        ld (hl),SEG_RAMD
        ld a,(rd_n)
        inc a
        ld (rd_n),a
        cp b
        jr z,rm_got
        jr rm_2
rm_3:   call nextmap
        jr rm_1
rm_got: ld a,(rd_n)
        or a
        ld a,E_NORAM
        ld b,0
        ret z
        call rdmake
rm_ask: ld a,(rd_n)
        ld b,a
        xor a
        ret
rm_del: ld a,(rd_n)
        or a
        ret z
        xor a
        ld (rd_n),a
        ld b,a
        ld iy,rdrec
        ld (cwdtxt + (RAMDRV - 1) * 64),a
        call fm_seen
        call segtab
rm_4:   ld a,(ix+0)
        or a
        ret z
        push bc
        ld b,(ix+1)
        ld l,0
rm_5:   ld a,(hl)
        cp SEG_RAMD
        jr nz,rm_6
        ld (hl),SEG_FREE
        inc (ix+2)
        dec (ix+3)
rm_6:   inc l
        djnz rm_5
        pop bc
        call nextmap
        jr rm_4
nextmap:                        ; IX = the next mapper's entry, H = its page of states. Keeps the rest.
        push de
        ld de,8
        add ix,de
        pop de
        inc h
        ld l,0
        ret

; The empty disk on rd_n segments.
rdmake: call clrboot
        ld iy,rdrec
        ld (iy+D_NUM),RAMDRV
        ld (iy+D_MEDIA),0FFh
        ld a,(rd_n)
        ld b,a
        ld a,2                  ; the ROM works out the layout (ramlay.asm)
        call romcall
        ld iy,rdrec
        ld hl,BOUNCE + 16
        ld de,bootbuf + 0Bh
        ld bc,32
        ldir
        ld hl,0
        ld a,1
        call fm_io
        ld (iy+D_CALL),0
        call mt_new             ; its record; then the FATs and the directory
        call clrboot
        ld l,(iy+D_DATA)
        ld h,b
rmk_3:  dec hl
        ld a,h
        or l
        ret z
        push hl
        ld a,l
        dec a
        jr z,rmk_4              ; a FAT's first sector? It gets FFh three times
        sub (iy+D_SPF)
rmk_4:  sub 1
        sbc a,a
        ld (bootbuf),a
        ld (bootbuf + 1),a
        ld (bootbuf + 2),a
        ld a,1
        call fm_io
        pop hl
        jr rmk_3

rdsecs: ld a,(rd_n)             ; HL = the sectors in the segments, 32 in each; A = the segments
        ld l,a
        ld h,0
        ld b,5
rmk_1:  add hl,hl
        djnz rmk_1
        ret

clrboot:                        ; bootbuf and BC = 0
        ld hl,bootbuf
        ld de,bootbuf + 1
        ld bc,511
        ld (hl),0
        ldir
        ret

; Sector DE of the RAM disk from or to HL, a place in page 2 or 3; carry: write. Out: carry, and A = 12: there is no such sector.
; Changes all but IY.
rdio:   ld bc,512
        ld ix,0
; The same for BC bytes from its byte IX on.
rdpart: push af
        ld a,d
        or e
        jr z,rmp_0
        push hl
        push bc
        call rdsecs
        or a
        sbc hl,de
        jr c,rmp_no
        dec de
        ld a,e
        and 31
        add a,a
        add a,40h
        ld h,a
        ld l,0
        push ix
        pop bc
        add hl,bc               ; the place in page 1
        push hl
        ld b,5
rmp_1:  srl d
        rr e
        djnz rmp_1
        inc e                   ; the segment's number, from 1
        call segtab
rmp_2:  ld b,(ix+1)
rmp_3:  ld a,(hl)
        cp SEG_RAMD
        jr nz,rmp_4
        dec e
        jr z,rmp_5
rmp_4:  inc l
        djnz rmp_3
        call nextmap
        jr rmp_2
rmp_5:  ld c,l                  ; C = the segment
        push bc
        call page1
        ld (v_page1),a
        ld h,40h
        ld a,(ix+0)
        call enaslt
        pop bc
        ld a,c
        out (MAP_P0 + 1),a
        pop de                  ; DE = in page 1,
        pop bc
        pop hl                  ; HL = the other side
        pop af
        jr c,rmp_6
        ex de,hl
rmp_6:  ldir
        ld a,(seg1)
        out (MAP_P0 + 1),a
        ld a,(v_page1)
        ld h,40h
        call enaslt
        ei
        or a
        ret
rmp_no: pop bc
        pop hl
        pop af
        ld a,12                 ; "other error", as 2.20
        scf
        ret
; Sector 0: zeros but for the 32 bytes at bootsav.
rmp_0:  pop af
        ex de,hl                ; DE = the other side, IX = the byte's number
rmp_7:  push af
        ld hl,rd_spare
        ld (hl),0
        ld a,ixh
        or a
        jr nz,rmp_8
        ld a,ixl
        sub 0Bh
        cp BOOTCMP
        jr nc,rmp_8
        add a,(RAMDRV - 1) * 32
        ld l,a
        ld h,bootsav / 256
rmp_8:  pop af
        push af
        ld a,(hl)
        jr nc,rmp_9
        ld a,(de)
        ld (hl),a
rmp_9:  ld (de),a
        inc de
        inc ix
        dec bc
        ld a,b
        or c
        jr z,rmp_10
        pop af
        jr rmp_7
rmp_10: pop bc
        ret

; For xv_go: x_run sectors from x_sec on between the RAM disk and the caller's memory at x_ptr, through page 3. They end at the first error:
; as the driver, A = the error with carry, and x_run etc. moved on to the bad sector.
rdxfer: ld ix,0
rmx_1:  push ix
        ld a,(x_wr)
        or a
        ld hl,(x_ptr)
        call nz,rmx_in
        pop ix
        push ix
        ld a,(x_wr)
        rrca
        ld de,(x_sec)
        ld hl,BOUNCE
        ld bc,BNCLEN
        call rdpart
        pop ix
        ret c
        push ix
        ld a,(x_wr)
        or a
        call z,rmx_out
        ld hl,(x_ptr)
        ld bc,BNCLEN
        add hl,bc
        ld (x_ptr),hl
        pop ix
        add ix,bc
        ld a,ixh
        cp 2
        jr nz,rmx_1
        ld hl,(x_sec)
        inc hl
        ld (x_sec),hl
        ld hl,x_run
        dec (hl)
        jr nz,rdxfer
        or a
        ret
rmx_in: ld de,BOUNCE
        jr rmx_mv
rmx_out: ld hl,BOUNCE
        ld de,(x_ptr)
rmx_mv: ld bc,BNCLEN
        jp umove
