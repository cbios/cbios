; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
;
; disk.asm -- the drives: which disk is in, calls to the disk drivers, disk errors, and the sector buffers.
;
; A driver is the part of a disk ROM behind its entries at $4010-$401F (System Specification 2.00, chapter 3). It runs in page 1, with the
; kernel's code in page 0 and its data, so the transfer's buffer, in page 2. All code here has IY = the drive's record.

DSKIO   equ 4010h
DSKCHG  equ 4013h

; From DRVTBL, at the kernel's start.
drvinit:
        ld a,1
        ld (curdrv),a
        ld hl,DRVTBL
        ld iy,drvtab
        ld bc,4 * 256 + 1       ; C = the drive's number
di_rom: push bc
        ld b,(hl)
        inc hl
        ld d,(hl)               ; its slot
        inc hl
        ld e,0                  ; the number in the ROM
        ld a,b
        or a
        jr z,di_none
di_unit:
        ld a,c
        cp MAXDRV + 1           ; H: too: the RAM disk's place, when there are fewer
        jr nc,di_none
        ld (iy+D_SLOT),d
        ld (iy+D_UNIT),e
        ld (iy+D_NUM),c
        inc e
        inc c
        push bc
        ld bc,32
        add iy,bc
        pop bc
        djnz di_unit
di_none:
        ld a,c
        pop bc
        ld c,a
        djnz di_rom
        call asg_all
        ld a,5
; There are A sector buffers, all empty, at the end of the segment.
setbufs:
        ld (nbuf),a
        call eachbuf
        ld (curbuf),ix
        ld h,(DATA + 4000h) / 256
        ld de,8
        xor a
sb_1:   dec h
        dec h
        ld (ix+B_DRV),a
        ld (ix+B_DIRTY),a
        ld (ix+B_ADR),a
        ld (ix+B_ADR + 1),h
        add ix,de
        djnz sb_1
        ret
eachbuf:                        ; IX and B for a loop through the buffers. Changes A.
        ld a,(nbuf)
        ld b,a
        ld ix,(bufs)
        ret

; IY = the record of drive A: 0 = the current one, 1 = A:. Its disk has been looked at. Carry, and A = the error: there is none such.
; What earlier calls have changed waits no longer, as on 2.20. Changes everything but IX.
seldrv: ld hl,mt_path
        ld (hl),1
        call seldrvh
        ld hl,mt_path
        ld (hl),0
        ret c
        call flushall
        or a
        ret
; The same for a call that has a handle or a file info block, and for the whole path: those leave the changes in the buffers.
seldrvh:
        or a
        jr nz,sl_1
        ld a,(curdrv)
sl_1:   call drvlog
        ret c
; The same, IY is known.
seliy:
        ld a,(callno)           ; once per call is enough
        cp (iy+D_CALL)
        ret z
        ld (iy+D_CALL),a
        push ix
        call mount
        pop ix
        or a
        ret

; IY = the record of the drive that the user's drive A, from 1, stands for (function 6Ah). Carry, and A = the error. Keeps the others.
drvlog: ld (u_log),a
        dec a
        cp MAXDRV
        inc a
        jr nc,drvrec            ; no such drive
        push hl
        add a,(asgtab & 255) - 1
        ld l,a
        ld h,asgtab / 256
        ld a,(hl)
        pop hl
; IY = the record of drive A itself. The same.
drvrec: push hl
        push bc
        ld b,a
        ld hl,DRIVES
        dec a
        cp (hl)
        jr c,dv_ok
        ld hl,rd_n
        cp RAMDRV - 1
        jr nz,dv_no
        dec (hl)                ; 0: no RAM disk
        inc (hl)
        jr z,dv_no
dv_ok:
        rrca
        rrca
        rrca
        ld c,a
        ld b,0
        ld iy,drvtab
        add iy,bc
        ld (u_ptr),iy
        or a
        pop bc
        pop hl
        ret
dv_no:  pop bc
        pop hl
        ld a,E_IDRV
        scf
        ret

; DE = drive IY's parameter block, 0: the RAM disk has none. Changes HL.
dpbadr: ld l,(iy+D_NUM)
        ld h,0
        add hl,hl
        ld de,DPBLIST - 2
        add hl,de
        ld e,(hl)
        inc hl
        ld d,(hl)
        ret

; Is it still the same disk? Otherwise its layout is read anew.
mount:  ld a,(iy+D_SLOT)        ; the RAM disk always is
        or a
        ret z
        ld a,(iy+D_OK)
        or a
        jp z,mt_new
        dec a
        jr nz,mt_chk
        ld a,(io_drv)
        cp (iy+D_NUM)
        jr nz,mt_ask
        ld hl,(JIFFY)
        ld de,(io_time)
        or a
        sbc hl,de
        ld de,IO_FRESH
        sbc hl,de
        ret c
mt_ask: call dpbadr             ; the driver may write in that block: it is a DOS 1 one
        ex de,hl
        ld b,0
        ld c,(iy+D_MEDIA)
        ld a,(iy+D_UNIT)
        scf                     ; as 2.20
        ld ix,DSKCHG
        call driver
        jr c,mt_chk             ; reading will tell
        dec b
        ret z                   ; 1: not changed
mt_chk: ld a,(iy+D_UNDEL)       ; it does not know, or the door was opened: is the boot sector still the same?
        push af
        call rdboot
        call undelget
        pop af
        ld c,(iy+D_UNDEL)       ; of the same disk ours is newer: it may not be written yet
        ld (iy+D_UNDEL),a
        call savadr
        ld hl,bootbuf + 0Bh
        ld b,BOOTCMP
mt_cmp: ld a,(de)
        cp (hl)
        jr nz,mt_oth
        inc hl
        inc de
        djnz mt_cmp
        ld (iy+D_OK),1
        ld a,(mt_path)          ; a call with a path or a drive reads the FAT and the directories again, for it can be a copy with the
        or a                    ; same volume id; one with a handle goes on with what is in the buffers. As on 2.20
        call nz,dropcln
        ld (iy+D_HINT + 1),0
        ld (iy+D_HINT),2
        jp cwdback
mt_oth: ld a,c
        ld (mt_und),a
        call eachbuf            ; another disk. Is there something that belongs on the one before?
mt_o1:  ld a,(ix+B_DRV)
        cp (iy+D_NUM)
        jr nz,mt_o2
        ld a,(ix+B_DIRTY)
        or a
        jr nz,mt_o3
mt_o2:  call bufnext
        djnz mt_o1
mt_o4:  ld a,(mt_und)
        ld (iy+D_UNDEL),a
        jr mt_set
mt_o3:  ld a,E_WDISK
        call wrong
        jr z,mt_o4
        jr mt_chk
mt_new: call rdboot
        call undelget
mt_set: call dropdrv
        call savadr             ; as it is on the disk, for the next comparison
        ld hl,bootbuf + 0Bh
        ld bc,BOOTCMP
        ldir
        call bpbok
        jr nc,mt_lay
        call drvlay             ; a DOS 1 disk can be without a layout there
        jp c,mt_bad
mt_lay: ld a,(bootbuf + 0Dh)    ; sectors per cluster
        ld (iy+D_SPC),a
        ld b,0FFh
mt_log: inc b
        srl a
        jr nc,mt_log
        ld (iy+D_CSH),b
        ld hl,(bootbuf + 0Eh)
        ld (iy+D_FAT),l
        ld (iy+D_FAT + 1),h
        ld a,(bootbuf + 10h)
        ld (iy+D_NFAT),a
        ld b,a
        ld a,(bootbuf + 16h)
        ld (iy+D_SPF),a
        ld e,a
        ld d,0
mt_fat: add hl,de
        djnz mt_fat
        ld (iy+D_ROOT),l
        ld (iy+D_ROOT + 1),h
        ex de,hl
        ld hl,(bootbuf + 11h)
        ld (iy+D_RENT),l
        ld (iy+D_RENT + 1),h
        ld bc,15                ; 16 entries in a sector
        add hl,bc
        ld b,4
mt_ent: srl h
        rr l
        djnz mt_ent
        add hl,de
        ld (iy+D_DATA),l
        ld (iy+D_DATA + 1),h
        ex de,hl
        ld hl,(bootbuf + 13h)
        or a
        sbc hl,de
        ld b,(iy+D_CSH)
        inc b
        jr mt_c2
mt_c1:  srl h
        rr l
mt_c2:  djnz mt_c1
        push hl
        inc hl
        ld (iy+D_MAXC),l
        ld (iy+D_MAXC + 1),h
        pop hl                  ; the sectors: only what is in a whole cluster
        ld b,(iy+D_CSH)
        inc b
        jr mt_c4
mt_c3:  add hl,hl
mt_c4:  djnz mt_c3
        add hl,de
        ld (iy+D_TOTAL),l
        ld (iy+D_TOTAL + 1),h
        ld a,(bootbuf + 15h)
        ld (iy+D_MEDIA),a
        push iy
        pop hl
        ld de,D_VOLID
        add hl,de
        ex de,hl
        call volid
        ld bc,4
        ldir
        xor a
        ld (iy+D_CWD),a
        ld (iy+D_CWD + 1),a
        ld (iy+D_HINT + 1),a
        ld (iy+D_HINT),2
        ld (iy+D_OK),1
        jr cwdback
mt_bad: ld (iy+D_OK),0
        ld hl,0FFFFh
        ld (io_sec),hl
        ld hl,io_flg
        ld (hl),2               ; should not be ignored
        call derror
        jp mt_new

; Carry: the layout in bootbuf is none, by what kernel 2.20 looks at (evidence/dos2k_format_220.out, bpb-...).
bpbok:  ld hl,(bootbuf + 0Bh)
        ld de,512
        or a
        sbc hl,de
        jr nz,bo_no
        ld a,(bootbuf + 0Dh)    ; a power of 2
        ld b,a
        dec a
        and b
        jr nz,bo_no
        or b
        jr z,bo_no
        ld a,(bootbuf + 10h)    ; 1 to 7 FATs
        dec a
        cp 7
        jr nc,bo_no
        ld hl,(bootbuf + 16h)   ; of 1 to 12 sectors
        dec hl
        ld a,h
        or a
        jr nz,bo_no
        ld a,l
        cp 12
        ccf
        ret
bo_no:  scf
        ret

BOOTCMP equ 32                  ; the layout and the volume id
; D_UNDEL from the boot sector; there it becomes 0, for the comparison.
undelget:
        call volid
        ld a,(hl)
        inc a
        ld hl,bootbuf + UNDELB
        ld a,(hl)
        ld (hl),0
        jr nz,ug_1
        xor a                   ; no volume id: that byte is something else
ug_1:   ld (iy+D_UNDEL),a
        ret

; Disk error A, that the disk is not the one wanted. As derror; the flags and the sector as 2.20 gives them.
wrong:  ld hl,0FFFFh
        ld (io_sec),hl
        ld hl,io_flg
        ld (hl),2
        push af
        xor a
        ld (io_wr),a
        pop af
        jp derror

; HL = the text of drive IY's current directory. Keeps the others but A.
cwdadr: ld a,(iy+D_NUM)
        dec a
        rrca
        rrca
        ld l,a
        and 3
        add a,cwdtxt / 256
        ld h,a
        ld a,l
        and 0C0h
        ld l,a
        ret
; Drive IY's current directory from its text; the root when it is not on this disk.
cwdback:
        call cwdadr
        ld a,(hl)
        or a
        ret z
        ld (iy+D_CWD),0
        ld (iy+D_CWD + 1),0
        push hl
        ld de,(d_dir)           ; the caller may be on its way through a directory
        push de
        ld de,0
cb_1:   ld (d_dir),de
        ld de,cwdnam
        call pname
        push hl
        call dirstart
cb_2:   call dirget
        jr c,cb_no
        ld a,(hl)
        or a
        jr z,cb_no
        push hl
        ld de,cwdnam
        ld b,11
cb_3:   ld a,(de)
        cp (hl)
        jr nz,cb_4
        inc hl
        inc de
        djnz cb_3
        bit 4,(hl)
        jr z,cb_4
        ld de,26 - 11
        add hl,de
        ld e,(hl)
        inc hl
        ld d,(hl)
        pop hl
        pop hl
        ld a,(hl)
        inc hl
        cp '\'
        jr z,cb_1
        ld (iy+D_CWD),e
        ld (iy+D_CWD + 1),d
        pop de
        pop hl
        jr cb_end
cb_4:   pop hl
        call dirnext
        jr nc,cb_2
cb_no:  pop hl
        pop de
        pop hl
        ld (hl),0
cb_end: ld (d_dir),de
        xor a
        ret

savadr: ld a,(iy+D_NUM)         ; DE = where the drive's are kept
        dec a
        rrca
        rrca
        rrca
        ld e,a
        ld d,bootsav / 256
        ret

; HL = the 4 bytes of the volume id in the boot sector, or 4 bytes FFh. Keeps DE.
volid:  push de
        ld hl,bootbuf + 20h
        ld de,vol_id
        ld b,6
vi_1:   ld a,(de)
        cp (hl)
        jr nz,vi_no
        inc hl
        inc de
        djnz vi_1
        inc hl                  ; the byte between tells of deleted files
        pop de
        ret
vi_no:  ld hl,no_id
        pop de
        ret
; Files of drive IY are about to be deleted. With a volume id their clusters stay readable in the second FAT until some are allocated.
undelset:
        ld a,(iy+D_VOLID + 3)
        inc a
        ret z
        ld a,(iy+D_UNDEL)
        or a
        ret nz
        call flushall           ; what belongs in both
        ld a,1
        call undelput
        push ix                 ; the mark is on the disk before the FATs differ; it counts when it has been written
        ld (iy+D_UNDEL),0
        ld ix,(curbuf)
        call flush1
        ld (iy+D_UNDEL),1
        pop ix
        ret
undelput:
        ld (iy+D_UNDEL),a
        push af
        ld de,0
        call getbuf
        ld de,UNDELB
        add hl,de
        pop af
        ld (hl),a
        jp setdirty
; Clusters are about to be allocated: both FATs are the same again.
undelend:
        ld a,(iy+D_UNDEL)
        or a
        ret z
        call flushall
        xor a
        call undelput
        ld b,(iy+D_SPF)
        ld e,(iy+D_FAT)
        ld d,(iy+D_FAT + 1)
ue_1:   call getbuf
        push ix
        ld ix,(curbuf)
        ld (ix+B_FAT),3
        pop ix
        call setdirty
        inc de
        djnz ue_1
        ret

rdboot: ld a,(iy+D_OK)
        or a
        jr nz,rb_1
        ld (iy+D_MEDIA),0F9h    ; a guess, good for the first track of every format
rb_1:   ld hl,0
        ld (io_sec),hl
        ld hl,bootbuf
        ld (io_adr),hl
        xor a
        ld (io_wr),a
        ld a,2                  ; ignoring an error is not recommended, and the sector is not told
        ld (io_flg),a
        call dskio
        jr z,rb_1               ; and it does not help: the disk must be known
        ret

; One sector, io_sec, from or to io_adr. Comes back when it is done, or its error ignored.
dskio:  call dskio1
        call c,fat2nd
        jr nc,io_don
        call ioerr
        ret z
        jr dskio
; A sector could not be read. One of the first FAT: the second FAT has it too, as 2.20 does it, and nobody is told. Carry, and A = the
; error A: it is another sector, or that one cannot be read either.
fat2nd: push af
        ld hl,(io_sec)
        push hl
        ld a,(io_wr)
        or h
        jr nz,f2_no
        ld a,l
        sub (iy+D_FAT)          ; in front of it: far above the FAT's length
        ld e,(iy+D_SPF)
        cp e
        jr nc,f2_no
        ld a,(iy+D_NFAT)
        dec a
        jr z,f2_no
        ld d,h                  ; 0
        add hl,de
        ld (io_sec),hl
        call dskio1
        jr f2_1
f2_no:  scf
f2_1:   pop hl
        ld (io_sec),hl
        pop bc
        ld a,b                  ; the first error
        ret
; Tries it once. Carry, and A = the driver's error.
dskio1: ld a,(io_wr)
        rrca                    ; the carry
        ld a,(iy+D_UNIT)
        ld b,1
        ld c,(iy+D_MEDIA)
        ld de,(io_sec)
        ld hl,(io_adr)
        inc (iy+D_SLOT)         ; 0: the RAM disk. Keeps the carry
        dec (iy+D_SLOT)
        jp z,rdio
        ld ix,DSKIO
        jp driver
; The driver's error A: Z: ignore it, NZ: try again.
ioerr:  call io_map
        jr derror
io_map: ld hl,errmap            ; to the DOS 2 code
        ld b,ERRMAP
io_e1:  cp (hl)
        inc hl
        jr z,io_e2
        inc hl
        djnz io_e1
        dec hl                  ; the last one is for all others
io_e2:  ld a,(hl)
        ret
io_don: ld a,(iy+D_NUM)
        ld (io_drv),a
        ld hl,(JIFFY)
        ld (io_time),hl
        or a                    ; NZ
        ret

; Tells the program of disk error A. Z: ignore it. NZ: try again. An abort does not come back.
derror: ld (e_regs + 5),a
        cp E_WDISK              ; that is not one of the DOS 1 codes a program knows: 12, as 2.20
        jr nz,de_0
        ld a,E_DISK
de_0:   ld c,a
        ld hl,errmap + 1        ; the DOS 1 code
        ld b,ERRMAP
de_1:   ld a,(hl)
        cp c
        jr z,de_2
        inc hl
        inc hl
        djnz de_1
        dec hl
        dec hl
de_2:   dec hl
        ld a,(io_wr)            ; bit 0: at a write
        or (hl)
        ld (e_regs + 1),a
        ld a,(iy+D_NUM)
        dec a
        ld (e_regs),a
        ld a,(io_wr)
        ld b,a
        ld a,(io_flg)
        or b
        ld (e_regs + 2),a
        ld hl,(io_sec)
        bit 3,a
        jr nz,de_3
        ld hl,0FFFFh            ; looking at the disk failed
de_3:   ld (e_regs + 3),hl
        push iy
        ld a,(fn)               ; the routine may make calls of its own
        push af
        ld hl,(x_ptr)
        push hl
        ld hl,(x_count)
        push hl
        ld hl,(x_done)
        push hl
        ld a,(e_regs + 5)
        push af
        ld a,(r_via)
        or a
        call nz,de_sys
        call r_derr
        pop hl
        ld a,h
        ld (e_regs + 5),a
        pop hl
        ld (x_done),hl
        pop hl
        ld (x_count),hl
        pop hl
        ld (x_ptr),hl
        pop af
        ld (fn),a
        pop iy
        ld a,c
        or a
        ret z
        dec a
        jr z,de_try
        call forget
        ld a,(u_cls)
        sub 1
        ld b,a
        call nc,gethnd          ; "close" closes also when it cannot write
        call nc,drophnd
        xor a
        ld (u_cls),a
        ld a,(e_regs + 5)
        ld b,a
        xor a
        ld (lasterr),a
        ld a,E_ABORT
        jp r_abort
; The routine behind $F300 has them elsewhere: A = the error, A' = the DOS 1 code, B = the drive, 1 = A:, C = the flags, DE = the sector.
de_sys: ld hl,(e_regs + 1)      ; L = the code, H = the flags
        ld a,(e_regs)
        ld c,h
        inc a
        ld b,a
        ld a,(e_regs + 5)
        ld (e_regs),a
        ld a,l
        ld (e_regs + 5),a
        ld (e_regs + 1),bc
        ret
de_try: inc a                   ; NZ
        ret

; Calls the driver of drive IY at IX, with the registers as they are and interrupts off, as 2.20: the driver's own timer would else stop
; the motor during a transfer when the other drive has been idle long enough. HL comes back in v_hl. Keeps IY; interrupts are on afterwards.
driver: ld (v_hl),hl
        ld (v_de),de
        ld (v_bc),bc
        push af
        pop hl
        ld (v_af),hl
        push ix
        call drz80
        pop ix
        call page1
        ld (v_page1),a
        ld a,(iy+D_SLOT)
        ld h,40h
        call enaslt
        push ix
        ld h,(iy+D_SLOT)        ; as an inter-slot call has it: the slot in the high byte
        ld l,0
        push hl
        pop iy
        ld hl,(v_af)
        push hl
        pop af
        ld bc,(v_bc)
        ld de,(v_de)
        ld hl,(v_hl)
        call dr_ix
        di
        ld (v_hl),hl
        push af
        push bc
        ld a,(v_page1)
        ld h,40h
        call enaslt
        call drback
        pop bc
        pop af
        pop ix
        ld iy,(u_ptr)
        ei
        ret
dr_ix:  jp (ix)

; A = the caller's slot in page 1.
page1:  ld a,(sv_psl)
        rrca
        rrca
        and 3
        ld e,a
        ld d,0
        ld hl,EXPTBL
        add hl,de
        ld a,(hl)
        and 80h
        or e
        ret p                   ; not expanded
        ld c,a
        ld a,(sv_psl)
        rlca
        rlca
        and 3
        cp e
        ld a,(sv_ssl)
        jr z,p1_1               ; the slot of page 3: as it was at the call
        ld hl,SLTTBL
        add hl,de
        ld a,(hl)
p1_1:   and 0Ch
        or c
        ret

; ENASLT, as the BIOS has it at $0024: slot A in the page of address HL, here for pages 1 and 2 only. Interrupts are off afterwards.
; Changes AF, BC, DE, HL.
enaslt: di
        ld e,a
        ld a,h
        rlca
        rlca
        and 3
        ld l,a                  ; the page
        ld a,e
        and 3
        ld c,a                  ; the primary slot,
        ld a,e
        rrca
        rrca
        and 3
        ld b,a                  ; the secondary slot,
        ld d,0FCh               ; and the mask, moved to the page's bits
en_1:   sla c
        sla c
        sla b
        sla b
        rlc d
        rlc d
        dec l
        jr nz,en_1
        bit 7,e
        jr z,en_2
        ld a,e
        rrca
        rrca
        and 0C0h
        ld l,a
        in a,(PSL)
        ld h,a
        and 3Fh
        or l
        out (PSL),a             ; that slot in page 3 for a moment: no stack
        ld a,(SSL)
        cpl
        and d
        or b
        ld (SSL),a
        ld b,a
        ld a,h
        out (PSL),a
        ld a,e
        and 3
        add a,SLTTBL & 255
        ld l,a
        ld h,SLTTBL / 256
        ld (hl),b
en_2:   in a,(PSL)
        and d
        or c
        out (PSL),a
        ret

; --- the sector buffers ---

; HL = the address of sector DE of drive IY, in a buffer. getnew does not read it: every byte will be written. Keeps BC, DE, IX, IY.
getnew: scf
        jr gb_0
getbuf: push ix                 ; often it is the one given last
        ld ix,(curbuf)
        ld a,(ix+B_DRV)
        cp (iy+D_NUM)
        jr nz,gb_s
        ld a,(ix+B_SEC)
        cp e
        jr nz,gb_s
        ld a,(ix+B_SEC + 1)
        cp d
        jr nz,gb_s
        ld l,(ix+B_ADR)
        ld h,(ix+B_ADR + 1)
        pop ix
        ret
gb_s:   pop ix
        or a
gb_0:   push ix
        push bc
        push de
        push af
        call eachbuf
gb_1:   ld a,(ix+B_DRV)
        cp (iy+D_NUM)
        jr nz,gb_2
        ld a,(ix+B_SEC)
        cp e
        jr nz,gb_2
        ld a,(ix+B_SEC + 1)
        cp d
        jr z,gb_got
gb_2:   call bufnext
        djnz gb_1
        call eachbuf            ; none: the one that has waited longest
        ld h,0
gb_3:   ld a,(ix+B_DRV)
        or a
        ld a,0FFh
        jr z,gb_4
        ld a,(bufclk)
        sub (ix+B_AGE)
gb_4:   cp h
        jr c,gb_5
        ld h,a
        ld (curbuf),ix
gb_5:   call bufnext
        djnz gb_3
        ld ix,(curbuf)
        push de
        call flush1
        pop de
        ld (ix+B_DRV),0         ; nothing, until it has been read
        ld l,(iy+D_DATA)        ; an error with a sector in front of the files, or of a directory, should not be ignored
        ld h,(iy+D_DATA + 1)
        dec hl
        or a
        sbc hl,de
        ld a,(io_sys)
        jr c,gb_7
        ld a,2
gb_7:   ld (ix+B_FAT),a
        ld (ix+B_SEC),e
        ld (ix+B_SEC + 1),d
        pop af
        push af
        jr c,gb_6
        ld (io_sec),de
        ld l,(ix+B_ADR)
        ld h,(ix+B_ADR + 1)
        ld (io_adr),hl
        xor a
        ld (io_wr),a
        ld a,(ix+B_FAT)
        or 8
        ld (io_flg),a
        push ix
        call dskio
        pop ix
gb_6:   ld a,(iy+D_NUM)
        ld (ix+B_DRV),a
gb_got: ld (curbuf),ix
        ld hl,bufclk
        inc (hl)
        ld a,(hl)
        ld (ix+B_AGE),a
        ld l,(ix+B_ADR)
        ld h,(ix+B_ADR + 1)
        pop af
        pop de
        pop bc
        pop ix
        ret

bufnext:
        push de
        ld de,8
        add ix,de
        pop de
        ret

; The buffer last given has been changed. Keeps all but the flags.
setdirty:
        push ix
        ld ix,(curbuf)
        ld (ix+B_DIRTY),1
        pop ix
        ret

; Writes buffer IX, when it has been changed; a sector of the FAT to every copy of it. Keeps IX and IY.
flush1: ld a,(ix+B_DIRTY)
        or a
        ret z
        ld (ix+B_DIRTY),0
        push iy
        ld a,(ix+B_DRV)
        call drvrec
        ld b,1
        bit 0,(ix+B_FAT)
        jr z,fl_1
        ld a,(iy+D_UNDEL)
        or a
        jr nz,fl_1
        ld b,(iy+D_NFAT)
fl_1:   ld l,(ix+B_SEC)
        ld h,(ix+B_SEC + 1)
fl_lp:  push bc
        push hl
        ld (io_sec),hl
        ld l,(ix+B_ADR)
        ld h,(ix+B_ADR + 1)
        ld (io_adr),hl
        ld a,1
        ld (io_wr),a
        ld a,(ix+B_FAT)
        and 2
        or 8
        ld (io_flg),a
        push ix
        call dskio
        pop ix
        pop hl
        ld e,(iy+D_SPF)
        ld d,0
        add hl,de
        pop bc
        jr z,fl_ign             ; ignored: the second copy of the FAT is left out, as on 2.20
        djnz fl_lp
fl_ign:
        pop iy
        ld (u_ptr),iy
        ret

; Writes all changed buffers, the one that has waited longest first, as 2.20: the FAT, a file's data, its directory. Keeps IX and IY.
flushall:
        push ix
fa_0:   call eachbuf
        ld c,0                  ; none yet
fa_1:   ld a,(ix+B_DIRTY)
        or a
        jr z,fa_3
        ld a,(bufclk)
        sub (ix+B_AGE)
        inc c
        dec c
        jr z,fa_2
        cp h
        jr c,fa_3
fa_2:   ld h,a
        ld c,1
        push ix
        pop de
fa_3:   call bufnext
        djnz fa_1
        dec c
        jr nz,fa_4
        push de
        pop ix
        call flush1
        jr fa_0
fa_4:   pop ix
        ret

; Forgets the buffers of drive IY that hold no change.
dropcln:
        push ix
        push bc
        ld c,0
        jr dd_0
; Forgets all of them.
dropdrv:
        push ix
        push bc
        ld c,0FFh
dd_0:   call eachbuf
dd_1:   ld a,(ix+B_DRV)
        cp (iy+D_NUM)
        jr nz,dd_2
        ld a,(ix+B_DIRTY)
        or a
        jr z,dd_3
        inc c
        dec c
        jr z,dd_2
dd_3:   ld (ix+B_DRV),0
        ld (ix+B_DIRTY),0
dd_2:   call bufnext
        djnz dd_1
        pop bc
        pop ix
        ret
