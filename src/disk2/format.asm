; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
;
; format.asm -- 67h: formatting by the disk driver, and the boot sector that makes a disk one of MSX-DOS 2. What it does with each code, and
; which errors it gives: evidence/dos2k_format_220.out. An error is returned, no disk error routine is called.

GETDPB  equ 4016h
CHOICE  equ 4019h
DSKFMT  equ 401Ch
E_IPARM equ 8Bh

f_format:                       ; A = 0: B, HL = the text of the choices; 1-7Fh: format; from 80h on: a new boot sector. HL, DE = a buffer
        ld (fm_ch),a
        ld a,b
        or a
        jr nz,fm_drv
        ld a,(curdrv)
fm_drv: call drvlog
        ret c
        ld a,(iy+D_SLOT)        ; the RAM disk has no driver
        ld b,a
        or a
        ld a,(fm_ch)
        jr z,fm_ram
        or a
        jr nz,fm_act
        ld ix,CHOICE
        call driver
        ld hl,(v_hl)
        ld b,(iy+D_SLOT)
        xor a
        ret
fm_act: call flushall
        ld a,(fm_ch)
        rlca
        jr c,fm_boot
        ld hl,(r_hl)
        ld de,(r_de)
        call piece
        call fmtdrv
        jr nc,fm_new
        ld b,E_IPARM
        cp 12
        jr z,fm_err
        ld b,E_NORAM
        cp 14
        jr z,fm_err
        call io_map
        ld b,a
fm_err: ld a,b
        ret
fm_ram: or a
        ld a,E_IFORM
        ret z
        ld a,E_IPARM
        ret p
        IF KERNEL = 0231h
        call fm_rd0             ; the RAM disk can get a new volume id
        call fm_id
        call mt_new
        xor a
        ELSE
        ld a,E_NCOMP
        ENDIF
        ret
; The boot sector in bootbuf to the disk, with a new volume id when bit 0 of the code is set
fm_id:  ld a,(fm_ch)
        rrca
        call c,newid
fm_wr0: ld hl,0
        ld a,1
        jr fm_io
fm_new: ld a,0FFh               ; the format's own boot sector gets a volume id
        ld (fm_ch),a
fm_boot:
        call fm_seen
        call drvlay
        ret c
        call fm_id
        ret c
        call fm_seen
        xor a
        ret

; bootbuf = the boot sector of the disk in drive IY, with the layout that the driver knows for the disk's media byte. Carry, and A = the error.
drvlay: ld hl,1                 ; the media byte is the FAT's first
        call fm_rd
        ret c
        ld a,(bootbuf)
        cp 0F8h
        ld b,a
        ld a,E_NDOS
        ret c
        ld (iy+D_MEDIA),b
        ld c,b
        call dpbadr
        ex de,hl
        push hl
        ld a,(iy+D_UNIT)
        ld ix,GETDPB
        call driver
        pop ix
        ld a,E_NCOMP
        ret c
        ld a,(ix+3)             ; no sectors of 512 bytes: the driver does not know this format
        cp 2
        ld a,E_NCOMP
        ret nz
        push ix
        call fm_rd0
        pop ix
        ret c
        push ix
        pop de
        ld b,(iy+D_MEDIA)
        ld a,4                  ; the ROM makes the layout of it (ramlay.asm, drvbpb)
        call romcall
        ld hl,BOUNCE + 16
        ld de,bootbuf + 0Bh
        ld bc,DB_LEN
        ldir
        or a
        ret

; What is known of the disk in drive IY goes: the next call looks at it as at one that was never seen.
fm_seen:
        ld (iy+D_OK),0
        ld (iy+D_CALL),0
        jp dropdrv

; Sector HL from (fm_rd) or to the disk of drive IY, at bootbuf. Carry, and A = the error.
fm_rd0: ld hl,0
fm_rd:  xor a
fm_io:  ld (io_wr),a
        ld (io_sec),hl
        ld hl,bootbuf
        ld (io_adr),hl
        call dskio1
        ret nc
        call io_map
        scf
        ret

; bootbuf gets a new volume id, and when it has none yet our boot program. Its name, the jump in front and what follows the layout stay.
newid:  call volid
        ld a,(hl)
        inc a
        jr nz,ni_id
        ld hl,bootbuf + 1Eh
        ld de,0
ni_1:   push de
        push hl
        ld a,1
        call romcall
        pop de
        ld hl,BOUNCE + 16
        ld bc,BOOTPART
        ldir
        ex de,hl
        pop de
        inc e
        ld a,e
        cp 5
        jr nz,ni_1
ni_id:  ld de,bootbuf + UNDELB
        xor a
        ld (de),a
        inc de
        ld hl,(JIFFY)
        ld b,4
ni_2:   ld a,r                  ; no byte has bit 7 set, that would be "no volume id"
        add a,l
        ld l,a
        ld a,h
        adc a,b
        ld h,a
        push hl
        add hl,hl
        add hl,hl
        ld a,h
        pop hl
        add hl,hl
        xor l
        and 7Fh
        ld (de),a
        inc de
        djnz ni_2
        ld b,5
        xor a
ni_3:   ld (de),a
        inc de
        djnz ni_3
        ret

; The largest part of the DE bytes from HL on that is in one page. Out: HL = its place, seen in page 2; BC = its size; A = its page.
piece:  ld bc,0
        ld (fm_siz),bc
pc_1:   push hl                 ; BC = what is left of the page
        ld a,h
        and 3Fh
        ld h,a
        ex de,hl
        push hl
        ld hl,4000h
        or a
        sbc hl,de
        ld b,h
        ld c,l
        pop hl
        ex de,hl                ; DE = the bytes left
        ld h,d
        ld l,e
        or a
        sbc hl,bc
        jr nc,pc_2
        ld b,d
        ld c,e
pc_2:   ld hl,(fm_siz)
        dec hl
        or a
        sbc hl,bc               ; the later one of two that are as large, as 2.20
        pop hl
        jr nc,pc_4
pc_3:   ld (fm_siz),bc
        ld (fm_adr),hl
        jr pc_5
pc_4:   ld a,(fm_siz)           ; 0 - 1: nothing yet
        push hl
        ld hl,fm_siz + 1
        or (hl)
        pop hl
        jr z,pc_3
pc_5:   add hl,bc
        ex de,hl
        or a
        sbc hl,bc
        ex de,hl
        ld a,d
        or e
        jr nz,pc_1
        ld bc,(fm_siz)
        ld hl,(fm_adr)
; HL = an address: out: A = its page, and HL = where it is with that page's memory in page 2.
page2hl:
        ld a,h
        rlca
        rlca
        and 3
        res 6,h
        set 7,h
        ret

; The driver of drive IY formats with choice fm_ch, with BC bytes at HL of the segment that the caller has in page A. The segment is in page 2
; meanwhile, as on 2.20; then the driver may use page 1 for itself. Carry, and A = the driver's error.
fmtdrv: ld (BOUNCE + 6),hl
        ld (BOUNCE + 2),bc
        ld b,a
        ld a,(fm_ch)
        ld h,a
        ld l,0
        ld (BOUNCE),hl
        ld d,(iy+D_UNIT)
        ld e,0
        ld (BOUNCE + 4),de
        ld hl,DSKFMT
; The entry HL of drive IY's driver, with the registers in BOUNCE, and in page 2 what the caller has in page B. Out: AF as the driver gives it, and
; BOUNCE + 3 = its B. Keeps IY.
drvpage:
        ld (BOUNCE + 10),hl
        ld a,(iy+D_SLOT)
        ld (BOUNCE + 8),a
        push bc
        call page1
        ld (BOUNCE + 9),a
        pop bc
        ld hl,(sv_psl)          ; and sv_ssl
        push hl
        ld a,(seg2)
        push af
        ld a,b
        cp 2
        jr z,ff_go
        ld e,a
        ld d,0
        ld hl,seg0
        add hl,de
        ld a,(hl)
        ld (seg2),a
        call slot2
ff_go:  call dio
        pop bc
        ld c,a
        ld a,b
        ld (seg2),a
        ld a,c
        pop hl
        ld (sv_psl),hl
        ld iy,(u_ptr)
        ret
