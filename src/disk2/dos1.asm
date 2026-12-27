; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
;
; dos1.asm -- the DOS 1 mode of a turbo R: this ROM steps aside, and the disk ROMs after it start without it, with Disk BASIC 1 or
; MSX-DOS 1. As kernels 2.30 and 2.31 it does so when the key 1 is held, or for a disk that is not made for MSX-DOS 2: its boot sector
; has no VOL_ID at 20h (evidence/dos2k_boot_probe.out). 2.20, the cartridge, never does. Part of bank 0.

CALSLT  equ 001Ch
RDSLT   equ 000Ch
DSKIO   equ 4010h               ; in a disk ROM: A = the drive, B sectors from DE on, C = the media byte, to HL; carry clear: read

; INIT asks. Z: a turbo R with the key 1 held. Changes AF.
dos1key:
        ld a,(MSXVER)
        cp 3
        jr c,dk_no
        xor a
        call SNSMAT             ; row 0: bit 1 is the key 1, 0 = held
        and 2
        ret
dk_no:  or 0FFh
        ret

; Before the kernel is put in place, on a turbo R. Carry: there is a disk for DOS 1 in the first drive. Changes all.
dos1disk:
        ld a,(DRVTBL)
        or a
        ret z
        ld iy,(DRVTBL)          ; the high byte: the slot
        ld ix,DSKIO
        ld hl,BOOTSEC
        ld de,0
        ld bc,01F9h
        ld a,22h                ; a disk ROM behind a DOS 2 kernel knows it by that (disk/kernel.asm, gate)
        ld (0F313h),a
        xor a
        call CALSLT
        ld hl,0F313h
        ld (hl),0
        ccf
        ret nc                  ; no disk
        ld a,(BOOTSEC)
        cp 0EBh
        jr z,dd_1
        cp 0E9h
        jr nz,dd_no
dd_1:   ld hl,BOOTSEC + 20h
        ld de,volid1
        ld b,VOLID1
dd_lp:  ld a,(de)
        cp (hl)
        scf
        ret nz
        inc hl
        inc de
        djnz dd_lp
dd_no:  or a
        ret
volid1: db "VOL_ID"
VOLID1  equ $ - volid1

; What INIT took is given back, and the disk ROMs with drives are started again, now without us: the first of them as the first one, the others
; after it, as in the ROM scan. Interrupts are off. Changes all.
dos1mode:
        di
        ld hl,OLDTIMI           ; the disk ROM's timer routine needs memory that goes now; it claims the hook again
        ld de,H_TIMI
        ld bc,5
        ldir
        pop iy                  ; the way back
        ld hl,(HIMEM)           ; the stack and BASIC's part above it, to where they were
        ld b,h
        ld c,l
        or a
        sbc hl,sp
        ld a,h
        cp 8
        jr nc,dm_low            ; it has not been moved (rom.asm, stackdown)
        ex de,hl
        ld hl,(HIMEM0)
        or a
        sbc hl,bc
        add hl,sp
        push hl
        pop ix                  ; the stack pointer then. What moves goes over our cells
        ld h,b
        ld l,c
        ld b,d
        ld c,e
        ld de,(HIMEM0)
        dec hl
        dec de
        exx                     ; the disk ROM's mark of a restart (disk/equates.inc, BASENT_REQ) is in the way: without
        ld hl,(0F33Dh)          ; it a disk that goes to BASIC starts for ever
        exx
        lddr
        exx
        ld (0F33Dh),hl
        exx
        ld sp,ix                ; HL and DE went down together, and (HIMEM0) is gone
        jr dm_1
dm_low: ld h,b
        ld l,c
        ld de,(HIMEM0)
dm_1:   or a                    ; HIMEM less what it was, below 0
        sbc hl,de
        ld b,h
        ld c,l
        call lower
        push iy
        ld hl,DRVTBL + 7        ; the disk ROMs with drives: the first one on top
        ld b,4
dm_2:   ld d,(hl)               ; the slot,
        dec hl
        ld e,(hl)               ; and its drives
        dec hl
        push de
        djnz dm_2
        inc hl
        ld b,20
        call clear
        xor a
        ld (DOSVER),a
        ld b,4
dm_3:   pop de                  ; an INIT may move the stack: only what is on it can be trusted
        ld a,e
        or a
        jr z,dm_4
        push bc
        ld a,d
        call dm_init
        di
        pop bc
dm_4:   djnz dm_3
        ret
; INIT of the ROM in slot A, with its slot in C as in the ROM scan.
dm_init:
        push af
        ld hl,4002h
        call RDSLT
        pop bc
        push bc
        push af
        ld a,b
        ld hl,4003h
        call RDSLT
        pop de                  ; D = the low byte of its INIT, A = the high one
        ld e,a
        ld a,d
        ld d,e
        ld e,a
        push de
        pop ix
        pop af
        ld c,a
        push af
        pop iy
        jp CALSLT
