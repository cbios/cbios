; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
;
; bootprog.asm -- in bank 0: the boot sector's part from 1Eh on, for a disk that gets a volume id. It is called at C01Eh (System Specification
; 2.1): first with the carry clear, which is for programs that need no MSX-DOS; then with it set, when there is no MSXDOS2.SYS or the kernel is
; a DOS 1 one. The same program is in our DOS 1 disks (disk/kernel.asm, fmt_boot).

BOOTAT  equ 0C01Eh
F37D    equ 0F37Dh

; DE = the number of a part of BOOTPART bytes. Out: it is at HL.
bootpart:
        push hl
        ld hl,bootimg
        ld bc,BOOTPART
        ld a,e
        or a
bp_1:   jr z,bp_2
        add hl,bc
        dec a
        jr bp_1
bp_2:   pop de
        ldir
        ret

bootimg:
        jr bootimg + 12h        ; over the volume id
        db "VOL_ID"
        ds 10
        ret nc
        push ix
        ld de,BOOTAT + bt_fcb - bootimg
        ld c,0Fh
        call F37D
        inc a
        jr z,bt_no              ; no MSXDOS.SYS: to BASIC
        ld de,0100h
        ld c,1Ah
        call F37D
        ld hl,1
        ld (BOOTAT + bt_fcb - bootimg + 14),hl
        ld h,3Fh                ; up to 3F01h bytes
        ld de,BOOTAT + bt_fcb - bootimg
        ld c,27h
        call F37D
        pop ix
        jp 0100h
bt_no:  pop ix
        ret
bt_fcb: db 0,"MSXDOS  SYS"
        ds 25
        ds 5 * BOOTPART - ($ - bootimg)
