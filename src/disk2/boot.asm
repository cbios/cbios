; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
;
; boot.asm -- from the kernel to MSX-DOS 2: the boot sector is called, MSXDOS2.SYS is read and started (System Specification 2.1 and 2.2; what
; it finds there: evidence/dos2k_boot_probe.out, and zerobas-dos's docs/interface/dos2.md). Part of bank 0; page 1 is this ROM all the time.

TOTEXT  equ 00D2h

; CALL SYSTEM: the command is at (SECBUF), a length and its characters. When there is nothing to start, Disk BASIC starts again.
sysboot:
        di
        ld sp,BOOTSEC + 300h    ; clear of the boot sector
        ld hl,0FFFFh
        call setstate
        call saveslots
        ld a,0C9h               ; no BASIC now
        call absw
        ei
        call endproc
        ld a,(DRIVES)
        or a
        jp z,bo_basic
        ld ix,TOTEXT            ; a text screen stays as it is
        call ts_ix
        jr bo_go
; The main ROM's own start-up screen, on an MSX2 the one the clock chip keeps: the routine whose address stands at 7D2Fh there, as the MSX-DOS 1 disk ROM
; does (disk/kernel-errtext.asm). The main ROM has to be in page 0 for it. What a boot sector then does to the screen stays: MSXDOS2.SYS finds it so.
; Evidence: evidence/dos2k_screen.out.
txtscr: ld hl,7D30h
        call ts_rd
        ld ixh,a
        dec hl
        call ts_rd
        ld ixl,a
ts_ix:  ld iy,(EXPTBL - 1)
        call 001Ch
        ei
        ret
ts_rd:  ld a,(EXPTBL)
        jp 000Ch
seldrv: ld c,0Eh
        jp SYSTEM
; b_state := HL; HL = b_himem then. Changes BC, DE.
setstate:
        ex de,hl
        ld hl,b_state
        call down
        ld (hl),e
        inc hl
        ld (hl),d
        inc hl
        ret
; Changes A, BC, HL.
saveslots:
        ld hl,b_slots
        call down
        in a,(PSL)
        ld (hl),a
        inc hl
        ld a,(SSL)
        cpl
        ld (hl),a
        ret
; What a program or a system has left open is closed, and its memory is free.
endproc:
        ld bc,0061h
        jp SYSTEM

; At the machine's start. Returns when there is nothing to start.
boot:   call txtscr
        ld a,(DRIVES)
        or a
        ret z
        ld hl,0
        add hl,sp
        call setstate
        ld de,(HIMEM)
        ld (hl),e
        inc hl
        ld (hl),d
        call saveslots
        xor a
        ld (WARMF),a
        ei
bo_go:
        ld a,0C9h
        call absw
        ld de,BOOTSEC
        ld c,1Ah
        call SYSTEM
; The first drive of every disk ROM is tried, in their order, whatever the drive was. The first disk with a program in its boot sector is it, and
; its drive the current one; otherwise A: is.
        ld hl,DRVTBL
        ld e,0
bo_drv: push hl
        push de
        ld l,e
        ld h,1                  ; one sector
        ld de,0
        ld c,2Fh
        call SYSTEM
        pop de
        or a
        jr nz,bo_next
        ld a,(BOOTSEC)          ; a jump: a boot sector with a program
        cp 0EBh
        jr z,bo_1
        cp 0E9h
        jr z,bo_1
bo_next:
        pop hl
        ld a,(hl)
        add a,e
        ld e,a                  ; the next ROM's first drive
        inc hl
        inc hl
        ld a,(DRIVES)           ; the fifth ROM's place in DRVTBL is never looked at: four have all the drives there are
        dec a
        cp e
        jr nc,bo_drv
        ld e,0
        call seldrv
        jr bo_basic
bo_1:   call seldrv
        ld hl,(RESV_TOP)          ; MSX-DOS has the memory up to the kernel's
        ld (HIMEM),hl
        ld (RESV_TOP + 2),hl      ; ASCII's MSXDOS2.SYS looks here; 0 until a disk is started, as on 2.20
        ld sp,BOOTSEC + 200h    ; C1FCh at its first instruction, as on 2.20: two calls
        or a
        call bootsec
        call page0
        ld a,(WARMF)
        or a
        jr z,bo_2nd
        ld hl,(SECBUF)          ; CALL SYSTEM's command goes where a program finds its own
        ld de,0080h
        ld bc,128
        ldir
bo_2nd:
        ld de,sysname
        ld a,1                  ; for reading
        ld c,43h
        call SYSTEM
        jr nz,bo_old
        push bc
        ld de,0100h
        ld hl,3F00h             ; page 1 is not RAM here
        ld c,48h
        call SYSTEM
        pop bc
        push af
        ld c,45h
        call SYSTEM
        pop af
        jr nz,bo_old
        call stddta
        ld hl,0
        call setstate
        ld c,19h                ; the current drive
        call SYSTEM
        inc a
        ld (BOOTDRV),a
        ld sp,0C1F8h
        ei
        jp 0100h

bo_old: ld sp,BOOTSEC + 202h    ; no MSXDOS2.SYS: the boot sector may start its own system
        ld a,0FFh
        ld (DOSRAN),a
        scf
        call bootsec
; Also the entry $4022: from MSX-DOS, with the command's text at $0080; from such a boot sector when it finds none; from a BASIC program, and then
; Disk BASIC starts again.
bo_basic:
        di
        ld hl,(ROMPAGE1 + 1)    ; no CALL yet: the stack can be anywhere
        ld de,b_state - rompage1
        add hl,de
        ld e,(hl)
        ld (hl),0FFh            ; BASIC from here on
        inc hl
        ld d,(hl)
        ld (hl),0FFh
        inc hl
        ex de,hl                ; DE = b_himem
        ld a,h
        or l
        jr z,bo_dos
        ld a,h
        and l
        inc a
        jr z,bo_none
        ld sp,hl                ; the machine's start: back to it
        push de
        call oldslots
        pop hl
        ld e,(hl)
        inc hl
        ld d,(hl)
        ld (HIMEM),de
        ei
        jr stddta
bo_dos: ld sp,BOOTSEC + 200h
        call secplace
        ex de,hl
        ld hl,0080h
        ld bc,128
        ldir
        jr bo_4
bo_none:
        ld sp,BOOTSEC + 200h
        call secplace
        ld (hl),0
bo_4:   call oldslots
        ld a,3
        call JUMPTAB + 8 * 3    ; PUT_P0, and pages 1 and 2
        ld a,2
        call JUMPTAB + 10 * 3
        ld a,1
        call JUMPTAB + 12 * 3
        ld hl,errvec            ; the system's own routines go
        call down
        ld (DISKVECT),hl
        ld hl,brkvec
        call down
        ld (BREAKVECT),hl
        ei
        call endproc
        call stddta
        call basicvar
        xor a
        jp hkent + 3 * H_DBASIC

; The 512 bytes below what is reserved in page 3, by the kernel or by a program that starts BASIC again. HL = their address too.
secplace:
        ld hl,(RESV_TOP)
        dec h
        dec h
        ld (SECBUF),hl
        ret

oldslots:
        ld hl,b_slots
        call down
        ld d,(hl)
        inc hl
        ld e,(hl)
        push de
        call page3slot
        pop de
        rlca
        jr nc,os_1
        ld a,d                  ; page 0 in the RAM's own slot: its subslot too
        rrca
        rrca
        xor d
        and 0C0h
        ld a,e
        jr z,os_2
        ld a,(SSL)              ; else page 0's subslot stays the RAM's, as on 2.20 (evidence/subslot_ref.out)
        cpl
        xor e
        and 3
        xor e
os_2:   ld (SSL),a
os_1:   ld a,d
        out (PSL),a
        ret

stddta: ld de,(SSECBUF)
        ld c,1Ah
        jp SYSTEM

; Our RAM in page 0, with the slot routines' and the interrupt's jumps, and zeros. Interrupts are on afterwards.
page0:  di
        call page3slot          ; C; in A only when it is expanded
        bit 7,c
        jr z,p0_1
        ld a,c
        rrca
        rrca
        and 3
        ld b,a
        ld a,(SSL)
        cpl
        and 0FCh
        or b
        ld (SSL),a
p0_1:   ld a,c
        and 3
        ld b,a
        in a,(PSL)
        and 0FCh
        or b
        out (PSL),a
        ld hl,0
        ld b,l
        call clear
        ld hl,sswt
        ld de,SSW
        ld bc,sswe - sswt
        ldir
        ld hl,p0tab
p0_2:   ld e,(hl)
        inc hl
        ld a,e
        or a
        jr z,p0_3
        ld d,0
        ld c,(hl)
        inc hl
        ld b,(hl)
        inc hl
        push hl
        ld h,b
        ld l,c
        call down
        ld a,0C3h
        ld (de),a
        inc de
        ld a,l
        ld (de),a
        inc de
        ld a,h
        ld (de),a
        pop hl
        jr p0_2
p0_3:   ei
        ret
p0tab:  db 0Ch
        dw rdslt
        db 14h
        dw wrslt
        db 1Ch
        dw cslt
        db 24h
        dw enslt
        db 30h
        dw callf
        db 38h
        dw userint
        db 0

; To $0040, for slots.asm: B = the primary register to use for a moment, H = the present one; in that slot's secondary register the bits C stay and
; D is added. Out: L = the register before, NZ. Changes AF.
sswt:   ld a,b
        out (PSL),a
        ld a,(SSL)
        cpl
        ld l,a
        and c
        or d
        ld (SSL),a
        ld a,h
        out (PSL),a
        or 0FFh
        ret
sswe:

sysname:
        db '\MSXDOS2.SYS',0
