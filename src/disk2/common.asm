; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
;
; common.asm -- the first bytes of banks 0, 2 and 3, the same in each: the cartridge header, the published entries and the entries of
; BASIC's hooks. So it does not matter which of them is in page 1 when somebody calls one. An error that BASIC raises leaves bank 2 there.
; Behind it each bank has, at the same address `tail`, its own number and its own table of jumps.

        org 4000h
        db "AB"
        dw e_init,hkent + 3 * H_STMT,0,0
        ds 4010h - $
        jp e_service            ; where a disk ROM has its driver: the kernel calls both in the same way
e_init: call to0
        jp t_init
        ds 401Fh - $
        ret                     ; MTOFF: this slot has no drives
        ds 4022h - $
        jp e_basic
        jp e_format             ; MSX-DOS 1's FORMAT
        ds 4029h - $
        jp e_motors
        ds 402Dh - $
        jp e_slot
        jp e_place
        ds 4038h - $
        dw vertext              ; COMMAND2.COM's VER takes the text from here, with RDSLT from the slot in $F348
vertext: db "MSX-DOS kernel version 2."
        IF KERNEL = 0231h
        db "31",0
        ELSE
        db "20",0
        ENDIF
; Bank 0 in page 1. Keeps all registers.
to0:    push af
        xor a
        ld (BANKSEL),a
        pop af
        ret
; What the kernel wants from bank 0; the bank that was there comes back. AF is as the service leaves it.
e_service:
        ex af,af'
        ld a,(tail)
        push af
        xor a
        ld (BANKSEL),a
        ex af,af'
        call t_service
        ex af,af'
        pop af
        ld (BANKSEL),a
        ex af,af'
        ret
;
e_basic:
        call to0
        jp t_basic
; CALL SYSTEM, from bank 2
e_boot: call to0
        jp t_boot
e_slot: ld a,(MASTER)
        ret
; $4030: MSXDOS.SYS 1 asks this when it starts and places itself below it. From then on $4022 finds a system that runs, not the machine's start.
e_place:
        push af
        push de
        ld hl,(ROMPAGE1 + 1)
        ld de,b_state - rompage1
        add hl,de
        xor a
        ld (hl),a
        inc hl
        ld (hl),a
        pop de
        pop af
        ld hl,(RESV_TOP)
        ret
        ds 4094h - $
        db 0                    ; openMSX takes this byte for the choice of the switch's address: 0 is $7FF0

; $4029: the motors of every disk ROM's drives off; programs call it. Out: A = 0, HL = the end of DRVTBL. Changes all.
e_motors:
        ld a,(tail)
        push af
        call to0
        call t_motors
        pop af
        ld (BANKSEL),a
        xor a
        ret

; One entry per hook: to the jump with the same number in bank 2. All registers but IX get there as they came, and the stack too.
hookin: ex (sp),ix              ; IX = behind the entry's CALL
        push af
        push de
        ld de,hktab - hkent - 3
        add ix,de
        ld a,2
        ld (BANKSEL),a
        pop de
        pop af
        inc sp
        inc sp
        jp (ix)
hkent:  rept HOOKN + 4
        call hookin
        endm
H_STMT  equ HOOKN               ; the entry of CALL statements
H_DBASIC equ HOOKN + 1          ; of Disk BASIC's start
H_BIN   equ HOOKN + 2           ; and of what follows the name in BSAVE and BLOAD
H_ABORT equ HOOKN + 3           ; and of a program that ends itself, or by a disk error, while BASIC runs
; H.RUNC, the first time
e_start:
        call to0
        jp t_start
; The boot sector's program, with bank 3 in page 1: there are the addresses MSX-DOS 1 calls. The carry goes with it, and A = 0: with 2 or
; 3 there a disk without a system says "Boot error" and does not go to BASIC (evidence/dos2k_boot_probe.out). Bank 0 afterwards.
bootsec:
        ld a,3
        ld (BANKSEL),a
        ld a,0                  ; keeps the carry
        ld de,0F368h
        ld hl,DISKVECT
        call BOOTSEC + 1Eh
        jp to0
; DE = a text that ends in $, for the screen; MSX-DOS 1 comes here from PRTEXT. Of a text at 4000h-7FFFh the RAM's bytes count. Out: DE = the $, A = $.
e_print:
        xor a
        ld (MBRFLAG),a          ; as sys in dos1sys.asm
        ld a,d
        and 0C0h
        cp 40h
        jr nz,dt_1
        push de
        ex de,hl
        ld a,(RAMAD0 + 1)
        call 000Ch              ; RDSLT
        ei
        pop de
        jr dt_2
dt_1:   ld a,(de)
dt_2:   cp '$'
        ret z
        inc de
        push de
        ld e,a
        ld c,2
        call SYSTEM
        pop de
        jr e_print
; The kernel's own routine for a program's end: A = 0C9h: back to the caller, 0F7h: to BASIC. Changes HL, DE.
absw:   ld hl,(ROMPAGE1 + 1)
        ld de,no_vec - rompage1
        add hl,de
        ld (hl),a
        ret
; BASIC starts. Changes AF, DE, HL.
absinit:
        ld a,0F7h
        call absw
        inc hl
        ld a,(MASTER)
        ld (hl),a
        inc hl
        ld (hl),(hkent + 3 * H_ABORT) mod 256
        inc hl
        ld (hl),(hkent + 3 * H_ABORT) / 256
        ret
; FORMAT in MSX-DOS 1.
e_format:
        ld a,3
        ld (BANKSEL),a
        jp t_format
tail:
t_bank  equ tail                ; the bank's number
hktab   equ tail + 1            ; in bank 2: HOOKN + 4 jumps
t_init  equ tail + 1            ; in bank 0: these jumps
t_start equ tail + 4
t_basic equ tail + 7
t_boot  equ tail + 10
t_service equ tail + 13
t_motors equ tail + 16
t_format equ tail + 1           ; in bank 3: this one
