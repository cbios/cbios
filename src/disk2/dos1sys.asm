; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
;
; dos1sys.asm -- bank 3 of the DOS 2 ROM: what MSX-DOS 1 calls when it runs on this kernel. Its MSXDOS.SYS puts the disk ROM in page 1 and calls a fixed
; address there for each function, with the function's registers but not its number (disk/docs/index-by-address.md). Each does what $F37D does with
; that number, as on kernel 2.20 (evidence/dos2k_entries_220.out). The boot sector's program is called with this bank in page 1 (common.asm, bootsec).

        include "equates.inc"
        include "resident.inc"
        include "common.asm"

RDSLT   equ 000Ch

        db 3                    ; the bank
        jp format               ; t_format

; The bytes between the entries are RETs: an address that is not known here then returns.

; Behind the CALL is the number of a function: its registers are the caller's, and it goes back there.
entry:  ex (sp),hl
        ld c,(hl)
        pop hl
; The call itself. $F306 becomes 0: the answer is in HL, and a MSXDOS.SYS that finds its flag still set gives the program HL = B, A. Keeps AF.
sys:    push af
        xor a
        ld (MBRFLAG),a
        pop af
        jp SYSTEM

; $50A9, at every return to COMMAND.COM: what is still in the sector buffers goes to the disk. Keeps HL. Out: A = 0.
flush:  push hl
        ld bc,0FF5Fh            ; all drives
        ld d,0                  ; the buffers stay valid
        call sys
        pop hl
        xor a
        ret

; $5183: a new line
newline:
        ld e,13
        call putc
        ld e,10
        call putc
        xor a
        ret
; E = a character for the screen. Keeps all but the flags.
putc:   push hl
        push de
        push bc
        push af
        ld c,2
        call sys
        pop bc
        ld a,b
        pop bc
        pop de
        pop hl
        ret
; A = a new key. Carry: CTRL + C.
key:    push bc
        ld hl,(PUTPNT)          ; what was typed before the question does not answer it
        ld (GETPNT),hl
        ld c,7
        call sys
        pop bc
        cp 3
        scf
        ret z
        or a
        ret

text:   ld a,(hl)
        or a
        ret z
        ld e,a
        call putc
        inc hl
        jr text

; --- the addresses ---
        ds 041EFh - $,0C9h
        call entry
        db 00Ch                 ; CPMVER

        ds 0436Ch - $,0C9h
        call entry
        db 013h                 ; FDEL
        ds 04392h - $,0C9h
        call entry
        db 017h                 ; FREN
        ds 04462h - $,0C9h
        call entry
        db 00Fh                 ; FOPEN
        ds 0456Fh - $,0C9h
        call entry
        db 010h                 ; FCLOSE
        ds 0461Dh - $,0C9h
        call entry
        db 016h                 ; FMAKE
        ds 046BAh - $,0C9h
        call entry
        db 02Fh                 ; RDABS
        ds 04720h - $,0C9h
        call entry
        db 030h                 ; WRABS
        ds 04775h - $,0C9h
        call entry
        db 014h                 ; RDSEQ
        ds 0477Dh - $,0C9h
        call entry
        db 015h                 ; WRSEQ
        ds 04788h - $,0C9h
        call entry
        db 021h                 ; RDRND
        ds 04793h - $,0C9h
        call entry
        db 022h                 ; WRRND
        ds 047B2h - $,0C9h
        call entry
        db 027h                 ; RDBLK
        ds 047BEh - $,0C9h
        call entry
        db 026h                 ; WRBLK
        ds 047D1h - $,0C9h
        call entry
        db 028h                 ; WRZER

; HL = the kernel's cell for A: after a break the reason, until the next call. Changes DE and the flags.
reason: ld hl,(ROMPAGE1 + 1)    ; it moves with the page-3 part
        ld de,r_a - rompage1
        add hl,de
        ret
; $543C, the console status. MSXDOS.SYS asks it between a break and $535D, and as on 2.20 that keeps the reason. Keeps BC and DE.
status: push de
        push bc
        call reason
        ld b,(hl)
        push hl
        push bc
        ld c,0Bh
        call sys
        pop bc
        ex (sp),hl
        ld (hl),b
        pop hl
        pop bc
        pop de
        or a
        ret

; $535D: MSXDOS.SYS's routine for the end of a program calls it. The words are MSX-DOS 2's; after another call the reason is no longer known
; (evidence/dos2k_break_220.out).
broken: call reason
        ld a,(hl)
        ld hl,br_c
        cp E_CTRLC
        jr z,br_1
        ld hl,br_stop
        cp E_STOP
        jr z,br_1
        ld hl,br_abort
        cp E_ABORT
        jr z,br_1
        ld hl,br_other
br_1:   call text
        xor a
        ret
br_c:   db 13,10,"*** Ctrl-C pressed",0
br_stop:
        db 13,10,"*** Ctrl-STOP pressed",0
br_abort:
        db 13,10,"*** Disk operation aborted",0
br_other:
        db 13,10,"*** User error 1",0

; $4025, FORMAT: HL = memory, BC = how much, which the driver may use. The questions are those of CALL FORMAT (basstmt.asm).
format: push hl
        push bc
        ld hl,fo_t1             ; "Drive name? (A,B,...) "
        call text
        ld a,(DRIVES)
        ld b,a
        ld e,'A'
        jr fo_2
fo_1:   ld d,e
        ld e,','
        call putc
        ld e,d
fo_2:   call putc
        inc e
        djnz fo_1
        ld hl,fo_t2
        call text
fo_d:   call key
        jp c,fo_a0
        and 0DFh
        ld c,a
        sub 'A'
        ld b,a
        ld a,(DRIVES)
        dec a
        cp b
        jr c,fo_d               ; another key: nothing happens
        ld e,c
        call putc
        inc b
        push bc                 ; [B = the drive]
        call newline
        ld c,67h
        call sys             ; B, HL = the choices
        jr nz,fo_e1
        ld a,h
        or l
        ld a,1
        jr z,fo_6
fo_4:   ld a,b
        push bc
        call RDSLT
        pop bc
        ei
        or a
        jr z,fo_5
        ld e,a
        call putc
        inc hl
        jr fo_4
fo_5:   ld hl,fo_t3
        call text
fo_k:   call key
        jr c,fo_a1
        cp '1'
        jr c,fo_k
        cp '9' + 1
        jr nc,fo_k
        ld e,a
        call putc
        sub '0'
fo_6:   pop bc
        ld c,a
        push bc                 ; [B = the drive, C = the choice]
        call newline
        ld hl,fo_t4
        call text
        call key
        jr c,fo_a1
        call newline
        pop bc
        ld a,c
        pop de                  ; DE = the length, HL = the memory
        pop hl
        push hl
        ld c,67h
        call sys
        pop de
        ld hl,fo_t5
        jr z,fo_p
        jr fo_e
fo_e1:  pop bc
        pop bc
        pop de
fo_e:   ld b,a                  ; the error's words go where the driver had its memory
        ld c,66h
        push de
        call sys
        pop hl
        jr fo_p
fo_a1:  pop bc
fo_a0:  pop bc
        pop bc
        call newline
        ld hl,fo_t6
fo_p:   call text
        xor a
        ret
fo_t1:  db "Drive name? (",0
fo_t2:  db ") ",0
fo_t3:  db "? ",0
fo_t4:  db "Strike a key when ready ",0
fo_t5:  db "Format complete",13,10,0
fo_t6:  db "Aborted",13,10,0

        ds 04FB8h - $,0C9h
        call entry
        db 011h                 ; SFIRST
        ds 05006h - $,0C9h
        call entry
        db 012h                 ; SNEXT
        ds 0501Eh - $,0C9h
        call entry
        db 023h                 ; FSIZE
        ds 0504Eh - $,0C9h
        call entry
        db 018h                 ; LOGIN
        ds 05058h - $,0C9h
        call entry
        db 01Ah                 ; SETDTA
        ds 0505Dh - $,0C9h
        call entry
        db 01Bh                 ; ALLOC
        ds 0509Fh - $,0C9h
        call entry
        db 00Dh                 ; DSKRST
        ds 050A9h - $,0C9h
        jp flush
        ds 050C4h - $,0C9h
        call entry
        db 019h                 ; CURDRV
        ds 050C8h - $,0C9h
        call entry
        db 024h                 ; SETRND
        ds 050D5h - $,0C9h
        call entry
        db 00Eh                 ; SELDSK
        ds 050E0h - $,0C9h
        call entry
        db 00Ah                 ; BUFIN
        ds 05183h - $,0C9h
        jp newline
        ds 0535Dh - $,0C9h
        jp broken
        ds 053A7h - $,0C9h
        call entry
        db 002h                 ; CONOUT
        ds 0543Ch - $,0C9h
        jp status               ; CONST
        ds 05445h - $,0C9h
        call entry
        db 001h                 ; CONIN
        ds 0544Eh - $,0C9h
        call entry
        db 008h                 ; INNOE
        ds 05454h - $,0C9h
        call entry
        db 006h                 ; DIRIO
        ds 05462h - $,0C9h
        call entry
        db 007h                 ; DIRIN
        ds 0546Eh - $,0C9h
        call entry
        db 003h                 ; AUXIN
        ds 05474h - $,0C9h
        call entry
        db 004h                 ; AUXOUT
        ds 0553Ch - $,0C9h
        call entry
        db 02Ah                 ; GDATE
        ds 05552h - $,0C9h
        call entry
        db 02Bh                 ; SDATE
        ds 055DBh - $,0C9h
        call entry
        db 02Ch                 ; GTIME
        ds 055E6h - $,0C9h
        call entry
        db 02Dh                 ; STIME
        ds 055FFh - $,0C9h
        call entry
        db 02Eh                 ; VERIFY
        ds 07FF0h - $,0C9h
