; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
;
; rom.asm -- bank 0 of the DOS 2 ROM: the cartridge header, and the start, which puts the kernel in place.
;
; The ROM is 64 KB, in banks of 16 KB that all appear in page 1, switched by a write to $7FF0, as openMSX models ASCII's cartridge.
; Without a memory mapper of 128 KB or more it changes nothing: the kernel does not start (Program Interface Specification 2.20, 5.1).
; The largest mapper becomes the primary one, and pages 2 and 3 move to it when they are elsewhere (pickmap, tomapper).

        include "equates.inc"
        include "resident.inc"
        include "slots.inc"

        include "common.asm"
        db 0                    ; the bank
        jp init
        jp start
        jp bo_basic
        jp sysboot
        jp service
        jp motors

; INIT, from the ROM scan. The first disk ROM is the master, and counts in DEVICE that it is there; the disk ROMs after it see that, and
; only add their drives to DRVTBL (evidence/dos2k_slave_which.out). As kernel 2.20: it takes the memory from $F1C9, and claims H.RUNC. The
; kernel is put in place from there, when every ROM has had its turn: a turbo R has by then copied its ROMs to the RAM's highest segments.
; Behind another disk ROM it does not count itself and takes no memory yet, but H.RUNC all the same: the kernel is the master then too, and the
; other ROM a driver among the rest (evidence/dos2k_slave_late_220.out).
init:   ld a,(DEVICE)
        or a
        ret m                   ; that ROM wants no others
        call dos1key
        ret z
        ld a,6
        call SNSMAT
        rra                     ; SHIFT held: no disk ROM takes part
        jr c,in_go
        ld a,0FFh
        ld (DEVICE),a
        call BEEP               ; the key has been seen
        jp extinit
in_go:  di
        call staletimi
        ld hl,NOTOP             ; what other ROMs have taken before us must leave room in page 3
        ld de,(HIMEM)
        or a
        sbc hl,de
        ret c
        ld a,h
        cp 4
        ret nc
        call ramslot
        call ram_off
        ld a,d
        cp 8
        jr nc,in_map
        call pickmap            ; only now the other slots: the test for RAM can upset a cartridge
        ld a,d
        cp 8
        ret c
in_map: ld a,(DEVICE)
        or a
        jr nz,in_late
        ld hl,(HIMEM)
        ld (HIMEM0),hl
        ld bc,NOTOP - INITTOP
        call stackdown          ; the disk ROMs after us move the stack too, and count on it being just below STKTOP
        call lower
        ld hl,(STKTOP)          ; after a restart the stack can be elsewhere; the disk ROMs move what is between it and STKTOP
        or a
        sbc hl,sp
        ld a,h
        cp 8
        jr c,in_stk
        ld hl,40h               ; as much as the ROM scan can have on it
        add hl,sp
        ld (STKTOP),hl          ; BASIC sets it again after the scan
in_stk: ld hl,DEVICE
        inc (hl)
        ld hl,DRVTBL
        ld b,20
        call clear
        xor a
        jr in_cells
in_late:                        ; another disk ROM came first. A kernel of our number or a newer one stays the master (evidence/kernelyield_probe.out)
        ld a,(DOSVER)
        cp KERNEL / 16
        ret nc
        ld a,(MSXVER)           ; on a turbo R it starts as if we were not there when DOS 1 is wanted: nothing of it has been touched yet
        cp 3
        jr c,in_2nd
        call bascart
        ret nz
        call dos1disk
        ret c
        di
in_2nd: or 0FFh
in_cells:
        push af                 ; Z: we are the first one
        ld hl,RAMAD0
        ld b,MASTER + 1 - RAMAD0
        call clear
        ld hl,STARTCLR          ; a Nextor behind us counts on zeros: no version of Nextor's yet in NEXTORVER and the four cells
        ld b,NEXTORVER + 5 - STARTCLR ; after it, no start drive in BOOTDRV, and the first cell of the range
        call clear
        ld l,low DOSVER         ; from here on already: a ROM after us can see it
        ld (hl),KERNEL / 16
        ld a,6                  ; CTRL held: no second drive on a single mechanism
        call SNSMAT
        and 2
        ld (TWODRV),a
        call extinit
        ld hl,DISKHOOKS         ; the disk system's hooks do nothing until someone takes them; disk drivers call some, from their INIT on
        ld de,DISKHOOKS + 1
        ld bc,DISKHOOKN - 1
        ld (hl),0C9h
        ldir
        ld hl,rdslotreg         ; the disk ROMs after us call it
        ld de,RDPSL
        ld bc,3
        ldir
        ld hl,H_RUNC
        pop af
        jr z,in_runc
        ld (hl),0C9h            ; the other disk ROM's start is not to run
in_runc:
        ld de,OLDRUNC
        ld bc,5
        ldir
        ld hl,H_TIMI
        ld c,5
        ldir
        call romslot
        ld hl,H_RUNC
        ld (hl),0F7h            ; RST $30, the slot, the address, RET
        inc hl
        ld (hl),a
        inc hl
        ld de,e_start
        ld (hl),e
        inc hl
        ld (hl),d
        inc hl
        ld (hl),0C9h
        ret

rdslotreg:
        in a,(PSL)
        ret

; A boot sector can go back to BASIC with a restart that keeps H.TIMI. When the hook calls a ROM that comes after us in the ROM scan, the claim is from
; before: that ROM would now save its own claim as the one before it, and call itself for ever. Changes AF, BC, DE, HL.
staletimi:
        ld a,(H_TIMI)
        cp 0F7h
        ret nz
        call romslot
        call scanplace
        ld c,a
        ld a,(H_TIMI + 1)
        call scanplace
        cp c
        ret c
        ret z
        ld a,0C9h
        ld (H_TIMI),a
        ret
; Slot A's place in the ROM scan. Changes B, L.
scanplace:
        ld b,a
        and 3
        add a,a
        add a,a
        ld l,a
        ld a,b
        rrca
        rrca
        and 3
        or l
        ret

; EXTBIO is valid from here on, with nobody behind it yet, and nobody behind the two after it, which a disk driver calls around a time without
; interrupts: DISINT and ENAINT (System Specification, 3.1). Changes AF, BC, DE, HL.
extinit:
        ld hl,HOKVLD
        bit 0,(hl)
        ret nz
        set 0,(hl)
        ld hl,EXTBIO
        ld de,EXTBIO + 1
        ld bc,3 * 5 - 1
        ld (hl),0C9h
        ldir
        ret

clear:  ld (hl),0
        inc hl
        djnz clear
        ret

; HIMEM goes down by BC, and with it what BASIC has laid out below it: the file buffers, all closed, their table, the string space and the
; stack's place. Interrupts are off. Changes all but IX and IY.
lower:  push iy
        ld hl,0
        or a
        sbc hl,bc
        push hl
        pop iy                  ; IY = -BC, for lo_get
        ld de,(FILTAB)          ; the table is written anew at its new place: stackdown has copied over the old one. A block takes 265 bytes,
        add hl,de               ; and NULBUF is 9 into the first
        push hl
        ld hl,(NULBUF)
        push iy
        pop de
        add hl,de
        ld de,-9
        add hl,de
        ex de,hl
        pop hl                  ; HL = the table, DE = the first block
        ld a,(MAXFIL)
        and 15
        inc a
        ld b,a
lo_lp:  ld (hl),e
        inc hl
        ld (hl),d
        inc hl
        xor a
        ld (de),a               ; closed
        push hl
        ld hl,265
        add hl,de
        ex de,hl
        pop hl
        djnz lo_lp
        ld hl,HIMEM
        call lo_one
        ld hl,MEMSIZ
        call lo_one
        ld hl,STKTOP
        call lo_one
        ld hl,SAVSTK
        call lo_one
        ld hl,NULBUF
        call lo_one
        ld hl,FILTAB
        call lo_one
        pop iy
        ret
lo_one: push hl                 ; IY is added to the word at HL
        call lo_get
        ex de,hl
        pop hl
        ld (hl),e
        inc hl
        ld (hl),d
        ret
; HL = the word at HL, plus IY; DE = HL + 2. Changes AF, BC.
lo_get: ld c,(hl)
        inc hl
        ld b,(hl)
        inc hl
        ex de,hl
        ld h,b
        ld l,c
        push iy
        pop bc
        add hl,bc
        ret

; The stack goes down by BC, when it lies in the 2 KB below HIMEM; the stack pointer with it. Interrupts are off. Changes all but BC.
stackdown:
        pop ix                  ; the way back
        ld hl,(HIMEM)
        or a
        sbc hl,sp
        jr c,sd_x
        ld a,h
        cp 8
        jr nc,sd_x
        ex de,hl                ; DE = how much
        ld hl,0
        add hl,sp
        push de
        push hl
        or a
        sbc hl,bc
        push hl
        pop iy                  ; the stack pointer then
        ex de,hl
        pop hl
        pop bc
        ldir
        ld sp,iy
        or a                    ; the two went up together: they still differ by what BC was
        sbc hl,de
        ld b,h
        ld c,l
sd_x:   jp (ix)

; Page 2 as ramslot found it, from C and IX. Changes AF.
ram_off:
        ld a,1
        out (MAP_P2),a
        push hl
        push ix
        pop hl
        ld a,l
        bit 7,c
        jr z,ro_1
        ld (SSL),a
ro_1:   ld a,h
        out (PSL),a
        pop hl
        ret

; Selects the slot of page 3 in page 2 and counts the segments there. Out: C = the slot, D = the segments (0: no mapper), IX = for ram_off.
ramslot:
        call page3slot
        in a,(PSL)
        ld h,a
        ld a,(SSL)
        cpl
        ld l,a
        push hl
        pop ix
        call ram2
        jp countsegs

; MTOFF in the slot of every disk ROM with drives. Out: HL = the end of DRVTBL. Changes all.
motors: ld hl,DRVTBL
        ld b,4
mo_1:   ld a,(hl)
        inc hl
        or a
        jr z,mo_2
        push bc
        push hl
        ld h,(hl)               ; the slot
        push hl
        pop iy
        ld ix,401Fh
        call 001Ch              ; CALSLT
        pop hl
        pop bc
mo_2:   inc hl
        djnz mo_1
        ret

; The first H.RUNC: the kernel's start. The hook is given back first, for the DOS 1 mode and a cartridge that BASIC starts.
start:  push af
        push bc
        push de
        push hl
        push ix
        push iy
        di
        ld hl,OLDRUNC
        ld de,H_RUNC
        ld bc,5
        ldir
        ld hl,DRVTBL
        ld bc,4 * 256
st_cnt: ld a,(hl)
        inc hl
        inc hl
        or a
        jr z,st_none
        inc c                   ; the disk ROMs with drives
st_none:
        djnz st_cnt
        ld a,(DEVICE)
        cp c
        ld bc,0
        push af                 ; [Z: the first of them was before us]
        jr z,st_dev             ; the first of them was before us
        ld hl,DRVINT + 3        ; the disk ROMs counted us as the first one; we have no drives, so the first of them is number 0 in DRVTBL,
        ld de,DRVINT            ; and it is by that number that they look here (evidence/dos2k_slave_two_220.out)
        ld c,12                 ; the fourth one's entry is behind the table until now
        ldir
st_dev: xor a
        ld (DEVICE),a
        ld (TWODRV),a
        pop bc
        ld a,(MSXVER)
        cp 3
        jr c,st_dos2
        bit 6,c                 ; its Z: INIT has looked already
        jr nz,st_r800
        call bascart            ; a turbo R has a DOS 1 mode, for what starts from a cartridge too
        jp nz,st_dos1
        call dos1disk
        jp c,st_dos1
st_r800:
        ld a,81h                ; the R800 without its DRAM mode, which hides the last four segments: they are counted
        call CHGCPU
        di
st_dos2:
        call pickmap
        ld a,c
        push af
        ld a,e                  ; BC = what the other mappers' entries in the variable table take
        dec a
        add a,a
        add a,a
        add a,a
        ld c,a
        ld b,0
        ld hl,INITTOP           ; how much lower our places are, for what other ROMs have taken
        ld de,(HIMEM)
        or a
        sbc hl,de
        ex de,hl
        ld hl,DTA
        or a
        sbc hl,de
        ld (SSECBUF),hl
        ld de,SLOTS - DTA
        add hl,de
        or a
        sbc hl,bc
        ld (RESV_TOP),hl
        ld de,rompage1 - SLOTS
        add hl,de
        ld (ROMPAGE1 + 1),hl    ; from here on `down` works
        ld hl,0
        ld (RESV_TOP + 2),hl
        ld hl,INITTOP - DOS2TOP
        add hl,bc
        ld b,h
        ld c,l
        call stackdown
        call lower
        pop af
        call tomapper
        call ramslot
        ld a,(MSXVER)
        cp 3
        ld a,82h                ; now with it: DOS 2 is for the R800 in that mode, as 2.30 and 2.31 have it
        call nc,CHGCPU
        di
        push bc
        push ix
        call install
        pop ix
        pop bc
        call ram_off
        call basicram
        ld a,(TXTTAB + 1)
        or a
        jr z,st_dos             ; a machine without BASIC
        call hooks
        ld a,0C9h
        ld (H_RUNC),a           ; who had it before is not called, and the hook is free
        call bascart            ; BASIC sees to it by itself
        jr z,st_dos
        call absinit
        jr st_end
st_dos: ld a,7                  ; the bell
        rst 18h                 ; OUTDO, as 2.20
        call boot
        ld a,0F3h
        ld (WARMF),a
        ld a,(TXTTAB + 1)
        or a
        jr z,st_end
        ld a,1
st_bas: ei
        jp hkent + 3 * H_DBASIC
st_dos1:
        call dos1mode
st_end: pop iy
        pop ix
        pop hl
        pop de
        pop bc
        pop af
        jp H_RUNC

; NZ: a cartridge is what the machine starts: it has taken H.STKE, or it has a BASIC program. Changes AF, B, DE, HL.
; Evidence: evidence/stkeboot_probe.out.
bascart:
        ld a,(H_STKE)
        cp 0C9h
        ret nz
        ld b,16
        ld de,4
        ld hl,SLTATR + 2
bc_1:   bit 7,(hl)
        ret nz
        add hl,de
        djnz bc_1
        ret

; Disk BASIC's part of page 3, between HIMEM and the kernel's: see equates.inc. Changes AF, BC, DE, HL.
basicram:
        call secplace
        call basicvar
        ld hl,200h
        ld (SECSIZE),hl
        ld hl,(SSECBUF)
        inc h
        inc h
        ld (DTAEND),hl
        xor a
        ld (MBRFLAG),a
        ld (BOOTDRV),a
        ld (LOGDRV),a
        ret
; The 13 bytes below (SECBUF). MSX-DOS uses them, so also when BASIC starts from there. Changes AF, BC, DE, HL.
basicvar:
        ld hl,(SECBUF)
        ld de,-13
        add hl,de
        ld b,13
        push hl
        call clear
        pop hl
        ld de,CV_H1 - CV_STUB
        add hl,de
        dec b                   ; FFh
        ld (hl),b
        inc hl
        ld (hl),b
        inc hl
        ld (hl),b
        ld de,CV_X - CV_RL
        add hl,de
        ld (hl),' '             ; FILNAM gets blanks for a path, as with the original kernels
        ret

; Disk BASIC's hooks: RST $30, this ROM's slot, the entry, RET. Changes AF, BC, DE, HL.
hooks:  ld hl,hooktab
        ld de,hkent
        ld b,HOOKN
hs_lp:  push bc
        ld c,(hl)
        inc hl
        ld b,(hl)
        inc hl
        push hl
        ld h,b
        ld l,c
        ld (hl),0F7h
        inc hl
        ld a,(MASTER)
        ld (hl),a
        inc hl
        ld (hl),e
        inc hl
        ld (hl),d
        inc hl
        ld (hl),0C9h
        inc de
        inc de
        inc de
        pop hl
        pop bc
        djnz hs_lp
        ret
hooktab:
        include "hooks.inc"

; Out: C = the slot of page 3; A too when it is expanded, else A = 0. Changes B, HL.
page3slot:
        in a,(PSL)
        rlca
        rlca
        and 3
        ld c,a
        ld b,0
        ld hl,EXPTBL
        add hl,bc
        ld a,(hl)
        and 80h
        ret z
        or c
        ld c,a
        ld a,(SSL)
        cpl
        and 0C0h
        rrca
        rrca
        rrca
        rrca
        or c
        ld c,a
        ret

; Out: A = the slot of page 2. Changes BC, HL.
page2slot:
        in a,(PSL)
        rrca
        rrca
        rrca
        rrca
        and 3
        ld c,a
        ld b,0
        ld hl,EXPTBL
        add hl,bc
        ld a,(hl)
        and 80h
        or c
        ret p
        ld hl,SLTTBL
        add hl,bc
        ld c,a
        ld a,(hl)
        and 30h
        rrca
        rrca
        or c
        ret

; The primary mapper to be, as kernel 2.20 takes it (evidence/dos2k_primary_220.out): the largest one, the one in the lowest slot when they are equal.
; On a turbo R it is the machine's own, as 2.30 has it; and an MSX1's BIOS does not set the segments, so there too it stays the one in page 3.
; Out: C = its slot, D = its segments, 0 when there is none, E = the number of mappers, 1 to 4. Page 2 is as it was, with segment 1. Interrupts are
; off, page 0 is the BIOS. Changes AF, B, HL.
pickmap:
        call page2slot
        push af
        call page3slot
        ld l,c                  ; L = page 3's slot, C = the best one until now
        ld h,0                  ; H = 1: only that one can be it
        ld a,(MSXVER)
        dec a
        cp 2
        jr c,pm_0
        inc h
pm_0:   ld de,0
        ld b,0                  ; the slot
pm_1:   ld a,b
        and 3
        push hl
        ld hl,EXPTBL
        add a,l
        ld l,a
        ld a,(hl)
        pop hl
        and 80h
        or b
        ld b,a
        push bc
        push de
        push hl
        ld h,80h
        call 0024h              ; ENASLT
        call countother
        ld a,d
        pop hl
        pop de
        pop bc
        cp 2                    ; one segment, or none: that is no mapper
        jr c,pm_3
        inc e
        bit 0,h
        jr z,pm_2
        push af
        ld a,b
        cp l
        jr z,pm_own
        pop af
        jr pm_3
pm_own: pop af
pm_2:   cp d
        jr c,pm_3
        jr z,pm_3
        ld d,a
        ld c,b
pm_3:   bit 7,b
        jr z,pm_4
        ld a,b                  ; the next secondary slot
        add a,4
        ld b,a
        bit 4,a
        jr z,pm_1
pm_4:   ld a,b
        and 3
        inc a
        ld b,a
        cp 4
        jr nz,pm_1
        ld a,e
        cp 5
        jr c,pm_5
        ld e,4                  ; the table has room for four
pm_5:   or a
        jr nz,pm_6
        inc e
pm_6:   pop af
        push bc
        push de
        ld h,80h
        call 0024h
        pop de
        pop bc
        ld a,1
        out (MAP_P2),a
        ret

; Pages 2 and 3 go to the mapper in slot A, with what is in them, the stack too. Interrupts are off, page 0 is the BIOS. Changes AF, BC, DE, HL.
tomapper:
        ld e,a
        push de
        call page3slot
        pop de
        ld a,e
        cp c
        ret z
        push de
        call page2slot
        pop de
        ld c,a                  ; C = where page 2 comes from, E = where all goes
        push bc
        push de
        ld a,e
        ld h,80h
        call 0024h              ; ENASLT
        xor a
        out (MAP_P2),a
        out (MAP_P3),a
        ld a,3
        out (MAP_P0),a
        dec a
        out (MAP_P0 + 1),a
        ld hl,0C000h            ; page 3 through page 2; $FFFF is a slot register
        ld de,8000h
        ld bc,3FFFh
        ldir
        pop de
        pop bc
        ld a,e                  ; the slot in page 3: no stack until it is there
        rrca
        rrca
        and 0C0h
        ld d,a
        in a,(PSL)
        and 3Fh
        or d
        out (PSL),a
        bit 7,e
        jr z,tm_1
        ld a,e
        and 0Ch
        rlca
        rlca
        rlca
        rlca
        ld d,a
        ld a,(SSL)
        cpl
        and 3Fh
        or d
        ld (SSL),a
        ld d,a
        ld a,e
        and 3
        add a,SLTTBL & 255
        ld l,a
        ld h,SLTTBL / 256
        ld (hl),d
tm_1:   push de
        ld a,c
        ld h,80h
        call 0024h
        ld a,1
        out (MAP_P2),a
        out (MAP_P3),a          ; page 2's new segment in page 3: again no stack
        ld hl,8000h
        ld de,0C000h
        ld bc,3FFFh
        ldir
        xor a
        out (MAP_P3),a
        ld a,(0BFFFh)
        pop de
        push af
        ld a,e
        ld h,80h
        call 0024h
        pop af
        ld (0BFFFh),a
        ret

; Slot C in page 2. Changes AF, B.
ram2:   ld a,c
        and 3
        rlca
        rlca
        rlca
        rlca
        ld b,a
        in a,(PSL)
        and 0CFh
        or b
        out (PSL),a
        ld a,c
        rlca
        ret nc
        ld a,c
        and 0Ch
        rlca
        rlca
        ld b,a
        ld a,(SSL)
        cpl
        and 0CFh
        or b
        ld (SSL),a
        ret

; D = the number of segments of the mapper in page 2, at most 255; 0: no mapper, or page 3 does not hold segment 0. Every byte is put back.
; A segment beyond the last one is an earlier one again, first of all segment 0, which page 3 shows.
countsegs:
        ld d,0
        ld hl,8000h
        xor a
        out (MAP_P2),a
        call alters
        ret nc
cn_lp:  inc d
        ld a,d
        inc a
        ret z                   ; 255
        ld a,d
        out (MAP_P2),a
        ld b,(hl)
        ld a,b
        cpl
        ld (hl),a
        cp (hl)
        ld (hl),b
        ret nz                  ; no RAM
        call alters
        jr nc,cn_lp
        ret

; Carry: another byte at HL is another byte at $C000. Changes AF, B, E.
alters: ld a,(0C000h)
        ld e,a
        ld b,(hl)
        ld a,b
        cpl
        ld (hl),a
        ld a,(0C000h)
        ld (hl),b
        cp e
        scf
        ret nz
        or a
        ret

; The kernel into its place. C = the slot, D = the segments; (ROMPAGE1 + 1) says where the page-3 part goes (down).
; That part is made ready in the kernel's data segment, in page 2, 16 KB below its nominal place. The variable table grows upwards there.
P2      equ 4000h
TAIL    equ 9000h               ; free until the kernel's own start
install:
        ld e,0                  ; a turbo R's last four segments stand in for its ROMs in the R800's DRAM mode
        ld a,(MSXVER)
        cp 3
        jr c,is_0
        ld e,4
is_0:   ld a,d                  ; below them the kernel's code and data
        sub e
        sub 2
        out (MAP_P2),a
        push bc
        push de
        ld hl,RESIDENT - P2
        ld de,RESIDENT - P2 + 1
        ld bc,DTA + 3 * 8 - RESIDENT - 1
        ld (hl),0
        ldir
        ld hl,resimage
        ld de,RESIDENT - P2
        ld bc,RESLEN
        ldir
        ld hl,slimage
        ld de,SLOTS - P2
        ld bc,SLLEN
        ldir
        push af
        ld hl,resreloc
        ld de,RESIDENT - P2
        call reloc
        ld hl,reslast - P2      ; what is behind the page-3 part goes elsewhere in the segment: the mapper variable table comes in its place
        ld de,TAIL
        ld bc,RESLEN - (reslast - RESIDENT)
        push hl
        ldir
        pop hl
        ld b,RESLEN - (reslast - RESIDENT)
        call clear
        pop af
        pop de
        pop bc

        ld (p_data + 1 - P2),a
        inc a
        ld (p_code + 1 - P2),a
        ld a,c                  ; the slot, for pages 0 and 2
        call both
        ld (p_psl + 1 - P2),a
        and 0Fh
        rlca
        rlca
        ld (p_x1p + 1 - P2),a
        ld a,c
        rrca
        rrca
        call both
        ld (p_ssl + 1 - P2),a
        and 0Fh
        rlca
        rlca
        ld (p_x1s + 1 - P2),a
        ld a,c
        and 3
        add a,SLTTBL & 255
        ld (p_sl2 + 1 - P2),a
        ld (p_sl4 + 1 - P2),a
        ld (p_sl7 + 1 - P2),a
        bit 7,c
        jr nz,is_1
        xor a                   ; not expanded: no secondary register to write
        ld hl,p_sl2 - P2
        call nop3
        ld hl,p_sl4 - P2
        call nop3
        ld hl,p_sl7 - P2
        call nop3
        ld hl,p_wr1 - P2
        call nop3
        ld hl,p_wr2 - P2
        call nop3
        ld hl,p_wr4 - P2
        call nop3
        ld hl,p_wr5 - P2
        call nop3
        ld hl,p_wr6 - P2
        call nop3
        ld hl,p_wr7 - P2
        call nop3
is_1:   ld a,(EXPTBL)           ; the main ROM's slot
        and 3
        ld (p_mpri + 1 - P2),a
        ld b,a
        ld a,c
        and 83h
        xor b
        cp 80h                  ; the same primary slot as the RAM's, expanded
        jr nz,is_2
        ld a,(EXPTBL)
        rrca
        rrca
        and 3
        ld (p_msub + 1 - P2),a
        push bc
        push de
        ld hl,p_wr2 - P2        ; LD (SSL),A
        ld de,p_wr3 - P2
        ld bc,3
        ldir
        pop de
        pop bc
is_2:   push bc                 ; the mapper variable table: the primary one, then the others
        push de
        push bc
        ld hl,BOUNCE
        call down
        pop bc
        push hl
        call others
        pop de
        ld a,b
        add a,a
        add a,a
        add a,a
        ld hl,VARTOP - P2
        add a,l                 ; no carry: 24 bytes at the most
        ld l,a
        jr is_6
is_5:   push bc                 ; the slot, the segments, and how many are free
        ld bc,-8
        add hl,bc
        ld a,(de)
        inc de
        ld (hl),a
        inc hl
        ld a,(de)
        inc de
        ld (hl),a
        inc hl
        ld (hl),a
        dec hl
        dec hl
        pop bc
is_6:   dec b
        jp p,is_5
        ld bc,-8
        add hl,bc
        push hl
        ld bc,P2
        add hl,bc
        call down
        ld (vartab - P2),hl
        pop hl
        pop de
        pop bc
        ld (hl),c
        inc hl
        ld (hl),d
        inc hl
        ld a,e
        add a,6
        ld b,a
        ld a,d
        sub b
        ld (hl),a
        inc hl
        ld (hl),b

        ld a,c
        ld hl,RAMAD0
        ld b,4
is_3:   ld (hl),a
        inc hl
        djnz is_3
        push de
        call romslot
        pop de
        ld (MASTER),a
        ld a,KERNEL / 16
        ld (DOSVER),a
        ld hl,DRVTBL            ; the drives of all disk ROMs
        ld bc,4 * 256
is_4:   ld a,(hl)
        add a,c
        ld c,a
        inc hl
        inc hl
        djnz is_4
        ld (DRIVES),a
        push de
        ld de,(SSECBUF)         ; every drive's parameter block gets the drive's number, and the address where the FAT can be seen
        ld hl,512 + 19
        add hl,de               ; the RAM disk's gets only that
        ld (hl),e
        inc hl
        ld (hl),d
        ld hl,DPBLIST
        ld a,(DRIVES)
        ld b,a
        ld c,0
        or a
        jr z,is_9
is_7:   push hl
        ld a,(hl)
        inc hl
        ld h,(hl)
        ld l,a
        or h
        jr z,is_8
        ld (hl),c
        push bc
        ld bc,19
        add hl,bc
        pop bc
        ld (hl),e
        inc hl
        ld (hl),d
is_8:   pop hl
        inc hl
        inc hl
        inc c
        djnz is_7
is_9:   ld a,c                  ; the drives that are not there have none
        cp 8
        jr nc,is_10
        ld (hl),b
        inc hl
        ld (hl),b
        inc hl
        inc c
        jr is_9
is_10:  pop de

        push de                 ; the page-3 part to its place
        ld hl,slreloc
        ld de,SLOTS - P2
        call reloc
        ld hl,KSTACK
        call down
        ld (DOSSP),hl
        ld a,(BASRVN)
        rrca
        rrca
        rrca
        rrca
        and 7
        ld (DATEFMT),a
        ld a,(MSXVER)
        cp 3
        jr c,is_cpu
        xor a
        ld (p_cpu1 - P2),a      ; NOP
        ld (p_cpu2 - P2),a
is_cpu:
        ld hl,SLOTS
        call down
        ex de,hl
        ld hl,SLOTS - P2
        ld bc,SLLEN
        ldir
        ld hl,EXTBIO            ; EXTBIO: ours first, then who was there
        ld de,oldext - P2
        ld bc,5
        ldir
        ld hl,RESIDENT
        call down
        ex de,hl
        ld hl,(SSECBUF)
        or a
        sbc hl,de
        ld b,h
        ld c,l
        ld hl,RESIDENT - P2
        ldir
        ld hl,jumps - reslast + TAIL
        ld de,JUMPTAB
        ld bc,16 * 3
        ldir
        ld hl,(v_prompt - reslast + TAIL)   ; the disk system's one hook that is ours
        ld (DISKHOOKS + 1),hl
        ld a,0C3h
        ld (DISKHOOKS),a
        ld (EXTBIO),a
        ld (SYSTEM),a
        ld (XFER),a
        ld (RAMPAGE1),a
        ld (ROMPAGE1),a
        ld (DOSFN),a
        ld (AUXIN),a
        ld (AUXOUT),a
        ld (PRTEXT + 3),a
        ld a,0CDh
        ld (PRTEXT),a           ; CALL ROMPAGE1; JP e_print
        ld hl,ROMPAGE1
        ld (PRTEXT + 1),hl
        ld hl,e_print
        ld (PRTEXT + 4),hl
        ld hl,AUXINH
        ld (AUXIN + 1),hl
        ld (hl),3Eh             ; LD A,$1A; RET
        inc hl
        ld (hl),1Ah
        inc hl
        ld (hl),0C9h
        ld hl,AUXOUTH
        ld (AUXOUT + 1),hl
        ld (hl),0C9h
        ld hl,(v_dosfn - reslast + TAIL)
        ld (DOSFN + 1),hl
        ld hl,(v_rom1 - reslast + TAIL)
        ld (ROMPAGE1 + 1),hl
        ld hl,(v_xfer - reslast + TAIL)
        ld (XFER + 1),hl
        ld hl,(v_ram1 - reslast + TAIL)
        ld (RAMPAGE1 + 1),hl
        ld hl,(v_ext - reslast + TAIL)
        ld (EXTBIO + 1),hl
        ld hl,(v_bdos - reslast + TAIL)
        ld (SYSTEM + 1),hl
        ld hl,(v_err - reslast + TAIL)
        ld (DISKVECT),hl
        ld hl,(v_brk - reslast + TAIL)
        ld (BREAKVECT),hl
        ld hl,(v_start - reslast + TAIL)
        ex (sp),hl              ; under what is on the stack
        push hl

        ld hl,KSTKLOW           ; bank 1 to the code segment; the copier runs in page 3
        call down
        push hl
        ex de,hl
        ld hl,copier
        ld bc,COPYLEN
        ldir
        pop hl
        ld a,(p_code + 1 - P2)
        out (MAP_P2),a
        call jphl
        ld hl,kerreloc
        ld de,8000h
        call reloc
        ld a,(BASRVN)           ; the character set: 0 is the Japanese one
        and 0Fh
        jr nz,st_set
        ld a,37h                ; SCF
        ld (8000h + K_JAPAN),a
st_set:
        pop de
        ld b,d                  ; the kernel's own start
        ld c,e
        pop hl
jphl:   jp (hl)

; The memory mappers in other slots than C, at most three: the slot and the segments of each go to HL. Out: B = their number. The data segment is
; in page 2 again. Page 0 is the BIOS.
others: ld a,(p_data + 1 - P2)
        push af
        push bc
        ld de,4 * 256           ; D = the slots to go; E = how many there are
        ld b,0                  ; B = the slot
ot_1:   ld a,b
        and 3
        push hl
        ld hl,EXPTBL
        add a,l
        ld l,a
        ld a,(hl)
        pop hl
        and 80h
        or b
        ld b,a
        cp c
        call nz,ot_look
        bit 7,b
        jr z,ot_2
        ld a,b                  ; the next secondary slot
        add a,4
        ld b,a
        bit 4,a
        jr z,ot_1
ot_2:   ld a,b
        and 3
        inc a
        ld b,a
        dec d
        jr nz,ot_1
        ld d,e
        pop bc
        call ram2
        pop af
        out (MAP_P2),a
        ld b,d
        ret
ot_look:
        ld a,e
        cp 3
        ret z
        push bc
        push de
        push hl
        ld a,b
        push af
        ld h,80h
        call 0024h              ; ENASLT
        call countother
        pop af
        pop hl
        ld b,d
        pop de
        ld c,a
        ld a,b
        cp 2                    ; one segment, or none: that is no mapper
        jr c,ot_4
        ld (hl),c
        inc hl
        ld (hl),b
        inc hl
        inc e
ot_4:   pop bc
        ret
; D = the segments of the mapper in page 2, at most 255; 0 when there is no RAM. As countsegs, but by its own segment 0.
countother:
        ld d,0
        ld hl,8000h
co_1:   ld a,d
        out (MAP_P2),a
        ld b,(hl)
        ld a,b
        cpl
        ld (hl),a
        cp (hl)
        jr nz,co_3              ; no RAM
        ld a,d
        or a
        jr z,co_2
        xor a                   ; is it segment 0 again?
        out (MAP_P2),a
        ld a,(hl)
        cp e
        ld a,d
        out (MAP_P2),a
        jr nz,co_3
co_2:   ld (hl),b
        xor a
        out (MAP_P2),a
        ld e,(hl)               ; what segment 0 has there
        inc d
        ld a,d
        inc a
        jr nz,co_1
        ret
co_3:   ld (hl),b
        ret

; A = this ROM's slot. Changes DE, HL.
romslot:
        in a,(PSL)
        rrca
        rrca
        and 3
        ld e,a
        ld d,0
        ld hl,EXPTBL
        add hl,de
        ld a,(hl)
        and 80h
        jr z,rs_1
        ld hl,SLTTBL            ; expanded: what is in its secondary register
        add hl,de
        ld a,(hl)
        and 0Ch
        or 80h
rs_1:   or e
        ret

both:   and 3                   ; bits 0 and 1 for page 0, and the same in bits 4 and 5 for page 2. Changes B.
        ld b,a
        rlca
        rlca
        rlca
        rlca
        or b
        ret

nop3:   ld (hl),a
        inc hl
        ld (hl),a
        inc hl
        ld (hl),a
        ret

; From the kernel's romcall: A = the service. HL = a place in page 3 to use, for the start has moved the kernel's part of it. The stack is there too; of the
; other pages nothing is known.
service:
        or a
        jp z,explain
        dec a
        jp z,bootpart
        dec a
        jp z,ramlay
        dec a
        jp z,clock
        dec a
        jp z,drvbpb
        jp tables

copier: ld a,1
        ld (BANKSEL),a
        ld hl,4000h
        ld de,8000h
        ld bc,4000h - 16        ; up to the switch: writing never happens there, and the kernel is shorter
        ldir
        xor a
        ld (BANKSEL),a
        ret
COPYLEN equ $ - copier

; The words that hold a page-3 address, through down. HL = the list: per word the distance from the one before, FFh for 254 and no word, 0 at
; the end; DE = where the part is.
reloc:  ld a,(hl)
        inc hl
        or a
        ret z
        cp 0FFh
        jr nz,re_1
        dec a
        add a,e
        ld e,a
        jr nc,reloc
        inc d
        jr reloc
re_1:   add a,e
        ld e,a
        jr nc,re_2
        inc d
re_2:   push hl
        ld h,d
        ld l,e
        push hl
        ld a,(hl)
        inc hl
        ld h,(hl)
        ld l,a
        call down
        ld b,h
        ld c,l
        pop hl
        ld (hl),c
        inc hl
        ld (hl),b
        pop hl
        jr reloc
; HL = where the page-3 part has what lies at HL nominally: as much lower as the routine behind ROMPAGE1 is than its label. Not by RESV_TOP: a
; program that keeps memory for itself lowers that. Changes BC and carry.
down:   ld bc,(ROMPAGE1 + 1)
        add hl,bc
        ld bc,0 - rompage1
        add hl,bc
        ret
down_de:
        ex de,hl
        call down
        ex de,hl
        ret

resimage:
        incbin "resident.bin"
RESLEN  equ $ - resimage
resreloc:
        incbin "resident.rel"
slimage:
        incbin "slots.bin"
SLLEN   equ $ - slimage
slreloc:
        incbin "slots.rel"
kerreloc:
        incbin "kernel.rel"

        include "boot.asm"
        include "dos1.asm"
        include "romtext.asm"
        include "bootprog.asm"
        include "ramlay.asm"
        include "clock.asm"
        include "tables.inc"
        include "tables.asm"
        end
