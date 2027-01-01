; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
;
; equates.inc -- addresses shared by the three parts of the DOS 2 ROM: rom.asm (bank 0), kernel.asm (bank 1), resident.asm (page 3).
; Published cells: MSX2 Technical Handbook, Program Interface Specification 2.20, System Specification 2.00.

; I/O ports
PSL       equ 0A8h              ; primary slot select
RTC_REG   equ 0B4h              ; clock chip: register number
RTC_DATA  equ 0B5h              ; clock chip: data, 4 bits
MAP_P0    equ 0FCh              ; mapper register of page 0; pages 1, 2 and 3 follow
MAP_P2    equ 0FEh
MAP_P3    equ 0FFh
SSL       equ 0FFFFh            ; secondary slot select of the slot in page 3, read inverted
BANKSEL   equ 7FF0h             ; the ROM's bank in page 1

; BIOS
BASRVN    equ 002Bh             ; bits 4-6: how the machine's country writes dates
MSXVER    equ 002Dh             ; 3: turbo R
CHGCPU    equ 0180h             ; turbo R: A = 0 the Z80, 1 the R800, 2 the R800 in DRAM mode; bit 7: the light follows
GETCPU    equ 0183h             ; the same, without bit 7
CHSNS     equ 009Ch
CHGET     equ 009Fh
CHPUT     equ 00A2h
LPTOUT    equ 00A5h
LPTSTT    equ 00A8h
BEEP      equ 00C0h
SNSMAT    equ 0141h

; work area
PRTEXT    equ 0F1C9h            ; MSX-DOS 1 calls this for a text that ends in $, as on every disk ROM and on 2.20 (evidence/dos2k_entries_220.out)
DISKHOOKS equ 0F24Fh            ; the disk system's hooks: 35 of 3 bytes
DISKHOOKN equ 105
NEXTORVER equ 0F318h            ; Nextor keeps its own version here, and gives way to a kernel that has left 30h or more
DOSVER    equ 0F313h            ; the kernel's version, 22h or 23h: a disk ROM or a program sees by it that a DOS 2 kernel runs
VERIFY    equ 0F30Dh            ; 0: a disk driver writes and no more, else it reads back what it wrote: its own cell, on kernel 1 too
STARTCLR  equ 0F2EFh            ; INIT clears the cells from here to the four behind NEXTORVER (evidence/kernelyield_probe.out)
KDSKVEC   equ 0F300h            ; MSXDOS2.SYS puts its own disk error routine and abort routine here (evidence/dos2k_vect.out)
KABVEC    equ 0F302h
DATEFMT   equ 0F30Eh            ; how a date is written: 0 year-month-day, 1 month-day-year, 2 day-month-year
BOOTDRV   equ 0F2FDh            ; the drive MSX-DOS starts from, 1 = A:
DOSSP     equ 0F2FEh            ; address of the stack that MSXDOS2.SYS uses for its calls: ASCII's file takes KSTACK from here
SSW       equ 0040h             ; while page 0 is RAM: boot.asm, sswt
BOOTSEC   equ 0C000h            ; the boot sector's place; the stack comes down over its last bytes
DISKVECT  equ 0F323h            ; address of a word that holds the disk error routine
BREAKVECT equ 0F325h            ; the same for the abort routine
TWODRV    equ 0F33Fh            ; during the ROM scan: not 0, and a disk ROM with one drive counts two (evidence/dos2k_slave_which.out)
RAMAD0    equ 0F341h            ; the RAM's slot in page 0; pages 1, 2 and 3 follow
LOGDRV    equ 0F2E1h            ; the drive of the last access; only its start, 0, is given here
DRIVES    equ 0F347h            ; the number of drives
MASTER    equ 0F348h            ; the disk ROM's slot
SSECBUF   equ 0F34Dh            ; address of 512 bytes that a disk driver may use; on 2.20 those of the first transfer address
RESV_TOP  equ 0F349h            ; MSXDOS2.SYS and BASIC stay below it: the lowest address the kernel uses in page 3, until a program lowers it
ROMPAGE1  equ 0F368h            ; JP to a routine that puts this ROM in page 1; by its address the kernel finds its part of page 3 (rom.asm, down)
DOSFN     equ 0F37Ah            ; JP to the function calls, as MSXDOS2.SYS makes them (evidence/dos2k_entry.out)
AUXINH    equ 0F327h            ; the serial driver's own routines, 5 bytes each: until there is one, Ctrl-Z in and nothing out
AUXOUTH   equ 0F32Ch
AUXIN     equ 0F371h            ; JP to the serial driver's routines
AUXOUT    equ 0F374h
RAMPAGE1  equ 0F36Bh            ; JP to a routine that puts RAM in page 1
MBRFLAG   equ 0F306h            ; not 0: a call of $F37D gives other registers back, on kernel 1; MSX-DOS 1 sets it before a call, and the disk ROM clears it when HL holds the answer
SECSIZE   equ 0F34Fh            ; the bytes of a sector, 200h
SECBUF    equ 0F351h            ; address of the 512 bytes where DSKI$ reads and DSKO$ writes. Disk BASIC's file names go there too
DTAEND    equ 0F353h            ; the end of the first transfer address's 512 bytes
DOSRAN    equ 0F346h            ; FFh when a boot sector gets the machine for MSX-DOS 1
WARMF     equ 0F340h            ; 0: MSXDOS2.SYS starts for the first time; else F3h
XFER      equ 0F36Eh            ; JP to a block copy with RAM in page 1, for disk drivers
DPBLIST   equ 0F355h            ; per drive the address of its disk ROM's parameter block
RDPSL     equ 0F365h            ; IN A,(PSL), RET
SYSTEM    equ 0F37Dh            ; JP to the function calls
LINLEN    equ 0F3B0h
CRTCNT    equ 0F3B1h
PUTPNT    equ 0F3F8h            ; the keyboard buffer: where the next key goes,
GETPNT    equ 0F3FAh            ; and where the next one comes from: equal when there is none
CSRX      equ 0F3DDh            ; the cursor's column, 1 = the left edge
TTYPOS    equ 0F661h            ; the column of PRINT, 0 = the left edge
CNSDFG    equ 0F3DEh            ; FFh: the function keys are shown
TXTTAB    equ 0F676h            ; the program's first byte
MEMSIZ    equ 0F672h            ; BASIC's layout below HIMEM: the string space's end,
STKTOP    equ 0F674h            ; the stack's top,
SAVSTK    equ 0F6B1h
MAXFIL    equ 0F85Fh            ; the highest file number,
FILTAB    equ 0F860h            ; the table of the file buffers' addresses,
BUF       equ 0F55Eh            ; BASIC's line buffer
NULBUF    equ 0F862h            ; and the buffer of file 0
HOKVLD    equ 0FB20h            ; bit 0: EXTBIO is there
DRVTBL    equ 0FB21h            ; 4 times: the number of drives, the slot of their disk ROM
DRVINT    equ 0FB29h            ; 4 times: slot and address of the timer routine that this disk ROM's own goes on with
HIMEM     equ 0FC4Ah
SLTATR    equ 0FCC9h            ; per page of every slot: bit 7, a BASIC program is there
H_STKE    equ 0FEDAh            ; BASIC calls it when it sets up its stack: a cartridge takes it to start after Disk BASIC
JIFFY     equ 0FC9Eh            ; the timer interrupt counts here
EXPTBL    equ 0FCC1h            ; bit 7 of byte n: slot n is expanded
SLTTBL    equ 0FCC5h            ; what is in the secondary slot register of slot n
DEVICE    equ 0FD99h            ; during the ROM scan: how many disk ROMs have started
INTFLG    equ 0FC9Bh            ; 3: CTRL + STOP was pressed, 4: STOP
H_TIMI    equ 0FD9Fh            ; the timer interrupt
H_RUNC    equ 0FECBh            ; BASIC calls it at its start, when the ROM scan is over, and then at NEW and RUN
EXTBIO    equ 0FFCAh

; Page 3, as measured on kernel 2.20 (evidence/dos2k_devices_220.out, dos2k_map_220_zb.out). The parts between them are the kernel's own.
; Where another ROM has taken memory, all of it lies as much lower, except what is at $F1C9 and above. build.py assembles with two values of
; SHIFT to learn which bytes of the kernel hold such an address.
        include "shift.inc"
        include "version.inc"     ; KERNEL: 0220h for the cartridge, 0231h for the ROM in a turbo R
NOTOP     equ 0F380h            ; HIMEM when no ROM has taken memory yet
INITTOP   equ 0F1C9h            ; HIMEM after our INIT
DOS2TOP   equ 0E61Ah            ; HIMEM with the kernel in
BOUNCE    equ 0E980h - SHIFT    ; what goes between the caller's memory and the kernel's passes here
BNCLEN    equ 128
KSTKLOW   equ 0EA00h - SHIFT
KSTACK    equ 0EB63h - SHIFT    ; where a call of $F37D puts the stack, and MSXDOS2.SYS before it calls $F37A (evidence/dos2k_entry.out)
SLOTS     equ 0E827h - SHIFT    ; the lowest of the kernel's memory
INTSTK    equ 0EA39h - SHIFT    ; where an interrupt in a program puts it: a hook then finds the stack where 2.20 has it
RESIDENT  equ KSTACK
VARTOP    equ 0EFB2h - SHIFT    ; the end of the mapper variable table with one mapper: the 0 behind its last entry. Every other mapper adds 8 bytes there,
                                ; and all below is lower by them, so the end stays where it is, just below the next
DTA       equ 0EFB4h - SHIFT    ; the disk transfer address at the start; 512 bytes; not one of the kernel's places: (SSECBUF) has it
JUMPTAB   equ 0F200h
OLDRUNC   equ JUMPTAB           ; between INIT and the start (approved by Joost): H.RUNC as INIT found it
OLDTIMI   equ JUMPTAB + 5       ; and H.TIMI
HIMEM0    equ JUMPTAB + 10      ; and HIMEM

; Disk BASIC's memory: the 512 bytes at (SECBUF), which end where the kernel's begin, and 13 bytes below them, down to HIMEM. The cells, from (SECBUF):
DBMEM     equ 512 + 13
CV_STUB   equ -13               ; 5: a jump back into this ROM, for BSAVE and BLOAD
CV_FL     equ -8                ; their options
CV_H1     equ -7                ; a file handle to close after an error, or FFh
CV_H2     equ -6                ; and another
CV_RL     equ -5                ; OPEN's LEN, less one
CV_ZERO   equ -4                ; 2: zeros, an empty text for BASIC to print
CV_X      equ -2                ; a file name for BASIC to parse, in the place of the real one
; the same as distances, for (IY-n)
NV_STUB   equ 13
NV_STUB1  equ 12
NV_STUB2  equ 11
NV_STUB3  equ 10
NV_STUB4  equ 9
NV_FL     equ 8
NV_H1     equ 7
NV_H2     equ 6
NV_RL     equ 5
HOOKN     equ 34                ; the hooks in hooks.inc

; the kernel's entries in page 0
K_BDOS    equ 0100h
K_ALLSEG  equ 0103h
K_FRESEG  equ 0106h
K_INIT    equ 0109h
K_PROMPT  equ 010Ch
K_JAPAN   equ 010Fh             ; OR A, RET; on a Japanese machine the start makes it SCF, RET
DB_LEN    equ 13                ; bytes of a boot sector's layout that a driver knows, from 0Bh on

; errors
E_WPROT   equ 0F8h
E_RNF     equ 0F9h
E_DATA    equ 0FAh
E_NRDY    equ 0FCh
E_DISK    equ 0FDh
E_WFILE   equ 0F4h
E_WRERR   equ 0FEh
E_NCOMP   equ 0FFh
E_UFORM   equ 0F7h
E_NDOS    equ 0F6h
E_WDISK   equ 0F5h
E_VERFY   equ 0FBh
E_SEEK    equ 0F3h
E_IFORM   equ 0F0h
E_NORAM   equ 0DEh
E_IPROC   equ 0C5h
E_IENV    equ 0C0h
E_RAMDX   equ 0BCh
E_IDATE   equ 0BEh
E_ITIME   equ 0BDh
E_ELONG   equ 0BFh
E_STOP    equ 09Fh
E_CTRLC   equ 09Eh
E_OUTERR  equ 09Ch
E_INERR   equ 09Bh
E_IBDOS   equ 0DCh
E_IDRV    equ 0DBh
E_IFNM    equ 0DAh
E_IPATH   equ 0D9h
E_PLONG   equ 0D8h
E_NOFIL   equ 0D7h
E_NODIR   equ 0D6h
E_DRFUL   equ 0D5h
E_DKFUL   equ 0D4h
E_DUPF    equ 0D3h
E_DIRE    equ 0D2h
E_FILRO   equ 0D1h
E_DIRNE   equ 0D0h
E_IATTR   equ 0CFh
E_DOT     equ 0CEh
E_SYSX    equ 0CDh
E_DIRX    equ 0CCh
E_FILEX   equ 0CBh
E_FOPEN   equ 0CAh
BOOTPART  equ 96                ; the boot program goes to the kernel in five parts; the sector's last 2 bytes stay
E_EOF     equ 0C7h
E_ACCV    equ 0C6h
E_BADFAT  equ 0F2h
E_FILAL   equ 0C8h
E_OVFL    equ 0C9h
E_NHAND   equ 0C4h
E_IHAND   equ 0C3h
E_NOPEN   equ 0C2h
E_IDEV    equ 0C1h
E_HDEAD   equ 0BAh
E_ISBFN   equ 0B8h
E_ABORT   equ 09Dh
