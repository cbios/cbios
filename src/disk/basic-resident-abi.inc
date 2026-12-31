; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; GENERATED FILE -- do not hand-edit. Produced by tools/gen_resident_abi.py
; from build/basic-reloc.sym (Makefile rule) on every build: BASIC's RAM cells
; and constants that the disk ROM uses.
;
; Clean-room: every value below is an address inside THIS project's own
; work area, read out of our own build's symbol file. Nothing here is derived
; from a disassembly or byte-copy of any reference ROM.

ONEFLG equ 0F6BBH   ; 1 B: $FF = currently inside a handler (no RESUME
DISK_FCB_NAME equ 0F569H   ; DISK-ONLY: +1..+11: 8.3 name field (11 bytes)
FAC equ 0F7F6H   ; float accumulator = DAC: value bytes as tokenised (8)
FACTYP equ 0F663H   ; 2=int / 3=string / 4=single / 8=double; also the type of a name just read (1)
FSECTOR_BUF equ 0ED95H   ; DISK-ONLY: file data / read sector buffer ($ED95..$EF94; the CF-3300's)
FWBUF equ 0EB95H   ; DISK-ONLY: FAT/dir metadata sector buffer ($EB95..$ED94; the CF-3300's)
DISKOP_ERR equ 0FC9AH   ; DISK-ONLY: ERR code of the last DSKIO failure, 0 = none (1)
TXTTAB equ 0F676H   ; sysvar: pointer to the BASIC text base
TXTMAX_NODISK equ 0F380H   ; NOT-A-CELL: the diskless build's text ceiling
DISKSLOT_OK equ 0FB21H   ; nonzero = DISKSLOT valid (1 B; the disk ROM's drive count once INIT ran)
LPTPOS equ 0F415H   ; printer head column, 0-based (1)
FLD_CUROFF equ 0F568H   ; DISK-ONLY: FIELD: the next field's first byte, in the channel's record at block+9 (2)
FLD_END equ 0F56AH   ; DISK-ONLY: FIELD: the end of the channel's record, block+9+reclen -- ERR 50's bound (2)
LINEBUF equ 0F55EH   ; ASCII input line = the reference's BUF (LINEMAX B) (1 B)
