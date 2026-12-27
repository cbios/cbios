; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
;
; tables.inc -- where the kernel has the tables of tables.asm: in its data segment, behind the handles.

DEV_CON   equ 0
DEV_NUL   equ 1
DEV_AUX   equ 2
DEV_PRN   equ 3

TABLES    equ 8380h             ; 176 bytes
uptab     equ TABLES            ; pairs: a character and its capital
UPTAB     equ 30
endchars  equ uptab + UPTAB * 2 ; what ends a file name,
ENDCHARS  equ 14
volends   equ endchars + ENDCHARS       ; and a volume name
VOLENDS   equ 6
devnames  equ volends + VOLENDS
wdmonth   equ devnames + 21     ; the days before each month, modulo 7
mdays     equ wdmonth + 12
errmap    equ mdays + 12        ; pairs: a driver's error and that of DOS 2; the last one is for all others
ERRMAP    equ 12
noresult  equ errmap + ERRMAP * 2       ; the functions from CP/M that give nothing back
NORES     equ 7
stdtab    equ noresult + NORES  ; the devices of handles 0 to 4
vol_id    equ stdtab + 5
no_id     equ vol_id + 6
TABLEN    equ no_id + 4 - TABLES
