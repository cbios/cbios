; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
;
; tables.asm -- in bank 0: tables of the kernel, which has no room for them. Its start copies them to TABLES. Each ds is 0 bytes long when tables.inc
; has the right lengths.

tables: ex de,hl
        ld hl,tabs
        ld bc,TABLEN
        ldir
        ret

; the international character set, as 2.20 does it on a European machine
tabs:   db 081h,09Ah, 082h,045h, 083h,041h, 084h,08Eh, 085h,041h, 086h,08Fh, 087h,080h, 088h,045h, 089h,045h, 08Ah,045h
        db 08Bh,049h, 08Ch,049h, 08Dh,049h, 091h,092h, 093h,04Fh, 094h,099h, 095h,04Fh, 096h,055h, 097h,055h, 098h,059h
        db 0A0h,041h, 0A1h,049h, 0A2h,04Fh, 0A3h,055h, 0A4h,0A5h, 0B1h,0B0h, 0B3h,0B2h, 0B5h,0B4h, 0B7h,0B6h, 0B9h,0B8h
        ds endchars - TABLES - ($ - tabs)
        db ':;,=+/"[]<>|',7Fh,0FFh
        ds volends - TABLES - ($ - tabs)
        db '/<>|',7Fh,0FFh
        ds devnames - TABLES - ($ - tabs)
        db DEV_CON,"CON",DEV_NUL,"NUL",DEV_AUX,"AUX",DEV_PRN,"PRN",DEV_PRN,"LST",0FFh
        ds wdmonth - TABLES - ($ - tabs)
        db 0,3,3,6,1,4,6,2,5,0,3,5
        ds mdays - TABLES - ($ - tabs)
        db 31,28,31,30,31,30,31,31,30,31,30,31
        ds errmap - TABLES - ($ - tabs)
        db 0,E_WPROT,2,E_NRDY,4,E_DATA,6,E_SEEK,8,E_RNF,10,E_WRERR,18,E_NDOS,20,E_NCOMP,22,E_UFORM,24,E_WDISK,8Ch,E_BADFAT,12,E_DISK
        ds noresult - TABLES - ($ - tabs)
        db 02h,04h,05h,0Ah,0Dh,1Ah,2Eh
        ds stdtab - TABLES - ($ - tabs)
        db DEV_CON,DEV_CON,DEV_CON,DEV_AUX,DEV_PRN
        ds vol_id - TABLES - ($ - tabs)
        db "VOL_ID",0FFh,0FFh,0FFh,0FFh
        ds TABLEN - ($ - tabs)
