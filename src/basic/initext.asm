; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; initext.asm -- the extension ROMs at boot, and where to find them later.
;
; The BIOS starts this BASIC before the cartridges and the disk ROM. `init` then calls C-BIOS's scan, search_roms_lp, from slot 1: every `AB` header at
; $4000 and $8000 has its INIT called and its other words marked in SLTATR ($FCC9), the published table, as on the
; VG-8020 and the CF-3300 (probes/basic/basic_probe_basicrom.py). CALL (basic/format.asm) and a cartridge with a BASIC
; program (basic/basicrom.asm) are found in that table.
;
; From the MSX2+ on the other subslots of slot 0 come first (search_roms_rest).
;
; SOURCES: the header and SLTATR ($FCC9: a byte for each page of each slot; bit 7 TEXT, 6 DEVICE, 5 STATEMENT),
; EXPTBL ($FCC1) and the slot-id byte -- MSX2 Technical Handbook. Own code. See basic/PROVENANCE.md.

; --- slt_slot: HL = an entry of SLTATR -> its slot and page ------------------
; out: A = the slot id (NZ: slot 0 has no entry), H = the page's high byte. Clobbers BC, DE.
slt_slot:
                ld      a,l
                sub     low SLTATR          ; 00ppssPP: slot, subslot, page
                ld      b,a
                rrca
                rrca
                ld      c,a                 ; PP00ppss
                and     $03
                add     a,a
                add     a,a
                ld      e,a                 ; 0000ss00
                ld      a,b
                rlca
                rlca
                rlca
                rlca
                and     $03                 ; pp
                ld      hl,EXPTBL
                add     a,l                 ; (EXPTBL + 3 is in the same 256 bytes)
                ld      l,a
                sub     low EXPTBL
                or      (hl)                ; bit 7: an expanded slot
                or      e
                ld      e,a
                ld      a,c
                and     $C0
                ld      h,a
                ld      a,e
                or      a
                ret
