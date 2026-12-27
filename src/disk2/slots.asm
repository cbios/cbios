; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
;
; slots.asm -- the slot routines behind $000C, $0014, $001C, $0024 and $0030 while page 0 is RAM (MSX2 Technical Handbook, appendix 1).
; They lie in page 3, so that they can switch pages 0 to 2. Their cells are in resident.asm. From zerobas-dos's MSXDOS.SYS.
; The secondary register of a slot that is not in page 3 can only be reached with that slot there for a moment: the few instructions
; for it stand at $0040 of page 0 (boot.asm, sswt), which the Program Interface Specification reserves for this (2.3).

        include "equates.inc"
        include "resident.inc"
        org SLOTS

; RDSLT: A = the slot, HL = the address. Out: A = the byte. WRSLT: the same, E = the byte. Interrupts are off afterwards.
rdslt:  push hl
        ld hl,rdh
        jr rw
wrslt:  push hl
        ld hl,wrh
rw:     di
        ld (cf_jp + 1),hl
        pop hl
        ld (cf_pg - 1),hl       ; H; L lands in cf_slot, which is written next
        ld (cf_slot),a
        jr cf_core
rdh:    ld a,(hl)
        ret
wrh:    ld (hl),e
        ret

; CALLF: RST $30, the slot, the address. IX and IY are lost.
callf:  ex (sp),hl
        push af
        push de
        ld a,(hl)
        db 0FDh                 ; LD IYH,A
        ld h,a
        inc hl
        ld e,(hl)
        inc hl
        ld d,(hl)
        inc hl
        push de
        pop ix
        pop de
        pop af
        ex (sp),hl
; CALSLT: the high byte of IY = the slot, IX = the address.
cslt:   di
        ld (cf_jp + 1),ix
        ld (cf_pg - 1),ix       ; the high byte; the low one lands in cf_slot
        ld (cf_slot - 1),iy     ; the high byte; the low one lands in cf_hl, which is written next
; cf_slot, cf_pg = an address's high byte and cf_jp are set; the registers are the caller's.
cf_core:
        call cf_sv
        ld a,(cf_pg)
        cp 0C0h
        jr c,cf_sw
        call cf_rg              ; page 3: it is there
        jp cf_jp
cf_sw:  call sela
        push hl                 ; H = the primary register before, L = the secondary one
        push bc                 ; C = the page's bits
        ld a,(cf_slot)
        push af
        call cf_rg
        call cf_jp
        push af                 ; what it gives, and in P/V whether it left interrupts on
        ld a,i
        di
        call cf_sv
        pop hl
        ld (cf_af),hl
        pop de                  ; D = the slot
        pop bc
        pop hl
        jp po,cf_di
        push hl                 ; on: go back through EI, RET
        ld hl,ei_ret
        ex (sp),hl
cf_di:  in a,(PSL)              ; the primary register first: the code at $0040 must be there for the other one
        ld b,a
        ld a,c
        cpl
        and b
        ld b,a
        ld a,h
        and c
        or b
        out (PSL),a
        bit 7,d
        jp z,cf_rg
        ld e,d
        ld a,l
        and c
        ld d,a
        in a,(PSL)
        ld h,a
        ld a,e
        call sx
        jp cf_rg

; ENASLT: A = the slot, H = the page's address. Page 3 is left alone.
enslt:  di
        push hl
        push de
        push bc
        push af
        ld (cf_slot),a
        ld a,h
        cp 0C0h
        call c,sela
        pop af
        pop bc
        pop de
        pop hl
        ret

; Slot cf_slot in the page of the address with high byte A. Out: H = the primary register before, L = the slot's secondary one (when it is
; expanded), C = the page's bits. Changes AF, B, DE.
sela:   rlca
        rlca
        and 3
        ld b,a
        ld a,(cf_slot)
        ld e,a
        and 3
        ld d,a
        ld a,e
        rrca
        rrca
        and 3
        ld e,a
        ld c,3
        inc b
        jr sl_2
sl_1:   sla c
        sla c
        sla d
        sla d
        sla e
        sla e
sl_2:   djnz sl_1
        in a,(PSL)
        ld h,a
        ld a,(cf_slot)
        bit 7,a
        jr z,sl_3
        push bc
        push de
        ld d,e
        call sx
        pop de
        pop bc
sl_3:   ld a,c
        cpl
        and h
        or d
        out (PSL),a
        ret

; The secondary register of slot A: the bits C become D. H = the primary register now. Out: L = the register before. Changes AF, BC, DE.
sx:     and 3
        rrca
        rrca
        ld b,a
        ld a,h
        and 3Fh
        or b
        ld b,a                  ; the primary register with that slot in page 3
        ld a,c
        cpl
        ld c,a
        ld a,b
        cp h
        call nz,SSW
        jr nz,sx_1
        ld a,(SSL)              ; it is there already
        cpl
        ld l,a
        and c
        or d
        ld (SSL),a
sx_1:   ld a,b                  ; the BIOS's copy of the register
        rlca
        rlca
        and 3
        add a,SLTTBL & 255
        ld e,a
        ld a,l
        and c
        or d
        ld d,SLTTBL / 256
        ld (de),a
        ret
slend:
        end
