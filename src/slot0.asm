; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; slot0.asm -- RDSLT and WRSLT to page 0 of slot 0-1, 0-2 or 0-3, for a main ROM that is in slot 0-0. Reading or writing there takes this
; ROM's page 0 away, so the access itself is made from page 1.
;
; Three pieces: slot0_page1_code has to be in page 1, the other two in page 0. The character set's place and the keyboard's tables leave
; different room in each country's ROM, so main.asm puts slot0_access_code where there is some.
;
; CLEAN-ROOM: own code. SOURCES: the slot select register, the secondary slot register ($FFFF) and the slot ID byte -- MSX2 Technical Handbook.

slot0_page1_code        MACRO
slot0_page1:
                ld      a,c
                xor     d
                and     $F0
                xor     d               ; A = the saved SSL, but pages 0 and 1
                bit     4,d
                ld      (SSL_REGS),a
                jr      nz,slot0_write
                ld      e,(hl)
slot0_write:
                jr      z,slot0_done
                ld      (hl),e
slot0_done:
                and     $F0
                ld      (SSL_REGS),a
                jp      slot0_end
                ENDM

; Input:   A  = slot ID, bit 6 set to write; HL = address; E = value to write
; Output:  another slot or page: nothing is done, D = the slot ID
;          (A is lost). Else it returns to the caller's caller, with A = E = the
;          value and interrupts off
; Changes: F; then also BC and D
slot0_access_code       MACRO
slot0_access:
                ld      d,a
                ld      a,h
                cp      $40
                ret     nc              ; not page 0
                ld      a,d
                and     $8F
                cp      $84
                ret     c               ; not expanded, or subslot 0
                and     $03
                ret     nz              ; not slot 0
                di
                ld      a,d
                rrca
                rrca
                and     $13
                ld      d,a             ; D = subslot, bit 4 set to write
                in      a,(PSL_STAT)
                ld      b,a             ; B = PSL
                and     $33             ; page 1: slot 0; page 3: slot 0, whose
                out     (PSL_STAT),a    ; secondary register is there. No stack.
                ld      a,(SSL_REGS)
                cpl
                ld      c,a             ; C = saved SSL
                and     $F0             ; pages 0 and 1: 0-0
                ld      (SSL_REGS),a
                jp      slot0_page1
                ENDM

slot0_end_code          MACRO
slot0_end:
                ld      a,c
                ld      (SSL_REGS),a
                ld      a,b
                out     (PSL_STAT),a
                pop     af              ; the return address in RDSLT or WRSLT
                ld      a,e
                ret
                ENDM

; vim:ts=8:expandtab:filetype=z8a:syntax=z8a:
