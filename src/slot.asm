;-------------------------------------
; 000Ch RDSLT
; Reads a value from an address in another slot.
; Input:   A  = slot ID: E000SSPP
;          HL = address to read
; Output:  A  = value read
;          F  = flags of the primary slot select value
;          B  = primary slot shifted to the page (expanded: the PSL)
;          C  = page mask (expanded: primary slot shifted to page 3)
;          D  = PSL, E = value read
;          Interrupts disabled.
; Changes: AF, BC, DE
; Note:    Page 0 of slot 0-1, 0-2 and 0-3 on a turbo R returns only A and E.
rdslt:
        IF MODEL_MSX = MODEL_MSXTR
                and     $BF             ; bit 6: 0 to read
                ld      d,a
                call    slot0_access
                ld      a,e
                ret     c
                ld      a,d
        ENDIF
                push    hl
                ld      d,a             ; init D in case call is not made
                and     a               ; expanded slot?
                di
                call    m,select_subslot
                pop     hl
                push    de              ; D = slot ID, E = saved SSL
                call    slt_select
                call    rdprim
                ld      a,e
                ; fall through

; Common end of RDSLT and WRSLT.
; Input:   AF = to return; HL = address
;          (SP) = slot ID and saved SSL
; Output:  expanded slot: B = PSL, C = PP000000 (set by restore_subslot)
slt_end:
                ex      (sp),hl         ; H = slot ID, L = saved SSL
                push    de
                ex      de,hl
                call    restore_subslot
                pop     de
                pop     hl              ; HL = address
                ret

; Compute the primary slot select value.
; Input:   D  = slot ID: E000SSPP
;          H  = high byte of the address
; Output:  A  = primary slot select value (and its flags)
;          B  = primary slot shifted to the page
;          C  = page mask
;          D  = current primary slot select (PSL)
slt_select:
                ld      a,h
                rlca
                rlca
                and     $03
                ld      c,a             ; C = page number
                ld      b,a
                ld      a,$FC
                call    rdsft
                ld      b,c             ; B = page number
                ld      c,a             ; C = mask (shifted)
                ld      a,d
                and     $03             ; A = 000000PP
                call    rdsft
                ld      b,a             ; B = primary slot (shifted)
                in      a,(PSL_STAT)
                ld      d,a             ; D = primary slot select for restore
                and     c
                or      b
                ret

; Shift a 2-bit slot field to the bit position of a page.
; Input:   A  = value to shift
;          B  = page number (0-3)
; Output:  A  = A rotated left by 2*B bits
;          B  = 0
; Changes: F
rdsft:
                inc     b
                dec     b
                ret     z
rdsft_lp:
                rlca
                rlca
                djnz    rdsft_lp
                ret

;-------------------------------------
; $0014 WRSLT
; Writes a value to an address in another slot.
; Input:   A  = slot ID: E000SSPP
;          HL = address to write
;          E  = value to write
; Output:  A  = PSL
;          F  = flags of the primary slot select value
;          B  = primary slot shifted to the page (expanded: the PSL)
;          C  = page mask (expanded: primary slot shifted to page 3)
;          D  = PSL, E = value written
;          Interrupts disabled.
; Changes: AF, BC, DE
wrslt:
        IF MODEL_MSX = MODEL_MSXTR
                or      $40             ; bit 6: 1 to write
                ld      d,a
                call    slot0_access
                ret     c
                ld      a,d
        ENDIF
                push    hl
                ld      d,a             ; D = slot ID
                push    de
                and     a               ; expanded slot?
                di
                call    m,select_subslot
                pop     bc              ; B = slot ID, C = data
                pop     hl
                push    de              ; D = slot ID, E = saved SSL
                ld      e,c             ; E = data
                call    slt_select
                call    wrprim
                jr      slt_end

        IF MODEL_MSX = MODEL_MSXTR
; The part of slot0_access that runs while page 0 is another subslot's. It has
; to be in page 1: BASIC puts it there.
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

; A turbo R's main ROM is in slot 0-0. Reading or writing page 0 of 0-1, 0-2 or
; 0-3 takes this code away, so the access itself is made from page 1.
; Input:   D  = slot ID, bit 6 set to write; HL = address; E = value to write
; Output:  CF = 0: another slot or page, nothing done; else E = value read
; Changes: AF; BC and D when CF = 1
slot0_access:
                ld      a,h
                and     $C0
                ret     nz              ; not page 0
                ld      a,d
                and     $83
                xor     $80
                ret     nz              ; not an expanded slot 0
                ld      a,d
                and     $0C
                ret     z               ; subslot 0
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
slot0_end:
                ld      a,c
                ld      (SSL_REGS),a
                ld      a,b
                out     (PSL_STAT),a
                scf
                ret
        ENDIF

;-------------------------------------
; $001C CALSLT
; Function : Executes inter-slot call.
; Input    : IY - High byte with input for A in RDSLT
;            IX - The address that will be called
; Remark   : Variables can never be given in alternative registers
;            of the Z-80 or IX and IY

calslt:
                ex      af,af'
                exx

; Select secondary slot of target:
; Note: This approach fails if target is in page 0 of slot 0.1, 0.2 or 0.3. A
; turbo R calls the main ROM then, and switches nothing.
                di
                push    iy
                pop     af              ; A = slot ID: E000SSPP
                push    ix
                pop     hl              ; HL = address to call
                ld      d,a             ; D = slot ID
        IF MODEL_MSX = MODEL_MSXTR
                and     $03
                ld      l,a
                ld      a,h
                and     $C0
                or      l
                jr      nz,calslt_other ; not page 0 of slot 0
                ex      af,af'
                exx
                jp      (ix)
calslt_other:
                ld      a,d
        ENDIF
                and     a               ; expanded slot?
                jp      p,calslt_prim
                ; The frame under the target is the references': 3 words (the
                ; caller's return, PSL, CLPRIM's call), 7 for an expanded slot.
                call    select_subslot
                push    de              ; D = slot ID, E = saved SSL
                push    de              ; two pad words
                push    de
                ld      hl,calslt_restore
                push    hl
calslt_prim:

; Calculate primary slot select value:
                ld      a,d             ; A = slot ID: E000SSPP
                and     $03
                ld      b,a             ; B = primary slot
                ld      c,$FC           ; C = mask
                ; Calculate page that contains call address.
                push    ix
                pop     af              ; A = high byte call address
                rlca
                rlca
                and     $03             ; A = page
                ; Shift B and C page*2 positions to the left.
                add     a,a
                jr      z,calslt_sh2
calslt_sh1:
                rlc     b
                rlc     c
                dec     a
                jr      nz,calslt_sh1
calslt_sh2:

; Select primary slot of target and perform call:
                in      a,(PSL_STAT)
                push    af
                and     c               ; C = mask (shifted)
                or      b               ; B = primary slot (shifted)
                exx
                jp      clprim

calslt_restore:
                ex      af,af'
                exx

; Restore secondary slot, with interrupts off while page 3 is switched;
; afterwards the interrupt state is the target's.
                pop     de              ; the pad words
                pop     de
                pop     de              ; D = slot ID, E = saved SSL
                ld      a,i             ; P/V: the target's interrupt state
                jp      pe,calslt_iff
                ld      a,i             ; again: an NMOS Z80 reads P/V 0 when
calslt_iff:                             ; an interrupt comes during LD A,I
                di
                call    restore_subslot
                call    pe,ei_ret
                ex      af,af'
                exx
                ret

;-------------------------------------
; $0024 ENASLT
; Selects a slot in the page specified by an address.
; Input:   A  = slot ID: ExxxSSPP
;               E  = expanded flag
;               SS = secondary slot number (only if expanded)
;               PP = primary slot number
;          HL = address inside the page to change
; Output:  Interrupts disabled.
; Changes: AF, BC, DE

enaslt:

; A=(A >> 6)&0x3
                di
                push    hl

                ld      l,a             ; L = ExxxSSPP

                and     $03             ; A = 000000PP
                ld      b,a
                ld      a,$AB
psl_dup_lp:
                add     a,$55
                dec     b
                jp      p,psl_dup_lp

                ld      d,a             ; D = PP PP PP PP

                ld      a,h
                rlca
                rlca
                and     $03

                ld      h,a             ; H = page number (0-3)

                ld      b,a

                ld      a,$C0
page_msk_lp:
                rlca
                rlca
                dec     b
                jp      p,page_msk_lp

                ld      e,a             ; E = page mask (00 00 00 11 << page)
                cpl
                ld      c,a             ; C = page mask complement

                ld      a,d
                and     e
                ld      b,a             ; B = 00 00 00 PP << page

                ld      a,l
                and     a
                jp      p,chg_psl

;SSL-Change
                rrca
                rrca
                and     $03             ; A = 000000SS

                push    hl
                push    bc

                ld      b,a
                ld      a,$AB
ssl_dup_lp:
                add     a,$55
                dec     b
                jp      p,ssl_dup_lp

                and     e
                ld      b,a             ; B = 00 00 00 SS << page

                ld      a,d
                and     $C0
                ld      h,a

                in      a,(PSL_STAT)
                ld      l,a
                and     $C0
                or      h
                out     (PSL_STAT),a

                ld      a,(SSL_REGS)
                cpl
                and     c               ; preserve other pages
                or      b
                ld      c,a
                ld      (SSL_REGS),a

                ld      a,l
                out     (PSL_STAT),a

                ; (SLTTBL + PP) <- RegC

                ld      hl,SLTTBL

                ld      a,d
                and     $03             ; A = 000000PP

                add     a,l
                ld      l,a             ; L = L + A

                ld      a,h
                adc     a,0
                ld      h,a             ; H = H + Cy

                ld      a,c
                ld      (hl),a

                pop     bc
                pop     hl

chg_psl:
                in      a,(PSL_STAT)
                and     c
                or      b
                out     (PSL_STAT),a

                pop     hl
                ret

;--------------------------------
; Select subslot.
; Input:   A  = slot ID: E000SSPP
;          HL = address which specifies page to select
;               (actually, only the highest 2 bits of H are relevant)
; Output:  D  = slot ID (same as input)
;          E  = original value of secondary slot select register
;          SLTTBL[slot] = new value of secondary slot select register
; Changes: AF, HL, BC
; Note:    Interrupts must be disabled before calling this routine.
select_subslot:
                ; Select primary slot of target in page 3.
                ; Note: Stack is unavailable until primary slot is restored.
                ld      d,a             ; D = E000SSPP
                rrca
                rrca
                ld      e,a             ; E = PPE000SS
                and     $C0
                ld      l,a             ; L = PP000000
                in      a,(PSL_STAT)
                ld      c,a             ; C = saved PSL
                and     $3F
                or      l
                out     (PSL_STAT),a
                ; Shift mask and subslot according to page.
                ld      a,e             ; A = PPE000SS
                and     $03
                ld      l,a             ; L = subslot
                ld      a,h             ; A = high byte of address
                ld      h,$03           ; H = mask
                jr      select_subslot_next
select_subslot_lp:
                add     hl,hl           ; Shift 2 bits to the left.
                add     hl,hl
select_subslot_next:
                sub     $40             ; Subtract 1 page.
                jr      nc,select_subslot_lp
                ld      a,h
                cpl
                ld      h,a
                ; Select secondary slot of target.
                ld      a,(SSL_REGS)
                cpl
                ld      e,a             ; E = saved SSL
                and     h               ; H = mask (shifted)
                or      l               ; L = subslot (shifted)
                ld      (SSL_REGS),a
                ld      l,a             ; L = value written to SSL_REGS
                ; Restore original primary slot in page 3.
                ld      a,c
                out     (PSL_STAT),a
                ; Update SLTTBL.
                ld      a,d
                and     $03             ; A = 000000PP
                ld      b,l             ; B = value written to SSL_REGS
                ld      hl,SLTTBL       ; (SLTTBL+3 is in the same 256 bytes)
                add     a,l
                ld      l,a
                ld      (hl),b
                ret

;--------------------------------
; Restore subslot, companion routine to select_subslot.
; Input:   D  = slot ID: E000SSPP
;          E  = original value of secondary slot select register
; Output:  SLTTBL[slot] = original value of secondary slot select register
;          B  = PSL, C = PP000000
;          Does nothing for a slot that is not expanded.
; Changes: HL, BC
; Note:    Interrupts must be disabled before calling this routine.
restore_subslot:
                push    af
                bit     7,d             ; expanded slot?
                jr      z,restore_subslot_end
                ; Select primary slot of target in page 3.
                ; Note: Stack is unavailable until primary slot is restored.
                ld      a,d
                rrca
                rrca
                and     $C0
                ld      c,a             ; C = PP000000
                in      a,(PSL_STAT)
                ld      b,a             ; B = saved PSL
                and     $3F
                or      c
                out     (PSL_STAT),a
                ; Restore secondary slot.
                ld      a,e
                ld      (SSL_REGS),a
                ; Restore original primary slot in page 3.
                ld      a,b
                out     (PSL_STAT),a
                ; Update SLTTBL.
                ld      a,d
                and     $03             ; A = 000000PP
                ld      hl,SLTTBL       ; (SLTTBL+3 is in the same 256 bytes)
                add     a,l
                ld      l,a
                ld      (hl),e
restore_subslot_end:
                pop     af
                ret

;--------------------------------

m_rdprim:
                out     (PSL_STAT),a
                ld      e,(hl)
                jr      m_wrprm1
m_wrprim:
                out     (PSL_STAT),a
                ld      (hl),e
m_wrprm1:
                ld      a,d
                out     (PSL_STAT),a
                ret
m_clprim:
                out     (PSL_STAT),a
                ex      af,af'
                call    cl_jp
                ex      af,af'
                pop     af
                out     (PSL_STAT),a
                ex      af,af'
                ret
m_cl_jp:
                jp      (ix)
m_prim_end:
                nop

rdprim:         equ     $F380
wrprim:         equ     rdprim+(m_wrprim-m_rdprim)
clprim:         equ     rdprim+(m_clprim-m_rdprim)
cl_jp:          equ     rdprim+(m_cl_jp-m_rdprim)

; vim:ts=8:expandtab:filetype=z8a:syntax=z8a:
