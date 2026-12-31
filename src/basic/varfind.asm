; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
;
; varfind.asm -- finding and making variables, and getypr (the published BIOS GETYPR entry).
; LAST in the low region, after every low-region pin (basic/main.asm), so no label moves.
;
; The variables lie between VARTAB and ARYTAB, the arrays between ARYTAB and STREND, and everything from
; STREND up to the machine stack is free. There is no end marker. See docs/concepts/variables.md.
; CLEAN-ROOM: own-design (basic/PROVENANCE.md); the layout is measured by PEEKing a variable table
; (evidence/vartab_run.out).

; --- var_find_typed: BC = the name, (FACTYP) = the type (2 / 3 / 4 / 8) ------
; out: CF and HL = the entry, or no carry: there is none. Never makes one: reading an unset variable
; must not create it. A formal of the running FN call hides the variable of the same name and type.
; Not found: HL = the variables' end. Keeps BC, IX. Clobbers A, DE, HL.
var_find_typed:
                ld      hl,(PRMLEN)
                ld      de,PARM1
                add     hl,de
                ex      de,hl
                call    vt_find             ; empty when no FN call is running
                sbc     a,a
                neg                         ; (CF stays)
                ld      (PRMFLG),a          ; 1: a formal, the published switch as the references leave it
                ret     c
                ld      hl,(VARTAB)
                ld      de,(ARYTAB)
                include "basic/varwalk.inc"

; --- var_alloc_or_find: the same, but a missing variable is made, with the value 0 ---
; out: CF and HL = the entry. No room raises Out of memory with nothing changed.
; Keeps BC, IX. Clobbers A, DE, HL.
; Evidence: evidence/edges_rank.py@75c35e018.
var_alloc_or_find:
                call    var_find_typed
                ret     c
                push    bc
                ld      a,(FACTYP)
                add     a,3
                ld      c,a
                ld      b,0
                ld      a,low (-STK_SCALAR_RESERVE) ; HL is at the variables' end
                call    var_room            ; the arrays move up
                push    hl
                add     hl,bc
                ld      (ARYTAB),hl
                pop     hl
                pop     bc
; var_head: HL = an entry, BC = the name, (FACTYP) = the type -> written. CF set, HL = its value; BC, DE kept.
var_head:
                ld      a,(FACTYP)
                ld      (hl),a
                inc     hl
                ld      (hl),b
                inc     hl
                ld      (hl),c
                inc     hl
                scf
                ret

    IF DEFINED MSX2_BASIC
; getypr -- RST 28h, the published MSX BIOS GETYPR: the type of the value in DAC (VALTYP,
; $F663 = FACTYP) in the FLAGS: integer M, string Z, single PO, double NC. Measured on the VG-8020 and CF-3300
; alike through a USR routine (evidence/getypr_probe.py@75c35e018 -> getypr_run.out): F = $AD / $01 / $04
; for an integer / single / double, which the classic `cp 8 / sub 3 / or a / scf` below gives;
; C-BIOS's $0028 gave $42 / $02 / $02.
getypr:
                ld      a,(FACTYP)
                cp      8
                jr      nc,gty_dbl          ; a double: NC
                sub     3                   ; 2 -> $FF (M), 3 -> 0 (Z), 4 -> 1 (PO)
                or      a
                scf
                ret
gty_dbl:
                sub     3
                or      a                   ; 8 -> 5 (PE), NC
                ret
; $0B98, which programs made from BASIC call: HL = the place in video memory of row L, column H, counted from 1.
; Evidence: evidence/cartentry_probe.py.
; DRAW and PLAY's parts here
    IF DEFINED MSX2_BASIC
MCL_PART        defl    13
                include "basic/mcl.asm"
    ENDIF
                ds      $0B98 - $, $00
                jp      curs2hl_at
    ENDIF
; --- var_room: open BC bytes (at least 2) at HL, between VARTAB and STREND ---
; Everything from HL up to STREND moves up and the opening is filled with zeros. HL and BC are kept.
; The end must stay a number of bytes below the machine stack, or Out of memory is raised with nothing changed: A = the low
; byte of minus that number. Interrupts stay on.
var_room:
                push    bc
                push    hl
                ld      hl,(STREND)
                add     hl,bc
vr_full:
                jp      c,out_of_memory
                ex      de,hl               ; DE = the new end
                ld      h,$FF
                ld      l,a
                add     hl,sp
                rst     $20
                jr      c,vr_full
                ld      hl,(STREND)
                ld      (STREND),de
                pop     bc
                push    bc                  ; BC = the opening
                push    hl
                sbc     hl,bc               ; (no carry: the RST found room)
                ld      b,h
                ld      c,l                 ; BC = the bytes to move
                pop     hl
                jr      z,vr_zero           ; (none: the difference was 0)
                dec     hl
                dec     de
                lddr
vr_zero:
                pop     hl
                ld      (hl),b              ; (BC = 0)
                pop     bc
                push    hl
                push    bc
                ld      d,h
                ld      e,l
                inc     de
                dec     bc
                ldir
                pop     bc
                pop     hl
                ret

; ary_find: BC = the name, (FACTYP) = the type -> CF and HL = the array, or no carry: there is none.
; Keeps BC, IX. Clobbers A, DE, HL.
ary_find:
                ld      hl,(ARYTAB)
aryf_lp:
                ld      de,(STREND)
                rst     $20
                ret     nc
                ld      a,(FACTYP)
                cp      (hl)
                inc     hl                  ; (keeps the flags)
                jr      nz,aryf_next
                ld      a,(hl)
                cp      b
                jr      nz,aryf_next
                inc     hl
                ld      a,(hl)
                dec     hl
                cp      c
                jr      nz,aryf_next
                dec     hl
                scf
                ret
aryf_next:                                  ; HL = the array + 1
                inc     hl
                inc     hl
                call    ary_after
                jr      aryf_lp
; ary_after: HL = an array's length field -> HL = the first byte after that array. Clobbers DE.
ary_after:
                ld      e,(hl)
                inc     hl
                ld      d,(hl)
                inc     hl
                add     hl,de
                ret

    IF NOT DEFINED MSX2_BASIC
; getypr -- RST 28h, the published MSX BIOS GETYPR: the type of the value in DAC (VALTYP,
; $F663 = FACTYP) in the FLAGS: integer M, string Z, single PO, double NC. Measured on the VG-8020 and CF-3300
; alike through a USR routine (evidence/getypr_probe.py@75c35e018 -> getypr_run.out): F = $AD / $01 / $04
; for an integer / single / double, which the classic `cp 8 / sub 3 / or a / scf` below gives;
; C-BIOS's $0028 gave $42 / $02 / $02.
getypr:
                ld      a,(FACTYP)
                cp      8
                jr      nc,gty_dbl          ; a double: NC
                sub     3                   ; 2 -> $FF (M), 3 -> 0 (Z), 4 -> 1 (PO)
                or      a
                scf
                ret
gty_dbl:
                sub     3
                or      a                   ; 8 -> 5 (PE), NC
                ret
; $0BF2, which programs made from BASIC call: HL = the place in video memory of row L, column H, counted from 1.
; Evidence: evidence/cartentry_probe.py.
; DRAW and PLAY's parts here
    IF NOT DEFINED MSX2_BASIC
MCL_PART        defl    37
                include "basic/mcl.asm"
    ENDIF
                ds      $0BF2 - $, $00
                jp      curs2hl_at
    ENDIF
