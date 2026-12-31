; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
;
; pubent-ptrget.inc -- PTRGET ($5EA4) and ex_beep (the BEEP statement), which fills the pad in front of it
; Included at the one source point where the fixed address falls; the code in front of the entry fills its pad.
; CLEAN-ROOM: own code; the entry's address and contract are the MSX2 Technical Handbook's (App. 2).

; ms_docnv -- MS-BASIC's $517A: DAC to the type in A (2, 4 or 8). A and HL kept. A string: Type mismatch.
ms_docnv:
                push    hl
                push    af
                ld      de,(DAC+2)          ; an integer's value, for the conversions
                cp      4
                jr      z,mdc_sng
                jr      nc,mdc_dbl
                call    fac_to_int_strict
                ex      de,hl
                call    ms_makint
                jr      mdc_end
mdc_sng:
                call    fac_to_sng
                jr      mdc_end
mdc_dbl:
                call    fac_to_dbl
mdc_end:
                pop     af
                pop     hl
                ret
; (ms_docnv belongs with basic/pubent-frcsng.inc; it sits here for room.)

; vsf_float_coerce: var_store_fac's (basic/vars.asm) coercion of FAC to a single
; (A = 4) or double (A = 8) target; here where there is room. Out: FAC packed in
; the target's type, FACTYP the target's, DE its int16 value; an Overflow is raised.
; A FAC whose exponent is 0 (the value 0; exponent byte 0 or &H80) with digit
; bytes in it keeps them and its sign bit, as the VG-8020's LET does: a single
; stored into a double is its 4 bytes and four zero bytes, a double stored into a
; single its digits rounded half up to 6 (evidence/KMA_run1.out, KMA FX 115, 116;
; KTR FY 6; KMC DCV 26, 27).
vsf_float_coerce:
                ld      b,a                 ; B := target type
                ld      a,(FACTYP)
                cp      2
                jr      z,vfc_typed         ; an integer: by its value
                ld      c,a                 ; C := FAC's type
                ld      a,(FAC)
                and     $7F
                jr      z,vfc_exp0          ; exponent 0, either sign
vfc_typed:
                ld      a,b
                cp      4
                jp      z,vfc_single
                rst     $28
                ret     nc                   ; a double already
                jp      fac_to_dbl
vfc_single      equ     fac_to_sng
vfc_exp0:
                ld      a,b
                ld      (FACTYP),a
                ld      de,0                ; the value is 0
                cp      c
                ret     z                   ; the same type: the bytes as they are
                cp      4
                jp      z,sng_round         ; double -> single
                xor     a                   ; single -> double: four zero bytes
                ld      hl,FAC+4
                ld      b,4
vfc_zlp:        ld      (hl),a
                inc     hl
                djnz    vfc_zlp
                ret

                include "basic/number.asm"
; PTRGET ($5EA4), MS-BASIC's "find a variable" (MSX2 Technical Handbook, App. 2), for code outside BASIC: HL =
; the variable's name. Body: zb_ptrget (basic/field.asm).
; With SUBFLG = 1: the whole array of that name, no brackets read. BC = its number of dimensions (a word for each and the
; values follow), DE = the bytes from there on; no such array: Illegal function call. Measured on nine machines
; (evidence/mainentry_probe.out).
ptrget_array:
                ld      (SUBFLG),a          ; 0
                call    req_letter
                call    var_name_key
                push    hl
                call    ary_find
                jp      nc,err_illegal
                inc     hl
                inc     hl
                inc     hl
                ld      e,(hl)
                inc     hl
                ld      d,(hl)
                inc     hl
                ld      b,h
                ld      c,l
                pop     hl
                ret
; --- str_is_temp: CF iff HL is a temporary. Clobbers A, DE.
str_is_temp:
                ld      de,TEMPPOOL
                rst     $20
                ccf
                ret     nc
                ld      de,TEMPBASE
                rst     $20
                ret
free_text:                                  ; basic/title.asm
    IF NOT DEFINED NO_FREE_LINE
                db      " Bytes free",0
    ENDIF
                ds      $5EA4 - $, $00
ptrget_ent:     jp      zb_ptrget           ; fixed address $5EA4
