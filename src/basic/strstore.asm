; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
;
; strstore.asm -- a string's bytes copied, its temporary dropped, a variable given it.
;
; CLEAN-ROOM: own code, on the published cells (see basic/strmake.asm).

; --- str_copy: HL = a string, DE = where -> its bytes copied, DE behind them.
; str_copy_n: only its first C bytes, C not 0.
str_copy:
                ld      a,(hl)
                or      a
                ret     z
                ld      c,a
str_copy_n:
                ld      b,0
                call    pu_deref_body
                ldir
                ret

; --- zb_frestr: FRESTR ($67D0), for code outside BASIC: VALTYP must be 3, or Type mismatch; DAC+2 = a string's descriptor,
; which goes if it is the newest temporary. Out: HL = the descriptor. Clobbers A, DE.
zb_frestr:
                rst     $28
                jp      nz,err_type
                ld      hl,(DAC+2)
; --- str_drop: HL = a string: if it is the newest temporary, it goes (Z). Clobbers A, DE.
str_drop:
                ld      de,(TEMPPT)
                call    H_FRET
                dec     de
                dec     de
                dec     de
                rst     $20
                ret     nz
                ld      (TEMPPT),hl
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

; --- str_store: HL = a string, DE = a variable's descriptor: the variable gets it. A
; temporary's bytes change owner and are charged once, as on the VG-8020; any other string
; is copied. Clobbers everything.
str_store:
                push    de
                call    str_is_temp
                ld      a,(hl)
                jr      nc,sst_copy
                ld      (hl),0              ; the temporary keeps nothing
                inc     hl
                ld      e,(hl)
                inc     hl
                ld      d,(hl)
                pop     hl
sst_put:                                    ; the string A, DE into HL; HL behind it
                ld      (hl),a
                inc     hl
                ld      (hl),e
                inc     hl
                ld      (hl),d
                inc     hl
                ret
sst_copy:
                push    hl
                call    str_room
                pop     hl
                push    af
                push    de
                call    str_copy
                pop     de
                pop     af
                pop     hl
                jr      sst_put
