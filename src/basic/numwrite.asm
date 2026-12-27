; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; numwrite.asm -- a number's text, the second half: its rounded digits written from right to left (basic/numtext.asm).
;
; CLEAN-ROOM: own design, checked by evidence/usingmany_probe.out.

; D = the digits in front of the point, E = the digits there are, B and C the columns.
nf_write:
                ld      hl,NF_END
                ld      (hl),0
                ld      a,(NF_FORM)
                bit     2,a
                jr      z,nf_front
                call    nf_sign
                dec     hl
                ld      (hl),a
nf_front:
                ld      a,(NF_FORM)
                rra
                jr      nc,nf_edge
                push    bc
                ld      c,'+'
                ld      a,(NF_EXP)
                or      a
                jp      p,nf_exppos
                neg
                ld      c,'-'
nf_exppos:
                ld      b,'0'-1
nf_tens:
                inc     b
                sub     10
                jr      nc,nf_tens
                add     a,'0'+10
                dec     hl
                ld      (hl),a
                dec     hl
                ld      (hl),b
                dec     hl
                ld      (hl),c
                dec     hl
                ld      (hl),'E'
                pop     bc
nf_edge:
                ld      a,l
                sub     b
                sub     c
                ld      b,a                     ; B = where the field begins
                ld      a,(NF_FORM)
                rla
                jr      c,nf_places
                ld      b,$FF                   ; as PRINT: nowhere
nf_places:
                ld      a,c
                or      a
                jr      z,nf_whole
                dec     c
                jr      z,nf_dot
                ld      a,c
                add     a,d
                ld      d,a
nf_placelp:
                call    nf_put
                dec     c
                jr      nz,nf_placelp
                inc     c                       ; C = 1: a 0 in front of the point only if there is room
nf_dot:
                dec     hl
                ld      (hl),'.'
nf_whole:
                ld      a,d
                dec     a
                jp      m,nf_none
nf_three:
                ld      c,3
nf_wholelp:
                call    nf_put
                ld      a,d
                or      a
                jr      z,nf_wholeend
                dec     c
                jr      nz,nf_wholelp
                ld      a,(NF_FORM)
                and     $41                     ; commas, but not with an exponent
                cp      $40
                jr      nz,nf_three
                dec     hl
                ld      (hl),','
                jr      nf_three
nf_none:
                ld      a,c
                or      a
                jr      nz,nf_lead
                dec     hl
                ld      (hl),'0'
nf_wholeend:
                ld      c,0
nf_lead:                                        ; E = the sign in front, D = the `$`, 0 for none
                ld      de,0
                ld      a,(NF_FORM)
                bit     4,a
                jr      z,nf_nodollar
                ld      d,PU_CURRENCY
nf_nodollar:
                bit     2,a
                jr      nz,nf_zero
                rla
                call    nf_sign                 ; (keeps CF: a format)
                jr      nc,nf_setsign
                cp      ' '
                jr      z,nf_zero
nf_setsign:
                ld      e,a
nf_zero:
                dec     c
                jr      nz,nf_nozero
                ld      a,l
                dec     a
                inc     d
                dec     d
                jr      z,nf_zero1
                dec     a
nf_zero1:
                inc     e
                dec     e
                jr      z,nf_zero2
                dec     a
nf_zero2:
                cp      b
                jr      c,nf_nozero
                dec     hl
                ld      (hl),'0'
nf_nozero:
                ld      a,d
                call    nf_putnz
                ld      a,e
                call    nf_putnz
                ld      a,(NF_FORM)
                rla
                ret     nc
                bit     6,a                     ; (`**`, one place up)
                ld      c,' '
                jr      z,nf_fill
                ld      c,'*'
nf_fill:
                ld      a,l
                cp      b
                ret     z
                jr      c,nf_over
                ld      a,c
                call    nf_putnz
                jr      nf_fill
nf_over:
                ld      a,'%'
nf_putnz:
                or      a
                ret     z
                dec     hl
                ld      (hl),a
                ret
