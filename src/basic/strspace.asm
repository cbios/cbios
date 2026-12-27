; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
;
; strspace.asm -- collecting the string space: every string in use moves up against the top, the free bytes end up below them.
;
; A string's bytes carry no length or owner: its descriptor, [length][address], is the only thing that knows them. So the strings
; are moved one at a time, the highest first, and each time all descriptors are read to find the next one down. That is quadratic, as
; it is on the VG-8020, and takes no memory. Evidence: evidence/gcwalk_probe.out.
; A descriptor counts when its bytes lie above STKTOP: a literal, a DATA item and a FIELDed variable have theirs elsewhere.
;
; CLEAN-ROOM: own code; the times are measured, and the cells are published (TEMP9 is MS-BASIC's own for this).

; --- str_gc: FRETOP as high as it can be. Clobbers everything but IY. Runs with interrupts on, in page 0.
; BC = the lowest string that has been moved, where it was; DE = the highest one found below that, IX = its descriptor's end.
str_gc:
                ld      hl,(MEMSIZ)
                ld      (FRETOP),hl
                inc     hl
sgc_next:
                ld      b,h
                ld      c,l
                ld      hl,(TEMPPT)
                ld      (TEMP9),hl
                ; The word at $39AE is PLAY's address in the reference's table of statements. Color Tochika and
                ; Color Midway fetch it and jump there. Here it is the operand of a load without effect.
    IF $ > $39AD
                db      PLAY_WORD_39AE_OVERRUN__MOVE_CODE_FROM_BEFORE_SGC_NEXT
    ENDIF
                ds      $39AD - $, $00              ; run through
                ld      de,$73E5
                ld      de,(STKTOP)
                ld      hl,TEMPPOOL
                call    sgc_run
                ld      hl,(ARYTAB)
                ld      (TEMP9),hl
                ld      hl,(VARTAB)
                call    sgc_vars
                ; the arguments of the FN calls that run
                ld      hl,PRMSTK
sgc_fn:                                     ; HL = a call's block: [the next one:2][its length:2][the formals]
                push    hl
                inc     hl
                inc     hl
                ld      a,(hl)
                inc     hl
                inc     hl
                push    hl
                add     a,l
                ld      l,a
                jr      nc,sgc_fnend
                inc     h
sgc_fnend:
                ld      (TEMP9),hl
                pop     hl
                call    sgc_vars
                pop     hl
                ld      a,(hl)
                inc     hl
                ld      h,(hl)
                ld      l,a
                or      h
                jr      nz,sgc_fn
                ld      hl,(ARYTAB)
sgc_array:
                push    de
                ld      de,(STREND)
                rst     $20
                jr      nc,sgc_move
                ld      a,(hl)
                inc     hl
                inc     hl
                inc     hl
                ld      e,(hl)
                inc     hl
                ld      d,(hl)
                inc     hl
                push    hl
                add     hl,de
                ld      (TEMP9),hl          ; the next array
                pop     hl
                ld      e,(hl)              ; the number of dimensions, 2 bytes each
                ld      d,0
                inc     hl
                add     hl,de
                add     hl,de
                pop     de
                cp      3
                call    z,sgc_run
                ld      hl,(TEMP9)
                jr      sgc_array
sgc_move:
                pop     de
                ld      hl,(STKTOP)
                rst     $20
                ret     z                   ; none was found: done
                push    de                  ; [the string]
                ld      c,(ix-2)
                ld      b,0
                ex      de,hl
                add     hl,bc
                dec     hl
                ld      de,(FRETOP)
                lddr
                ld      (FRETOP),de
                inc     de
                ld      (ix-1),e
                ld      (ix+0),d
                pop     hl
                jp      sgc_next

; --- sgc_vars: the strings of the variables from HL up to (TEMP9). --- sgc_run: of the descriptors from HL up to there.
sgcv_other:
                add     a,l
                ld      l,a
                jr      nc,sgc_vars
                inc     h
sgc_vars:
                ld      a,(TEMP9)
                cp      l
                jr      nz,sgcv_one
                ld      a,(TEMP9+1)
                cp      h
                ret     z
sgcv_one:
                ld      a,(hl)              ; the type, which is the value's size
                inc     hl
                inc     hl
                inc     hl
                cp      3
                jr      nz,sgcv_other
                call    sgc_see
                jr      sgc_vars
sgc_run:
                ld      a,(TEMP9)
                cp      l
                jr      nz,sgcr_one
                ld      a,(TEMP9+1)
                cp      h
                ret     z
sgcr_one:
                call    sgc_see
                jr      sgc_run
; HL = a descriptor: if its bytes lie between DE and BC it is the best so far. HL ends behind it.
sgc_see:
                ld      a,(hl)
                inc     hl
                or      a
                ld      a,(hl)
                inc     hl
                jr      z,sgcs_next          ; an empty one has no bytes
                push    hl
                ld      h,(hl)
                ld      l,a
                rst     $20
                jr      c,sgcs_no
                push    hl
                or      a
                sbc     hl,bc
                pop     hl
                jr      nc,sgcs_no
                ex      de,hl
                pop     ix
                push    ix
sgcs_no:
                pop     hl
sgcs_next:
                inc     hl
                ret
