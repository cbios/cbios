; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
;
; pubent-coord.inc -- "[STEP](x,y)", at MS-BASIC's own addresses: the MSX2's sub-ROM calls both.
; in: HL = the text; out: BC = x, DE = y, -32768..32767, HL past the ')'; the point is in GXPOS/GYPOS and is the last
; point, GRPACX/GRPACY, from here on: an error further on in the statement leaves it there.
;
; Clean-room: own code; what the two do was measured by calling them on nine machines (evidence/mainentry_probe.out).

; $579C: the first point of LINE, CIRCLE, PAINT and PUT SPRITE. An `@` in front is allowed. At a `-` it is the last point,
; and HL stays there.
; cl_red_op -- + - * / ^ or a comparison of numbers is worked out (cl_red_num, basic/expr.asm): DORES := its number, 0 to 5.
; C = the operator's id: 3 to 7, or $10 on for a comparison.
cl_red_op:
                ld      a,c
                sub     PLUS_TOKEN-GT_TOKEN
                cp      5
                jr      c,cro_set
                ld      a,5
cro_set:
                ld      (DORES),a
                jp      cl_red_num
; exc_tape's CLOSE: HL = the block. The byte given back and the buffer are 0 afterwards, as on the references.
; Evidence: evidence/tapecells_probe.out.
ext_close:
                push    hl
                ld      a,(hl)
                dec     a
                call    nz,cas_ascii_finish ; a file that was written: Ctrl-Z and the last block
                pop     hl
                ld      bc,9
                add     hl,bc               ; the buffer; B = 0 for 256
                call    zero_fill           ; A = 0
                ld      (CASPRV),a
                jp      TAPIOF              ; motor off
; loc_next: parse ONE argument position.
;   out: CF=0 -> A = the argument's byte value (0..255)
;        CF=1 -> the argument was omitted and its comma has been consumed
;   Aborts directly on `Missing operand`, `Type mismatch` and either domain error.
;   HL advances.
;
; It is an ordinary call/ret: every abort resets SP from SAVSTK (raise_error_hl's
; trap arm and fre_abort_low both do), so an error raised from inside a helper
; cannot land back in the caller and error a second time (docs/spec-basic-abort-depth.md
; §4, docs/spec-basic-locarg.md §3.1). `make locarg-acceptance`
; runs every abort class untrapped and reads the whole screen tail to catch that.
loc_next:
                call    req_operand         ; A = (HL); ERR 24 if the argument position is
                                            ; empty (`LOCATE :`, `LOCATE 5,3,:`)
                cp      ','
                ; An argument position is a byte argument (docs/spec-basic-locarg.md §4).
                jp      nz,eval_byte_arg ; A = E = 0..255 and CF = 0, or raises:
                                            ; ERR 13 string, ERR 6 past int16,
                                            ; ERR 5 outside 0..255
                inc     hl                  ; consume the comma
                scf                         ; CF = 1: omitted
                ret
                ds      $579C - $, $00
coord_first:
                dec     hl
                rst     $10
                cp      '@'
                jr      nz,crf_minus
                rst     $10
crf_minus:
                cp      MINUS_TOKEN
                jr      z,crd_last
                ds      $57AB - $, $00      ; (run through)
; $57AB: the point of PSET and PRESET, and LINE's second one.
parse_coord:
                call    coord_read
                jr      crd_store
crd_last:
                ld      bc,(GRPACX)
                ld      de,(GRPACY)
crd_store:
                ld      (GXPOS),bc
                ld      (GYPOS),de
crd_ac:
                ld      (GRPACX),bc
                ld      (GRPACY),de
                ret
; The same without storing it: POINT's.
coord_read:
                                            ; raise resets SP, as for the x below)
                dec     hl
                rst     $10
                cp      STEP_TOKEN
                push    af                  ; Z: STEP, relative
                jr      nz,pc_open
                rst     $10
pc_open:
                rst     $08
                db      '('
                call    eval_int16_checked      ; DE = x, ERR 6 if > int16 (HL guarded)
                push    de
                rst     $08
                db      ','
                call    eval_int16_checked      ; DE = y
                rst     $08
                db      ')'
                pop     bc                  ; BC = x ; DE = y
                pop     af                  ; ZF = STEP (pushed at pc_flag)
                ret     nz                  ; absolute -> done
                ; --- STEP: add the last-referenced point (HL is the cursor, kept) ---
                push    hl
                call    gr_from_last
                pop     hl
                ret
; (A raise resets SP, so what is pushed here goes with it.)
