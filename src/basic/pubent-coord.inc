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
    IF NOT DEFINED MSX2_BASIC
SCREEN_PART     defl    3
                include "basic/screenmsx1.asm"
    ENDIF
; DRAW and PLAY's parts here
    IF NOT DEFINED MSX2_BASIC
MCL_PART        defl    18
                include "basic/mcl.asm"
    ELSE
MCL_PART        defl    1
                include "basic/mcl.asm"
    ENDIF
; rnd_ext -- the file whose block is at HL is open for neither INPUT nor OUTPUT: Bad file mode for a disk's. A cartridge reads and
; writes it, and so do the screens and the printer, as far as they can. Out: A = 0, Z.
; Evidence: evidence/fileflow_probe.out, probes/basic/basic_probe_opengrp.py.
rnd_ext:
                call    blk_dev
                jr      c,rnx_ok
                call    blk_ext
                jp      nc,gp_bfm
rnx_ok:
                xor     a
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
                ld      (GRPACX),bc
                ld      (GYPOS),de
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
                ld      hl,(GRPACX)
                add     hl,bc
                ld      b,h
                ld      c,l                 ; BC = x + GRPACX
                ld      hl,(GRPACY)
                add     hl,de
                ex      de,hl               ; DE = y + GRPACY
                pop     hl
                ret
; (A raise resets SP, so what is pushed here goes with it.)
