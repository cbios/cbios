; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
;
; pubent-math.inc -- the bodies of MS-BASIC's math-pack entries a disk ROM calls directly
; A disk ROM runs in page 1 and calls these in page 0 with a plain `call`, so every body is page 0.
; CLEAN-ROOM: own code over basic/dacmath.asm; each contract is measured black box on the
; reference (inputs in DAC / ARG / VALTYP / BC:DE, outputs read back; evidence/mathpack_bb.py,
; evidence/AE_nmscalbas_ref.out).

; DADD ($269A; the jump there is C-BIOS's dadd_slot, cbios/src/inlin.asm): DAC := DAC + ARG, both doubles; VALTYP 8.
; The NMS 1200's LOF and LOC call it.
ms_dadd:
                call    dac_dbl
                jp      fp_add

; $325C: DAC (a single) times the single in BC:DE; DAC := the double product, VALTYP 8. The operand
; goes to ARG as the reference leaves it: C, B, E, D, then zeros (BC:DE widened to a double).
ms_smul:
                ld      (ARG),bc
                ld      (ARG+2),de
                ld      hl,0
                ld      (ARG+4),hl
                ld      (ARG+6),hl
                call    dac_dbl
                jp      fp_mul

; FRCINT ($2F8A; the jump there is in basic/str-engine.asm): DAC, of any type, to an integer in DAC+2 and HL, cut towards 0; VALTYP 2.
; Outside -32768 to 32767: Overflow; a string: Type mismatch. Evidence: evidence/frcint_probe.py.
ms_frcint:
                rst     $28
                ld      hl,(DAC+2)
                jp      m,makint
                jp      z,err_type
                ld      c,0
                call    fac_to_int_num
                ex      de,hl
                jp      makint

; ms_todbl sits in basic/main.asm, before the $4000 header, for room.
