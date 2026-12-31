; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
;
; mschan-len.inc -- EOF, LOF and LOC of the disk file whose block is at HL, by A = 4, 6, 8: H.EOF, H.LOF, H.LOC. The handler drops its
; return word and returns to the next: DAC = the value (EOF -1 or 0, VALTYP 2; LOF and LOC doubles, VALTYP 8).
; Included by basic/field.asm, in the pad in front of a pin.
; CLEAN-ROOM: own code; the hooks' frames are this project's measurements (docs/archive/disk/disk-basic-hooks.md).

din_out:
                ei
                ret
