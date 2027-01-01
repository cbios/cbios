; Copyright (c) 2027 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; island-1502.asm -- BASIC code in C-BIOS's padding before the routine at $1502 (cbios/src/main.asm: calc_queue_address).
; CLEAN-ROOM: original code, placed in C-BIOS's padding (cbios/src/main.asm places it).

; DRAW and PLAY's parts here
    IF DEFINED MSX2_BASIC
MCL_PART        defl    45
                include "basic/mcl.asm"
    ENDIF
                ds      $1502 - $
