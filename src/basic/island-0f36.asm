; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; island-0f36.asm -- BASIC code in C-BIOS's padding before the CAPS key's routine at $0F36.
; CLEAN-ROOM: original code, placed in C-BIOS's padding (cbios/src/main.asm places it).

; DRAW and PLAY's parts here
    IF NOT DEFINED MSX2_BASIC
SCREEN_PART     defl    1
                include "basic/screenmsx1.asm"
MCL_PART        defl    31
                include "basic/mcl.asm"
    ELSE
MCL_PART        defl    46
                include "basic/mcl.asm"
CIRCLE_PART     defl    4
                include "basic/circle.asm"
MCL_PART        defl    43
                include "basic/mcl.asm"
    ENDIF
                ds      $0F36 - $
