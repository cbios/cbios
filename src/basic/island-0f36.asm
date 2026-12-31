; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; island-0f36.asm -- BASIC code in C-BIOS's padding before the CAPS key's routine at $0F36.
; CLEAN-ROOM: original code, placed in C-BIOS's padding (cbios/src/main.asm places it).

; DRAW and PLAY's parts here
    IF NOT DEFINED MSX2_BASIC
CIRCLE_PART     defl    5
                include "basic/circle.asm"
MCL_PART        defl    27
                include "basic/mcl.asm"
MCL_PART        defl    31
                include "basic/mcl.asm"
    ELSE
CIRCLE_PART     defl    7
                include "basic/circle.asm"
MCL_PART        defl    2
                include "basic/mcl.asm"
MCL_PART        defl    31
                include "basic/mcl.asm"
    ENDIF
                ds      $0F36 - $
