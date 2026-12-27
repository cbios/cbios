; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; island-0b18.asm -- island 3: BASIC code in C-BIOS's padding before its ISR tail pin at $0D01.
; CLEAN-ROOM: original code, placed in C-BIOS's padding (cbios/src/main.asm places it).

    IF DEFINED MSX2_BASIC                   ; C-BIOS's MSX2 code ends earlier
                include "basic/linefill.asm"
                include "basic/lineseg.asm"
    ENDIF
; DRAW and PLAY's parts here
MCL_PART        defl    46
                include "basic/mcl.asm"
    IF NOT DEFINED MSX2_BASIC
MCL_PART        defl    24
                include "basic/mcl.asm"
MCL_PART        defl    42
                include "basic/mcl.asm"
    ELSE
MCL_PART        defl    25
                include "basic/mcl.asm"
MCL_PART        defl    53                      ; it runs on into this
                include "basic/mcl.asm"
MCL_PART        defl    49
                include "basic/mcl.asm"
    IF MODEL_MSX = MODEL_MSXTR
                include "inlin_take.asm"  ; the line editor's
    ENDIF
    ENDIF
; The tokeniser (basic/tokenise.asm) at a character that is no letter, digit or mark of BASIC's: from 128 on it is left out of
; the line, and so is a graphic character of two codes, 1 and the next. In quotes, REM and DATA they stay.
; Evidence: evidence/tokraw_probe.out.
tk_raw:
                add     a,a
                jr      c,tk_drop
                jp      tk_plain
tk_pair:                                    ; A = 0, HL at the 1
                inc     hl
                or      (hl)
                jr      z,tk_next           ; the line's end
tk_drop:
                inc     hl
tk_next:
                jp      tk_loop

                ds      $0B18 - $          ; the island's start: the addresses the layout was measured on

; C-BIOS src/main.asm pads `ds $0D01 - $` from the code before it up to its
; pinned compat ISR-exit tail at $0D01 ("Hacker" jumps to $0D02, Star Force calls
; $0D0E). The island starts at $0B18, where the layout was measured; C-BIOS's code
; ends below it.
; The pad is C-BIOS's deliberate "wrong jumper" slide (src/main.asm, "put RET
; instruction there"): with the island filled, only a stray jump into the bytes
; after the table still slides to the RET at $0D01. No published contract names those addresses.

; A self-contained page-0 file, entered by `call` only and ending in a transfer.
                include "basic/varfind.asm"
; DRAW and PLAY's parts here
    IF NOT DEFINED MSX2_BASIC
MCL_PART        defl    31
                include "basic/mcl.asm"
MCL_PART        defl    39
                include "basic/mcl.asm"
    ELSE
MCL_PART        defl    45
                include "basic/mcl.asm"
    ENDIF
                ds      $0C00 - $           ; a page of its own
                include "basic/math-coeffs.inc"
    IF $ > $0D01
                db      ISLAND3_OVERRAN_0D01__IT_WOULD_OVERWRITE_CBIOS
    ENDIF
; DRAW and PLAY's parts here
    IF NOT DEFINED MSX2_BASIC
MCL_PART        defl    32
                include "basic/mcl.asm"
    ELSE
MCL_PART        defl    39
                include "basic/mcl.asm"
    ENDIF
