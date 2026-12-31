; The keyboard's tables for C-BIOS
;
; Copyright (c) 2008 Eric Boon.  All rights reserved.
; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; Rows 0-5 without the letters, for the keyboard of this country.
        IF LOCALE_KBD = LOCAL_KBD_US
                include "scancodes_us.asm"
        ENDIF
        IF LOCALE_KBD = LOCAL_KBD_UK
                include "scancodes_uk.asm"
        ENDIF
        IF LOCALE_KBD = LOCAL_KBD_FR
                include "scancodes_fr.asm"
        ENDIF
        IF LOCALE_KBD = LOCAL_KBD_DE
                include "scancodes_de.asm"
        ENDIF
        IF LOCALE_KBD = LOCAL_KBD_JP
                include "scancodes_jp.asm"
        ENDIF

; vim:ts=8:expandtab:filetype=z8a:syntax=z8a:
