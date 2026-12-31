; The keyboard's tables for C-BIOS
;
; Copyright (c) 2008 Eric Boon.  All rights reserved.
; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

        IF KEY_ACCENTS
                include "scancodes_accents.asm"
        ENDIF
; the last rows are not locale specific
scode_tbl_otherkeys:
                db              $1B,$09,$03,$08,$18,$0D ;07: SELECT is $18; F4 and F5 are before them
                db      $20,$0B,$12,$7F,$1D,$1E,$1F,$1C ;08
                db      "*+/01234"                      ;09
                db      "56789-,."                      ;0a

; vim:ts=8:expandtab:filetype=z8a:syntax=z8a:
