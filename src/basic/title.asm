; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; title.asm -- the header at the top of the screen before the first prompt, in the layout of MSX-BASIC's: the version, the licence
; where that has its copyright, and the free memory. No new line behind it: the prompt and a disk ROM's line begin with one.
; CLEAN-ROOM: the text is our own, no text of a reference ROM; see basic/PROVENANCE.md.

    IF NOT DEFINED MSX2_BASIC
show_title:                                 ; HL = banner_text
                call    print_string
    ELSE
show_free:                                  ; C-BIOS's SETSCR has printed the first two lines (cbios/src/basic_sub.asm)
    ENDIF
    IF NOT DEFINED NO_FREE_LINE
                ld      hl,-11
                ld      de,(SAVSTK)
                add     hl,de               ; CF set
                ld      de,(STREND)
                sbc     hl,de               ; what FRE(0) says at the prompt: its evaluation takes 12 bytes of the stack
                call    ln_div_entry
                ld      hl,free_text
                jp      print_string
    ENDIF
    IF NOT DEFINED MSX2_BASIC
banner_text:
                db      "C-BIOS BASIC version 1.0",13,10
                db      "Free software, BSD licence",13,10,0
    ENDIF
