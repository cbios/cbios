; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
; CLEAN-ROOM: original code. What the statements do is from the public MSX-BASIC language reference and what the VG-8020 answers
; (docs/keywords/); the BIOS calls are the published ones.
;
; screenmsx1.asm -- the MSX1's SCREEN, COLOR and WIDTH. From the MSX2 on they are the sub-ROM's, part 6 goes there. The parts stand
; in gaps between the fixed entries: the file is included once for each, with SCREEN_PART its number.

    IF SCREEN_PART = 1
; COLOR [text][,background][,border]. The first two take effect together, behind every error the statement can give.
ex_color:
                jp      z,err_missop
                ld      de,(FORCLR)         ; E = the text's colour, D = the background's
                cp      ','
                jr      z,clr_back
                call    clr_eval
                ld      e,a
                ld      a,(hl)
                cp      ','
                jr      nz,clr_end
clr_back:
                rst     $10
                jr      z,clr_set
                cp      ','
                jr      z,clr_border
                call    clr_eval
                ld      d,a
                ld      a,(hl)
                cp      ','
                jr      nz,clr_end
clr_border:
                rst     $10                 ; a comma at the end: Missing operand
                jp      z,err_missop
                call    clr_eval
                ld      (BDRCLR),a
                jr      clr_set             ; `COLOR 3,5,7X` sets all three, then is an error
clr_end:
                call    stmt_must_end       ; `COLOR 3,5X` sets nothing (evidence/before_error.out)
clr_set:
                ld      (FORCLR),de
                ld      a,e
                ld      (ATRBYT),a
                push    hl
                ld      a,(SCRMOD)
                call    CHGCLR
                pop     hl
                ret
    ENDIF

    IF SCREEN_PART = 2
; SCREEN [mode][,[sprites][,[click][,[baud][,printer]]]]
ex_screen:
                call    H_SCRE
                jp      z,err_missop
                cp      ','
                jr      z,scs_sprites
                call    eval_byte_arg
                cp      4
                jr      nc,scs_bad
                push    hl
                call    scr_mode
                pop     hl
scs_sprites:
                call    scs_arg
                jr      c,scs_click
                cp      4                   ; bit 1: 16 x 16, bit 0: twice as big
                jr      nc,scs_bad
                push    hl
                ld      hl,RG1SAV
                xor     (hl)
                and     $03
                xor     (hl)
                ld      (hl),a
                call    CLRSPR              ; writes the register, and clears the sprites
                pop     hl
scs_click:
                call    scs_arg
                jr      c,scs_baud
                ld      (CLIKSW),a
scs_baud:
                call    scs_arg
                jr      c,scs_printer
                dec     a
                cp      2
scs_bad:
                jp      nc,err_illegal
                call    cas_sel
scs_printer:
                call    scs_arg
                ret     c                   ; one more comma: Syntax error
                ld      (NTMSXP),a          ; 0: an MSX printer
                ret
    ENDIF

    IF SCREEN_PART = 3
; The next argument: A = its value, 0 to 255; C-flag: left out. Without a comma the statement is done: not back to it.
scs_arg:
                call    list_next
                jr      nz,scs_done
                call    req_operand
                cp      ','
                scf
                ret     z
                jp      eval_byte_arg       ; (C-flag off)
scs_done:
                pop     af
                ret
    ENDIF

    IF SCREEN_PART = 4
; WIDTH n: 1 to 32 in SCREEN 1, 1 to 40 in every other mode. LINL40 or LINL32, next to each other, keep it for the mode.
; The width in force already: nothing happens, as on the VG-8020.
ex_width:
                jp      z,err_missop
                call    eval_byte_arg       ; E = the width, D = 0
                call    H_WIDT
                ld      bc,LINL40
                ld      d,40
                ld      a,(OLDSCR)          ; the text mode there is, or the last one on a graphics screen
                dec     a
                jr      nz,scw_bound
                inc     bc
                ld      d,32
scw_bound:
                ld      a,e
                dec     a                   ; 0 becomes 255
                cp      d
                jp      nc,err_illegal
                ld      a,(LINLEN)
                cp      e
                ret     z
                push    hl
                ld      a,12
                rst     $18                 ; POS(0) becomes 0 with it, but not on a graphics screen, which ignores it
                ld      a,e
                ld      (LINLEN),a
                ld      (bc),a
                ld      a,12
                rst     $18
                call    scr_zones
                pop     hl
                ret
    ENDIF

    IF SCREEN_PART = 5
; A = a colour, 0 to 15. DE kept.
clr_eval:
                push    de
                call    eval_byte_arg
                pop     de
                cp      16
                ret     c
                jp      err_illegal
    ENDIF

    IF SCREEN_PART = 6
; From MSX2 on these are the BIOS's sub-ROM's, at its published entries (cbios/src/basic_sub.asm).
ex_screen:
                call    H_SCRE
                ld      ix,$0159
                jr      exc_sub
ex_color:
                ld      ix,$0155
exc_sub:                                    ; HL = the text, A and F as CHRGTR left them; HL back at the end
                call    $015F               ; EXTROM
                ret
ex_width:
                call    req_operand
                call    eval_byte_arg   ; A = E = the width
                call    H_WIDT
                ld      ix,$015D
                jr      exc_sub
    ENDIF
