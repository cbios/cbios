; INLIN/PINLIN/QINLIN routines for C-BIOS
;
; Copyright (c) 2007 Eric Boon.  All rights reserved.
;
; Redistribution and use in source and binary forms, with or without
; modification, are permitted provided that the following conditions
; are met:
; 1. Redistributions of source code must retain the above copyright
;    notice, this list of conditions and the following disclaimer.
; 2. Redistributions in binary form must reproduce the above copyright
;    notice, this list of conditions and the following disclaimer in the
;    documentation and/or other materials provided with the distribution.
;
; THIS SOFTWARE IS PROVIDED BY THE AUTHOR ``AS IS'' AND ANY EXPRESS OR
; IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE IMPLIED WARRANTIES
; OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE ARE DISCLAIMED.
; IN NO EVENT SHALL THE AUTHOR BE LIABLE FOR ANY DIRECT, INDIRECT,
; INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING, BUT
; NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES; LOSS OF USE,
; DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND ON ANY
; THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT
; (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE OF
; THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
;
; What the editor prints goes through OUTDO, so H.OUTD and H.ISFL see it.
        IF DEFINED KANJI_SCREEN
INLIN_OUT       MACRO
                call    chput
                ENDM
        ELSE
INLIN_OUT       MACRO
                rst     $18
                ENDM
        ENDIF

;--------------------------------
; $00B4 QINLIN
; Function : Prints "? " and reads a line, as INLIN
; Output   : See PINLIN
; Registers: All
qinlin:
        IF NOT DEFINED KANJI_SCREEN
        IF NOT DEFINED ARABIC_SCREEN
                call    H_QINL
        ENDIF
        ENDIF
                ld      a,'?'
                INLIN_OUT
                ld      a,' '
                INLIN_OUT
                ; continue with inlin

;--------------------------------
; $00B1 INLIN
; Function : Reads a line typed with the screen editor, from the column
;            the cursor is at (column 1 when AUTFLG is set)
; Output   : See PINLIN
; Registers: All
inlin:
        IF NOT DEFINED KANJI_SCREEN
        IF NOT DEFINED ARABIC_SCREEN
                call    H_INLI
        ENDIF
        ENDIF
                ld      a,(CSRY)
                dec     a
                jr      z,inlin_top
                call    inlin_linttb    ; the row above: a new line starts here
                ld      (hl),$AF
inlin_top:
                ld      a,(AUTFLG)
                or      a
                ld      a,1
                jr      nz,inlin_start
                ld      a,(CSRX)
inlin_start:
                ld      hl,(CSRY)       ; L = the row
                ld      h,a             ; H = the column the line starts at
                ld      (FSTPOS),hl
        IF DEFINED ARABIC_SCREEN
                call    ar_mode
        ENDIF
                jr      inlin_loop

; BS: one cell left within the logical line, then as DEL. At column 1 the
; cursor goes to the row above only if that row continues onto this one.
inlin_bs:
        IF DEFINED KANJI_SCREEN
                call    kt_onto         ; on a kanji's second cell: the character before the kanji goes
        ENDIF
                ld      hl,CSRX
                dec     (hl)
        IF DEFINED ARABIC_SCREEN
                jr      nz,inlin_bs_left
        ELSE
                jr      nz,inlin_del
        ENDIF
                inc     (hl)            ; column 1
                ld      a,(CSRY)
                dec     a
                jr      z,inlin_del
                ld      e,a
                call    inlin_linttb
                jr      nz,inlin_del    ; a line starts here: stay
                ld      l,e
                call    inlin_lastcol   ; the row above, its last column
        IF DEFINED KANJI_SCREEN
                call    rd_curs
                or      a
                jr      nz,inlin_del
                ld      hl,CSRX         ; free, a kanji did not fit: the cell before it
                dec     (hl)
inlin_del:
                call    kt_del
                jr      inlin_esc
        ELSE
; DEL: delete the character under the cursor and pull the rest of the
; logical line one cell left; its last cell becomes a space.
        IF DEFINED ARABIC_SCREEN
inlin_bs_left:
                call    ar_back
        ENDIF
inlin_del:
        IF DEFINED ARABIC_SCREEN
                call    inlin_lastrow_cur ; E := the line's last row
                call    ar_delete
                jr      inlin_esc
        ELSE
                ld      hl,(CSRY)
                push    hl              ; the cursor, put back at the end
                call    inlin_lastrow_cur ; E := the line's last row
                call    curs2hl
inlin_del_cell:
                push    hl              ; this cell
                call    inlin_next
                jr      z,inlin_del_done
                call    rd_curs         ; the next cell's character
                ex      (sp),hl
                call    wrtvrm          ; into this cell
                pop     hl
                jr      inlin_del_cell
        IF MODEL_MSX = MODEL_MSXTR
inlin_del_done:
                pop     hl              ; the line's last cell
                ld      a,' '
                call    wrtvrm
                jr      inlin_setcur
; $268C DECSUB, the math pack's: DAC := DAC - ARG, both doubles. Evidence: evidence/dblentry_probe.py.
                ds      $268C - $
                call    dac_dbl
                jp      fp_sub
inlin_char:
                call    inlin_type
                jr      inlin_loop
                ds      $269A - $       ; a disk ROM calls the double-precision add here
                jp      ms_dadd
        ELSE
inlin_del_done:
                pop     hl              ; the line's last cell
                ld      a,' '
                call    wrtvrm
        ENDIF
        ENDIF
        ENDIF
inlin_setcur:
                pop     hl
                ld      (CSRY),hl
; ESC does nothing in the editor. BS, DEL and INS also end here.
inlin_esc:
                call    chput_restore_cursor
inlin_loop:
                call    chget
                push    af
                call    chput_remove_cursor ; the screen as it is, for BS/DEL/Enter
                pop     af
        IF DEFINED KANJI_SCREEN
                call    kt_key          ; with half a kanji typed
        ENDIF
        IF DEFINED ARABIC_SCREEN
                call    ar_key          ; it comes back when the key is one for below
        ENDIF
                ld      hl,INSFLG
                cp      8
                jr      z,inlin_bs
                cp      $7F
                jr      z,inlin_del
                cp      $12
                jr      z,inlin_ins
                cp      9
                jr      z,inlin_tab
                cp      $1B
                jr      z,inlin_esc
                cp      ' '
                jr      nc,inlin_char
        IF NOT DEFINED KANJI_SCREEN
                cp      1
                jr      z,inlin_put     ; a graphic character's header: insert mode stays
        ENDIF
        IF DEFINED ARABIC_SCREEN
                call    ar_mode_end
        ELSE
                ld      (hl),0          ; another control code ends insert mode
                inc     l
                inc     l
                ld      (hl),0          ; CSTYLE, two bytes after INSFLG
        ENDIF
                cp      13
                jp      z,inlin_enter
                cp      3
                jp      z,inlin_break   ; CTRL+C, also what CTRL+STOP queues
                cp      2
                jp      z,inlin_wordl   ; CTRL+B
                cp      6
                jp      z,inlin_wordr   ; CTRL+F
                cp      5
                jr      z,inlin_clreol  ; CTRL+E
                cp      $0E
                jp      z,inlin_eol     ; CTRL+N
                cp      $15
                jr      z,inlin_clrln   ; CTRL+U
inlin_put:
        IF DEFINED KANJI_SCREEN
                call    kt_left
                jr      z,inlin_esc
        ENDIF
                INLIN_OUT
                jr      inlin_loop
        IF VDP != TMS99X8
        IF MODEL_MSX != MODEL_MSXTR
        IF NOT DEFINED KANJI_SCREEN
; $268C DECSUB, the math pack's: DAC := DAC - ARG, both doubles. Evidence: evidence/dblentry_probe.py.
                ds      $268C - $
                call    dac_dbl
                jp      fp_sub
; The tape's: a 0 bit, one low cycle, 2 halves
cas_readbit_0:
                call    cas_half
                or      a
                ret
                ds      $269A - $       ; a disk ROM calls the double-precision add here
                jp      ms_dadd
        ENDIF
        ENDIF
        ENDIF
        IF MODEL_MSX = MODEL_MSXTR
        IF NOT DEFINED KANJI_SCREEN
; $26FA DECNRM, the math pack's: the number in DAC without zeros in front, rounded. Evidence: evidence/cartentry_probe.py.
                ds      $26FA - $
                jp      dad_norm
        ENDIF
        ENDIF
;--------------------------------
; $00AE PINLIN
; Function : Reads a line typed with the screen editor, from column 1
; Output   : BUF - the line, ended by a 0; HL - BUF - 1
;            C-flag set when it ends with the STOP key
; Registers: All
pinlin:
        IF NOT DEFINED KANJI_SCREEN
        IF NOT DEFINED ARABIC_SCREEN
                call    H_PINL
        ENDIF
        ENDIF
                ld      a,(AUTFLG)
                or      a
                jp      nz,inlin        ; AUTO's number is part of the line
                inc     a               ; the whole line, from column 1
                jp      inlin_start

        IF MODEL_MSX != MODEL_MSXTR
inlin_char:
                call    inlin_type
                jr      inlin_loop
        ENDIF

; INS: insert mode on or off; the insert cursor shows while it is on.
inlin_ins:
                ld      a,(hl)
        IF DEFINED ARABIC_SCREEN
                sub     1               ; 0 to 1, any other to 0
                sbc     a,a
                and     1
                ld      (hl),a
        ELSE
                cpl
                ld      (hl),a
                and     $AF
        ENDIF
                inc     l
                inc     l
                ld      (hl),a          ; CSTYLE
                jp      inlin_esc

; TAB: spaces up to the next tab stop.
inlin_tab:
                call    text_mode
                jr      nc,inlin_tab_end
inlin_tab_lp:
                call    chput_remove_cursor ; CHPUT put it back
                ld      a,' '
                call    inlin_type
                ld      a,(CSRX)
                dec     a
                and     7
                jr      nz,inlin_tab_lp
inlin_tab_end:
                jp      inlin_loop

; CTRL+U: to where the line is read from, then clear it as CTRL+E.
inlin_clrln:
                ld      a,(CSRY)
                call    inlin_firstrow
                call    inlin_startpos
; CTRL+E: clear from the cursor to the end of the logical line; the line
; now ends on the cursor's row.
inlin_clreol:
        IF DEFINED KANJI_SCREEN
                call    kt_onto         ; a kanji goes as a whole
        ENDIF
                ld      hl,(CSRY)
                push    hl
                call    inlin_lastrow_cur   ; E := the line's last row
inlin_clreol_lp:
                push    de
                call    chput_esc_k     ; this row, from CSRX; LINTTB $AF
                pop     de
                ld      hl,(CSRY)
                ld      a,l
                cp      e
                jp      z,inlin_setcur  ; the cursor goes back where it was
                inc     l
                ld      h,1
                ld      (CSRY),hl
                jr      inlin_clreol_lp

        IF VDP != TMS99X8
        IF MODEL_MSX != MODEL_MSXTR
        IF NOT DEFINED KANJI_SCREEN
; $26FA DECNRM, the math pack's: the number in DAC without zeros in front, rounded. Evidence: evidence/cartentry_probe.py.
                ds      $26FA - $
                jp      dad_norm
        ENDIF
        ENDIF
        ENDIF

; CTRL+F: to the start of the next word, over the whole screen. Words are
; runs of the characters inlin_wordc knows. From row 1, column 1 a word that starts on
; column 2 is passed over, as the originals do.
inlin_wordr:
                call    text_bottom
                ld      e,a             ; the screen's last row
                ld      hl,(CSRY)
                dec     h
                dec     l
                ld      a,h
                or      l
                call    z,inlin_next
inlin_wordr_in:
                call    inlin_wordc
                jr      c,inlin_wordr_out
                call    inlin_next
                jr      nz,inlin_wordr_in
inlin_wordr_out:
                call    inlin_wordc
                jr      nc,inlin_wordr_end
                call    inlin_next
                jr      nz,inlin_wordr_out
inlin_wordr_end:
                jp      inlin_cursor

; D = a line's first row -> CSRY, CSRX := where the line is read from:
; FSTPOS's column if input started on that row, else column 1.
; Changes: AF, HL
inlin_startpos:
                ld      hl,(FSTPOS)
                ld      a,l
                cp      d
                ld      l,d
                jr      z,inlin_startpos_col
                ld      h,1
inlin_startpos_col:
                jp      chput_set_csr

        IF VDP = TMS99X8
        IF NOT DEFINED ARABIC_SCREEN
; $268C DECSUB, the math pack's: DAC := DAC - ARG, both doubles. Evidence: evidence/dblentry_probe.py.
                ds      $268C - $
                call    dac_dbl
                jp      fp_sub
; The tape's: a 0 bit, one low cycle, 2 halves
cas_readbit_0:
                call    cas_half
                or      a
                ret
                ds      $269A - $       ; a disk ROM calls the double-precision add here
                jp      ms_dadd
        ENDIF
        ENDIF

; A = a row (1-24) -> D = the first row of the logical line through it.
; Changes: AF, C, HL
inlin_firstrow:
                ld      d,a
                dec     a
                ret     z
                ld      c,a
                call    inlin_linttb
                ld      a,c
                jr      z,inlin_firstrow ; the row above continues on this one
                ret

; The cursor one cell back, over the whole screen.
; Output : Z if it was at row 1, column 1 (and stays there)
; Changes: AF, HL
inlin_prev:
                ld      hl,(CSRY)
                dec     h
                jr      nz,inlin_prev_set
                ld      a,l
                dec     a
                ret     z
                ld      l,a
inlin_lastcol:                          ; the cursor to the last column of row L
                ld      a,(LINLEN)
                ld      h,a             ; NZ from the DEC A
inlin_prev_set:
                ld      (CSRY),hl
                ret

; The cursor to the next cell of the logical line that ends on row E.
; Output : Z if it was on the line's last cell (and stays there)
; Changes: AF, HL
inlin_next:
                ld      hl,(CSRY)
                ld      a,(LINLEN)
                cp      h
                jr      nz,inlin_next_col
                ld      a,l
                cp      e
                ret     z
                ld      h,0
                inc     l
inlin_next_col:
                inc     h               ; NZ
                ld      (CSRY),hl
                ret

; CTRL+B: to the start of the previous word, over the whole screen. It
; stops at row 1, column 1, also when the word starts on column 2.
inlin_wordl:
                call    text_bottom
                ld      e,a
inlin_wordl_out:
                call    inlin_prev
                jr      z,inlin_cursor
                call    inlin_wordc
                jr      c,inlin_wordl_out
inlin_wordl_in:
                call    inlin_prev
                jr      z,inlin_cursor
                ld      a,h
                dec     a
                dec     l
                or      l
                jr      z,inlin_cursor
                call    inlin_wordc
                jr      nc,inlin_wordl_in
                call    inlin_next      ; back onto the word's first letter
inlin_cursor:
                jp      inlin_esc

; A = the character at the cursor, HL = its address in VRAM.
rd_curs:
                call    curs2hl
                jp      rdvrm

        IF VDP = TMS99X8
        IF NOT DEFINED ARABIC_SCREEN
; $26FA DECNRM, the math pack's: the number in DAC without zeros in front, rounded. Evidence: evidence/cartentry_probe.py.
                ds      $26FA - $
                jp      dad_norm
        ENDIF
        ENDIF

; CTRL+STOP or CTRL+C: an empty line in BUF, C set; the screen stays as
; it is and the cursor goes to the row after the line, as with Enter.
inlin_break:
                call    inlin_lastrow_cur   ; E := the line's last row
                xor     a
                ld      (BUF),a
                scf
                jr      inlin_end

; Enter: the logical line under the cursor, rows D to E, goes into BUF.
inlin_enter:
                ld      a,','
                ld      (BUF-1),a       ; stops the trim below
                call    inlin_lastrow_cur   ; E := the line's last row (also in A)
                call    inlin_firstrow  ; D := its first row
                call    inlin_startpos
                ld      bc,BUF
                ld      d,254           ; at most 254 characters
inlin_cell:
                call    rd_curs
        IF DEFINED ARABIC_SCREEN
                cp      $80
                jr      c,inlin_cell_take
                call    ar_run          ; Arabic letters are read from right to left
                jr      inlin_cell_taken
inlin_cell_take:
        ENDIF
                call    inlin_take
        IF DEFINED ARABIC_SCREEN
inlin_cell_taken:
        ENDIF
                jr      z,inlin_trim    ; BUF is full
                call    inlin_next
                jr      nz,inlin_cell
inlin_trim:                             ; drop the trailing spaces
                dec     bc
                ld      a,(bc)
                cp      ' '
                jr      z,inlin_trim
                inc     bc
                xor     a               ; NC: ended with Enter
                ld      (bc),a
                ld      a,13            ; A = the Enter, flags kept
inlin_end:
                push    af
                ld      a,e
                call    inlin_linttb
                ld      (hl),$AF        ; the line ends on its last row
                ld      a,$1B           ; ESC Y: to that row
                INLIN_OUT
                ld      a,'Y'
                INLIN_OUT
                ld      a,e
                add     a,$1F
                INLIN_OUT
                ld      a,' '
                INLIN_OUT
                ld      a,10            ; to the next row; on row 24 it scrolls
                INLIN_OUT
                ld      hl,BUF-1
                pop     af
                ret     c
                INLIN_OUT               ; the Enter itself
                ret

        IF DEFINED KANJI_SCREEN         ; (in the main ROM it is with BASIC's pieces)
                include "inlin_take.asm"
        ENDIF
        IF DEFINED ARABIC_SCREEN
                include "inlin_take.asm"
        ENDIF

; CTRL+N: to the cell after the last character on the logical line's last row,
; or to its column 1.
inlin_eol:
                call    inlin_lastrow_cur   ; E := the line's last row
                ld      l,e
                ld      h,1
                ld      (CSRY),hl
                ld      b,h
                ld      c,l             ; C, B: the row and column to go to
inlin_eol_lp:
                call    rd_curs
                cp      ' '
                jr      z,inlin_eol_next
                ld      hl,(CSRY)       ; a character: the cell after it
                ld      a,(LINLEN)
                cp      h
                jr      nz,inlin_eol_col
                ld      h,0             ; column 1 of the next row, but no
                call    text_bottom     ; further than the bottom row
                dec     a
                cp      l
                jr      c,inlin_eol_col
                inc     l
inlin_eol_col:
                inc     h
                ld      b,h
                ld      c,l
inlin_eol_next:
                call    inlin_next
                jr      nz,inlin_eol_lp
                ld      (CSRY),bc
                jp      inlin_cursor

; The character A: over the one at the cursor, or inserted.
inlin_type:
                ld      hl,INSFLG
                inc     (hl)
                dec     (hl)
        IF DEFINED KANJI_SCREEN
                push    af
                push    af
                call    nz,kt_insert
                pop     af
                call    z,kt_over
                pop     af
        ELSE
                jp      z,inlin_out

; Insert A at the cursor: the rest of the logical line moves one cell
; right. When the line's last cell is not free, or the cursor is on it, the
; line first gets a new row: inserted below it, or on row 24 the screen
; scrolls up. Evidence: probes/programs/random_keys.py.
inlin_insert:
                push    af
                ld      hl,(CSRY)
                push    hl              ; the cursor
                call    inlin_lastrow_cur ; E := the line's last row
                call    inlin_next
        IF DEFINED ARABIC_SCREEN
                jr      nz,inlin_insert_look
                bit     7,c             ; C = the key
                jr      z,inlin_insert_row
                ld      a,(INSFLG)
                cp      2               ; the cursor stays on an Arabic letter, so there the line needs no more room
                jr      c,inlin_insert_row
inlin_insert_look:
        ELSE
                jr      z,inlin_insert_row
        ENDIF
                ld      l,e
                call    inlin_lastcol
                call    rd_curs         ; the line's last cell
                cp      ' '
                jr      z,inlin_insert_shift
        IF MODEL_MSX = MODEL_MSXTR
        IF NOT DEFINED KANJI_SCREEN
                jr      inlin_insert_row
; $289F DECDIV, the math pack's: DAC := DAC / ARG, both doubles. A disk ROM calls it. Evidence: evidence/dbldiv_probe.py.
                ds      $289F - $
                call    dac_dbl
                jp      fp_div
        ENDIF
        ENDIF
inlin_insert_row:
                call    text_bottom
                dec     a
                cp      e
                jr      c,inlin_insert_scroll
                inc     e               ; the line's new last row
                push    de
                ld      hl,CSRY
                inc     (hl)
                call    chput_esc_ll    ; a new row below the line
                jr      inlin_insert_link
inlin_insert_scroll:
                pop     hl              ; on the bottom row the screen
                dec     l               ; scrolls up, the cursor with it
                jr      nz,inlin_insert_up
                inc     l               ; but not above the first row
inlin_insert_up:
                push    hl
                push    de
                call    chput_ctrl_home
                call    chput_esc_m
inlin_insert_link:
                pop     de
                ld      a,e
                dec     a
                call    inlin_linttb
                ld      (hl),0          ; the line continues on its new row
inlin_insert_shift:
                pop     hl
                ld      (CSRY),hl
        IF DEFINED ARABIC_SCREEN
                pop     af
                or      a
                ret     z               ; only a new row
                call    ar_insert
                ret     c               ; an Arabic letter, and it is there
        ELSE
                push    hl
                ld      d,' '           ; the cell at the cursor becomes free
inlin_insert_lp:
                call    rd_curs
                ld      c,a
                ld      a,d
                call    wrtvrm
                ld      d,c
                call    inlin_next
                jr      nz,inlin_insert_lp
                pop     hl
                ld      (CSRY),hl
                pop     af
        ENDIF
        ENDIF
inlin_out:
                INLIN_OUT               ; the character, as typed
                ret

; A = a row (1-24), or the cursor's row from inlin_lastrow_cur -> E = the
; last row of the logical line through it, also in A.
; Changes: AF, HL
inlin_lastrow_cur:
                ld      a,(CSRY)        ; the cursor's row
inlin_lastrow:
                ld      e,a
                call    text_bottom
                dec     a
                cp      e
                ld      a,e
                ret     c               ; the bottom row
                call    inlin_linttb
                ld      a,e
                ret     nz              ; the line ends on this row
                inc     a
                jr      inlin_lastrow

; A = a row (1-24) -> HL = its LINTTB entry, A = the entry, Z if 0
; (the row continues on the next). Changes: AF
inlin_linttb:
                add     a,(LINTTB-1) & $FF
                ld      l,a
                ld      h,LINTTB >> 8   ; LINTTB does not cross a page
                ld      a,(hl)
                or      a
                ret

; vim:ts=8:expandtab:filetype=z8a:syntax=z8a:
