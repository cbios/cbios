; CHPUT routine for C-BIOS
;
; Copyright (c) 2006 Eric Boon.  All rights reserved.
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
; -------------------------------------
; $00A2 CHPUT
; Function : Output character in A to screen
; Input    : A = character code
; Output   : -
; Changes  : -

chput:
                push    hl                      ; save all regs
                push    de
                push    bc
                push    af
        IF NOT DEFINED KANJI_SCREEN
        IF NOT DEFINED ARABIC_SCREEN
                call    H_CHPU                  ; call hook
; Programs that write text in SCREEN 2 come back from H.CHPU five bytes
; further on, behind this test.
                call    text_mode               ; this only works in
                jr      nc,chput_exit           ; screen modes 0 and 1
        ENDIF
        ENDIF
                call    chput_remove_cursor
                pop     af                      ; restore char to put in A
                push    af
                call    chput_decode_char
chput_shown:
                call    chput_restore_cursor
                ld      a,(CSRX)
                dec     a
                ld      (TTYPOS),a              ; the column, from 0
chput_exit:
                pop     af
                pop     bc
                pop     de
                pop     hl
                ret

; -- decode character in A
chput_decode_char:                              
        IF DEFINED KANJI_SCREEN
                call    kt_second               ; the second byte of a kanji?
                ret     z
        ELSE
        IF DEFINED ARABIC_SCREEN
                call    ar_header
        ELSE
                call    cnvchr                  ; Graphic character?
        ENDIF
                ret     nc                      ; NC  -> graphic extension hdr
                jr      nz,chput_putchar        ; C,NZ -> graphic character
        ENDIF
                push    af                      ; (C,Z -> normal char)
                ld      a,(ESCCNT)              ; ESC sequence?
                or      a
                jp      nz,chput_escape
                pop     af
                cp      $20                     ; Control code?
                jr      c,chput_ctrl_search
                cp      127                     ; DEL? 
        IF DEFINED ARABIC_SCREEN
                call    z,ar_is_ltr             ; from right to left it is a character
        ENDIF
                jp      z,chput_erase
        
; -- print a normal character and move cursor to next position
chput_putchar:
        IF DEFINED KANJI_SCREEN
                call    kt_first                ; the first byte of a kanji waits
                ret     z
                call    kt_cell
        ELSE
        IF DEFINED ARABIC_SCREEN
                call    ar_room
                call    ar_cell
                call    ar_is_ltr
                jp      nz,ar_advance           ; to the left
        ELSE
                call    curs2hl                 ; output character to screen
                call    wrtvrm
        ENDIF
        ENDIF
chput_advance:
                ld      hl,(CSRY)               ; h = (CSRX), l = (CSRY)
                ld      a,(LINLEN)
                inc     h
                cp      h
                jr      nc,chput_set_csr
chput_continue_line:
                ld      a,l                     ; make logical line continue
                call    inlin_linttb
                ld      (hl),0                  ; move cursor to start of
                call    chput_ctrl_cr           ; new line
                jr      chput_ctrl_lf

; -- Handle control code
chput_ctrl_search:
                ld      b,12
                ld      hl,chput_ctrl_table
                jp      search_table 

; -- Fill with spaces until next TAB stop
chput_ctrl_tab:
                ld      a,$20
        IF DEFINED ARABIC_SCREEN
                call    ar_cell
                call    chput_advance           ; to the right in every mode
        ELSE
                call    chput_putchar
        ENDIF
                ld      a,(CSRX)
                dec     a
                and     7
                jr      nz,chput_ctrl_tab
                ret

; -- Line Feed.
chput_ctrl_lf:
                call    chput_esc_b
                ret     nc                      ; moved down a row
        IF DEFINED KANJI_SCREEN
                jp      kt_scroll               ; on the bottom row
        ENDIF
chput_scroll_up:
                ld      hl,(CSRY)               ; on the bottom row: scroll
chput_scroll:
                push    hl
                call    chput_ctrl_home
                call    chput_esc_m             ; delete the top row
                jr      chput_esc_jj_done       ; the cursor stays

        IF VDP = TMS99X8
        IF NOT DEFINED ARABIC_SCREEN
; DSPFNK with the cursor on the key line's row (DE = the cursor, CNSDFG = $FF): the rows above the key line scroll up, and
; the cursor goes up with its row and shows there when it is on. Evidence: probes/basic/answers/keyoncursor.out
dspfnk_scroll:
                ld      hl,chput_restore_cursor
                push    hl
                ex      de,hl
                dec     l
                jr      chput_scroll
        ENDIF
        ENDIF

; -- Home cursor
chput_ctrl_home:
chput_esc_h:
                ld      hl,$0101
chput_set_csr:                          ; the cursor to column H, row L
                ld      (CSRY),hl
                ret

; -- Form Feed / Cls
chput_ctrl_ff:  equ     cls
chput_esc_e:    equ     cls
chput_esc_j:    equ     cls

; -- Clear till end of screen
chput_esc_jj:
                call    chput_esc_k             ; clear till end of line
                ld      hl,(CSRY)               ; save current cursor pos
                push    hl
                call    chput_ctrl_cr           ; move to line start
chput_esc_jj_loop:
                call    chput_esc_b             ; the next row, down to the
                jr      c,chput_esc_jj_done     ; bottom row
                call    chput_esc_k             ;   clear till end of line
                jr      chput_esc_jj_loop       ; loop

; -- Clear line; the cursor stays where it is
chput_esc_l:
                ld      hl,(CSRY)               ; save current cursor pos
                push    hl
                call    chput_ctrl_cr
                call    chput_esc_k
chput_esc_jj_done:
                pop     hl                      ; restore cursor pos
                jr      chput_set_csr
                
; -- Carriage return
chput_ctrl_cr:
                ld      a,1
                jr      chput_right_left_ok

; -- Escape
chput_ctrl_esc:
                ld      a,$FF
                ld      (ESCCNT),a
                ret

; -- Cursor right
chput_ctrl_right:
                call    chput_esc_c             ; C: moved
                ret     c
                call    chput_esc_b
                ret     z                       ; on the bottom row: stays
                jr      chput_ctrl_cr           ; else column 1 of the next

; -- Cursor left
chput_ctrl_bs:
chput_ctrl_left:
                call    chput_esc_d             ; NZ: moved
                ret     nz
                call    chput_esc_a             ; the row above
                ret     z
        IF DEFINED KANJI_SCREEN
                call    kt_last_cell            ; not the one a kanji left free
        ELSE
                ld      a,(LINLEN)
        ENDIF
chput_right_left_ok:
                ld      (CSRX),a
                ret
                
; -- Cursor right, no wrap
chput_esc_c:
                ld      a,(CSRX)
                ld      hl,LINLEN
                cp      (hl)
                ret     nc
                inc     a
                jr      chput_right_left_ok

; -- Cursor left, no wrap
chput_esc_d:
                ld      a,(CSRX)
                dec     a
                ret     z
                jr      chput_right_left_ok

; -- Cursor up
chput_ctrl_up:
chput_esc_a:
                ld      a,(CSRY)
                dec     a
                ret     z
                ld      (CSRY),a
                ret

; -- Cursor down
chput_ctrl_down:
chput_esc_b:
                ; Output: NC and NZ when it moved down a row; C on the bottom row
                ; (Z), where it stays, or below it: then it moves up a row
                call    text_bottom
                ld      hl,CSRY
                cp      (hl)
                jr      c,chput_esc_b_below
                scf
                ret     z
                inc     (hl)
                or      a                       ; NC, NZ
                ret
chput_esc_b_below:
                dec     (hl)
                sbc     a,a                     ; C and NZ, with row 0 too
                ret

; -- Handle ESC mode (ESCCNT in A and != 0)
chput_escape:
                ld      b,a                     ; b := (ESCCNT)
                inc     a                       ; (ESCCNT) == -1 ?
                jr      nz,chput_escape_1
                ld      (ESCCNT),a
                pop     af                        ; restore character in A 
                ld      b,15                    ; search in table
                ld      hl,chput_esc_table
                jp      search_table

chput_escape_1: ; ----------------------------
                pop     af
                ld      hl,(CSRY)               ; for ESC Y: L = row, H = column
                djnz    chput_escape_2
                
                ; -- ESCCNT == 1: 'ESC x <n>'
                ld      c,0                     ; CSTYLE/CSRSW := 0
                jr      chput_esc_xy

chput_escape_2: ; ----------------------------
                djnz    chput_escape_3

                ; -- ESCCNT == 2: 'ESC y <n>'
                ld      c,1                     ; CSTYLE/CSRSW := 1

chput_esc_xy:
                ld      hl,CSTYLE
                cp      '4'
                jr      z,chput_esc_xy_set
                dec     hl                      ; CSRSW
                cp      '5'
                jr      nz,chput_escape_reset
chput_esc_xy_set:
                ld      (hl),c
                jr      chput_escape_reset
chput_escape_3: ; ----------------------------
                djnz    chput_escape_4

                ; -- ESCCNT == 3: 'ESC Y <n> <m>', the column
                sub     $1F
                ld      h,a
                call    set_cursor
chput_escape_reset:
                xor     a
                jr      chput_escape_set

chput_escape_4: ; ----------------------------
                djnz    chput_escape_reset

                ; -- ESCCNT == 4: 'ESC Y <n>', the row
                sub     $1F
                ld      l,a
                call    set_cursor
                ld      a,3
                jr      chput_escape_set

; -- the cursor to column H, row L
; A column of 0 or past LINLEN becomes LINLEN, a row of 0 or past
; CRTCNT + CNSDFG (mod 256) becomes that sum: with the function key line
; on (CNSDFG = $FF) the cursor stays off its row.
set_cursor:
                ld      de,(LINLEN)             ; E = LINLEN, D = CRTCNT
                ld      a,(CNSDFG)
                add     a,d
                ld      d,a                     ; D = the row limit
                ld      a,h
                dec     a
                cp      e                       ; Cy: 1 <= column <= LINLEN
                jr      c,set_cursor_x
                ld      h,e
set_cursor_x:   ld      a,l
                dec     a
                cp      d                       ; Cy: 1 <= row <= the limit
                jr      c,set_cursor_y
                ld      l,d
set_cursor_y:   jp      chput_set_csr

; -- C: a text screen (SCRMOD 0 or 1). Changes A
text_mode:
                ld      a,(SCRMOD)
                cp      2
                ret

; -- ESCCNT := 1, 2 or 4
chput_esc_x:
                ld      a,1
                db      $21                     ; LD HL,nn: skips the next LD A
chput_esc_y:
                ld      a,2
                db      $21
chput_esc_yy:
                ld      a,4
chput_escape_set:
                ld      (ESCCNT),a
                ret

; -- Clear till end of line
chput_esc_k:
                ld      a,(CSRY)
                call    inlin_linttb            ; update LINTTB
                ld      (hl),$AF                ; a blanked row: not linked
; Blanks the cursor's row from the cursor to the end of the line; HL = the
; cursor's VRAM address. Also the function key line's span (fnk_span).
        IF DEFINED KANJI_SCREEN
                jp      kt_blank
        ELSE
chput_esc_k_fill:
        IF VDP != TMS99X8
                call    chput_esc_k_area
        IF MODEL_MSX != MODEL_SUBROM
                push    af
                jp      filvrm_low              ; the first 16K in any mode
        ELSE
                jp      filvrm
        ENDIF
chput_esc_k_area:
        ENDIF
                ld      a,(LINLEN)
                ld      hl,CSRX
                sub     (hl)
                jr      nc,chput_esc_k_count
                xor     a                       ; past the end: one cell
chput_esc_k_count:
                inc     a                       ; because CSRX is 1-based
                ld      c,a
                ld      b,0
                ld      a,32
        IF VDP = TMS99X8
                call    curs2hl
                jp      filvrm
        ELSE
                jp      curs2hl
        ENDIF
        ENDIF
                
; -- Insert line
chput_esc_ll:
                call    chput_ctrl_cr           ; move to start of line
                ld      hl,(CSRY)               ; save current cursor pos
                push    hl
                call    text_bottom
                cp      l
                jr      c,chput_esc_m_none      ; below the bottom row
                ld      (CSRY),a
                ld      e,a
                sub     l                       ; A := lines from CSRY to bottom
                inc     a
                ; Move LINTTB down as well. One entry more than needed is
                ; moved, into the entry of the inserted line, which
                ; chput_esc_k rewrites when it clears that line. The line
                ; that moves to the bottom row cannot continue below it.
                ld      c,a
                ld      b,0
                ld      d,b
                ld      hl,LINTTB-1             ; HL := the bottom row's entry
                add     hl,de
                push    hl
                ld      d,h
                ld      e,l
                dec     hl                      ; DE := HL, HL := HL - 1
                lddr
                pop     hl
                ld      (hl),h                  ; bottom row: line ends, $FB
                                                ; (H: LINTTB's page)
                ld      b,a
                ld      a,(CSRY)
                jr      chput_esc_ll_loop_end

chput_esc_ll_loop:
                call    curs2hl
                ex      de,hl
                dec     a
                ld      (CSRY),a
                call    curs2hl
                call    chput_copy_line
chput_esc_ll_loop_end:
                djnz    chput_esc_ll_loop

                pop     hl                      ; restore cursor position
                ld      (CSRY),hl
                jr      chput_esc_k

; -- Delete line (and scroll rest up)
chput_esc_m:
                ld      hl,FSTPOS
                dec     (hl)                    ; INLIN's start row moves up too
                call    chput_ctrl_cr           ; move to start of line
                ld      hl,(CSRY)
                push    hl                      ; save cursor pos
                call    text_bottom             ; A := lines from CSRY to bottom
                sub     l
                jr      c,chput_esc_m_none      ; below the bottom row
                inc     a
                ; Move LINTTB up as well. One entry more than needed is
                ; moved, into the bottom line's entry, which chput_esc_k
                ; rewrites when it clears that line.
                ld      c,a
                ld      b,0
                ld      h,b
                ld      de,LINTTB-1             ; DE := LINTTB + (CSRY) - 1
                add     hl,de
                ld      d,h
                ld      e,l
                inc     hl                      ; HL := DE + 1
                ldir
                ld      b,a
                ld      a,(CSRY)
                jr      chput_esc_m_loop_end

chput_esc_m_loop:
                call    curs2hl                 ;   Copy 1 line:
                ex      de,hl                   ;     de = dest in VRAM
                inc     a                       ;     next line
                ld      (CSRY),a
                call    curs2hl                 ;     hl = src in VRAM
                call    chput_copy_line
chput_esc_m_loop_end:
                djnz    chput_esc_m_loop        ; endloop

                call    chput_esc_k             ; clear till end of line
chput_esc_m_none:
                jp      chput_esc_jj_done       ; restore cursor position

; Output   : A = the bottom text row: CRTCNT, or one less while the function
;            key line is on (CNSDFG $FF)
; Changes  : AF
text_bottom:
                ld      a,(CNSDFG)
                rla                             ; C: the key line is on
                ld      a,(CRTCNT)
                sbc     a,0
                ret

        IF DEFINED KANJI_SCREEN
chput_copy_line: equ    kt_copy_line
        ELSE
; -- Copy line: from HL to DE
chput_copy_line:
                push    af
                push    bc
                ld      b,0
                ld      a,(LINLEN)
                ld      c,a
                
        IF MODEL_MSX != MODEL_MSX1
                cp      41
                jr      c,chput_copy_line_2
                ld      c,40
                call    chput_copy_line_copy
                ld      a,(LINLEN)
                sub     40
                ld      c,a
chput_copy_line_2:
        ENDIF

                call    chput_copy_line_copy
                pop     bc
                pop     af
                ret

chput_copy_line_copy:
                push    hl
                push    de
                push    bc
                ld      de,LINWRK
                call    ldirmv
                pop     bc
                pop     de
                push    de
                push    bc
                ld      hl,LINWRK
                call    ldirvm
                pop     bc
                pop     hl
                add     hl,bc
                ex      de,hl
                pop     hl
                add     hl,bc
                ret

        ENDIF

; -- Erase: move left as BS does, then blank the cell the cursor is on
chput_erase:
                call    chput_ctrl_left         ; Z: the cursor did not move
                ret     z
                ld      a,32
        IF DEFINED KANJI_SCREEN
                jp      kt_cell
        ELSE
        IF DEFINED ARABIC_SCREEN
                jp      ar_cell
        ELSE
                jr      chput_write_cursor
        ENDIF
        ENDIF

; -- disable cursor
chput_remove_cursor:
                ld      a,(CSRSW)               ; Cursor visible?
                dec     a
                ret     nz
chput_undraw_cursor:
        IF DEFINED KANJI_SCREEN
                jp      kt_undraw_cursor
        ELSE
        IF NOT DEFINED ARABIC_SCREEN
                call    H_ERAC
                call    text_mode
                ret     nc

        ENDIF
                ld      a,(CURSAV)              ; get saved character
chput_write_cursor:
                call    curs2hl                 ; and drop it at the
                jp      wrtvrm
        ENDIF

; -- enable cursor
chput_restore_cursor:
                ld      a,(CSRSW)               ; Cursor visible?
                dec     a
                ret     nz
chput_draw_cursor:
        IF DEFINED KANJI_SCREEN
                jp      kt_draw_cursor
        ELSE
        IF DEFINED ARABIC_SCREEN
                jp      ar_draw_cursor
        ELSE
                call    H_DSPC
                call    text_mode
                ret     nc

                call    rd_curs                 ; the character at the cursor goes to CURSAV
                ld      (CURSAV),a
                
                ld      l,a                     ; its pattern: CGPBAS + 8 * A
                ld      h,0
                add     hl,hl
                add     hl,hl
                add     hl,hl
                ld      de,(CGPBAS)
                push    de
                add     hl,de
                ld      de,LINWRK               ; copy pattern to LINWRK
                ld      bc,8
                push    bc
                call    ldirmv
                ld      hl,LINWRK               ; invert the complete pattern
                ld      a,(CSTYLE)
                or      a
                jr      z,chput_restore_cursor_invert
                ld      l,LINWRK % 256 + 6      ; or only the lower 2 lines
chput_restore_cursor_invert:
                ld      a,(hl)                  ; invert!
                cpl
                ld      (hl),a
                inc     l
                bit     5,l                     ; LINWRK is $FC18: set behind the eighth line
                jr      z,chput_restore_cursor_invert
                pop     bc                      ; copy inverted pattern to
                pop     hl                      ; pattern 255
                ld      de,255*8
                add     hl,de
                ex      de,hl
                ld      hl,LINWRK
                call    ldirvm
                call    curs2hl                 ; place char 255 at cursor pos
                ld      a,255
                jp      wrtvrm
        ENDIF
        ENDIF

; -- Control character search table
chput_ctrl_table:
                db      7
                dw      beep ; chput_ctrl_beep
                db      8
                dw      chput_ctrl_bs
                db      9
                dw      chput_ctrl_tab
                db      10
        IF DEFINED ARABIC_SCREEN
                dw      ar_lf
        ELSE
                dw      chput_ctrl_lf
        ENDIF
                db      11
                dw      chput_ctrl_home
                db      12
                dw      chput_ctrl_ff
                db      13
        IF DEFINED ARABIC_SCREEN
                dw      ar_cr
        ELSE
                dw      chput_ctrl_cr
        ENDIF
                db      27
                dw      chput_ctrl_esc
                db      28
                dw      chput_ctrl_right
                db      29
                dw      chput_ctrl_left
                db      30
                dw      chput_ctrl_up
                db      31
                dw      chput_ctrl_down

; -- Escape character search table
chput_esc_table:
                db      'j'
                dw      chput_esc_j
                db      'E'
                dw      chput_esc_e
                db      'K'
                dw      chput_esc_k
                db      'J'
                dw      chput_esc_jj
                db      'l'
                dw      chput_esc_l
                db      'L'
                dw      chput_esc_ll
                db      'M'
                dw      chput_esc_m
                db      'Y'
                dw      chput_esc_yy
                db      'A'
                dw      chput_esc_a
                db      'B'
                dw      chput_esc_b
                db      'C'
                dw      chput_esc_c
                db      'D'
                dw      chput_esc_d
                db      'H'
                dw      chput_esc_h
                db      'x'
                dw      chput_esc_x
                db      'y'
                dw      chput_esc_y

; vim:ts=8:expandtab:filetype=z8a:syntax=z8a:
