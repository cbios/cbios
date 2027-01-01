; C-BIOS Arabic ROM: Arabic letters, text from right to left, a second alphabet on the keyboard
;
; Copyright (c) 2026 Joost Yervante Damad.  All rights reserved.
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


; An ordinary European MSX1 or MSX2 becomes an Arabic one with this ROM of 16 KB in a slot of its own. It has the font, the CALL statements
; for text, and it does its work from the hooks. docs/concepts/arabic-msx.md says what the original machines do.
;
; A string has one code for each letter. The screen has a code for each shape of a letter, and what shape it gets depends on the cells to
; its left and right. Those are looked at and changed when a character is put on the screen, so no memory is needed for it.
;
; The state is in the cells where the original machines have it:
;   ARBFLG  $FCAD   the direction: 0 to the right, 1 to the left, 2 to the left in letters of two rows
;   KANAST  $FCAC   255: the keyboard types Arabic
;   INSFLG  $FCA8, CSTYLE $FCAA   how the line editor puts an Arabic letter: 2 at the cursor, 3 over the one there, 4 behind it
;   NOCON   $FD0A   1: letters are not joined
; Evidence: evidence/arabicmsx_probe.out, evidence/arabictext_probe.out

                org     $4000

                db      "AB"
                dw      ar_init
                dw      call_statement
                dw      0               ; device
                dw      0               ; basic text
                dw      0,0,0
                ds      $4022 - $,$C9   ; a few cartridges call $4010 to $401F in the slot in CGPNT: they come back

                include "hardware.asm"
VDP:            equ     TMS99X8
MODEL_MSX:      equ     MODEL_MSX2      ; for 80 columns; it runs on the MSX1 too
ARABIC_SCREEN:  equ     1
                include "systemvars.asm"
                include "hooks.asm"
                include "romcall.asm"

ARBFLG:         equ     $FCAD
NOCON:          equ     $FD0A

rdvrm:          equ     $004A
B_WRTVDP:       equ     $0047
wrtvrm:         equ     $004D
setrd:          equ     $0050
filvrm:         equ     $0056
ldirmv:         equ     $0059
ldirvm:         equ     $005C
B_CHGCLR:       equ     $0062
chget:          equ     $009F
B_CNVCHR:       equ     $00AB
beep:           equ     $00C0
cls:            equ     $00C3           ; with Z set, as it is behind a found control code
B_FNKSB:        equ     $00C9

; The CALL statements, for call_statement: the name with a 0 behind it, then the routine's address.
call_names:
                db      "ARB0",0
                dw      as_arb0
                db      "ARB1",0
                dw      as_arb1
                db      "ARB2",0
                dw      as_arb2
                db      "ARBNUM",0
                dw      as_arbnum
                db      "ARBVAL",0
                dw      as_arbval
                db      "DCOLOR",0
                dw      as_dcolor
                db      "ENGL",0
                dw      as_engl
                db      "FNKEY",0
                dw      as_fnkey
                db      "INDNUM",0
                dw      as_indnum
                db      "INDVAL",0
                dw      as_indval
                db      "LATIN",0
                dw      as_latin
                db      "NOCON",0
                dw      as_nocon
                db      "RECON",0
                dw      as_recon
                db      0               ; the end

;--------------------------------
; The start: the font and the hooks.
ar_init:
                in      a,(PSL_STAT)
                rrca
                rrca
                and     3
                ld      c,a             ; the primary slot in page 1
                ld      b,0
                ld      hl,EXPTBL
                add     hl,bc
                ld      a,(hl)
                and     $80
                or      c
                ld      c,a
                jp      p,ar_init_slot
                inc     hl
                inc     hl
                inc     hl
                inc     hl              ; SLTTBL: the subslots
                ld      a,(hl)
                and     $0C
                or      c
                ld      c,a
ar_init_slot:
                ld      a,c
                ld      (CGPNT),a
                ld      hl,ar_font
                ld      (CGPNT + 1),hl
                xor     a
                ld      (NOCON),a
                ld      hl,ar_hooks
ar_init_hook:
                ld      e,(hl)
                inc     hl
                ld      d,(hl)
                inc     hl
                ld      a,d
                or      a
                ret     z
                di
                ld      a,$F7           ; RST $30, the slot, the address, RET
                ld      (de),a
                inc     de
                ld      a,c
                ld      (de),a
                inc     de
                ldi
                inc     bc
                ldi
                inc     bc
                ld      a,$C9
                ld      (de),a
                ei
                ld      a,h
                cp      ar_hooks_msx1 >> 8
                jr      nz,ar_init_hook
                ld      a,l
                cp      ar_hooks_msx1 & $FF
                jr      nz,ar_init_hook
                ld      a,($002D)       ; the MSX2's sub-ROM loads the font in every text mode by itself, and cannot call a slot from a hook
                or      a
                jr      z,ar_init_hook
                ret

ar_hooks:
                dw      H_CHPU,ar_h_chput
                dw      H_DSPC,ar_h_dspc
                dw      H_QINL,ar_h_qinl
                dw      H_INLI,ar_h_inli
                dw      H_PINL,ar_h_pinl
                dw      H_KEYC,ar_h_keyc
                dw      H_OUTD,ar_h_outd
                dw      H_READ,ar_h_read
                dw      H_MAIN,ar_h_main
                dw      H_ERRF,ar_h_errf
ar_hooks_msx1:
                dw      H_INIP,ar_h_inip
                dw      0

;--------------------------------
; A hook's handler that does the whole job of the routine in the main ROM which called the hook leaves through ar_drop: it goes back to
; that routine's caller. The hook is RST $30, slot, handler, RET, so the word on the stack that points behind the handler's address is the
; way back into the hook, and the main ROM's return address is the word above it.

; DE = the handler. Out: HL = where the main ROM's return address is on the stack. Changes AF, BC
ar_frame:
                ld      hl,2
                add     hl,sp
ar_frame_lp:
                ld      c,(hl)
                inc     hl
                ld      b,(hl)
                inc     hl
                dec     bc
                ld      a,(bc)
                cp      d
                jr      nz,ar_frame_lp
                dec     bc
                ld      a,(bc)
                cp      e
                jr      nz,ar_frame_lp
                dec     bc
                dec     bc
                ld      a,(bc)
                cp      $F7
                jr      nz,ar_frame_lp
                ret

; Jump here with AF, BC, DE and HL for the caller on the stack, AF on top; HL = where the main ROM's return address is, A = 2 and how
; many bytes above it go as well.
ar_drop:
                ld      e,a
                ld      d,0
                ld      b,h
                ld      c,l
                ex      de,hl
                add     hl,de
                push    hl              ; behind the bytes that go
                ld      hl,2
                add     hl,sp
                ld      a,c
                sub     l
                ld      c,a
                ld      a,b
                sbc     a,h
                ld      b,a             ; BC = the bytes that stay
                add     hl,bc
                pop     de
                dec     hl
                dec     de
                lddr
                inc     de
                ex      de,hl
                ld      sp,hl
                pop     af
                pop     bc
                pop     de
                pop     hl
                ret

;--------------------------------
; H.CHPU: A = the character
; From left to right the main ROM prints what has nothing to do with Arabic.
ar_h_chput:
                ld      c,a
                ld      a,(SCRMOD)
                cp      2
                ret     nc
                ld      a,(ARBFLG)
                or      a
                ld      a,c
                jr      nz,ar_chput
                ld      a,(ESCCNT)
                ld      hl,GRPHED
                or      (hl)
                ret     nz
                ld      a,c
                cp      ' '
                ret     c
                cp      127
                jr      z,ar_h_chput_beside
                jr      nc,ar_chput
ar_h_chput_beside:
                call    ar_beside
                ret     nc
                ld      a,c
ar_chput:
                ld      c,a
                sub     $80
                jr      c,ar_chput_go
                ld      hl,ar_shape_alone
                ld      e,a
                ld      d,0
                add     hl,de
                ld      a,(hl)
                cp      127
                jr      z,ar_chput_do
ar_chput_go:
                ld      a,c
ar_chput_do:
                call    ar_print
                ld      de,ar_h_chput
                call    ar_frame
                ld      bc,9            ; the registers as they were: the four words above the return address
                add     hl,bc
                ld      b,4
ar_chput_regs:
                ld      d,(hl)
                dec     hl
                ld      e,(hl)
                dec     hl
                push    de
                djnz    ar_chput_regs
                dec     hl
                ld      a,10
                jr      ar_drop

; CHPUT. From right to left TTYPOS, the column for commas and TAB, follows only behind a control code, and LF does not count with the small
; letters. ESC does, the rest of its sequence does not.
ar_print:
                call    ar_is_ltr
                jp      z,chput
                push    hl
                push    bc
                ld      c,a
                ld      hl,TTYPOS
                ld      b,(hl)
                call    chput
                ld      a,c
                cp      ' '
                jr      nc,ar_print_keep
                cp      1
                jr      z,ar_print_keep
                cp      13
                jr      z,ar_print_start
                cp      10
                jr      nz,ar_print_done
                ld      a,(ARBFLG)
                dec     a
                jr      nz,ar_print_done
                jr      ar_print_keep
ar_print_start:
                ld      b,0
ar_print_keep:
                ld      (hl),b
ar_print_done:
                ld      a,c
                pop     bc
                pop     hl
                ret

; H.DSPC: the cursor is drawn here, as it has shapes of its own and is character 127, where the main ROM's is 255
ar_h_dspc:
                call    text_mode
                ret     nc
                call    ar_draw_cursor
                ld      de,ar_h_dspc
; Back to the caller of the main ROM's routine, with any registers. DE = the handler
ar_leave:
                push    hl
                push    de
                push    bc
                push    af
                call    ar_frame
                ld      a,2
                jp      ar_drop

; H.INIP, on the MSX1: the font goes to the video memory, in SCREEN 0 the letters 6 dots wide. Another font, in CGPNT, is the main ROM's job.
ar_h_inip:
                ld      hl,(CGPNT + 1)
                ld      de,ar_font
                rst     $20
                ret     nz
                ld      hl,(CGPNT + 1)
                call    ar_load
                ld      a,(SCRMOD)
                or      a
                ld      hl,ar_font6
                call    z,ar_load_letters
                ld      de,ar_h_inip
                jr      ar_leave

; H.QINL, H.INLI, H.PINL: the line editor
ar_h_qinl:
                ld      hl,qinlin
                ld      de,ar_h_qinl
                jr      ar_line
ar_h_inli:
                ld      hl,inlin
                ld      de,ar_h_inli
                jr      ar_line
ar_h_pinl:
                ld      hl,pinlin
                ld      de,ar_h_pinl
ar_line:
                call    text_mode
                ret     nc
                push    de
                call    ar_is_ltr
                call    z,ar_line_edit
                call    nz,ar_read      ; ar_line_edit comes back with Z
                pop     de
                jr      ar_leave
ar_line_edit:
                call    ar_jp_hl
                ld      a,13
                ret     nc
                sbc     a,a             ; Z and C cannot both come from a compare: the flags by hand
                push    af
                pop     bc
                set     6,c
                push    bc
                pop     af
                ret
ar_jp_hl:
                jp      (hl)

; H.READ, before the prompt: text goes to the right again, and there is a line feed, but not behind an error message or "Break". What tells
; them apart is in the hook itself: the handler of H.ERRF puts the address of ar_h_read_quiet there, for one time.
ar_h_read:
                call    text_mode
                jr      nc,ar_to_right
                push    hl
                push    de
                push    bc
                ld      a,(ARBFLG)
                or      a
                call    nz,ar_line_start
                ld      a,10
                call    chput
                pop     bc
                pop     de
                pop     hl
                ret
ar_h_read_quiet:
                push    hl
                ld      hl,ar_h_read
                ld      (H_READ + 2),hl
                pop     hl
ar_to_right:
                xor     a
                ld      (ARBFLG),a
                ret
; Text goes to the right, from the start of the row
ar_line_start:
                call    chput_remove_cursor
                call    ar_to_right
                ld      (TTYPOS),a
                inc     a
                ld      (CSRX),a
                jp      chput_restore_cursor

; H.MAIN: for each line that BASIC reads the keyboard types Latin first
ar_h_main:
                ld      a,(KANAST)
                inc     a
                ret     nz
; The keyboard types Latin, and the lamp of the CODE key is off. Changes AF
ar_latin_keys:
                xor     a
; The same with A = 0, or Arabic with A = 255
ar_keys:
                ld      (KANAST),a
                push    bc
                cpl
                and     $80             ; bit 7 of the sound chip's port B: 0, the lamp is on
                ld      b,a
                ld      a,i
                push    af
                di
                ld      a,15
                out     ($A0),a
                in      a,($A2)
                and     $7F
                or      b
                out     ($A1),a
                pop     af
                pop     bc
                ret     po
                ei
                ret

; H.ERRF: a message, whose text is at HL, goes to the right. The cursor is on a new line already.
ar_h_errf:
                push    hl
                push    de
                push    bc
                ld      a,(H_READ + 3)  ; the hook is still this ROM's?
                cp      ar_h_read >> 8
                jr      nz,ar_h_errf_text
                ld      a,(H_READ + 2)
                cp      ar_h_read & $FF
                jr      nz,ar_h_errf_text
                ld      a,(H_READ)
                cp      $F7
                jr      nz,ar_h_errf_text
                ld      hl,ar_h_read_quiet
                ld      (H_READ + 2),hl
ar_h_errf_text:
                call    text_mode
                jr      nc,ar_h_errf_flag
                call    ar_is_ltr
                call    nz,ar_line_start
ar_h_errf_flag:
                call    ar_to_right
                pop     bc
                pop     de
                pop     hl
                ret

; H.OUTD: LIST. A line's text goes out from BUF, HL behind the character in A. On the screen a run of Arabic letters is turned around, so that it
; reads from right to left; Enter turns it back. A is on the stack above the main ROM's return address. BC, DE and HL are the caller's.
ar_h_outd:
                cp      $80
                ret     c
                push    hl
                push    de
                push    bc
                call    ar_h_outd_turn
                pop     bc
                pop     de
                pop     hl
                ret
ar_h_outd_turn:
                ld      c,a
                ld      a,(PRTFLG)
                ld      b,a
                ld      a,(ARBFLG)
                or      b
                ret     nz
                ld      de,(PTRFIL)
                or      d
                or      e
                ret     nz
                dec     hl
                ld      de,BUF
                push    hl
                sbc     hl,de           ; NC from the OR
                ld      a,h
                pop     hl
                or      a
                ret     nz
                ld      a,(hl)
                cp      c
                ret     nz
                ld      d,h
                ld      e,l
                ld      a,(CSRX)        ; as far as there is a column for it on this row
                ld      b,a
ar_h_outd_start:
                dec     de
                ld      a,(de)
                cp      $80
                jr      c,ar_h_outd_first
                djnz    ar_h_outd_start
ar_h_outd_first:
                inc     de              ; the first of the run's letters on this row
                push    hl
                ld      hl,(CSRX - 1)
                ld      a,(LINLEN)
                sub     h
                pop     hl
                ld      b,h
                ld      c,l
                jr      z,ar_h_outd_last
                push    hl
                ld      h,a
ar_h_outd_end:
                inc     bc
                ld      a,(bc)
                cp      $80
                jr      c,ar_h_outd_end_before
                dec     h
                jr      nz,ar_h_outd_end
                inc     bc
ar_h_outd_end_before:
                dec     bc              ; and the last
                pop     hl
ar_h_outd_last:
                ex      de,hl
                add     hl,bc
                or      a
                sbc     hl,de           ; as far from the end as this one is from the start
                ld      a,(hl)
                push    af
                ld      de,ar_h_outd
                call    ar_frame
                pop     af
                inc     hl
                inc     hl
                inc     hl
                ld      (hl),a
                ret

; H.KEYC: A = the key's number, 8 * row + bit. The CODE key goes from one alphabet to the other, and types 255, for the line editor. The
; keys of rows 0 to 5 type Arabic then, but with CTRL or GRAPH they are the main ROM's. This runs in the interrupt.
ar_h_keyc:
                ld      c,a
                cp      52
                jr      z,ar_h_keyc_code
                cp      64              ; the space bar
                jr      z,ar_h_keyc_arabic
                cp      48
                ret     nc
ar_h_keyc_arabic:
                ld      a,(KANAST)
                inc     a
                ld      a,c
                ret     nz
                ld      a,(NEWKEY + 6)
                ld      e,a
                and     6
                cp      6
                ld      a,c
                ret     nz
                cp      64
                jr      z,ar_h_keyc_space
                ld      hl,ar_key_table
                ld      b,0
                add     hl,bc
                bit     0,e
                jr      nz,ar_h_keyc_get
                ld      c,48            ; with SHIFT
                add     hl,bc
ar_h_keyc_get:
                ld      a,(hl)
                or      a
                call    nz,ar_key_put
                ld      a,48            ; nothing more to type
                ret
ar_h_keyc_space:
                ld      a,' ' + $80
                call    ar_key_put
                ld      a,48
                ret
ar_h_keyc_code:
                ld      a,(KANAST)
                inc     a
                jr      z,ar_h_keyc_set
                ld      a,255
ar_h_keyc_set:
                call    ar_keys
                ld      a,255
                call    ar_key_put
                ld      a,48
                ret

; A into the keyboard buffer, with a click
ar_key_put:
                ld      hl,(PUTPNT)
                ld      (hl),a
                inc     hl
                ld      a,l
                cp      (KEYBUF + 40) & $FF
                jr      nz,ar_key_put_next
                ld      hl,KEYBUF
ar_key_put_next:
                ld      a,(GETPNT)
                cp      l
                ret     z               ; full
                ld      (PUTPNT),hl
                ld      a,(CLIKSW)
                or      a
                ret     z
                ld      hl,CLIKFL
                ld      a,(hl)
                or      a
                ret     nz
                ld      a,$0F           ; bit 7 of port C: set
                ld      (hl),a
                out     (PPI_REGS),a
                ld      b,14
ar_key_click:
                djnz    ar_key_click
                dec     a               ; reset
                out     (PPI_REGS),a
                ret

;--------------------------------
; Putting characters on the screen

; Z: text goes to the right. Every other register is kept
ar_is_ltr:
                push    bc
                ld      b,a
                ld      a,(ARBFLG)
                or      a
                ld      a,b
                pop     bc
                ret

; The header of a graphic character, for chput_decode_char: A and the flags as CNVCHR's. From right to left it is an ordinary character, a
; blank one: C and NZ say so.
ar_header:
                call    ar_is_ltr
                jp      z,B_CNVCHR
                ld      hl,GRPHED
                ld      (hl),0
                cp      1
                jr      z,ar_header_one
                cp      a
                scf
                ret
ar_header_one:
                or      a
                scf
                ret

; CR: to the side where a line starts
ar_cr:
                call    ar_is_ltr
                jp      z,chput_ctrl_cr
                ld      a,(LINLEN)
                ld      (CSRX),a
                ret

; LF: the tall letters have two rows
ar_lf:
                ld      a,(ARBFLG)
                cp      2
                call    z,chput_ctrl_lf
                jp      chput_ctrl_lf

; The cursor one to the left, and from the first column to the next line
ar_advance:
                ld      hl,(CSRY)
                dec     h
                jp      nz,chput_set_csr
                ld      a,l
                call    inlin_linttb
                ld      (hl),0          ; the line goes on
                call    ar_cr
                jr      ar_lf

; A tall letter on the bottom row: the screen goes up one row first. Keeps A
ar_room:
                push    af
                ld      a,(ARBFLG)
                cp      2
                jr      nz,ar_room_done
                call    text_bottom
                ld      hl,CSRY
                cp      (hl)
                jr      nz,ar_room_done
                call    chput_scroll_up
                ld      hl,CSRY
                dec     (hl)
ar_room_done:
                pop     af
                ret

; C: there is an Arabic letter in the cell left or right of the cursor. DE = where the cursor's cell is in the video memory. Keeps BC
ar_beside:
                call    curs2hl
                ld      d,h
                ld      e,l
                ld      a,(CSRX)
                dec     a
                jr      z,ar_beside_first
                dec     hl
                call    setrd
                ex      (sp),hl
                ex      (sp),hl
                in      a,(VDP_DATA)
                ld      l,a
                jr      ar_beside_cell
ar_beside_first:
                call    setrd           ; the first column: nothing on the left
                ld      l,0
                ex      (sp),hl
                ex      (sp),hl
ar_beside_cell:
                in      a,(VDP_DATA)    ; the cell itself
                ld      a,(CSRX)
                ld      h,a
                ld      a,(LINLEN)
                cp      h
                in      a,(VDP_DATA)
                jr      nz,ar_beside_right
                xor     a               ; the last one: nothing on the right
ar_beside_right:
                or      l
                add     a,a
                ret

; A character of a string, A, into the cell at the cursor, in the shape its neighbours give it; and they get theirs. The cursor
; itself is off. Codes below 128 go as they are.
ar_cell:
                cp      $80
                jr      c,ar_cell_code
                ld      hl,ar_shape_alone - $80
                ld      c,a
                ld      b,0
                add     hl,bc
                ld      a,(hl)
ar_cell_code:
                ld      c,a
                ld      a,(NOCON)
                or      a
                jr      nz,ar_cell_single
                ld      a,c
                cp      $80
                jr      nc,ar_cell_join
                call    ar_beside
                jr      c,ar_cell_join
                ex      de,hl
                ld      a,c
                jp      ar_put
ar_cell_single:
                ld      a,c
                call    curs2hl
                jp      ar_put

; The cells around the cursor in their shapes, after it was moved there. A blank is no letter.
ar_fix:
                call    rd_curs
                ld      c,a

; C = the screen code for the cell at the cursor. A window of nine cells goes on the stack; the cell itself is the fifth. A cell outside the row
; counts as a blank.
ar_cell_join:
                ld      hl,-9
                add     hl,sp
                ld      sp,hl
                ex      de,hl           ; DE = the window
                call    curs2hl
                push    hl
                ld      a,(CSRX)
                dec     a
                cp      4
                jr      c,ar_window_start
                ld      a,4
ar_window_start:
                ld      b,a             ; so many cells on the left are in the row
                ld      a,l
                sub     b
                ld      l,a
                jr      nc,ar_window_read
                dec     h
ar_window_read:
                call    setrd           ; never below address 0: in the MSX2's own screens that is no place near the end of 16 KB
                ex      de,hl
                push    hl
                ld      a,4
                sub     b
                jr      z,ar_window_cells
ar_window_before:
                ld      (hl),0          ; the others are blank
                inc     hl
                dec     a
                jr      nz,ar_window_before
ar_window_cells:
                ld      a,b
                add     a,5
                ld      b,a
ar_window_lp:
                in      a,(VDP_DATA)
                ld      (hl),a
                inc     hl
                djnz    ar_window_lp
                ld      a,(LINLEN)
                ld      b,a
                ld      a,(CSRX)
                add     a,4
                sub     b
                jr      c,ar_window_done
                jr      z,ar_window_done
                ld      b,a             ; so many are past the end of the row
ar_window_after:
                dec     hl
                ld      (hl),0
                djnz    ar_window_after
ar_window_done:
                pop     hl
                inc     hl
                inc     hl
                inc     hl
                inc     hl
                ld      (hl),c
                pop     de              ; DE = where the cell is in the video memory
                call    ar_shape
                ex      de,hl
                call    ar_put          ; always
                ex      de,hl
                ; the cell to the right, and behind a vowel sign the next one too
                push    hl
                push    de
                call    ar_right
                call    ar_type
                cp      $40
                jr      c,ar_join_left
                cp      $80
                call    c,ar_right
ar_join_left:
                pop     de
                pop     hl
                call    ar_left
                call    ar_type
                cp      $40
                jr      c,ar_join_done
                cp      $80
                call    c,ar_left
ar_join_done:
                ld      hl,9
                add     hl,sp
                ld      sp,hl
                ret

ar_right:
                inc     hl
                inc     de
                jr      ar_reshape
ar_left:
                dec     hl
                dec     de
; The cell at HL of the window, DE in the video memory, gets the shape it should have. Keeps HL and DE
ar_reshape:
                call    ar_type
                ret     z
                ld      c,(hl)
                call    ar_shape
                cp      c
                ret     z
                ex      de,hl
                call    ar_put
                ex      de,hl
                ret

; The screen code A to HL in the video memory, and with the tall letters the lower half to the row below. Keeps BC, DE and HL
ar_put:
                call    wrtvrm
                push    bc
                ld      b,a
                ld      a,(ARBFLG)
                cp      2
                jr      nz,ar_put_done
                push    hl
                push    de
                ld      a,' '
                bit     7,b
                jr      z,ar_put_low
                ld      e,b
                ld      d,0
                push    hl
                ld      hl,ar_lower - $80
                add     hl,de
                ld      a,(hl)
                pop     hl
ar_put_low:
                push    af
                call    text_bytes_per_line
                pop     af
                add     hl,bc
                call    wrtvrm
                pop     de
                pop     hl
ar_put_done:
                pop     bc
                ret

; What the cell at HL of the window is: A = the number of its letter, and in the bits 7 and 6 how it joins: 0 not at all (then Z), $40 a vowel
; sign, $80 with the letter on its right, $C0 on both sides. Keeps the rest
ar_type:
                ld      a,(hl)
                sub     $80
                jr      nc,ar_type_get
                xor     a
                ret
ar_type_get:
                push    hl
                push    bc
                ld      c,a
                ld      b,0
                ld      hl,ar_kind
                add     hl,bc
                ld      a,(hl)
                pop     bc
                pop     hl
                or      a
                ret

; NC: the vowel sign at HL is on the line between two letters
ar_on_line:
                inc     hl
                call    ar_type
                dec     hl
                cp      $C0
                ret     c
                dec     hl
                call    ar_type
                inc     hl
                cp      $80
                ret

; NC: the cell at HL joins the one on its left, if that joins it
ar_gives:
                call    ar_type
                cp      $C0
                ret     nc
                cp      $80
                ccf
                ret     c
                jr      ar_sign
; NC: the cell at HL joins the one on its right, if that joins it
ar_takes:
                call    ar_type
                cp      $80
                ret     nc
ar_sign:
                cp      $40
                ret     c
                jr      ar_on_line

; A = the code of the shape that the cell at HL should have, now also in the window. Changes B
ar_shape:
                call    ar_type
                ld      a,(hl)
                ret     z
                ld      b,0
                call    ar_gives
                jr      c,ar_shape_right
                dec     hl
                call    ar_takes
                inc     hl
                jr      c,ar_shape_right
                inc     b               ; joined on the left
ar_shape_right:
                call    ar_takes
                jr      c,ar_shape_get
                inc     hl
                call    ar_gives
                dec     hl
                jr      c,ar_shape_get
                inc     b
                inc     b               ; on the right
ar_shape_get:
                call    ar_type
                and     $3F
                push    hl
                push    de
                ld      l,a
                ld      h,0
                add     hl,hl
                add     hl,hl
                ld      e,b
                ld      d,0
                add     hl,de
                ld      de,ar_shapes
                add     hl,de
                ld      a,(hl)
                pop     de
                pop     hl
                ld      (hl),a
                ret

; The cursor: the character under it goes to CURSAV, and character 127 gets its picture, turned over where the cursor's shape is.
ar_draw_cursor:
                call    rd_curs
                ld      (CURSAV),a
                ld      l,a
                ld      h,0
                add     hl,hl
                add     hl,hl
                add     hl,hl
                ld      de,(CGPBAS)
                add     hl,de
                ld      de,LINWRK
                ld      bc,8
                call    ldirmv
                ld      a,(CSTYLE)
                cp      5
                jr      c,ar_draw_cursor_shape
                ld      a,1
ar_draw_cursor_shape:
                add     a,a
                add     a,a
                add     a,a
                ld      e,a
                ld      d,0
                ld      hl,ar_cursors
                add     hl,de
                ld      de,LINWRK
                ld      b,8
ar_draw_cursor_lp:
                ld      a,(de)
                xor     (hl)
                ld      (de),a
                inc     hl
                inc     de
                djnz    ar_draw_cursor_lp
                ld      hl,(CGPBAS)
                ld      de,127 * 8
                add     hl,de
                ex      de,hl
                ld      hl,LINWRK
                ld      bc,8
                call    ldirvm
                call    curs2hl
                ld      a,127
                jp      wrtvrm

ar_cursors:
                db      $FF,$FF,$FF,$FF,$FF,$FF,$FF,$FF ; 0: the full square
                db      $00,$00,$00,$00,$00,$00,$FF,$FF ; 1 and others: its lower part
                db      $3C,$04,$04,$04,$04,$04,$04,$3C ; 2: a right bracket, Arabic at the cursor
                db      $FC,$84,$84,$84,$84,$84,$84,$FC ; 3: an empty square, Arabic over what is there
                db      $F0,$80,$80,$80,$80,$80,$80,$F0 ; 4: a left bracket, Arabic behind the cursor

; HL = the address in the video memory of the cell at the cursor, or at column H and row L. Keeps the rest
curs2hl:
                ld      hl,(CSRY)
curs2hl_at:
                push    af
                push    bc
                push    de
                call    text_bytes_per_line
                ld      a,(LINLEN)
                neg
                add     a,c
                inc     a
                srl     a               ; the free cells at the left
                add     a,h
                dec     a
                ld      b,a
                dec     l
                ld      a,l
                add     a,a
                add     a,a
                add     a,a
                ld      l,a
                ld      h,0
                ld      e,l
                ld      d,h
                add     hl,hl
                add     hl,hl           ; 32 cells for a row
                bit     5,c
                jr      z,curs2hl_80
                bit     3,c
                jr      z,curs2hl_32
                add     hl,de           ; 40
                jr      curs2hl_32
curs2hl_80:
                add     hl,de
                add     hl,hl
curs2hl_32:
                ld      e,b
                add     hl,de
                ld      de,(NAMBAS)
                add     hl,de
                pop     de
                pop     bc
                pop     af
                ret

; BC = the cells of a row in the video memory. Changes AF
text_bytes_per_line:
                ld      bc,32
                ld      a,(SCRMOD)
                or      a
                ret     nz
                ld      c,40
                ld      a,(LINLEN)
                cp      41
                ret     c
                ld      c,80
                ret

search_table:                           ; B entries at HL: a byte, its routine
                cp      (hl)
                inc     hl
                jr      z,search_found
                inc     hl
                inc     hl
                djnz    search_table
                ret
search_found:
                ld      a,(hl)
                inc     hl
                ld      h,(hl)
                ld      l,a
                jp      (hl)

;--------------------------------
; Reading a line from right to left, for INPUT and LINE INPUT. Characters come behind each other, and BS, DEL and the cursor key to the right
; take the last one away. Nothing else is edited. HL = qinlin: the prompt "? " first
; Output: as PINLIN's
ar_read:
                push    hl
                ld      a,255           ; the keyboard types Arabic
                call    ar_keys
                pop     de
                ld      hl,qinlin
                rst     $20
                jr      nz,ar_read_start
                ld      a,'?' + $80
                call    ar_print
                ld      a,' ' + $80
                call    ar_print
ar_read_start:
                ld      a,','
                ld      (BUF - 1),a
                ld      bc,BUF
ar_read_lp:
                push    bc
                call    chget
                pop     bc
                cp      255
                jr      z,ar_read_lp    ; the CODE key: it has done its work
                cp      13
                jr      z,ar_read_end
                cp      3
                jr      z,ar_read_break
                cp      8
                jr      z,ar_read_back
                cp      28
                jr      z,ar_read_back
                cp      127
                jr      z,ar_read_back
                cp      ' '
                jr      c,ar_read_lp
                ld      hl,BUF + 254
                or      a
                sbc     hl,bc
                jr      z,ar_read_lp    ; full
                ld      (bc),a
                inc     bc
                call    ar_print
                jr      ar_read_lp

ar_read_back:
                ld      hl,BUF
                or      a
                sbc     hl,bc
                jr      z,ar_read_lp
                dec     bc
                push    bc
                call    chput_remove_cursor
                ld      hl,(CSRY)
                ld      a,(LINLEN)
                cp      h
                inc     h
                jr      nz,ar_read_blank
                ld      h,1             ; from the last column to the first of the line above
                ld      a,(ARBFLG)
                cpl
                inc     a
                add     a,l
                ld      l,a
ar_read_blank:
                ld      (CSRY),hl
                ld      a,' '
                call    ar_cell
                call    chput_restore_cursor
                pop     bc
                jr      ar_read_lp

ar_read_break:
                ld      bc,BUF
                scf
ar_read_end:                            ; NC behind the compare with 13
                push    af
                xor     a
                ld      (bc),a
                ld      a,13
                call    ar_print
                ld      a,10
                call    ar_print
                ld      hl,BUF - 1
                pop     af
                ret

;--------------------------------
; The Arabic part of the line editor. While the keyboard types Arabic a letter goes in at the cursor, which stays where it is, so that a word
; grows to the left; or over the one at the cursor, which goes to the left; or behind the cursor. INS and SELECT choose.

; The mode for a new line: Keeps A
ar_mode:
                push    af
                ld      a,(KANAST)
                inc     a
                ld      a,2
                jr      z,ar_mode_new
                ld      a,(INSFLG)
                sub     2
                cp      3
                jr      nc,ar_mode_done ; not an Arabic one
                xor     a
ar_mode_new:
                ld      (INSFLG),a
                ld      (CSTYLE),a
ar_mode_done:
                pop     af
                ret

; Behind a control code: Latin insert mode ends, an Arabic one stays. Enter ends mode 4, and mode 2 follows mode 3. Keeps A
ar_mode_end:
                push    af
                ld      a,(KANAST)
                inc     a
                ld      a,0
                jr      nz,ar_mode_new
                pop     af
                push    af
                cp      13
                jr      nz,ar_mode_done
                ld      a,(INSFLG)
                sub     4
                jr      z,ar_mode_new
                ld      a,2
                jr      ar_mode_new

; The key A in the line editor. It comes back when the key is an ordinary one, and HL = INSFLG follows.
ar_key:
                ld      c,a
                inc     a
                jr      z,ar_key_code
                ld      a,c
                cp      8
                jr      z,ar_key_bs
                ld      a,(KANAST)
                inc     a
                ld      a,c
                jr      nz,ar_key_latin
                pop     hl              ; not back but on in the editor
                cp      127
                jr      z,ar_key_del
                cp      $12             ; INS
                jr      z,ar_key_ins
                cp      $18             ; SELECT
                jr      z,ar_key_sel
                cp      9
                jr      z,ar_key_none
                cp      $1B
                jr      z,ar_key_none
                cp      $80
                jr      nc,ar_key_letter
                jp      (hl)
ar_key_bs:
                call    rd_curs         ; on an Arabic letter BS is DEL
                cp      $80
                ld      a,c
                ret     c
                pop     hl
                call    inlin_lastrow_cur
                call    ar_delete_back
                jr      ar_key_none
ar_key_del:
                jp      inlin_del
ar_key_latin:
                cp      $18             ; SELECT does nothing then
                ret     nz
                pop     hl
                jr      ar_key_none
ar_key_ins:
                ld      a,(INSFLG)
                sub     4
                jr      z,ar_key_two
                ld      a,4
                jr      ar_key_set
ar_key_sel:
                ld      a,(INSFLG)
                sub     3
                jr      z,ar_key_two
                ld      a,3
                jr      ar_key_set
ar_key_two:
                ld      a,2
ar_key_set:
                ld      (INSFLG),a
                ld      (CSTYLE),a
ar_key_none:
                jp      inlin_esc

; The CODE key. Back to Latin the cursor goes behind the word that grew at it.
ar_key_code:
                pop     hl
                ld      a,(KANAST)
                inc     a
                jr      z,ar_key_two
                ld      a,(INSFLG)
                cp      2
                jr      nz,ar_key_code_off
                call    inlin_lastrow_cur ; E := the line's last row
ar_key_code_lp:
                call    rd_curs
                cp      $80
                jr      c,ar_key_code_off
                call    inlin_next
                jr      nz,ar_key_code_lp
                call    ar_next_row
ar_key_code_off:
                xor     a
                jr      ar_key_set

; A letter, in C. Insert mode 4 puts it behind the cell at the cursor; if no Arabic letter is there the cursor goes along, and mode 2 begins.
ar_key_letter:
                ld      a,(INSFLG)
                cp      3
                jr      z,ar_key_over
                cp      4
                jr      nz,ar_key_insert
                call    rd_curs
                cp      $80
                jr      nc,ar_key_insert
                call    inlin_lastrow_cur
                call    inlin_next
                call    z,ar_next_row
                ld      a,3             ; until it is in: the cursor does not go along to the next row
                ld      (INSFLG),a
                ld      a,c
                call    inlin_type
                jp      ar_key_two
ar_key_insert:
                ld      a,c
                call    inlin_type      ; INSFLG is not 0: it makes room, and ar_insert puts it there
                jr      ar_key_none
; Mode 3: over the letter at the cursor, which goes to the left; from the first column to the end of the row below, a new one if the line ends here.
ar_key_over:
                ld      a,c
                call    ar_cell
                ld      hl,CSRX
                dec     (hl)
                jr      nz,ar_key_none
                inc     (hl)
                call    inlin_lastrow_cur
                ld      a,(CSRY)
                cp      e
                call    z,ar_new_row
                ld      hl,(CSRY)
                inc     l
                call    inlin_lastcol
                jr      ar_key_none
; The line is full: the cursor goes to the start of a new row below it. Keeps BC
ar_next_row:
                push    bc
                call    ar_new_row
                pop     bc
                ld      hl,(CSRY)
                ld      h,1
                inc     l
                ld      (CSRY),hl
                ret
ar_new_row:
                xor     a               ; no character
                push    af
                ld      hl,(CSRY)
                push    hl
                jp      inlin_insert_row

; How the line editor stores a line: a run of Arabic letters is read from right to left, but each row for itself. So the last character of a full
; row is, if it ends with a run, the run's leftmost letter; and the first one of a row that starts with a run is the run's rightmost letter.

; Room for the character A at the cursor, in the logical line that ends on row E with a blank. An Arabic letter goes in too, and C is set: at the
; cursor, which stays on it; in insert mode 4 behind the cell at the cursor, which stays on that cell. Else NC, A kept and the cursor at the room.
ar_insert:
                push    af
                ld      hl,(CSRY)
                ld      b,h             ; B = the column where it goes in, and what is there goes to the right
                ld      c,h             ; C = the column of what the cursor stays on; 0 when that is in its place
                ld      d,' '           ; D = the character that goes in
                cp      $80
                jr      c,ar_insert_first
                ld      a,(KANAST)
                inc     a
                jr      nz,ar_insert_first
                pop     hl
                push    hl
                ld      l,h
                ld      h,0
                ld      de,ar_shape_alone - $80
                add     hl,de
                ld      d,(hl)
                call    inlin_lastrow_cur
                ld      a,(INSFLG)
                sub     3
                jr      c,ar_insert_first
                add     a,b
                cp      b
                ld      b,a
                jr      nz,ar_insert_first
                ld      c,0
ar_insert_first:
                ld      hl,(CSRY)
                push    hl              ; the cursor afterwards
ar_insert_row:
                call    ar_row_out      ; L = the place of the character that has to leave the row, counted with the new one
                ld      a,c
                or      a
                jr      z,ar_insert_move
                cp      l
                jr      z,ar_insert_move ; it is the one that leaves
                jr      c,ar_insert_stay
                dec     a
ar_insert_stay:
                ld      h,a
                ld      c,l
                ld      a,(CSRY)
                ld      l,a
                ex      (sp),hl
                ld      l,c
                ld      c,0
ar_insert_move:
                ld      a,l
                cp      b
                jr      z,ar_insert_next
                push    bc
                jr      c,ar_insert_left
                ld      c,l
                dec     c               ; from B to L - 1
                jr      ar_insert_slide
ar_insert_left:
                dec     b               ; from B - 1 down to L
                ld      c,l
ar_insert_slide:
                call    ar_slide
                pop     bc
ar_insert_next:
                ld      hl,CSRY
                ld      a,(hl)
                cp      e
                jr      z,ar_insert_done
                inc     (hl)
                call    ar_row_first
                ld      a,d
                cp      $80
                ld      b,1
                jr      c,ar_insert_row_2
                ld      a,l
                or      a
                jr      z,ar_insert_row_2
                ld      b,l
                inc     b               ; behind the run's rightmost letter
ar_insert_row_2:
                ld      a,c
                or      a
                jr      z,ar_insert_row
                ld      c,b
                jr      ar_insert_row
ar_insert_done:
                pop     hl
                ld      (CSRY),hl
                pop     af
                cp      $80
                ccf
                ret     nc
                ld      l,a
                ld      a,(KANAST)
                inc     a
                ld      a,l
                scf
                ret     z
                or      a
                ret

; With D put in at column B (1 to LINLEN + 1) of the cursor's row, what leaves it? L = its place, 1 to LINLEN + 1: the row's last one, or the
; leftmost of the run that ends the row. Changes AF, H, CSRX
ar_row_out:
                ld      a,(LINLEN)
                ld      (CSRX),a
                ld      l,a
                inc     l               ; so far
ar_row_out_lp:
                ld      a,(CSRX)
                cp      b
                jr      c,ar_row_out_new
                push    hl
                call    rd_curs
                pop     hl
                cp      $80
                ret     c
                ld      hl,CSRX
                ld      a,(hl)
                dec     (hl)
                ld      l,a
                inc     l
                jr      ar_row_out_lp
ar_row_out_new:
                ld      a,d
                cp      $80
                ret     c
                ld      l,b
ar_row_out_left:
                ld      a,(CSRX)
                or      a
                ret     z
                push    hl
                call    rd_curs
                pop     hl
                cp      $80
                ret     c
                ld      hl,CSRX
                ld      a,(hl)
                dec     (hl)
                ld      l,a
                jr      ar_row_out_left

; L = how many Arabic letters the cursor's row starts with. Changes AF, H, CSRX
ar_row_first:
                ld      l,0
ar_row_first_lp:
                ld      a,(LINLEN)
                cp      l
                ret     z
                ld      a,l
                inc     a
                ld      (CSRX),a
                push    hl
                call    rd_curs
                pop     hl
                cp      $80
                ret     c
                inc     l
                jr      ar_row_first_lp

; The character D goes into column B of the cursor's row, what was there into the next one, and so on up or down to column C, whose character
; comes back in D. The letters at both ends get their shapes. Changes AF, HL, CSRX
ar_slide:
                push    bc
ar_slide_lp:
                ld      a,b
                ld      (CSRX),a
                call    rd_curs
                push    af
                ld      a,d
                call    wrtvrm
                pop     af
                ld      d,a
                ld      a,b
                cp      c
                jr      z,ar_slide_end
                inc     b
                jr      c,ar_slide_lp
                dec     b
                dec     b
                jr      ar_slide_lp
ar_slide_end:
                pop     bc
                ld      a,(NOCON)
                or      a
                ret     nz
                push    bc
                push    de
                call    ar_fix          ; at column C
                pop     de
                pop     bc
                ld      a,b
                cp      c
                ret     z
                ld      (CSRX),a
                push    bc
                push    de
                call    ar_fix
                pop     de
                pop     bc
                ret

; DEL: the character at the cursor goes, and the logical line, which ends on row E, closes up. The cursor stays on what follows: the letter on
; the left, if both are Arabic.
ar_delete:
                ld      hl,(CSRY)
                dec     h
                jr      ar_delete_start
; BS on an Arabic letter. With one on its right: in insert modes 2 and 3 this one goes and the cursor stays on that one; else that one goes. Without one the
; cursor goes, when the run came from the row above, to its last letter there; else BS is as DEL.
ar_delete_back:
                ld      hl,(CSRY)
                ld      a,(LINLEN)
                cp      h
                jr      z,ar_delete_above
                inc     h
                ld      (CSRY),hl
                push    hl
                call    rd_curs
                pop     hl
                cp      $80
                jr      c,ar_delete_alone
                ld      a,(INSFLG)
                cp      2
                jr      z,ar_delete_this
                cp      3
                jr      nz,ar_delete
ar_delete_this:
                dec     h
                ld      (CSRY),hl
                jr      ar_delete_start
ar_delete_alone:
                dec     h
                ld      (CSRY),hl
ar_delete_above:
                push    hl              ; the cursor
                call    ar_back
                ld      hl,(CSRY)
                dec     h
                jr      nz,ar_delete_like
                ld      a,l
                dec     a
                jr      z,ar_delete_like
                ld      l,a
                call    inlin_linttb
                jr      nz,ar_delete_like ; a line starts here
                call    ar_last
                cp      $80
                jr      c,ar_delete_like
                call    ar_back
                ld      hl,(CSRY)
                ex      (sp),hl         ; the cursor afterwards
                ld      (CSRY),hl
                ld      b,h
                ld      c,0
                jr      ar_delete_row
ar_delete_like:
                pop     hl
                ld      (CSRY),hl
                jr      ar_delete
; To the last column of the row above the cursor's. A = the character there
ar_last:
                ld      hl,(CSRY)
                dec     l
                call    inlin_lastcol
                jp      rd_curs

; H = the column where the cursor goes if this is an Arabic letter
ar_delete_start:
                ld      a,(CSRX)
                ld      b,a             ; B = the empty column
                push    hl
                call    rd_curs
                pop     hl
                cp      $80
                jr      c,ar_delete_first
                ld      a,h
                or      a
                jr      z,ar_delete_first
                ld      (CSRX),a
                push    hl
                call    rd_curs
                pop     hl
                cp      $80
                jr      c,ar_delete_first
                push    hl
                ld      c,h             ; C = that column + 1: there if the letters move to the right. 0: it stays
                inc     c
                jr      ar_delete_row
ar_delete_first:
                ld      h,b
                push    hl              ; the cursor afterwards
                ld      c,0
ar_delete_row:
                ld      l,0             ; what comes in: a blank on the last row, or the first character of the next row
                ld      d,' '
                ld      a,(CSRY)
                cp      e
                jr      z,ar_delete_find
                ld      hl,CSRY
                inc     (hl)
                call    ar_row_first
                ld      a,l
                or      a
                jr      nz,ar_delete_get
                inc     l
ar_delete_get:
                ld      a,l
                ld      (CSRX),a
                push    hl
                call    rd_curs
                ld      d,a
                ld      hl,CSRY
                dec     (hl)
                pop     hl
ar_delete_find:
                ld      h,l
                push    hl
                call    ar_row_in
                ld      a,l
                pop     hl
                ld      l,a             ; H = its column there, L = where it goes
                cp      b
                jr      nc,ar_delete_slide
                ld      a,c
                or      a
                jr      z,ar_delete_slide
                ex      (sp),hl         ; the letters left of the empty column move to it, and the cursor with them
                ld      h,c
                ex      (sp),hl
ar_delete_slide:
                push    hl
                ld      c,b
                ld      b,l
                call    ar_slide        ; from L to the empty column
                pop     hl
                ld      b,h
                ld      c,0             ; the cursor's column is right from now on
                ld      a,(CSRY)
                cp      e
                jr      z,ar_delete_done
                ld      hl,CSRY
                inc     (hl)
                jr      ar_delete_row
ar_delete_done:
                pop     hl
                ld      (CSRY),hl
                ret

; Where D goes as the last one of the cursor's row, when the character in column B goes. L = the column: the row's last one, or for an Arabic letter
; in front of the run that ends the row. Changes AF, H, CSRX
ar_row_in:
                ld      a,(LINLEN)
                ld      l,a
                ld      (CSRX),a
                ld      a,d
                cp      $80
                ret     c
ar_row_in_lp:
                ld      a,(CSRX)
                or      a
                ret     z
                push    hl
                call    rd_curs
                pop     hl
                cp      $80
                ret     c
                ld      a,(CSRX)
                cp      b
                jr      z,ar_row_in_empty
                ld      l,a
                cp      b
                jr      c,ar_row_in_empty
                dec     l               ; it comes one to the left
ar_row_in_empty:
                ld      a,(CSRX)
                dec     a
                ld      (CSRX),a
                jr      ar_row_in_lp

; BS came to the cell at the cursor: from a run of Arabic letters it takes the last one, the leftmost
ar_back:
                call    rd_curs
                cp      $80
                ret     c
ar_back_lp:
                ld      hl,CSRX
                dec     (hl)
                jr      z,ar_back_end
                call    rd_curs
                cp      $80
                jr      nc,ar_back_lp
                ld      hl,CSRX
ar_back_end:
                inc     (hl)
                ret

; Enter: the run of Arabic letters that starts at the cursor goes into BUF, from right to left. The cursor ends on the run's last cell of the row.
; BC, D and Z as for inlin_take
ar_run:
                ld      a,(CSRX)
                push    af              ; its first column
ar_run_end:
                ld      a,(LINLEN)
                ld      hl,CSRX
                cp      (hl)
                jr      z,ar_run_last
                inc     (hl)
                call    rd_curs
                cp      $80
                jr      nc,ar_run_end
                ld      hl,CSRX
                dec     (hl)
ar_run_last:
                pop     hl              ; H = its first column
                ld      a,(CSRX)
                ld      l,a             ; and L the last
                push    hl
ar_run_lp:
                call    rd_curs
                call    ar_letter_of
                call    inlin_take
                pop     hl
                ret     z               ; BUF is full
                push    hl
                ld      a,(CSRX)
                cp      h
                jr      z,ar_run_done
                dec     a
                ld      (CSRX),a
                jr      ar_run_lp
ar_run_done:
                pop     hl
                ld      a,l
                ld      (CSRX),a
                or      a               ; NZ
                ret

; A character of the screen, A, as it is in a string. Changes F, HL
ar_letter_of:
                cp      $80
                ret     c
                push    bc
                ld      c,a
                ld      b,0
                ld      hl,ar_letters - $80
                add     hl,bc
                ld      a,(hl)
                pop     bc
                ret

                include "chput.asm"
                include "inlin.asm"

;--------------------------------
; The CALL statements. HL = the text behind the name, and it stays.

; CALL ARB0, ARB1, ARB2: text goes to the left, in letters of 6x8, 8x8 or 8x16 dots
as_arb0:
                ld      de,ar_font6
                ld      c,1
                jr      as_arabic
as_arb1:
                ld      de,0
                ld      c,1
                jr      as_arabic
as_arb2:
                ld      de,ar_font16
                ld      c,2
as_arabic:
                push    hl
                push    de
                call    text_mode
                call    c,chput_remove_cursor
                ld      a,c
                ld      (ARBFLG),a
                call    ar_cr
                pop     de
                call    text_mode
                jr      nc,as_done
                push    de
                ld      hl,ar_font
                call    ar_load
                pop     hl
                ld      a,h
                or      a
                call    nz,ar_load_letters
                ld      a,(ARBFLG)
                cp      2
                call    z,ar_load_lower
                call    chput_restore_cursor
as_done:
                pop     hl
                or      a
                ret

; CALL LATIN, CALL ENGL: to the right. The letters on the screen stay as they are.
as_engl:
as_latin:
                push    hl
                call    text_mode
                call    c,chput_remove_cursor
                xor     a
                ld      (ARBFLG),a
                ld      (TTYPOS),a
                ld      (KANAST),a      ; the keyboard types Latin letters again
                ld      (INSFLG),a
                ld      (CSTYLE),a
                inc     a
                ld      (CSRX),a
                call    text_mode
                call    c,chput_restore_cursor
                jr      as_done

; CALL NOCON, CALL RECON: letters printed from now on are not joined, or are
as_nocon:
                ld      a,1
                jr      as_con
as_recon:
                xor     a
as_con:
                ld      (NOCON),a
                or      a
                ret

; CALL INDVAL, ARBVAL: the digits 0 to 9 show as Arabic ones, or as Latin ones; ARBNUM, INDNUM: the same the other way round for codes $B0-$B9
as_indval:
                ld      de,$90 * 256 + '0'
                jr      as_digits
as_arbval:
                ld      de,'0' * 256 + '0'
                jr      as_digits
as_arbnum:
                ld      de,'0' * 256 + $90
                jr      as_digits
as_indnum:
                ld      de,$90 * 256 + $90
as_digits:                              ; the pictures of ten characters from D on in the ROM, to E on in the video memory
                push    hl
                call    text_mode
                jr      nc,as_done
                push    de
                ld      l,e
                ld      de,(CGPBAS)
                call    as_eight
                pop     bc
                push    hl
                ld      l,b
                ld      de,ar_font
                call    as_eight
                pop     de
                ld      bc,10 * 8
                call    ldirvm
                jr      as_done
as_eight:                               ; HL = DE + 8 * L
                ld      h,0
                add     hl,hl
                add     hl,hl
                add     hl,hl
                add     hl,de
                ret

; CALL DCOLOR: white on dark blue, with a light blue border; in SCREEN 1 the Arabic half of the characters is white on black
as_dcolor:
                push    hl
                ld      hl,FORCLR
                ld      (hl),15
                inc     hl
                ld      (hl),4
                inc     hl
                ld      (hl),7
                call    B_CHGCLR
                ei
                ld      a,(SCRMOD)
                dec     a
                jr      nz,as_done
                ld      hl,(T32COL)
                ld      de,16
                add     hl,de
                ld      bc,16
                ld      a,$F1
                call    filvrm
                ld      bc,$F707        ; register 7: the border, and a colour for text that SCREEN 1 does not use
                call    B_WRTVDP
                ei
                jp      as_done

; CALL FNKEY: the texts of the function keys
as_fnkey:
                push    hl
                ld      hl,as_fnkey_texts
                ld      de,FNKSTR
                ld      b,10
as_fnkey_lp:
                ld      c,16
as_fnkey_char:
                ld      a,(hl)
                ld      (de),a
                inc     de
                dec     c
                inc     hl
                or      a
                jr      nz,as_fnkey_char
as_fnkey_pad:
                ld      (de),a
                inc     de
                dec     c
                jr      nz,as_fnkey_pad
                djnz    as_fnkey_lp
                ld      a,($002D)       ; F7 is _arb2 on the MSX1 and _arb0 on the MSX2
                or      a
                jr      z,as_fnkey_show
                ld      a,'0'
                ld      (FNKSTR + 6 * 16 + 4),a
as_fnkey_show:
                call    B_FNKSB
                jp      as_done
as_fnkey_texts:
                db      "color ",0
                db      "_arb1 ",0
                db      "goto ",0
                db      "list ",0
                db      "run",13,0
                db      "_dcolor",0
                db      "_arb2 ",0
                db      "_engl ",0
                db      "list.",13,30,30,0
                db      12,"run",13,0

; The font at HL to the video memory, all of it, or the letters from $80 to $FE only
ar_load:
                ld      de,(CGPBAS)
                ld      bc,256 * 8
                jp      ldirvm
ar_load_letters:
                push    hl
                ld      hl,(CGPBAS)
                ld      de,$80 * 8
                add     hl,de
                ex      de,hl
                pop     hl
                ld      bc,127 * 8
                jp      ldirvm
; The lower halves of the tall letters, in the characters 0 to 15, 30 and 31
ar_load_lower:
                ld      hl,ar_font_lower
                ld      de,(CGPBAS)
                ld      bc,16 * 8
                call    ldirvm
                ld      hl,(CGPBAS)
                ld      de,30 * 8
                add     hl,de
                ex      de,hl
                ld      hl,ar_font_lower + 16 * 8
                ld      bc,2 * 8
                jp      ldirvm

;--------------------------------
; Tables

; For the codes of a string from $80: the letter's shape when it stands alone, as a screen code. The codes without a letter show what they do on
; the AX-170 and the AX-370; those with $7F are character 127.
ar_shape_alone:
                db      $10,$11,$12,$13,$14,$15,$16,$17,$18,$19,$1A,$1B,$1C,$1D,$6E,$6F         ; $80
                db      $70,$71,$72,$73,$74,$75,$76,$77,$78,$79,$7A,$7B,$7C,$7D,$7E,$7F         ; $90
                db      $80,$81,$82,$83,$84,$85,$86,$87,$88,$89,$8A,$8B,$8C,$8D,$8E,$8F         ; $A0
                db      $90,$91,$92,$93,$94,$95,$96,$97,$98,$99,$9A,$9B,$9C,$9D,$9E,$9F         ; $B0
                db      $A0,$F0,$D7,$D9,$DF,$E0,$A2,$E2,$A4,$E4,$A6,$A8,$AA,$AC,$AE,$E5         ; $C0
                db      $E6,$E7,$E8,$B0,$B2,$B4,$B6,$B7,$B8,$BA,$C3,$BB,$BC,$BD,$BE,$BF         ; $D0
                db      $F1,$C7,$C9,$CB,$CD,$CF,$D1,$D3,$E9,$EA,$D5,$F2,$F3,$F4,$F5,$F7         ; $E0
                db      $F9,$FB,$FD,$EE,$ED,$EF,$EC,$7F,$7F,$7F,$7F,$DB,$DC,$DD,$DE,$7F         ; $F0

; For the screen codes from $80: the code in a string
ar_letters:
                db      $A0,$A1,$A2,$A3,$A4,$A5,$A6,$A7,$A8,$A9,$AA,$AB,$AC,$AD,$AE,$AF         ; $80
                db      $B0,$B1,$B2,$B3,$B4,$B5,$B6,$B7,$B8,$B9,$BA,$BB,$BC,$BD,$BE,$BF         ; $90
                db      $C0,$C6,$C6,$C8,$C8,$CA,$CA,$CB,$CB,$CC,$CC,$CD,$CD,$CE,$CE,$D3         ; $A0
                db      $D3,$D4,$D4,$D5,$D5,$D6,$D6,$D7,$D8,$D9,$D9,$DB,$DC,$DD,$DE,$DF         ; $B0
                db      $D9,$D9,$DA,$DA,$DA,$DA,$E1,$E1,$E2,$E2,$E3,$E3,$E4,$E4,$E5,$E5         ; $C0
                db      $E6,$E6,$E7,$E7,$EA,$EA,$EA,$C2,$C2,$C3,$C3,$FB,$FC,$FD,$FE,$C4         ; $D0
                db      $C5,$C5,$C7,$C7,$C9,$CF,$D0,$D1,$D2,$E8,$E9,$E9,$F6,$F4,$F3,$F5         ; $E0
                db      $C1,$E0,$EB,$EC,$ED,$EE,$EE,$EF,$EF,$F0,$F0,$F1,$F1,$F2,$F2,$20         ; $F0

; For the screen codes from $80: how the letter joins, and its number in ar_shapes (ar_type)
ar_kind:
                db      $00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00         ; $80
                db      $00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00         ; $90
                db      $00,$C4,$C4,$C6,$C6,$C8,$C8,$C9,$C9,$CA,$CA,$CB,$CB,$CC,$CC,$D1         ; $A0
                db      $D1,$D2,$D2,$D3,$D3,$D4,$D4,$D5,$D6,$D7,$D7,$00,$00,$00,$00,$00         ; $B0
                db      $D7,$D7,$D8,$D8,$D8,$D8,$DA,$DA,$DB,$DB,$DC,$DC,$DD,$DD,$DE,$DE         ; $C0
                db      $DF,$DF,$E0,$E0,$E3,$E3,$E3,$80,$80,$81,$81,$00,$00,$00,$00,$82         ; $D0
                db      $83,$83,$85,$85,$87,$8D,$8E,$8F,$90,$A1,$A2,$A2,$AF,$AD,$AC,$AE         ; $E0
                db      $00,$D9,$64,$65,$66,$67,$67,$68,$68,$69,$69,$6A,$6A,$6B,$6B,$00         ; $F0

; The screen codes of a letter: alone, joined on the left, on the right, on both sides
ar_shapes:
                db      $D7,$D7,$D8,$D8         ;  0: $C2 alef, madda
                db      $D9,$D9,$DA,$DA         ;  1: $C3 alef, hamza above
                db      $DF,$DF,$DF,$DF         ;  2: $C4 waw, hamza
                db      $E0,$E0,$E1,$E1         ;  3: $C5 alef, hamza below
                db      $A2,$A1,$A2,$A1         ;  4: $C6 yeh, hamza
                db      $E2,$E2,$E3,$E3         ;  5: $C7 alef
                db      $A4,$A3,$A4,$A3         ;  6: $C8 beh
                db      $E4,$E4,$E4,$E4         ;  7: $C9 teh marbuta
                db      $A6,$A5,$A6,$A5         ;  8: $CA teh
                db      $A8,$A7,$A8,$A7         ;  9: $CB theh
                db      $AA,$A9,$AA,$A9         ; 10: $CC jeem
                db      $AC,$AB,$AC,$AB         ; 11: $CD hah
                db      $AE,$AD,$AE,$AD         ; 12: $CE khah
                db      $E5,$E5,$E5,$E5         ; 13: $CF dal
                db      $E6,$E6,$E6,$E6         ; 14: $D0 thal
                db      $E7,$E7,$E7,$E7         ; 15: $D1 reh
                db      $E8,$E8,$E8,$E8         ; 16: $D2 zain
                db      $B0,$AF,$B0,$AF         ; 17: $D3 seen
                db      $B2,$B1,$B2,$B1         ; 18: $D4 sheen
                db      $B4,$B3,$B4,$B3         ; 19: $D5 sad
                db      $B6,$B5,$B6,$B5         ; 20: $D6 dad
                db      $B7,$B7,$B7,$B7         ; 21: $D7 tah
                db      $B8,$B8,$B8,$B8         ; 22: $D8 zah
                db      $BA,$B9,$C1,$C0         ; 23: $D9 ain
                db      $C3,$C2,$C5,$C4         ; 24: $DA ghain
                db      $F1,$F1,$F1,$F1         ; 25: $E0 tatweel
                db      $C7,$C6,$C7,$C6         ; 26: $E1 feh
                db      $C9,$C8,$C9,$C8         ; 27: $E2 qaf
                db      $CB,$CA,$CB,$CA         ; 28: $E3 kaf
                db      $CD,$CC,$CD,$CC         ; 29: $E4 lam
                db      $CF,$CE,$CF,$CE         ; 30: $E5 meem
                db      $D1,$D0,$D1,$D0         ; 31: $E6 noon
                db      $D3,$D2,$D3,$D2         ; 32: $E7 heh
                db      $E9,$E9,$E9,$E9         ; 33: $E8 waw
                db      $EA,$EA,$EB,$EB         ; 34: $E9 alef maksura
                db      $D5,$D4,$D6,$D4         ; 35: $EA yeh
                db      $F2,$F2,$F2,$F2         ; 36: $EB fathatan
                db      $F3,$F3,$F3,$F3         ; 37: $EC dammatan
                db      $F4,$F4,$F4,$F4         ; 38: $ED kasratan
                db      $F5,$F5,$F5,$F6         ; 39: $EE fatha
                db      $F7,$F7,$F7,$F8         ; 40: $EF damma
                db      $F9,$F9,$F9,$FA         ; 41: $F0 kasra
                db      $FB,$FB,$FB,$FC         ; 42: $F1 shadda
                db      $FD,$FD,$FD,$FE         ; 43: $F2 sukun
                db      $EE,$EE,$EE,$EE         ; 44: $F3 lam-alef, madda
                db      $ED,$ED,$ED,$ED         ; 45: $F4 lam-alef, hamza above
                db      $EF,$EF,$EF,$EF         ; 46: $F5 lam-alef, hamza below
                db      $EC,$EC,$EC,$EC         ; 47: $F6 lam-alef

; For the screen codes from $80: what the row below shows with the tall letters
ar_lower:
                db      $80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80         ; $80
                db      $80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80         ; $90
                db      $80,$80,$05,$0D,$0D,$80,$80,$80,$80,$0D,$00,$80,$08,$80,$08,$80         ; $A0
                db      $09,$80,$09,$80,$09,$80,$09,$80,$80,$80,$08,$80,$80,$80,$80,$80         ; $B0
                db      $80,$08,$80,$08,$80,$08,$80,$80,$80,$0A,$80,$80,$80,$0B,$01,$02         ; $C0
                db      $80,$0B,$80,$80,$03,$0E,$0E,$80,$80,$80,$80,$80,$80,$80,$80,$06         ; $D0
                db      $07,$07,$80,$80,$80,$80,$80,$06,$06,$06,$04,$05,$0C,$0C,$0C,$0F         ; $E0
                db      $80,$80,$80,$80,$1E,$80,$80,$80,$80,$1F,$1F,$80,$80,$80,$80,$80         ; $F0

; The keys of rows 0 to 5 in the Arabic alphabet, and with SHIFT
ar_key_table:
                db      $B0,$B1,$B2,$B3,$B4,$B5,$B6,$B7,$B8,$B9,$AD,$BD,$DC,$CC,$DB,$E3         ; key $00
                db      $A7,$BB,$AC,$AE,$AF,$00,$D4,$F6,$CF,$EA,$CB,$C8,$E4,$C7,$E7,$CA         ; key $10
                db      $E6,$E5,$E8,$C9,$CE,$CD,$D6,$E2,$D3,$E1,$D9,$D1,$D5,$E9,$DA,$D7         ; key $20
                ; SHIFT
                db      $A8,$A1,$C0,$A3,$A4,$A5,$DE,$A6,$AA,$A9,$DF,$AB,$FC,$FD,$FB,$BA         ; key $00
                db      $A2,$FE,$BE,$BC,$BF,$00,$C2,$F4,$D0,$C6,$EC,$C8,$F5,$C3,$EF,$CA         ; key $10
                db      $E6,$E0,$C4,$F3,$EE,$DD,$F7,$EB,$C5,$F1,$F0,$D2,$ED,$C1,$F2,$D8         ; key $20

; The fonts, made by tools/arabic_font.py
ar_font:
                incbin  "arabic_font.bin"
ar_font6:       equ     ar_font + 256 * 8
ar_font16:      equ     ar_font6 + 127 * 8
ar_font_lower:  equ     ar_font16 + 127 * 8

                ds      $8000 - $,$FF

; vim:ts=8:expandtab:filetype=z8a:syntax=z8a:
