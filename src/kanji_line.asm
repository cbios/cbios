; C-BIOS kanji driver ROM: the input line, where kana become kanji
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
; CLEAN-ROOM: written from the published interface to a dictionary, MSX-JE (docs/concepts/msx-je.md), and from what the screen and
; the keys of the FS-A1WX, FS-A1WSX, FS-A1ST, FS-A1GT and FS-A1FX do (evidence/kanjikeys_probe.out, docs/concepts/kanji.md).

; CTRL+SPACE or GRAPH+SELECT opens it in the place of the function keys, and closes it. All of it happens in CHGET, before that
; takes a key: a program that does not read keys has no input line. What was accepted goes into the key buffer, in front of the
; keys that wait, and the program reads it from there. Without a dictionary the letters go on as full-width ones.

KL_FLAGS:       equ     44
KL_OPEN:        equ     0               ; the line is there
KL_TEXT:        equ     1               ; the dictionary has a text, or got a key such as F1
KL_REST:        equ     2               ; a part was accepted: the dictionary has to show the rest
KL_KEYS:        equ     3               ; the function keys were on when it was opened
KL_SLOT:        equ     45              ; the dictionary: its slot
KL_ENTRY:       equ     46              ; and its entry; the high byte is 0 when there is none
KL_COLUMN:      equ     48              ; where the next character goes, from 1
KL_CURSOR:      equ     49              ; the cursor's column, or 0
KL_END:         equ     50              ; the column behind the last character
KL_COLOURS:     equ     51
KL_PASS:        equ     52              ; so many bytes in the key buffer are accepted text
KL_NEXT:        equ     53              ; and the first of them is here
KL_COLUMNS:     equ     28              ; the window of a dictionary
KL_WORK:        equ     356             ; what our dictionary needs

B_CHSNS:        equ     $009C
B_RDSLT:        equ     $000C
B_CALSLT:       equ     $001C
KL_BUFFER_END:  equ     KEYBUF + KT_KEYBUF

; H.CHGE. All registers but AF are kept.
kt_chge:
                push    hl
                push    de
                push    bc
                call    kt_block
                ld      hl,INTFLG
                ld      a,(hl)
                sub     4
                jr      nz,kl_next
                ld      (hl),a          ; it ends the pause of STOP, as CHGET does
kl_next:
                call    kl_passes
                jr      nz,kl_go
                bit     KL_REST,(ix + KL_FLAGS)
                jr      z,kl_key
                call    kl_ask
                jr      kl_next
kl_key:
                call    kl_wait         ; C = the first key
                call    kl_toggle
                jr      c,kl_next
                bit     KL_OPEN,(ix + KL_FLAGS)
                jr      z,kl_go
                ld      a,(ix + KL_ENTRY + 1)
                or      a
                jp      z,kl_letter
                bit     KL_TEXT,(ix + KL_FLAGS)
                jr      nz,kl_dictionary
                ld      a,c             ; without a text the control keys are the program's
                cp      $7F
                jr      z,kl_go
                cp      ' '
                jr      nc,kl_dictionary
                dec     a               ; but not the 1 of F1 to F5
                jr      nz,kl_go
kl_dictionary:
                call    kl_give
                jr      kl_next
kl_go:
                pop     bc
                pop     de
                pop     hl
                ret

; NZ: the first byte in the key buffer is accepted text, and it is counted.
kl_passes:
                ld      a,(ix + KL_PASS)
                or      a
                ret     z
                ld      hl,(GETPNT)
                ld      a,(PUTPNT)
                cp      l
                jr      z,kl_passes_none
                ld      a,(ix + KL_NEXT)
                cp      l
                jr      nz,kl_passes_none       ; the buffer was emptied
                call    kl_after
                ld      (ix + KL_NEXT),l
                dec     (ix + KL_PASS)
                or      1
                ret
kl_passes_none:
                xor     a
                ld      (ix + KL_PASS),a
                ret

; HL = the place in the key buffer behind HL. Changes AF.
kl_after:
                inc     hl
                ld      a,l
                cp      KL_BUFFER_END & $FF
                ret     nz
                ld      hl,KEYBUF
                ret

; A = the second byte in the key buffer. Z: there is none.
kl_second:
                ld      hl,(GETPNT)
                call    kl_after
                ld      a,(PUTPNT)
                cp      l
                ld      a,(hl)
                ret

; Waits for a key, with the text's cursor on the screen as CHGET shows it -> C = the key; it stays in the buffer.
kl_wait:
                ld      hl,(GETPNT)
                ld      c,(hl)
                ld      a,(PUTPNT)
                cp      l
                ret     nz
                ld      a,(CSRSW)
                or      a
                push    af
                call    z,kt_draw_cursor
kl_wait_halt:
                ei
                halt
                call    B_CHSNS
                jr      z,kl_wait_halt
                pop     af
                call    z,kt_undraw_cursor
                jr      kl_wait

; The first key goes. Changes AF, HL.
kl_take:
                di
                ld      hl,(GETPNT)
                call    kl_after
                ld      (GETPNT),hl
                ei
                ret

; C in front of the keys that wait. When the buffer is full the newest key goes. Changes AF, HL, DE.
kl_unread:
                di
                ld      hl,(GETPNT)
                call    kl_before
                ld      de,(PUTPNT)
                ld      a,e
                cp      l
                jr      nz,kl_unread_room
                push    hl
                call    kl_before
                ld      (PUTPNT),hl
                pop     hl
kl_unread_room:
                ld      (hl),c
                ld      (GETPNT),hl
                ei
                ret
kl_before:
                ld      a,l
                cp      KEYBUF & $FF
                jr      nz,kl_before_step
                ld      hl,KL_BUFFER_END
kl_before_step:
                dec     hl
                ret

; Carry: the key C has opened or closed the line, and is gone. These two keys are a space and a SELECT with CTRL or GRAPH down
; now. With a text they are the dictionary's.
kl_toggle:
                ld      a,(NEWKEY + 6)
                ld      b,a
                ld      a,c
                cp      ' '
                jr      nz,kl_toggle_select
                bit     1,b
                jr      kl_toggle_down
kl_toggle_select:
                cp      $18
                jr      nz,kl_toggle_not
                bit     2,b
kl_toggle_down:
                jr      nz,kl_toggle_not
                bit     KL_TEXT,(ix + KL_FLAGS)
                jr      nz,kl_toggle_not
                call    kl_take
                bit     KL_OPEN,(ix + KL_FLAGS)
                jr      nz,kl_toggle_off
                call    kl_open
                scf
                ret
kl_toggle_off:
                call    kl_close
                scf
                ret
kl_toggle_not:
                or      a
                ret

;--------------------------------
; Without a dictionary: a letter becomes a full-width one.
kl_letter:
                ld      a,c
                call    kt_is_first
                jr      c,kl_letter_two
                cp      ' '
                jp      c,kl_go
                cp      $7F
                jp      nc,kl_go
                call    kl_take
                ld      h,high kj_ascii_page
                ld      a,c
                add     a,a
                ld      l,a
                ld      c,(hl)          ; the second byte
                inc     l
                ld      b,(hl)          ; the first
                call    kl_unread
                ld      c,b
                call    kl_unread
kl_letter_two:                          ; a kana is two bytes already
                ld      (ix + KL_PASS),2
                call    kl_pass_from
                jp      kl_next
kl_pass_from:
                ld      hl,(GETPNT)
                ld      (ix + KL_NEXT),l
                ret

;--------------------------------
; The key C to the dictionary, and what it accepts into the key buffer.
kl_give:
                ld      a,(NEWKEY + 6)
                ld      b,a
                ld      hl,(GETPNT)
                ld      a,c
                cp      1
                jr      z,kl_give_pair
                cp      3
                jp      z,kl_give_stop
                cp      $82
                jp      z,kl_give_kana
                bit     0,b
                jr      nz,kl_give_same
                cp      ' '             ; with SHIFT: a full-width space
                ld      e,14
                jr      z,kl_give_other
                ld      e,7             ; to the first character
                cp      $1D
                jr      z,kl_give_other
                dec     e               ; behind the last one
                cp      $1C
                jr      nz,kl_give_same
kl_give_other:
                ld      (hl),e
kl_give_same:
                push    bc
                push    hl
                call    kl_ask
                pop     hl
                pop     bc
                call    kl_left         ; not taken: the key as it was
                jr      nz,kl_accepted
                ld      (hl),c
; What was accepted, KL_PASS bytes in KB_LINE, goes in front of the keys. A SELECT with GRAPH that accepted it closes the line.
kl_accepted:
                ld      a,(ix + KL_PASS)
                or      a
                ret     z
                ld      a,c
                cp      $18
                jr      nz,kl_accepted_text
                ld      a,(NEWKEY + 6)
                bit     2,a
                jr      nz,kl_accepted_text
                bit     KL_TEXT,(ix + KL_FLAGS)
                jr      nz,kl_accepted_text
                call    kl_take
                call    kl_accepted_text
                jp      kl_close
kl_accepted_text:
                ld      b,(ix + KL_PASS)
                ld      e,b
                ld      d,0
                ld      hl,KB_LINE
                add     hl,de
                ex      de,hl
                call    kt_place
kl_accepted_byte:                       ; from the last one on
                dec     hl
                ld      c,(hl)
                push    hl
                call    kl_unread
                pop     hl
                djnz    kl_accepted_byte
                jr      kl_pass_from

; Z: the first key is still the one at HL. Changes AF.
kl_left:
                ld      a,(GETPNT)
                cp      l
                ret

; F1 to F5; with CTRL, F5 makes hiragana again.
kl_give_pair:
                call    kl_second
                jr      nz,kl_give_pair_there
                call    kl_take         ; CTRL+A takes the next key with it
kl_give_pair_wait:
                halt
                call    B_CHSNS
                jr      z,kl_give_pair_wait
                jp      kl_take
kl_give_pair_there:
                cp      '5'
                jr      nz,kl_give_first
                bit     1,b
                jr      nz,kl_give_first
                ld      (hl),'?'
kl_give_first:
                ld      hl,(GETPNT)
                jr      kl_give_same

; CTRL+STOP accepts all of the text, and is not a break then.
kl_give_stop:
                ld      a,(INTFLG)
                cp      3
                jr      nz,kl_give_same
                xor     a
                ld      (INTFLG),a
                call    kl_take
kl_give_all:
                ld      c,'5'
                call    kl_unread
                ld      c,1
                call    kl_unread
                call    kl_ask
                bit     KL_REST,(ix + KL_FLAGS)
                jr      z,kl_give_end
                call    kl_ask
                jr      kl_give_all
kl_give_end:
                ld      c,0
                jp      kl_accepted

; A kana of two bytes is the one of the MSX again.
kl_give_kana:
                call    kl_second
                jr      z,kl_give_first
                ld      hl,kt_typed_codes
                ld      bc,kt_typed_codes_end - kt_typed_codes
                cpir
                ld      a,kt_typed_codes_end - kt_typed_codes - 1
                ld      e,c
                ld      c,$82
                jr      nz,kl_give_first
                sub     e
                add     a,$86
                cp      $A0
                jr      c,kl_give_code
                add     a,$E0 - $A0
kl_give_code:
                ld      c,a
                call    kl_take
                ld      hl,(GETPNT)
                ld      (hl),c
                jp      kl_give_same

; The dictionary takes a key, or shows what is left after a part was accepted. What it accepts goes to KB_LINE.
kl_ask:
                ld      a,6
                call    kl_call
                rrca
                push    af
                call    c,kl_draw
                pop     af
                res     KL_REST,(ix + KL_FLAGS)
                set     KL_TEXT,(ix + KL_FLAGS) ; any key begins one, also F1
                bit     1,a
                jr      z,kl_ask_accepted
                res     KL_TEXT,(ix + KL_FLAGS)
kl_ask_accepted:
                rrca
                ret     nc
                bit     KL_TEXT,(ix + KL_FLAGS)
                jr      z,kl_ask_get
                set     KL_REST,(ix + KL_FLAGS)
kl_ask_get:
                ld      a,7
                call    kl_call
                push    hl
                ld      e,(ix + KL_PASS)
                ld      d,0
                ld      hl,KB_LINE
                add     hl,de
                ex      de,hl
                call    kt_place
                pop     de
kl_ask_byte:
                ld      a,(ix + KL_PASS)
                cp      KT_KEYBUF - 2
                ret     nc
                ld      a,(de)
                or      a
                ret     z
                ld      (hl),a
                inc     hl
                inc     de
                inc     (ix + KL_PASS)
                jr      kl_ask_byte

; Call A of the dictionary, with DE -> A, HL
kl_call:
                push    ix
                push    ix
                pop     hl
                push    de
                ld      de,KB_WORK
                add     hl,de
                pop     de
                ld      iyl,0
                push    af
                ld      a,(ix + KL_SLOT)
                ld      iyh,a
                pop     af
                push    hl
                ld      l,(ix + KL_ENTRY)
                ld      h,(ix + KL_ENTRY + 1)
                ex      (sp),hl
                pop     ix
                call    B_CALSLT
                ei
                pop     ix
                ret

;--------------------------------
kl_open:
                call    kl_find
                ld      a,(CNSDFG)
                or      a
                ld      a,1             ; KL_OPEN
                jr      z,kl_open_flags
                ld      a,9             ; and KL_KEYS
kl_open_flags:
                ld      (ix + KL_FLAGS),a
                ld      (ix + KL_PASS),0
                ld      a,(ix + KL_ENTRY + 1)
                or      a
                jr      z,kl_open_row
                ld      de,KL_WORK
                ld      a,2
                call    kl_call
                ld      a,4
                call    kl_call
kl_open_row:
                ld      a,(ix + KB_GRAPH)
                or      a
                jr      nz,kl_open_graph
                call    kl_two_rows
                jr      nz,kl_open_keys
                ld      a,(ix + KL_ENTRY + 1)
                or      a
                jr      z,kl_open_graph ; the function keys stay
                call    kt_key_row
kl_open_keys:
                call    kt_keys_place   ; CNSDFG, and the cursor's row stays free
                jr      kl_show
kl_open_graph:
                ld      a,$FF
                ld      (CNSDFG),a
                jr      kl_show

kl_close:
                ld      a,(ix + KL_ENTRY + 1)
                or      a
                ld      a,3
                call    nz,kl_call
                call    kl_blank
                bit     KL_KEYS,(ix + KL_FLAGS)
                ld      (ix + KL_FLAGS),0
                jr      nz,kl_close_keys
                xor     a
                ld      (CNSDFG),a
kl_close_keys:
                ld      a,(CNSDFG)
                or      a
                ret     z
                ld      a,(ix + KB_GRAPH)
                or      a
                ret     nz
                jp      kt_draw_keys

; Z: 24 rows. The line is below them then, on row 25.
kl_two_rows:
                ld      a,(CRTCNT)
                cp      24
                ret

; The line without a text
kl_show:
                call    kl_blank
                ld      a,1
                ld      (ix + KL_COLUMN),a
                ld      (ix + KL_END),a
                ld      (ix + KL_CURSOR),a
                call    kl_row
                push    hl
                ld      a,(ix + KL_ENTRY + 1)
                or      a
                jr      z,kl_show_bar
                call    kl_cursor_on
                jr      kl_row_end
kl_show_bar:                            ; no dictionary: a bar as long as a row
                ld      a,(LINLEN)
                ld      b,a
                ld      a,1
                call    kl_fill
                jr      kl_row_end

; Its row, blank
kl_blank:
                call    kl_row
                push    hl
                ld      a,(ix + KB_GRAPH)
                or      a
                jr      nz,kl_blank_graph
                ld      a,(CSRY)
                dec     a
                ld      e,(ix + KB_ROW)
                call    kt_times
                ld      b,e
                call    kt_lines
                jr      kl_row_end
kl_blank_graph:
                ld      a,(LINLEN)
                ld      b,a
                ld      a,1
                call    kt_erase
; CSRY is HL's again, with what kl_row left on the stack
kl_row_end:
                pop     hl
                ld      (CSRY),hl
                ret

; The cursor goes to the line's row, for the routines that draw; HL = where it was.
kl_row:
                ld      hl,(CSRY)
                push    hl
                call    kl_two_rows
                jr      nz,kl_row_set
                inc     a
kl_row_set:
                ld      l,a
                ld      h,1
                ld      (CSRY),hl
                pop     hl
                ret

; B cells from cell A on in the text's colour
kl_fill:
                ld      hl,BAKCLR
                ld      c,(hl)
                push    bc
                push    hl
                ld      c,a
                ld      a,(FORCLR)
                ld      (hl),a
                ld      a,c
                call    kt_erase
                pop     hl
                pop     bc
                ld      (hl),c
                ret

; The cursor: behind the text a block, on it the colours change.
kl_cursor_on:
                ld      a,(ix + KL_CURSOR)
                or      a
                ret     z
                cp      (ix + KL_END)
                ld      b,1
                jr      nc,kl_fill
; B cells from cell A on: other colours, and with a second time the old ones
kl_reverse:
                ld      c,a
                ld      a,(ix + KB_GRAPH)
                cp      KG_TILES
                ret     nc
                call    kt_put_four
                ret     nz
                ld      a,c
                call    kt_rect
                ld      (ix + KB_CLR),$BB
                ld      a,VDP_XOR
                jp      kt_run
kl_cursor_off:
                ld      a,(ix + KL_CURSOR)
                or      a
                ret     z
                cp      (ix + KL_END)
                ld      b,1
                jr      c,kl_reverse
                jp      kt_erase

;--------------------------------
; The drawing codes at HL
kl_draw:
                ld      de,(FORCLR)     ; and BAKCLR
                push    de
                ld      de,(CSRY)
                push    de
                push    hl
                call    kl_row
                call    kl_cursor_off
                pop     hl
kl_draw_next:
                ld      a,(hl)
                inc     hl
                or      a
                jr      z,kl_draw_end
                cp      ' '
                jr      nc,kl_draw_character
                push    hl
                ld      hl,kl_codes
                ld      b,(kl_codes_end - kl_codes) / 3
                call    search_table
                pop     hl
                jr      nc,kl_draw_next
                inc     hl              ; the code has a byte behind it
                jr      kl_draw_next
kl_draw_end:
                pop     de
                pop     hl
                ld      (FORCLR),hl
                push    de
                call    kl_cursor_on
                pop     de
                ld      (CSRY),de
                ret
kl_draw_character:
                call    kt_is_first
                jr      nc,kl_draw_narrow
                ld      d,a
                ld      e,(hl)
                inc     hl
                push    hl
                call    kl_ink
                ld      a,(ix + KL_COLUMN)
                push    af
                cp      KL_COLUMNS
                call    c,kt_wide
                pop     af
                add     a,2
                jr      kl_draw_column
kl_draw_narrow:
                ld      e,a
                push    hl
                call    kl_ink
                ld      a,(ix + KL_COLUMN)
                push    af
                cp      KL_COLUMNS + 1
                call    c,kt_narrow
                pop     af
                inc     a
kl_draw_column:
                ld      (ix + KL_COLUMN),a
                ld      (ix + KL_CURSOR),a
                cp      (ix + KL_END)
                jr      c,kl_draw_drawn
                ld      (ix + KL_END),a
kl_draw_drawn:
                pop     hl
                jr      kl_draw_next

; FORCLR and BAKCLR are the line's. Changes AF, BC, HL.
kl_ink:
                ld      a,(ix + KL_COLOURS)
                ld      b,a
                rrca
                rrca
                rrca
                rrca
                and     $0F
                ld      c,a             ; the letters
                ld      a,b
                and     $0F
                ld      hl,FORCLR
                ld      (hl),c
                inc     hl
                ld      (hl),a
                ret

; The codes. [SP + 2] = HL, at the byte behind the code. Carry: that byte belongs to it.
kl_codes:
                db      5
                dw      kl_code_clear
                db      8
                dw      kl_code_back
                db      12
                dw      kl_code_window
                db      18
                dw      kl_code_reverse
                db      23
                dw      kl_code_skip
                db      24
                dw      kl_code_column
                db      25
                dw      kl_code_skip
                db      26
                dw      kl_code_colours
kl_codes_end:
kl_code_window:
                ld      a,1
                jr      kl_code_clear_from
kl_code_back:
                ld      a,(ix + KL_COLUMN)
                dec     a
                jr      nz,kl_code_clear_from
kl_code_clear:
                ld      a,(ix + KL_COLUMN)
kl_code_clear_from:
                ld      (ix + KL_COLUMN),a
                ld      (ix + KL_CURSOR),a
                ld      (ix + KL_END),a
                ld      c,a
                ld      a,KL_COLUMNS + 2        ; one more for the cursor
                sub     c
                ld      b,a
                ret     z
                ld      hl,6            ; FORCLR and BAKCLR as they were, on the stack
                add     hl,sp
                ld      a,(hl)
                inc     hl
                ld      h,(hl)
                ld      l,a
                ld      (FORCLR),hl
                ld      a,c
                call    kt_erase
                or      a
                ret
kl_code_reverse:
                pop     de
                pop     hl
                push    hl
                push    de
                ld      b,(hl)
                ld      a,(ix + KL_COLUMN)
                call    kl_reverse
kl_code_skip:
                scf
                ret
kl_code_column:
                pop     de
                pop     hl
                push    hl
                push    de
                ld      a,(hl)
                ld      (ix + KL_CURSOR),a
                or      a
                jr      z,kl_code_skip
                ld      (ix + KL_COLUMN),a
                scf
                ret
kl_code_colours:
                pop     de
                pop     hl
                push    hl
                push    de
                ld      a,(hl)
                ld      (ix + KL_COLOURS),a
                scf
                ret

;--------------------------------
; Our dictionary among those device 16 of the extended BIOS names. Others can want more than KL_WORK bytes: they say 512.
kl_find:
                ld      (ix + KL_ENTRY + 1),0
                in      a,($A8)         ; the slot of the RAM in page 3
                rlca
                rlca
                and     3
                ld      c,a
                ld      b,0
                ld      hl,EXPTBL
                add     hl,bc
                bit     7,(hl)
                jr      z,kl_find_slot
                inc     hl
                inc     hl
                inc     hl
                inc     hl              ; SLTTBL
                ld      a,(hl)
                rrca
                rrca
                rrca
                rrca
                and     $0C
                or      c
                or      $80
                ld      c,a
kl_find_slot:
                ld      b,c
                ld      de,KB_DOTS
                call    kt_place
                push    ix
                push    hl
                ld      de,16 * 256
                call    EXTBIO
                pop     de
                pop     ix
kl_find_next:                           ; DE = an entry, HL = behind the last one
                ld      a,l
                cp      e
                ret     z
                push    hl
                inc     de
                ld      a,(de)
                ld      (ix + KL_SLOT),a
                inc     de
                push    de
                ld      hl,KL_NAME
                ld      de,kl_name
kl_find_byte:
                push    de
                ld      a,(ix + KL_SLOT)
                call    B_RDSLT
                ei
                pop     de
                ld      c,a
                ld      a,(de)
                cp      c
                jr      nz,kl_find_other
                inc     de
                inc     hl
                ld      a,e
                cp      kl_name_end & $FF
                jr      nz,kl_find_byte
                pop     hl
                ld      a,(hl)
                ld      (ix + KL_ENTRY),a
                inc     hl
                ld      a,(hl)
                ld      (ix + KL_ENTRY + 1),a
                pop     hl
                ret
kl_find_other:
                pop     de
                inc     de
                inc     de
                pop     hl
                jr      kl_find_next
KL_NAME:        equ     $400A           ; kanji_dict.asm has these letters in its header
kl_name:        db      "ZBJE"
kl_name_end:

; In kt_typed: DE = PUTPNT before the key. F1 to F5 are pairs of codes for the dictionary. Without it, or with SHIFT, their texts stay.
kl_function:
                push    ix
                call    kt_block
                bit     KL_OPEN,(ix + KL_FLAGS)
                jr      z,kl_function_text
                ld      a,(ix + KL_ENTRY + 1)
                or      a
                jr      z,kl_function_text
                ld      a,(OLDKEY + 6)
                rra
                jr      nc,kl_function_text
                cpl                     ; bits 4 to 6: F1 to F3
                rrca
                rrca
                rrca
                rrca
                and     7
                ld      c,a
                ld      a,(OLDKEY + 7)
                cpl
                and     3               ; F4, F5
                add     a,a
                add     a,a
                add     a,a
                or      c
                ld      (PUTPNT),de
                push    af
                ld      a,1
                call    kt_typed_store
                pop     af
                ld      c,'0'
kl_function_bit:
                inc     c
                rra
                jr      nc,kl_function_bit
                ld      a,c
                call    kt_typed_store
kl_function_text:
                pop     ix
                ret

; NZ: a function key that is held down has put its text in the key buffer again. DE = PUTPNT before it.
kl_repeats:
                ld      a,(PUTPNT)
                sub     e
                jr      nc,kl_repeats_length
                add     a,KT_KEYBUF
kl_repeats_length:
                cp      3
                jr      c,kl_repeats_not
                ld      a,(OLDKEY + 6)
                or      $1F
                inc     a
                ret     nz
                ld      a,(OLDKEY + 7)
                or      $FC
                inc     a
                ret
kl_repeats_not:
                xor     a
                ret
