; C-BIOS kanji driver ROM: CALL KANJI, the text screen with kanji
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


; PRINT on a graphics screen in the kanji mode: SCREEN 2 to 8 and 10 to 12. The text goes into the picture, letters and
; background, in the active page, without the logical operation of PSET. The characters are not kept anywhere, so nothing of the
; program's VRAM is lost. The size of the text is set at the first character, not by SCREEN.
; The measured machines are the FS-A1WSX and the FS-A1GT (zerobas, evidence/kanjigraph_probe.out).
;
;   SCREEN 5, 8, 10-12   32 letters on 13 lines, 24 lines with KANJI2 and KANJI3; 40 letters of 6 dots
;   SCREEN 6, 7          64 letters or 80
;   SCREEN 2, 4          32 or 40, on 12 lines
;   SCREEN 3             8 or 10, on 3 lines: a dot of a letter is a block
;
; With KANJI2 and KANJI3 the odd lines of a letter go into the page after the active one.

KG_BITMAP:      equ     1               ; what KB_GRAPH says
KG_TILES:       equ     2
KG_BLOCKS:      equ     3

VDP_FILL_DOTS:  equ     $80             ; LMMV
VDP_AND_DOTS:   equ     $81             ; LMMV, AND
VDP_OR_DOTS:    equ     $82             ; LMMV, OR
VDP_SEND_DOTS:  equ     $B0             ; LMMC

KG_INK_DOT:     equ     KB_SX           ; these commands have no source: its bytes are free
KG_BACK_DOT:    equ     KB_SX + 1
KG_SEND:        equ     KB_SY + 1

; In SCREEN 2 to 4 no VDP command is made: its bytes in the work area are free.
KG_DOTS:        equ     KB_CMD          ; three bytes of a letter's line
KG_MASK:        equ     KB_CMD + 3      ; the dots of these bytes that are the letter's
KG_SHIFT:       equ     KB_CMD + 6
KG_ADDRESS:     equ     KB_CMD + 7      ; the line's first byte
KG_INK:         equ     KB_CMD + 9      ; the colour byte
KG_CELLS:       equ     KB_CMD + 10

; The kind, the cells of 8 dots on a line, those of 6.
kg_sizes:
                db      KG_TILES,32,40
                db      KG_BLOCKS,8,10
                db      KG_TILES,32,40
                db      KG_BITMAP,32,40
                db      KG_BITMAP,64,80
                db      KG_BITMAP,64,80
                db      KG_BITMAP,32,40

; Before a character. In another mode than the last one was in, the text starts at the first cell. A is kept.
kg_first:
                call    kg_begin
                push    af
                ld      a,(SCRMOD)
                cp      (ix + KB_SEEN)
                ld      (ix + KB_SEEN),a
                call    nz,kg_home
                pop     af
                ret

; The cursor to the first cell, and no free places. Changes HL.
kg_home:
                ld      hl,$0101
                ld      (CSRY),hl
                ld      (ix + KB_LEAD),0
                ld      (ix + KB_FREE),0
                ld      (ix + KB_FREE + 1),0
                ld      (ix + KB_FREE + 2),0
                ret

; Before the key line is drawn or taken away, on any screen. The text's size stays what it is until a character is printed.
; Carry: the row is not on the screen.
kg_keys:
                ld      a,(SCRMOD)
                cp      2
                ccf
                ret     nc
                ld      hl,(LINLEN)     ; and CRTCNT
                push    hl
                call    kg_begin
                pop     hl
                ld      a,(CRTCNT)
                ld      (LINLEN),hl
                cp      h
                ret

; HL, A = the byte and the bit of row A, from 0, in KB_FREE.
kg_bit:
                push    de
                push    bc
                ld      c,a
                and     7
                ld      b,a
                inc     b
                ld      a,c
                rrca
                rrca
                rrca
                and     3
                add     a,KB_FREE
                ld      e,a
                ld      d,0
                call    kt_place
                ld      a,$80
kg_bit_lp:
                rlca
                djnz    kg_bit_lp
                pop     bc
                pop     de
                ret

; Z: the last cell of row A stays free. NZ: it does not. Changes AF, B, HL.
kg_mark:
                push    af
                call    kg_bit
                ld      b,a
                pop     af
                ld      a,b
                jr      z,kg_mark_free
                cpl
                and     (hl)
                ld      (hl),a
                ret
kg_mark_free:
                or      (hl)
                ld      (hl),a
                ret

; The work area and the screen's size for text on this graphics screen. A is kept.
kg_begin:
                push    af
                call    kt_slot
                ld      c,(hl)          ; KS_MODE
                ld      a,(SCRMOD)
                sub     2
                cp      7
                jr      c,kg_begin_mode
                ld      a,6
kg_begin_mode:
                ld      e,a
                add     a,a
                add     a,e
                ld      e,a
                ld      d,0
                ld      hl,kg_sizes
                add     hl,de
                ld      b,(hl)
                ld      (ix + KB_GRAPH),b
                ld      (ix + KB_MARGIN),d
                ld      (ix + KB_SHOWN),d
                ld      (ix + KB_DIRTY),d
                ld      (ix + KB_CW),8
                ld      (ix + KB_ROW),16
                inc     hl
                bit     6,c
                jr      z,kg_begin_eight
                inc     hl
                ld      (ix + KB_CW),6
kg_begin_eight:
                ld      a,(hl)
                ld      (LINLEN),a
                ld      a,3
                dec     b
                jr      z,kg_begin_bitmap
                dec     b
                jr      nz,kg_begin_rows
                ld      a,12
                jr      kg_begin_rows
kg_begin_bitmap:
                ld      a,13
                bit     7,c
                jr      z,kg_begin_rows
                ld      (ix + KB_ROW),8
                ld      a,24
kg_begin_rows:
                ld      (CRTCNT),a
                pop     af
                ret

; Z: the V9958's SCREEN 10, where a letter leaves the low three bits of a dot, a part of the picture's colour. For SCRMOD 8.
kg_ten:
                ld      a,(RG25SAV)
                and     $18
                cp      $18
                ret     nz
                ld      a,(MODE)
                and     $20
                ret

; A colour's dot in this mode, for the logical commands: A to A.
kg_colour:
                push    bc
                ld      b,a
                ld      a,(SCRMOD)
                cp      6
                ld      a,b
                jr      c,kg_colour_four
                jr      z,kg_colour_two
                ld      a,(SCRMOD)
                rra
                ld      a,b
                jr      c,kg_colour_four
                call    kg_ten
                ld      a,b
                jr      nz,kg_colour_done
                add     a,a
                add     a,a
                add     a,a
                add     a,a
                or      8
                jr      kg_colour_done
kg_colour_two:
                and     3
kg_colour_four:
                and     $0F
kg_colour_done:
                pop     bc
                ret

; NZ: SCREEN 10. Then the rectangle's upper five bits are cleared, for an OR. Changes AF.
kg_keep_low:
                ld      a,(SCRMOD)
                cp      8
                jr      nz,kg_keep_none
                call    kg_ten
                jr      nz,kg_keep_none
                ld      (ix + KB_CLR),7
                ld      a,VDP_AND_DOTS
                call    kg_run
                or      1
                ret
kg_keep_none:
                xor     a
                ret

;--------------------------------
; For SCREEN 6, 8 and 10 to 12, with one byte sent for each dot: KG_INK_DOT and KG_BACK_DOT, and the command.
kg_ink_dots:
                call    kg_keep_low
                ld      a,VDP_SEND_DOTS
                jr      z,kg_ink_send
                add     a,2             ; OR
kg_ink_send:
                ld      (ix + KG_SEND),a
                ld      a,(FORCLR)
                call    kg_colour
                ld      (ix + KG_INK_DOT),a
                ld      a,(BAKCLR)
                call    kg_colour
                ld      (ix + KG_BACK_DOT),a
                ret

; KB_NY lines from HL on, and DE bytes further after each. At the page's end they go on in the next page, as on the measured
; machines; a blank goes on at the page's top.
kg_put_part:
                push    hl
                push    de
                exx
                pop     de
                pop     hl
                exx                     ; HL' = the dots, DE' = to skip
                call    kt_op_wait
                ld      d,(ix + KG_INK_DOT)
                ld      e,(ix + KG_BACK_DOT)
                ld      c,(ix + KG_SEND)
                push    de
                push    bc
                ld      de,KB_DX
                call    kt_place
                di
                ld      a,36
                out     ($99),a
                ld      a,$80 + 17
                out     ($99),a
                ei
                ld      bc,8 * 256 + $9B
                otir                    ; DX to NY: next is R#44, for the first dot
                pop     bc
                pop     de
                ld      l,0             ; the command has not begun
                ld      a,(ix + KB_NY)
                ld      iyl,a
kg_put_line:
                ld      a,(ix + KB_BYTES)
                ld      iyh,a
kg_put_byte:
                exx
                ld      a,(hl)
                inc     hl
                exx
                ld      h,a
                bit     3,(ix + KB_CW)
                jr      nz,kg_put_eight
                push    de
                push    hl
                call    kt_squeeze
                ld      a,e
                pop     hl
                pop     de
                ld      h,a
kg_put_eight:
                ld      b,(ix + KB_CW)
kg_put_dot:
                rlc     h
                ld      a,e
                jr      nc,kg_put_back
                ld      a,d
kg_put_back:
                bit     0,l
                jr      z,kg_put_first
                push    af
kg_put_wait:
                in      a,($99)         ; S#2: is the VDP ready for a dot?
                rlca
                jr      nc,kg_put_wait
                pop     af
                out     ($9B),a
kg_put_next:
                djnz    kg_put_dot
                dec     iyh
                jr      nz,kg_put_byte
                exx
                add     hl,de
                exx
                xor     a               ; an interrupt can come between the lines
                call    kg_status
                ei
                ld      a,2
                call    kg_status
                dec     iyl
                jr      nz,kg_put_line
                xor     a
                call    kg_status
                ei
                ret
kg_put_first:
                out     ($9B),a
                xor     a
                out     ($9B),a
                ld      a,c
                out     ($9B),a
                ld      l,1
                di
                ld      a,$80 + 44
                out     ($99),a
                ld      a,$80 + 17
                out     ($99),a
                ld      a,2
                call    kg_status
                jr      kg_put_next

; The status register that port $99 gives := A. Interrupts are off after it.
kg_status:
                di
                out     ($99),a
                ld      a,$80 + 15
                out     ($99),a
                ret

;--------------------------------
; SCREEN 6: a byte is four dots. A colour above 3, such as the 4 there is at the start, gives a pattern: its bits are not cut off
; first. Changes B.
kg_four:
                ld      b,a
                add     a,a
                add     a,a
                or      b
                ld      b,a
                add     a,a
                add     a,a
                add     a,a
                add     a,a
                or      b
                ret

; From cell A on, the last B cells of the cursor's row: the background, up to the picture's edge. Letters of 6 dots do not reach
; that: 40 of them leave two cells of 8, 80 leave four, and 10 one.
kg_blank:
                push    af
                push    bc
                ld      a,(CSRY)
                dec     a
                inc     b               ; NZ
                call    kg_mark
                pop     bc
                pop     af
                call    kg_erase
                bit     3,(ix + KB_CW)
                ret     nz
                ld      a,(LINLEN)
                ld      c,a
                ld      b,0
                add     a,10
kg_blank_more:
                sub     20
                jr      c,kg_blank_edge
                inc     b
                jr      kg_blank_more
kg_blank_edge:
                ld      a,b
                or      a
                ret     z
                ld      a,c             ; three quarters of them, rounded down
                add     a,3
                rrca
                rrca
                and     $3F
                neg
                add     a,c
                inc     a
                ld      (ix + KB_CW),8
                call    kg_erase
                ld      (ix + KB_CW),6
                ret

; B cells from cell A on: the background.
kg_erase:
                ld      c,a
                ld      a,(ix + KB_GRAPH)
                dec     a
                ld      a,c
                jr      nz,kg_erase_tiles
                call    kt_rect
                ld      (ix + KB_SY),0
                ld      a,(SCRMOD)
                cp      6
                jr      nz,kg_erase_dot
                ld      a,(ix + KB_DX)
                or      (ix + KB_NX)
                and     3
                jr      nz,kg_erase_dot ; letters of 6 dots: not whole bytes
                ld      a,(BAKCLR)
                call    kg_four
                ld      (ix + KB_CLR),a
                ld      a,VDP_FILL
                jr      kg_erase_run
kg_erase_dot:
                call    kg_keep_low
                push    af
                ld      a,(BAKCLR)
                call    kg_colour
                ld      (ix + KB_CLR),a
                pop     af
                ld      a,VDP_FILL_DOTS
                jr      z,kg_erase_run
                ld      a,VDP_OR_DOTS
kg_erase_run:
; The command A over KB_NY lines, which can go on at the page's top: as far as neither KB_DY nor KB_SY goes past it.
kg_run:
                ld      d,a
                ld      c,(ix + KB_NY)
                ld      e,(ix + KB_DY)
                push    bc
kg_run_part:
                ld      b,c
                ld      a,(ix + KB_DY)
                call    kg_run_fits
                ld      a,(ix + KB_SY)
                call    kg_run_fits
                ld      (ix + KB_NY),b
                ld      a,d
                call    kt_run
                ld      a,(ix + KB_DY)
                add     a,b
                ld      (ix + KB_DY),a
                ld      a,(ix + KB_SY)
                add     a,b
                ld      (ix + KB_SY),a
                ld      a,c
                sub     b
                ld      c,a
                jr      nz,kg_run_part
                pop     bc
                ld      (ix + KB_NY),c
                ld      (ix + KB_DY),e
                ret
kg_run_fits:                            ; B lines from line A on, or as many as there are
                neg
                ret     z
                cp      b
                ret     nc
                ld      b,a
                ret
kg_erase_tiles:
                push    af
                push    bc
                ld      de,KB_DOTS
                call    kt_place
                ld      b,16
kg_erase_dots:
                ld      (hl),0
                inc     hl
                djnz    kg_erase_dots
                pop     bc
                pop     af
kg_erase_cell:
                push    af
                push    bc
                ld      b,1
                call    kg_tiles
                pop     bc
                pop     af
                inc     a
                djnz    kg_erase_cell
                ret

;--------------------------------
; Clears the picture, as CHR$(12) does; the cursor goes to the first cell.
kg_clear:
                push    hl
                push    de
                push    bc
                call    kg_home
                ld      hl,LINTTB
                ld      b,24
kg_clear_rows:
                ld      (hl),$AF
                inc     hl
                djnz    kg_clear_rows
                ld      a,(ix + KB_GRAPH)
                dec     a
                jr      nz,kg_clear_tiles
                call    kg_whole
                ld      (ix + KB_NY),212
                call    kt_back         ; two dots, for SCREEN 5 and 7
                ld      a,(SCRMOD)
                rra
                jr      c,kg_clear_run
                rra
                ld      a,(BAKCLR)
                call    c,kg_four       ; SCREEN 6
                ld      (ix + KB_CLR),a
kg_clear_run:
                ld      a,VDP_FILL
                call    kt_run
                jr      kg_clear_done
kg_clear_tiles:
                call    kg_ink
                dec     a
                jr      z,kg_clear_two
                ld      a,(BAKCLR)      ; SCREEN 3: every block
                call    kt_colour
                ld      a,(ix + KB_CLR)
                ld      hl,(MLTCGP)
                ld      b,6
                call    kg_fill
                jr      kg_clear_done
kg_clear_two:
                xor     a
                ld      hl,(GRPCGP)
                ld      b,24
                call    kg_fill
                ld      a,(ix + KG_INK)
                ld      hl,(GRPCOL)
                ld      b,24
                call    kg_fill
kg_clear_done:
                pop     bc
                pop     de
                pop     hl
                ret

; A = the kind less one; the colour byte of SCREEN 2 to KG_INK.
kg_ink:
                push    bc
                ld      a,(BAKCLR)
                and     $0F
                ld      b,a
                ld      a,(FORCLR)
                add     a,a
                add     a,a
                add     a,a
                add     a,a
                or      b
                ld      (ix + KG_INK),a
                pop     bc
                ld      a,(ix + KB_GRAPH)
                dec     a
                ret

; B * 256 bytes from the VRAM address HL on := A.
kg_fill:
                push    af
                call    kt_setwrt
                pop     af
                ld      c,0
kg_fill_lp:
                out     ($98),a
                dec     c
                jr      nz,kg_fill_lp
                djnz    kg_fill_lp
                ret

; A command over the active page's whole width.
kg_whole:
                call    kt_whole
                ld      a,(ACPAGE)
                ld      (ix + KB_DY + 1),a
                ld      (ix + KB_SY + 1),a
                ld      a,(SCRMOD)
                sub     6
                cp      2
                ld      a,1
                adc     a,0             ; SCREEN 6 and 7: 512 dots
                ld      (ix + KB_NX + 1),a
                ret

;--------------------------------
; Row B, from 0, to row C.
kg_copy:
                push    bc
                ld      a,b
                call    kg_bit
                cpl
                or      (hl)
                inc     a               ; Z: its last cell stayed free
                ld      a,c
                call    kg_mark
                pop     bc
                ld      a,(ix + KB_GRAPH)
                dec     a
                jr      nz,kg_copy_tiles
                push    bc
                call    kg_whole
                pop     bc
                ld      e,(ix + KB_ROW)
                ld      (ix + KB_NY),e
                ld      a,c
                call    kt_times
                call    kt_line
                ld      (ix + KB_DY),a
                ld      a,b
                call    kt_times
                call    kt_line
                ld      (ix + KB_SY),a
                ld      a,VDP_COPY
                jp      kg_run
kg_copy_tiles:
                dec     a
                ld      hl,(MLTCGP)
                jr      nz,kg_copy_row
                ld      hl,(GRPCOL)
                call    kg_copy_row
                ld      hl,(GRPCGP)
kg_copy_row:                            ; 512 bytes of the table HL, 64 at a time
                push    bc
                ld      d,h
                ld      e,l
                ld      a,b
                add     a,a
                add     a,h
                ld      h,a
                ld      a,c
                add     a,a
                add     a,d
                ld      d,a
                ld      b,8
kg_copy_lp:
                push    bc
                push    hl
                push    de
                call    kt_setrd
                ld      de,KB_LINE
                call    kt_place
                push    hl
                ld      bc,64 * 256 + $98
                inir
                pop     de
                pop     hl              ; to
                call    kt_setwrt
                ex      de,hl
                ld      bc,64 * 256 + $98
                otir
                ld      hl,64
                add     hl,de
                ex      de,hl
                pop     hl
                ld      bc,64
                add     hl,bc
                pop     bc
                djnz    kg_copy_lp
                pop     bc
                ret

;--------------------------------
; SCREEN 2 to 4: KB_DOTS, B cells from cell A on.
kg_tiles:
                ld      (ix + KG_CELLS),b
                dec     a
                call    kt_width_of     ; L = the first dot
                ld      a,(CSRY)
                dec     a
                add     a,a
                ld      h,a             ; a row is 512 bytes
                call    kg_ink
                dec     a
                jp      nz,kg_blocks
                ld      a,(ix + KG_INK)
                ld      iyl,a
                ld      a,l
                and     7
                ld      (ix + KG_SHIFT),a
                xor     l
                ld      l,a
                ld      de,(GRPCGP)
                add     hl,de
                ld      (ix + KG_ADDRESS),l
                ld      (ix + KG_ADDRESS + 1),h
                ld      hl,$FF00        ; the dots of one or two cells of 8 or 6
                bit     3,(ix + KB_CW)
                jr      nz,kg_tiles_one
                ld      h,$FC
kg_tiles_one:
                dec     b
                jr      z,kg_tiles_mask
                ld      hl,$FFFF
                bit     3,(ix + KB_CW)
                jr      nz,kg_tiles_mask
                ld      l,$F0
kg_tiles_mask:
                call    kg_shift
                ld      (ix + KG_MASK),h
                ld      (ix + KG_MASK + 1),l
                ld      (ix + KG_MASK + 2),c
                ld      de,KB_DOTS
                call    kt_place
                ld      b,16
kg_tiles_line:
                push    bc
                call    kg_line
                push    hl
                ex      de,hl
                call    kg_shift
                ld      (ix + KG_DOTS),h
                ld      (ix + KG_DOTS + 1),l
                ld      (ix + KG_DOTS + 2),c
                ld      l,(ix + KG_ADDRESS)
                ld      h,(ix + KG_ADDRESS + 1)
                push    hl
                push    ix
                ld      b,3
kg_tiles_byte:
                ld      a,(ix + KG_MASK)
                or      a
                jr      z,kg_tiles_next
                cpl
                ld      c,a
                call    rdvrm
                and     c
                or      (ix + KG_DOTS)
                ld      c,a
                call    kt_setwrt
                ld      a,c
                out     ($98),a
                push    hl
                ld      de,(GRPCGP)     ; the same place in the colours
                or      a
                sbc     hl,de
                ld      de,(GRPCOL)
                add     hl,de
                call    kt_setwrt
                ld      a,iyl
                out     ($98),a
                pop     hl
kg_tiles_next:
                ld      de,8
                add     hl,de
                inc     ix
                djnz    kg_tiles_byte
                pop     ix
                pop     hl
                inc     hl              ; the next line: below eight of them 256 bytes further
                ld      a,l
                and     7
                jr      nz,kg_tiles_below
                ld      de,256 - 8
                add     hl,de
kg_tiles_below:
                ld      (ix + KG_ADDRESS),l
                ld      (ix + KG_ADDRESS + 1),h
                pop     hl
                pop     bc
                djnz    kg_tiles_line
                ret

; HL and C = HL's 16 dots, KG_SHIFT places to the right. Changes AF, B.
kg_shift:
                ld      c,0
                ld      a,(ix + KG_SHIFT)
                or      a
                ret     z
                ld      b,a
kg_shift_lp:
                srl     h
                rr      l
                rr      c
                djnz    kg_shift_lp
                ret

; DE = the dots of a letter's line at HL, from the left; HL to the next line. Changes AF, C.
kg_line:
                ld      d,(hl)
                inc     hl
                ld      e,0
                ld      a,(ix + KG_CELLS)
                dec     a
                jr      z,kg_line_one
                ld      e,(hl)
                inc     hl
kg_line_one:
                bit     3,(ix + KB_CW)
                ret     nz
                push    hl              ; six dots of each eight, side by side
                ld      c,e
                ld      a,d
                call    kt_squeeze
                ld      d,e
                ld      a,c
                call    kt_squeeze
                ld      a,e
                rlca
                rlca
                and     3
                or      d
                ld      d,a
                ld      a,e
                add     a,a
                add     a,a
                ld      e,a
                pop     hl
                ret

; SCREEN 3: a dot is a block, four bits. L = the first block, H = the row's address / 256.
kg_blocks:
                ld      (ix + KG_SHIFT),l
                ld      a,h
                ld      iyh,a
                ld      iyl,0           ; the line
                ld      de,KB_DOTS
                call    kt_place
                ld      a,(FORCLR)
                call    kt_colour
                ld      d,a             ; D = a letter's two blocks, E = the background's
                call    kt_back
                ld      e,a
kg_blocks_line:
                push    de
                call    kg_line
                ld      b,d             ; BC = the dots
                ld      c,e
                pop     de
                push    hl
                ld      a,(ix + KB_CW)
                bit     1,(ix + KG_CELLS)
                jr      z,kg_blocks_count
                add     a,a
kg_blocks_count:
                ld      (ix + KG_DOTS),a
                ld      a,(ix + KG_SHIFT)
kg_blocks_dot:
                push    af
                push    de
                ld      (ix + KG_MASK),a
                and     $FE             ; two blocks to a byte, eight bytes to a letter of SCREEN 3
                add     a,a
                add     a,a
                ld      l,a
                ld      a,iyl
                and     7
                or      l
                ld      l,a
                ld      a,iyl
                rrca
                rrca
                rrca
                and     1
                add     a,iyh
                ld      h,a
                ld      a,e
                sla     c
                rl      b
                jr      nc,kg_blocks_back
                ld      a,d
kg_blocks_back:
                ld      de,(MLTCGP)
                add     hl,de
                ld      e,a
                call    rdvrm
                ld      d,a
                xor     e
                bit     0,(ix + KG_MASK)
                jr      nz,kg_blocks_right
                and     $F0
                jr      kg_blocks_put
kg_blocks_right:
                and     $0F
kg_blocks_put:
                xor     d
                push    af
                call    kt_setwrt
                pop     af
                out     ($98),a
                pop     de
                pop     af
                inc     a
                dec     (ix + KG_DOTS)
                jr      nz,kg_blocks_dot
                pop     hl
                inc     iyl
                ld      a,iyl
                cp      16
                jr      nz,kg_blocks_line
                ret
