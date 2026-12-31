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


; CALL KANJI shows SCREEN 0 and 1 as a bitmap: letters of 8x16 (or 6x16) dots and kanji of 16x16 (12x16) that take two
; cells. SCRMOD stays 0 or 1. The measured machines are the FS-A1WX, FS-A1WSX and FS-A1GT (zerobas, evidence/kanjimode_probe.out):
;
;   KANJI0  32 to 64 letters on 13 lines          KANJI2  the same on 24 lines, interlaced
;   KANJI1  40 to 80 of 6 dots on 13 lines        KANJI3  the same on 24 lines, interlaced
;
; Up to 32 or 40 letters it is SCREEN 5, above that SCREEN 7. The text itself, a byte for a cell, is in the part of the page
; that never shows: line 232 from the top of the picture on, a line for each row. The picture scrolls by R#23, and the text
; goes along. A kanji is its two bytes; a cell that stays free at the end of a row because the kanji did not fit is 0.
;
; Printing and the line editor are C-BIOS's own, assembled here a second time over the routines of this file. The BIOS comes
; here through hooks, and the sub-ROM, in the same slot, for the screen mode, CLS, WIDTH and the function key line.

; This slot's 8 bytes in SLTWRK, as the references have them
KS_MODE:        equ     0               ; bit 6: 6 dots wide, bit 7: interlaced; the rest is $2C
KS_ON:          equ     1               ; $20: the kanji mode is on
KS_BLOCK:       equ     4               ; the work area, below HIMEM
KS_LEN:         equ     6               ; the line length

; The work area; IX has its address
KB_CW:          equ     0               ; a cell's dots: 8 or 6
KB_ROW:         equ     1               ; a row's lines in a page: 16, or 8 with interlace
KB_LEAD:        equ     2               ; the first byte of a kanji, waiting for the second
KB_SHOWN:       equ     3               ; the cursor is on the screen, at KB_CUR
KB_DIRTY:       equ     5               ; the first row to draw again, or 0; the last one; the first cell in the first
KB_BYTES:       equ     8
KB_MARGIN:      equ     KB_COLOURS + 2  ; the free cells left of the text
KB_CMD:         equ     9               ; the VDP command, R#32-R#46
KB_SX:          equ     KB_CMD
KB_SY:          equ     KB_CMD + 2
KB_DX:          equ     KB_CMD + 4
KB_DY:          equ     KB_CMD + 6
KB_NX:          equ     KB_CMD + 8
KB_NY:          equ     KB_CMD + 10
KB_CLR:         equ     KB_CMD + 12
KB_ARG:         equ     KB_CMD + 13
KB_OP:          equ     KB_CMD + 14
KB_CUR:         equ     KB_CMD + 15     ; DX to CLR of the cursor
KB_COLOURS:     equ     KB_CUR + 9      ; the colours in KB_TABLE
KB_TABLE:       equ     64              ; on a multiple of 32, as the work area is: what the VDP gets for four dots
KB_HOOKS:       equ     KB_TABLE + 32   ; the hooks as they were
KT_HOOKS:       equ     7
KB_DOTS:        equ     KB_HOOKS + 5 * KT_HOOKS ; a letter's or a kanji's 16 lines
KB_LINE:        equ     KB_DOTS + 32    ; a row of text
KB_CODE:        equ     KB_LINE + 82    ; kt_stubs

KT_BAND:        equ     232             ; the text's first line, from the picture's top

VDP_FILL:       equ     $C0             ; HMMV
VDP_COPY:       equ     $D0             ; HMMM
VDP_SEND:       equ     $F0             ; HMMC
VDP_XOR:        equ     $83             ; LMMV, exclusive or

B_CLS:          equ     $00C3
B_CHGMOD:       equ     $005F
B_CHGET:        equ     $009F
B_BEEP:         equ     $00C0

;--------------------------------
; CALL KANJI, KANJI0 to KANJI3. As CALL MUSIC does (fmbasic.asm), it has a CLEAR done first: that takes the work area off
; HIMEM, and the statement comes back from BUF.
kt_kanji0:
                ld      c,$2C
                jr      kt_kanji
kt_kanji1:
                ld      c,$6C
                jr      kt_kanji
kt_kanji2:
                ld      c,$AC
                jr      kt_kanji
kt_kanji3:
                ld      c,$EC
kt_kanji:
                ld      a,l             ; from the text in BUF?
                cp      (K_BUF + kt_again_hl - kt_again) & $FF
                jr      nz,kt_kanji_new
                ld      a,h
                cp      K_BUF / 256
                jr      z,kt_kanji_go
kt_kanji_new:
                call    kt_end
                push    bc
                push    hl
                ld      hl,kt_again
                ld      de,K_BUF
                ld      bc,kt_again_end - kt_again
                ldir
                pop     hl
                pop     bc
                ld      (K_BUF + kt_again_text - kt_again),hl
                ld      a,c             ; the digit: bits 7 and 6
                rlca
                rlca
                and     3
                add     a,'0'
                ld      (K_BUF + kt_again_digit - kt_again),a
                ld      hl,(K_MEMSIZ)
                ld      de,(K_STKTOP)
                or      a
                sbc     hl,de
                ld      (K_BUF + kt_again_room - kt_again),hl
                call    kt_slot
                ld      de,KS_BLOCK + 1
                add     hl,de
                ld      a,(hl)
                or      a
                ld      hl,(HIMEM)
                jr      nz,kt_kanji_top ; it has its RAM
                ld      de,-KB_SIZE
                add     hl,de
                ld      a,l
                and     $E0             ; for KB_TABLE
                ld      l,a
kt_kanji_top:
                ld      (K_BUF + kt_again_top - kt_again),hl
                ld      hl,K_BUF
                ld      ix,K_NEWSTT
                jp      call_basic

EXTBIO:         equ     $FFCA
HOKVLD:         equ     $FB20           ; bit 0: EXTBIO can be called
K_BUF:          equ     $F55E
K_MEMSIZ:       equ     $F672
K_STKTOP:       equ     $F674
K_NEWSTT:       equ     $4601           ; BASIC goes on with the statement at HL
kt_again:
                db      ":",$92,$1C     ; CLEAR, an integer
kt_again_room:
                dw      0
                db      ",",$0C         ; a hexadecimal number
kt_again_top:
                dw      0
                db      ":",$CA,"KANJI" ; CALL
kt_again_digit:
                db      "0"
kt_again_hl:
                db      0
kt_again_text:
                dw      0
kt_again_end:

kt_kanji_go:
                push    bc
                call    kt_slot
                ld      de,KS_BLOCK + 1
                add     hl,de
                ld      a,(hl)
                or      a
                jr      nz,kt_go_set
                ld      de,(HIMEM)      ; the first time: the work area
                ld      (hl),d
                dec     hl
                ld      (hl),e
                call    kt_block
                call    kt_hook_extbio
kt_go_set:
                pop     bc
                call    kt_set
                ld      hl,(K_BUF + kt_again_text - kt_again)
                or      a
                ret

; The kanji mode C (KS_MODE's value) on.
kt_set:
                call    kt_block
                call    kt_slot
                ld      (hl),c          ; KS_MODE
                inc     hl
                ld      a,(hl)
                ld      (hl),$20        ; KS_ON
                or      a
                call    z,kt_hook
                xor     a
                ld      (ix + KB_SHOWN),a
                ld      (ix + KB_COLOURS),a     ; the table for 0 on 0
                ld      (ix + KB_COLOURS + 1),a
                ld      de,KB_TABLE
                call    kt_place
                ld      b,32
kt_set_table:
                ld      (hl),a
                inc     hl
                djnz    kt_set_table
                ld      a,(OLDSCR)
                call    B_CHGMOD
                ei
                ret

; The statement ends here, or it is a syntax error.
kt_end:
                call    call_look
                or      a
                ret     z
                cp      ':'
                ret     z
                jp      call_syntax

;--------------------------------
; CALL ANK: back to the normal text screen. The work area stays.
kt_ank:
                call    kt_end
                push    hl
                call    kt_off
                pop     hl
                or      a
                ret

kt_off:
                call    kt_slot
                inc     hl
                bit     5,(hl)
                ret     z
                ld      (hl),0
                call    kt_block
                call    kt_unhook
                ld      a,24
                ld      (CRTCNT),a
                ld      a,(RG8SAV)      ; sprites on, no interlace
                and     $FD
                ld      d,a
                ld      c,8
                call    kt_reg
                ld      a,(RG8SAV + 1)
                and     $F3
                ld      d,a
                inc     c
                call    kt_reg
                ld      a,(OLDSCR)
                call    B_CHGMOD
                ld      ix,$0141        ; INIPLT
                jp      kt_subrom

;--------------------------------
; Device 17 of the extended BIOS, there from the first CALL KANJI on.
; E = 0: A = the mode: 0 is ANK, 1 to 4 are KANJI0 to KANJI3. E = 1: the mode becomes A. All other registers are kept.
kt_extbio:
                push    hl
                push    de
                push    bc
                push    af
                dec     e
                jr      z,kt_extbio_set
                inc     e
                jr      nz,kt_extbio_done
                call    kt_slot
                ld      a,(hl)
                inc     hl
                rlca
                rlca
                and     3
                inc     a
                bit     5,(hl)
                jr      nz,kt_extbio_mode
                xor     a
kt_extbio_mode:
                pop     bc
                ld      b,a             ; for A
                push    bc
                jr      kt_extbio_done
kt_extbio_set:
                or      a
                jr      z,kt_extbio_off
                dec     a
                cp      4
                jr      nc,kt_extbio_done
                rrca
                rrca
                or      $2C
                ld      c,a
                call    kt_set
                jr      kt_extbio_done
kt_extbio_off:
                call    kt_off
kt_extbio_done:
                pop     af
                pop     bc
                pop     de
                pop     hl
                ret

; Puts it before what is in the hook.
kt_hook_extbio:
                ld      hl,kt_stub_extbio
                ld      de,kt_stub_extbio - kt_stubs + KB_CODE
                push    hl
                call    kt_place
                ex      de,hl
                pop     hl
                push    de
                ld      bc,kt_stub_extbio_old - kt_stub_extbio
                ldir
                ld      hl,EXTBIO
                di
                ld      bc,5
                ldir
                ld      a,$C9
                ld      (de),a
                pop     hl
                ld      a,$C3
                ld      (EXTBIO),a
                ld      (EXTBIO + 1),hl
                ld      de,kt_stub_extbio_slot - kt_stub_extbio
                add     hl,de
                ld      a,(EXBRSA)
                ld      (hl),a
                ld      hl,HOKVLD
                set     0,(hl)          ; there is an extended BIOS
                ei
                ret

;--------------------------------
; CALL CLS: also in the kanji mode, where the statement CLS is an error.
kt_cls_stmt:
                call    kt_end
                push    hl
                xor     a
                call    B_CLS
                ei
                pop     hl
                or      a
                ret

;--------------------------------
; CALL PALETTE: the standard colours; CALL PALETTE(colour,red,green,blue).
kt_palette:
                call    call_look
                cp      '('
                jr      z,kt_palette_one
                call    kt_end
                push    hl
                call    kt_is_on
                jr      z,kt_palette_normal
                call    kt_palette_all
                jr      kt_palette_done
kt_palette_normal:
                ld      ix,$0141        ; INIPLT
                call    kt_subrom
kt_palette_done:
                pop     hl
                or      a
                ret
kt_palette_all:
                ld      d,0
                call    kt_palette_index
                ld      hl,kt_colour_table
                ld      bc,32 * 256 + $9A
                otir
                ret
kt_colour_table:
                dw      $000,$000,$611,$733,$117,$327,$151,$627
                dw      $171,$373,$661,$664,$411,$265,$555,$777
kt_palette_one:
                inc     hl
                ld      c,16
                call    kt_palette_arg
                ld      d,a
                ld      b,3
kt_palette_lp:
                push    de
                call    call_expect
                db      ','
                pop     de
                ld      c,8
                push    de
                push    bc
                call    kt_palette_arg
                pop     bc
                pop     de
                push    af              ; [red] [green] [blue]
                djnz    kt_palette_lp
                push    de
                call    call_expect
                db      ')'
                call    kt_end
                pop     de
                pop     bc              ; B = blue
                pop     af
                ld      e,a             ; green
                pop     af
                add     a,a
                add     a,a
                add     a,a
                add     a,a
                or      b
                push    hl
                call    kt_is_on
                jr      nz,kt_palette_reg
                ld      ix,$014D        ; SETPLT
                call    kt_subrom
                jr      kt_palette_done
kt_palette_reg:
                push    af
                call    kt_palette_index
                pop     af
                out     ($9A),a
                ld      a,e
                out     ($9A),a
                jr      kt_palette_done

; The copy of the palette in VRAM is where the picture is now: only the VDP's registers change. D = the first colour.
kt_palette_index:
                di
                ld      a,d
                out     ($99),a
                ld      a,$80 + 16
                out     ($99),a
                ei
                ret

; NZ: the kanji mode is on, and it is a text screen. A is kept.
kt_is_on:
                push    hl
                push    bc
                ld      b,a
                call    kt_slot
                inc     hl
                ld      a,(SCRMOD)
                cp      2
                sbc     a,a
                and     (hl)
                ld      a,b
                pop     bc
                pop     hl
                ret

; A = the byte at HL, less than C, or an error. DE is lost.
kt_palette_arg:
                push    bc
                call    call_getbyt
                pop     bc
                ld      a,e
                cp      c
                ret     c
                jp      call_illegal

kt_subrom:
                ld      iy,(EXBRSA - 1)
                call    $001C           ; CALSLT
                ei
                ret

;--------------------------------
; HL = this slot's entry in SLTWRK. Changes AF.
kt_slot:
                push    bc
                ld      a,(EXBRSA)      ; the sub-ROM's slot is this one
                ld      c,a
                and     3
                add     a,a
                add     a,a
                ld      b,a
                ld      a,c
                rrca
                rrca
                and     3
                or      b
                add     a,a
                add     a,a
                add     a,a
                add     a,SLTWRK & $FF
                ld      l,a
                ld      h,SLTWRK / 256
                pop     bc
                ret

; IX = the work area. All others are kept.
kt_block:
                push    af
                push    hl
                push    de
                call    kt_slot
                ld      de,KS_BLOCK
                add     hl,de
                ld      e,(hl)
                inc     hl
                ld      d,(hl)
                push    de
                pop     ix
                pop     de
                pop     hl
                pop     af
                ret

; HL = the work area + DE. Changes DE.
kt_place:
                push    ix
                pop     hl
                add     hl,de
                ret

;--------------------------------
; The hooks. Each jumps to a piece of code in the work area, which calls this ROM.
kt_hooks:
                dw      H_CHPU, kt_stub_chput - kt_stubs + KB_CODE
                dw      H_DSPC, kt_stub_dspc - kt_stubs + KB_CODE
                dw      H_ERAC, kt_stub_erac - kt_stubs + KB_CODE
                dw      H_ERAF, kt_stub_eraf - kt_stubs + KB_CODE
                dw      H_QINL, kt_stub_qinl - kt_stubs + KB_CODE
                dw      H_INLI, kt_stub_inli - kt_stubs + KB_CODE
                dw      H_PINL, kt_stub_pinl - kt_stubs + KB_CODE

; In SCREEN 2 and up they do nothing. Else the BIOS routine is left: its return address and what CHPUT has on the stack go.
; $F7 is RST $30, a call to another slot; the slot is filled in.
kt_stubs:
kt_stub_chput:
                push    ix
                push    iy
                db      $F7,0
                dw      kt_chput
                pop     iy
                pop     ix
                ret     c               ; no text screen
                pop     af
                pop     af
                pop     bc
                pop     de
                pop     hl
                ret
kt_stub_dspc:
                ld      a,(SCRMOD)
                cp      2
                ret     nc
                inc     sp
                inc     sp
                push    ix
                push    iy
                db      $F7,0
                dw      kt_do_dspc
                pop     iy
                pop     ix
                ret
kt_stub_erac:
                ld      a,(SCRMOD)
                cp      2
                ret     nc
                inc     sp
                inc     sp
                push    ix
                push    iy
                db      $F7,0
                dw      kt_do_erac
                pop     iy
                pop     ix
                ret
kt_stub_eraf:
                ld      a,(SCRMOD)
                cp      2
                ret     nc
                inc     sp
                inc     sp
                push    ix
                push    iy
                db      $F7,0
                dw      kt_do_eraf
                pop     iy
                pop     ix
                ret
kt_stub_qinl:
                ld      a,(SCRMOD)
                cp      2
                ret     nc
                inc     sp
                inc     sp
                push    ix
                push    iy
                db      $F7,0
                dw      kt_do_qinl
                pop     iy
                pop     ix
                ret
kt_stub_inli:
                ld      a,(SCRMOD)
                cp      2
                ret     nc
                inc     sp
                inc     sp
                push    ix
                push    iy
                db      $F7,0
                dw      kt_do_inli
                pop     iy
                pop     ix
                ret
kt_stub_pinl:
                ld      a,(SCRMOD)
                cp      2
                ret     nc
                inc     sp
                inc     sp
                push    ix
                push    iy
                db      $F7,0
                dw      kt_do_pinl
                pop     iy
                pop     ix
                ret
kt_stubs_end:
kt_stub_extbio:                         ; this one is set once
                push    af
                ld      a,d
                cp      17
                jr      nz,kt_stub_extbio_not
                pop     af
                push    ix
                push    iy
                db      $F7
kt_stub_extbio_slot:
                db      0
                dw      kt_extbio
                pop     iy
                pop     ix
                ret
kt_stub_extbio_not:
                pop     af
kt_stub_extbio_old:                     ; the hook as it was, and a RET
KB_SIZE:        equ     KB_CODE + kt_stub_extbio_old - kt_stubs + 6

; Puts the code in the work area and the hooks onto it.
kt_hook:
                ld      hl,kt_stubs
                ld      de,KB_CODE
                push    hl
                call    kt_place
                ex      de,hl
                pop     hl
                ld      bc,kt_stubs_end - kt_stubs
                ldir
                ld      hl,kt_hooks
                ld      de,KB_HOOKS
                push    hl
                call    kt_place
                ex      de,hl           ; DE = where the old ones go
                pop     hl
                ld      b,KT_HOOKS
kt_hook_lp:
                push    bc
                ld      c,(hl)
                inc     hl
                ld      b,(hl)          ; BC = the hook
                inc     hl
                push    hl
                ld      h,b
                ld      l,c
                push    bc
                ld      bc,5
                di
                ldir
                pop     bc              ; the hook
                pop     hl
                push    de
                ld      e,(hl)
                inc     hl
                ld      d,(hl)
                inc     hl
                push    hl
                call    kt_place        ; the piece of code
                ld      a,$C3
                ld      (bc),a
                inc     bc
                ld      a,l
                ld      (bc),a
                inc     bc
                ld      a,h
                ld      (bc),a
                ei
kt_hook_slot:                           ; the slot behind its RST $30
                ld      a,(hl)
                inc     hl
                cp      $F7
                jr      nz,kt_hook_slot
                ld      a,(EXBRSA)
                ld      (hl),a
                pop     hl
                pop     de
                pop     bc
                djnz    kt_hook_lp
                ret

; The hooks as they were.
kt_unhook:
                ld      de,KB_HOOKS
                call    kt_place
                ld      de,kt_hooks
                ld      b,KT_HOOKS
kt_unhook_lp:
                push    bc
                ld      a,(de)
                ld      c,a
                inc     de
                ld      a,(de)
                ld      b,a
                inc     de
                inc     de
                inc     de
                push    de
                ld      d,b
                ld      e,c
                ld      bc,5
                di
                ldir
                ei
                pop     de
                pop     bc
                djnz    kt_unhook_lp
                ret

;--------------------------------
; What the hooks call
kt_chput:                               ; A = the character; carry: not a text screen
                ld      l,a
                ld      a,(SCRMOD)
                cp      2
                ccf
                ret     c
                call    kt_block
                ld      a,l
                call    chput
                or      a
                ret
kt_do_dspc:
                call    kt_block
                jp      kt_draw_cursor
kt_do_erac:
                call    kt_block
                jp      kt_undraw_cursor
kt_do_qinl:
                call    kt_block
                jp      qinlin
kt_do_inli:
                call    kt_block
                jp      inlin
kt_do_pinl:
                call    kt_block
                jp      pinlin
kt_do_eraf:                             ; the function key line off
                call    kt_block
                xor     a
                ld      (CNSDFG),a
                ld      hl,(CSRY)
                push    hl
                ld      a,(CRTCNT)
                ld      l,a
                ld      h,1
                ld      (CSRY),hl
                call    chput_esc_k
                pop     hl
                ld      (CSRY),hl
                ld      a,(LINLEN)
                ret

chget:          equ     kt_chget
cls:            equ     kt_clear
beep:           equ     B_BEEP

; CHGET for the line editor: the rows it has changed are drawn first.
kt_chget:
                call    kt_flush
                call    B_CHGET
                jp      kt_block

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
; What the sub-ROM calls, with IX = the address. Interrupts can be on or off.

; The screen mode, after the normal one is set and with the screen off. The text gets the width in dots that WIDTH's number
; has in the normal mode: SCREEN 0's letters have 6 dots, SCREEN 1's 8. It has 26 cells at least.
kt_mode:
                call    kt_block
                call    kt_slot
                ld      a,(LINLEN)
                ld      e,a
                ld      d,0
                bit     6,(hl)
                ld      a,(SCRMOD)
                jr      z,kt_mode_eight
                or      a               ; 6 dots
                ld      a,e
                jr      z,kt_mode_len
                srl     a               ; SCREEN 1: 5/4
                srl     a
                add     a,e
                jr      kt_mode_len
kt_mode_eight:
                or      a               ; 8 dots
                ld      a,e
                jr      nz,kt_mode_len
                ld      h,d             ; SCREEN 0: 4/5
                ld      l,e
                add     hl,hl
                add     hl,hl
                ld      e,5
                ld      a,$FF
                or      a
kt_mode_fifth:
                inc     a
                sbc     hl,de
                jr      nc,kt_mode_fifth
kt_mode_len:
                cp      26
                jr      nc,kt_mode_set
                ld      a,26
                jr      kt_mode_set

; WIDTH A. Carry: it cannot be.
kt_width:
                call    kt_block
                call    kt_limits
                cp      26
                ret     c
                ld      c,a
                ld      a,b
                cp      c
                ret     c
                ld      a,c             ; also when it is the width already: that clears the screen
kt_mode_set:
                ld      (LINLEN),a
                push    af
                call    kt_slot
                pop     af
                ld      e,(hl)          ; KS_MODE
                ld      bc,KS_LEN
                add     hl,bc
                ld      (hl),a
                ld      (ix + KB_CW),8
                ld      (ix + KB_ROW),16
                call    kt_limits
                cp      c
                ld      hl,kt_regs_5
                jr      c,kt_mode_regs
                jr      z,kt_mode_regs
                ld      hl,kt_regs_7
                ld      c,b
kt_mode_regs:
                sub     c               ; the text in the middle, in whole cells
                neg
                inc     a
                srl     a
                ld      (ix + KB_MARGIN),a
                bit     6,e
                jr      z,kt_mode_8
                ld      (ix + KB_CW),6
kt_mode_8:
                ld      d,(hl)          ; R#0
                ld      c,0
                call    kt_reg
                ld      a,(RG1SAV)      ; the sprites' size stays
                and     $63
                ld      d,a
                inc     c
                call    kt_reg
                inc     hl
                ld      d,(hl)
                ld      c,5
                call    kt_reg
                inc     hl
                ld      d,(hl)
                inc     c
                call    kt_reg
                ld      a,(BAKCLR)
                and     $0F
                ld      d,a
                inc     c
                call    kt_reg
                ld      a,(RG8SAV)      ; no sprites
                or      2
                ld      d,a
                inc     c
                call    kt_reg
                ld      a,(RG8SAV + 1)  ; 212 lines; interlace, both pages by turns
                and     2
                or      $80
                ld      d,a
                ld      b,$1F
                ld      a,13
                bit     7,e
                jr      z,kt_mode_lines
                ld      (ix + KB_ROW),8
                ld      a,d
                or      $0C
                ld      d,a
                ld      b,$3F
                ld      a,24
kt_mode_lines:
                ld      (CRTCNT),a
                inc     c
                call    kt_reg
                ld      d,b
                ld      c,2
                call    kt_reg
                call    kt_clear
                or      a
                ret
kt_regs_5:
                db      $06,$EF,$0F
kt_regs_7:
                db      $0A,$F7,$1E

; C, B = the longest line in SCREEN 5 and in SCREEN 7. A is kept.
kt_limits:
                push    af
                push    hl
                call    kt_slot
                ld      bc,64 * 256 + 32
                bit     6,(hl)
                jr      z,kt_limits_done
                ld      bc,80 * 256 + 40
kt_limits_done:
                pop     hl
                pop     af
                ret

; R#C := D, and its copy in RAM. Changes AF.
kt_reg:
                push    hl
                push    bc
                ld      b,0
                ld      a,c
                cp      8
                ld      hl,RG0SAV
                jr      c,kt_reg_save
                ld      hl,RG8SAV - 8
kt_reg_save:
                add     hl,bc
                ld      (hl),d
                di
                ld      a,d
                out     ($99),a
                ld      a,c
                or      $80
                out     ($99),a
                ei
                pop     bc
                pop     hl
                ret

kt_cls:
                call    kt_block
; Clears the screen: the cursor to the first cell, the key line drawn again.
kt_clear:
                push    hl
                push    de
                push    bc
                xor     a
                ld      (ix + KB_LEAD),a
                ld      (ix + KB_SHOWN),a
                ld      (ix + KB_DIRTY),a
                ld      d,a
                ld      c,23
                call    kt_reg
                call    kt_whole
                ld      (ix + KB_NY),KT_BAND    ; up to the text
                call    kt_back
                ld      a,VDP_FILL
                call    kt_run
                ld      hl,$0101        ; the text: spaces
                ld      (CSRY),hl
                call    kt_whole
                ld      (ix + KB_DY),KT_BAND
                ld      (ix + KB_NY),24
                ld      (ix + KB_CLR),' '
                ld      a,VDP_FILL
                call    kt_op
                ld      hl,LINTTB
                ld      b,24
kt_clear_rows:
                ld      (hl),$AF
                inc     hl
                djnz    kt_clear_rows
                ld      a,(CNSDFG)
                or      a
                call    nz,kt_draw_keys
                pop     bc
                pop     de
                pop     hl
                ret

; A command over the picture's whole width, from line 0 of page 0.
kt_whole:
                xor     a
                ld      (ix + KB_DX),a
                ld      (ix + KB_DX + 1),a
                ld      (ix + KB_DY),a
                ld      (ix + KB_DY + 1),a
                ld      (ix + KB_NX),a
                ld      (ix + KB_NY + 1),a
                inc     a               ; 256 dots
                call    kt_seven
                jr      z,kt_whole_set
                inc     a               ; 512
kt_whole_set:
                ld      (ix + KB_NX + 1),a
                ret

; NZ: it is SCREEN 7. A is kept.
kt_seven:
                push    hl
                ld      hl,RG0SAV
                bit     3,(hl)
                pop     hl
                ret

; The command's colour: the background, two dots of it.
kt_back:
                ld      a,(BAKCLR)
kt_colour:
                and     $0F
                ld      c,a
                add     a,a
                add     a,a
                add     a,a
                add     a,a
                or      c
                ld      (ix + KB_CLR),a
                ret

;--------------------------------
; The function key line, for DSPFNK. With the cursor on its row the text scrolls up first.
kt_keys:
                call    kt_block
                ld      hl,(CSRY)
                ld      a,(CRTCNT)
                cp      l
                jr      nz,kt_keys_on
                xor     a
                ld      (CNSDFG),a
                dec     l
                push    hl
                call    chput_ctrl_home
                call    chput_esc_m
                pop     hl
                ld      (CSRY),hl
kt_keys_on:
                ld      a,$FF
                ld      (CNSDFG),a
; Draws it. The five labels, each in (LINLEN + 1) / 5 cells and cut to one less, are made in KB_LINE.
kt_draw_keys:
                ld      de,KB_LINE
                call    kt_place
                push    hl
                ld      b,82
kt_keys_blank:
                ld      (hl),' '
                inc     hl
                djnz    kt_keys_blank
                ld      a,(LINLEN)
                inc     a
kt_keys_slot:
                inc     b
                sub     5
                jr      nc,kt_keys_slot
                dec     b
                ld      c,b             ; C = a label's cells
                ld      de,FNKSTR
                ld      a,(NEWKEY + 6)
                and     1               ; 0: SHIFT is down
                ld      (FNKSWI),a
                jr      nz,kt_keys_set
                ld      de,FNKSTR + 5 * 16
kt_keys_set:
                pop     hl
                ld      b,5
kt_keys_lp:
                push    bc
                push    hl
                push    de
                ld      b,c
                dec     b
kt_keys_char:
                ld      a,(de)
                inc     de
                or      a
                jr      z,kt_keys_next
                cp      ' '
                jr      nc,kt_keys_put
                ld      a,' '
kt_keys_put:
                ld      (hl),a
                inc     hl
                djnz    kt_keys_char
kt_keys_next:
                pop     de
                ld      hl,16
                add     hl,de
                ex      de,hl
                pop     hl
                pop     bc
                push    bc
                ld      b,0
                add     hl,bc
                pop     bc
                djnz    kt_keys_lp
                ld      hl,(CSRY)
                push    hl
                ld      a,(CRTCNT)
                ld      l,a
                ld      h,1
                ld      (CSRY),hl
                call    kt_draw_line
                pop     hl
                ld      (CSRY),hl
                ret

;--------------------------------
; The text in VRAM

; HL = the VRAM address of the cursor's cell. All others are kept.
curs2hl:
                push    af
                ld      a,(CSRY)
                dec     a
                ld      hl,RG8SAV + 23 - 8
                add     a,(hl)
                add     a,KT_BAND
                ld      h,a
                ld      a,(CSRX)
                dec     a
                ld      l,a
                call    kt_seven
                jr      nz,curs2hl_done ; 256 bytes to a line
                srl     h               ; 128
                jr      nc,curs2hl_done
                set     7,l
curs2hl_done:
                pop     af
                ret

; The VDP's address := HL, to read or to write. Changes AF.
kt_setwrt:
                ld      a,h
                and     $3F
                or      $40
                jr      kt_address
kt_setrd:
                ld      a,h
                and     $3F
kt_address:
                push    af
                di
                ld      a,h
                rlca
                rlca
                and     3
                out     ($99),a
                ld      a,$80 + 14
                out     ($99),a
                ld      a,l
                out     ($99),a
                pop     af
                out     ($99),a
                ei
                ret

; A = the byte at HL.
rdvrm:
                call    kt_setrd
                push    hl
                pop     hl
                in      a,($98)
                ret

; The byte at HL := A.
kt_poke:
                push    af
                call    kt_setwrt
                pop     af
                out     ($98),a
                ret

; For the line editor: the text only. kt_flush draws the row, before the next key.
wrtvrm:
                call    kt_poke
                push    hl
                push    de
                push    af
                ld      hl,(CSRY)       ; L = the row, H = the cell; it may be the one before
                dec     h
                jr      nz,wrtvrm_cell
                inc     h
                dec     l
                jr      nz,wrtvrm_row
                inc     l
wrtvrm_row:
wrtvrm_cell:
                ld      a,(CSRY)
                ld      d,a
                ld      a,(ix + KB_DIRTY)
                or      a
                jr      z,wrtvrm_first
                cp      l
                jr      c,wrtvrm_last   ; a row above is the first one
                jr      nz,wrtvrm_new
                ld      a,(ix + KB_DIRTY + 2)
                cp      h
                jr      c,wrtvrm_last
                jr      wrtvrm_new
wrtvrm_first:
                ld      (ix + KB_DIRTY + 1),d
wrtvrm_new:
                ld      (ix + KB_DIRTY),l
                ld      (ix + KB_DIRTY + 2),h
wrtvrm_last:
                ld      a,(ix + KB_DIRTY + 1)
                cp      d
                jr      nc,wrtvrm_done
                ld      (ix + KB_DIRTY + 1),d
wrtvrm_done:
                pop     af
                pop     de
                pop     hl
                ret

; Draws the rows wrtvrm has changed.
kt_flush:
                ld      a,(ix + KB_DIRTY)
                or      a
                ret     z
                push    hl
                push    de
                push    bc
                ld      hl,(CSRY)
                push    hl
                ld      l,a
                ld      h,(ix + KB_DIRTY + 2)
kt_flush_row:
                ld      (CSRY),hl
                push    hl
                call    kt_read_line
                call    kt_draw_line
                pop     hl
                ld      h,1
                ld      a,l
                inc     l
                cp      (ix + KB_DIRTY + 1)
                jr      nz,kt_flush_row
                ld      (ix + KB_DIRTY),0
                pop     hl
                ld      (CSRY),hl
                pop     bc
                pop     de
                pop     hl
                ret

; The text of the cursor's row to KB_LINE.
kt_read_line:
                ld      hl,(CSRY)
                push    hl
                ld      h,1
                ld      (CSRY),hl
                call    curs2hl
                call    kt_setrd
                ld      de,KB_LINE
                call    kt_place
                ld      a,(LINLEN)
                ld      b,a
                ld      c,$98
                inir
                pop     hl
                ld      (CSRY),hl
                ret

; Draws KB_LINE on the cursor's row, from the cursor's cell on.
kt_draw_line:
                ld      a,(LINLEN)
                ld      b,a
                ld      de,KB_LINE
                call    kt_place
                push    hl
                ld      e,b
                ld      d,0
                add     hl,de
kt_draw_trim:                           ; the spaces at the end need one command
                dec     hl
                ld      a,(hl)
                or      a
                jr      z,kt_draw_trimmed
                cp      ' '
                jr      nz,kt_draw_text
kt_draw_trimmed:
                djnz    kt_draw_trim
kt_draw_text:
                pop     hl              ; B = the cells up to the last character
                ld      c,1             ; C = the cell
kt_draw_cell:
                ld      a,b
                cp      c
                jr      c,kt_draw_rest
                ld      a,(hl)
                inc     hl
                call    kt_is_first
                jr      nc,kt_draw_one
                ld      a,(LINLEN)
                cp      c
                jr      z,kt_draw_one
                ld      a,(CSRX)        ; a kanji: also when only its second cell is asked for
                dec     a
                cp      c
                jr      z,kt_draw_two
                jr      nc,kt_draw_skip
kt_draw_two:
                push    hl
                push    bc
                ld      e,(hl)
                dec     hl
                ld      d,(hl)
                ld      a,c
                call    kt_wide
                pop     bc
                pop     hl
kt_draw_skip:
                inc     hl
                inc     c
                inc     c
                jr      kt_draw_cell
kt_draw_one:
                ld      a,(CSRX)
                dec     a
                cp      c
                jr      nc,kt_draw_next
                push    hl
                push    bc
                dec     hl
                ld      e,(hl)
                ld      a,c
                call    kt_narrow
                pop     bc
                pop     hl
kt_draw_next:
                inc     c
                jr      kt_draw_cell
kt_draw_rest:                           ; from cell C on
                ld      a,(CSRX)
                cp      c
                jr      nc,kt_draw_from
                ld      a,c
kt_draw_from:
                ld      c,a
                ld      a,(LINLEN)
                sub     c
                ret     c
                inc     a
                ld      b,a
                ld      a,c
                jp      kt_erase

; Carry: A is the first byte of a kanji. A is kept.
kt_is_first:
                cp      $81
                ccf
                ret     nc
                cp      $A0
                ret     c
                cp      $E0
                ccf
                ret     nc
                cp      $FD
                ret

; A = 0: the cursor's cell has a character by itself; 1, 2: the first or second cell of a kanji. Changes AF.
kt_kind:
                push    hl
                push    bc
                call    curs2hl
                ld      a,(CSRX)
                dec     a
                jr      z,kt_kind_cell
                dec     hl
                call    rdvrm           ; the cell before it
                inc     hl
                call    kt_is_first
                jr      c,kt_kind_scan
kt_kind_cell:
                call    rdvrm
                call    kt_is_first
                ld      a,0
                jr      nc,kt_kind_done ; neither: a character by itself
kt_kind_scan:
                ld      hl,(CSRY)
                push    hl
                ld      b,h
                ld      h,1
                ld      (CSRY),hl
                call    curs2hl
                call    kt_setrd
                pop     hl
                ld      (CSRY),hl
kt_kind_lp:
                in      a,($98)
                call    kt_is_first
                jr      nc,kt_kind_one
                dec     b
                jr      z,kt_kind_first
                in      a,($98)
                dec     b
                ld      a,2
                jr      z,kt_kind_done
                jr      kt_kind_lp
kt_kind_one:
                djnz    kt_kind_lp
                xor     a
                jr      kt_kind_done
kt_kind_first:
                ld      a,(LINLEN)      ; alone in the last cell
                cp      h
                ld      a,1
                jr      nz,kt_kind_done
                dec     a
kt_kind_done:
                pop     bc
                pop     hl
                ret

; The cursor from a kanji's second cell onto its first.
kt_onto:
                call    kt_kind
                cp      2
                ret     nz
                ld      hl,CSRX
                dec     (hl)
                ret

;--------------------------------
; The line editor's part. After INS and DEL the logical line is laid out again from the cursor on, a character at a time:
; a kanji that does not fit at a row's end goes to the next row and the cell stays free, and a free cell that is not
; needed any more goes. Evidence: evidence/kanjitext_probe.py.
; Characters that are read but not yet written wait in a ring of 64 bytes. It is in BUF, which gets its line only at Enter.
KT_RING:        equ     $F580
KT_SRC:         equ     $F5C0           ; the row and column of the next cell to read; row 0: all are read
KT_AT:          equ     $F5C2           ; the cursor

; A = a key. With the first byte of a kanji waiting, a control key ends that; BS and DEL are then only a step to the left.
kt_key:
                cp      $7F
                jr      z,kt_key_control
                cp      ' '
                ret     nc
kt_key_control:
                push    af
                ld      a,(ix + KB_LEAD)
                ld      (ix + KB_LEAD),0
                or      a
                jr      z,kt_key_done
                pop     af
                cp      8
                jr      z,kt_key_left
                cp      $7F
                ret     nz
kt_key_left:
                ld      a,$1D
                ret
kt_key_done:
                pop     af
                ret

; Before A is typed over what is there: of a kanji that loses one half the other half goes too.
kt_over:
                call    kt_item
                ret     c
                ld      a,d
                or      a
                jp      z,kt_split
                ld      hl,(CSRY)
                push    hl
                ld      a,(LINLEN)
                cp      h
                jr      nz,kt_over_two
                call    kt_split        ; the kanji goes to the next row
                call    text_bottom
                ld      hl,(CSRY)
                cp      l
                jr      z,kt_over_done
                inc     l
                ld      h,1
                ld      (CSRY),hl
kt_over_two:
                ld      hl,CSRX
                inc     (hl)
                call    kt_kind
                dec     a
                call    z,kt_split_first
                ld      hl,CSRX
                dec     (hl)
                call    kt_kind
                cp      2
                call    z,kt_split_kind
kt_over_done:
                pop     hl
                ld      (CSRY),hl
                ret

; A = a character. C: the first byte of a kanji, which only waits. D = the first byte that waited for this one, or 0.
kt_item:
                ld      d,(ix + KB_LEAD)
                inc     d
                dec     d
                jp      z,kt_is_first
                or      a
                ret

; Room at the cursor for the character A, which is printed over it afterwards.
kt_insert:
                call    kt_item
                ret     c
                push    af
                call    kt_onto
                ld      hl,(CSRY)
                ld      (KT_AT),hl
                call    inlin_lastrow_cur ; E := the line's last row
                ld      bc,low KT_RING
                ld      a,d
                or      a
                call    nz,kt_ring_in
                pop     af
                call    kt_ring_in
                ld      hl,(KT_AT)
                ld      a,l
                cp      e
                jr      nz,kt_insert_last
                ld      a,h             ; up to the line's end: a new row
                add     a,b
                dec     a
                ld      hl,LINLEN
                cp      (hl)
                jr      nc,kt_insert_row
kt_insert_last:
                ld      l,e
                call    inlin_lastcol
                call    rd_curs
                cp      ' '
                jr      z,kt_insert_lay
kt_insert_row:
                call    kt_row
kt_insert_lay:
                ld      hl,(KT_AT)
                jr      kt_lay_from

; DEL: the character at the cursor goes, or the one behind a free cell.
kt_del:
                call    kt_onto
                ld      hl,(CSRY)
                ld      (KT_AT),hl
                call    inlin_lastrow_cur
                ld      bc,low KT_RING
kt_del_free:
                call    rd_curs
                or      a
                jr      nz,kt_del_char
                call    inlin_next
                jr      nz,kt_del_free
kt_del_char:
                call    kt_kind
                dec     a
                call    z,inlin_next
                call    inlin_next
                ld      hl,(CSRY)
                jr      nz,kt_lay_from
                ld      l,0
kt_lay_from:
                ld      (KT_SRC),hl
                ld      hl,(KT_AT)
                ld      (CSRY),hl
                ld      d,0
                call    kt_lay
                ld      hl,(KT_AT)
                ld      (CSRY),hl
                ret

; Lays out the line from the cursor to its last row E. B, C = the ring's characters and where the first one is;
; D = 1: it is the second byte of a kanji whose first one is written.
kt_lay:
                ld      hl,(KT_SRC)
                ld      a,l
                or      a
                jr      z,kt_lay_write
                ld      a,b
                or      a
                jr      z,kt_lay_read
                dec     a
                or      d
                jr      nz,kt_lay_ahead
                call    kt_ring_first   ; one alone: it may need its second byte
                jr      c,kt_lay_read
kt_lay_ahead:
                ld      hl,(KT_SRC)     ; a cell is read before it is written
                ld      a,(CSRY)
                cp      l
                jr      nz,kt_lay_write
                ld      a,(CSRX)
                cp      h
                jr      nz,kt_lay_write
kt_lay_read:
                ld      hl,(CSRY)
                push    hl
                ld      hl,(KT_SRC)
                ld      (CSRY),hl
                call    rd_curs
                or      a
                call    nz,kt_ring_in
                call    inlin_next
                ld      hl,(CSRY)
                jr      nz,kt_lay_more
                ld      l,0
kt_lay_more:
                ld      (KT_SRC),hl
                pop     hl
                ld      (CSRY),hl
                jr      kt_lay
kt_lay_write:
                ld      a,b
                or      a
                ld      a,' '
                jr      z,kt_lay_cell   ; no more: spaces
                dec     d
                jr      z,kt_lay_take   ; a kanji's second byte
                inc     d
                ld      a,b
                dec     a
                jr      z,kt_lay_take
                call    kt_ring_first
                jr      nc,kt_lay_take
                ld      hl,LINLEN
                ld      a,(CSRX)
                cp      (hl)
                ld      a,0
                jr      z,kt_lay_cell   ; it does not fit
                inc     d
kt_lay_take:
                ld      l,c
                inc     c
                res     6,c
                dec     b
                ld      h,high KT_RING
                ld      a,(hl)
kt_lay_cell:
                call    curs2hl
                call    wrtvrm
                call    inlin_next
                jr      nz,kt_lay
                push    bc              ; the line is full: is what is left only spaces?
                inc     b
kt_lay_rest:
                dec     b
                jr      z,kt_lay_done
                ld      l,c
                inc     c
                res     6,c
                ld      h,high KT_RING
                ld      a,(hl)
                cp      ' '
                jr      z,kt_lay_rest
                pop     bc
                call    kt_row
                jp      kt_lay
kt_lay_done:
                pop     bc
                ret

; A = the ring's first character; C: a kanji's first byte. Changes HL.
kt_ring_first:
                ld      h,high KT_RING
                ld      l,c
                ld      a,(hl)
                jp      kt_is_first

; A goes into the ring. Changes HL.
kt_ring_in:
                push    af
                ld      a,c
                add     a,b
                and     $BF
                ld      l,a
                ld      h,high KT_RING
                inc     b
                pop     af
                ld      (hl),a
                ret

; A new last row for the line that ends on row E: below it, or on the bottom row the screen scrolls up and KT_AT with it.
; The cursor goes to its first cell. Changes AF, HL.
kt_row:
                call    kt_flush        ; what is written so far moves with the picture
                call    text_bottom
                dec     a
                cp      e
                jr      c,kt_row_scroll
                inc     e
                push    de
                push    bc
                ld      l,e
                ld      h,1
                ld      (CSRY),hl
                call    chput_esc_ll
                jr      kt_row_link
kt_row_scroll:
                push    de
                push    bc
                ld      hl,KT_AT
                dec     (hl)
                jr      nz,kt_row_up
                inc     (hl)            ; not above the first row
kt_row_up:
                call    chput_ctrl_home
                call    chput_esc_m
kt_row_link:
                pop     bc
                pop     de
                ld      a,e
                dec     a
                call    inlin_linttb
                ld      (hl),0
                ld      l,e
                ld      h,1
                ld      (CSRY),hl
                ret

;--------------------------------
; Printing

; A = a character. Z: it was the second byte of a kanji, which is now on the screen.
kt_second:
                push    af
                ld      a,(ix + KB_LEAD)
                or      a
                jr      z,kt_second_no
                ld      (ix + KB_LEAD),0
                ld      d,a
                pop     af
                push    af
                cp      ' '             ; a control character is itself, all others belong to the kanji
                jr      c,kt_second_no
                cp      $7F
                jr      z,kt_second_no
                ld      e,a
                pop     af
                ld      a,(CSRX)
                ld      hl,LINLEN
                cp      (hl)
                push    de
                jr      c,kt_second_fits
                xor     a               ; one cell is left: it stays free
                call    kt_cell
                ld      hl,(CSRY)
                call    chput_continue_line
kt_second_fits:
                pop     de
                call    curs2hl
                ld      a,d
                call    kt_poke
                ld      a,e             ; next to it
                out     ($98),a
                ld      a,(CSRX)
                call    kt_wide
                ld      hl,CSRX
                inc     (hl)
                call    chput_advance
                xor     a
                ret
kt_second_no:
                pop     af              ; NZ, A kept
                push    hl
                ld      l,a
                or      1
                ld      a,l
                pop     hl
                ret

; Z: A is the first byte of a kanji and waits. A is kept.
kt_first:
                call    kt_is_first
                jr      c,kt_first_wait
                push    hl
                ld      l,a
                or      1
                ld      a,l
                pop     hl
                ret
kt_first_wait:
                ld      (ix + KB_LEAD),a
                cp      a
                ret

; The character A in the cursor's cell. Half a kanji beside it stays: only the line editor takes that away.
kt_cell:
                call    curs2hl
                call    kt_poke
                ld      e,a
                ld      a,(CSRX)
                jp      kt_narrow

; The cursor's cell gets something else: the other half of a kanji it is part of becomes a space.
kt_split:
                call    kt_kind
kt_split_kind:
                or      a
                ret     z
                ld      hl,CSRX
                dec     a
                jr      z,kt_split_first
                dec     (hl)
                call    kt_split_space
                inc     (hl)
                ret
kt_split_first:
                ld      hl,CSRX
                inc     (hl)
                call    kt_split_space
                dec     (hl)
                ret
kt_split_space:
                push    hl
                call    curs2hl
                ld      a,' '
                call    kt_poke
                ld      a,(CSRX)
                ld      b,1
                call    kt_erase
                pop     hl
                ret

; From the cursor to the end of its row: spaces.
kt_blank:
                call    curs2hl
                call    kt_setwrt
                ld      a,(LINLEN)
                ld      hl,CSRX
                sub     (hl)
                jr      nc,kt_blank_count
                xor     a
kt_blank_count:
                inc     a
                ld      b,a
                ld      c,a
                ld      a,' '
kt_blank_lp:
                out     ($98),a
                djnz    kt_blank_lp
                ld      b,c
                ld      a,(hl)

; B cells of the cursor's row from cell A on: the background.
kt_erase:
                call    kt_rect
                call    kt_back
                ld      a,VDP_FILL
                jp      kt_run

;--------------------------------
; The cursor: foreground and background change places in its cell, or in both cells of a kanji; the low lines for insert mode.
kt_draw_cursor:
                push    hl
                push    de
                push    bc
                ld      a,(ix + KB_SHOWN)
                or      a
                jr      nz,kt_cursor_done
                call    kt_kind
                ld      b,1
                ld      hl,CSRX
                or      a
                jr      z,kt_cursor_cell
                inc     b
                dec     a
kt_cursor_cell:
                ld      c,a
                ld      a,(hl)
                sub     c
                call    kt_rect
                ld      a,(CSTYLE)
                or      a
                jr      z,kt_cursor_colour
                ld      a,(ix + KB_NY)
                rrca
                rrca
                ld      (ix + KB_NY),a  ; a quarter
                ld      c,a
                add     a,a
                add     a,c
                add     a,(ix + KB_DY)
                ld      (ix + KB_DY),a
kt_cursor_colour:
                ld      a,(FORCLR)
                ld      hl,BAKCLR
                xor     (hl)
                call    kt_colour
                ld      de,KB_DX
                call    kt_place
                push    hl
                ld      de,KB_CUR
                call    kt_place
                ex      de,hl
                pop     hl
                ld      bc,9
                ldir
                ld      (ix + KB_SHOWN),1
                jr      kt_cursor_xor
kt_undraw_cursor:
                push    hl
                push    de
                push    bc
                ld      a,(ix + KB_SHOWN)
                or      a
                jr      z,kt_cursor_done
                ld      (ix + KB_SHOWN),0
                ld      de,KB_CUR
                call    kt_place
                push    hl
                ld      de,KB_DX
                call    kt_place
                ex      de,hl
                pop     hl
                ld      bc,9
                ldir
kt_cursor_xor:
                ld      a,VDP_XOR
                call    kt_run
kt_cursor_done:
                pop     bc
                pop     de
                pop     hl
                ret

;--------------------------------
; Scrolling

; A line feed on the bottom row: the text scrolls up one row. The cursor stays.
kt_scroll:
                call    kt_flush
                ld      hl,FSTPOS
                dec     (hl)            ; INLIN's start row moves up too
                call    text_bottom
                push    af
                ld      de,LINTTB
                sub     2
                jr      c,kt_scroll_one ; one row or none: no row below it
                ld      c,a
                ld      b,0
                inc     c
                ld      hl,LINTTB + 1
                ldir
kt_scroll_one:
                ld      a,$AF
                ld      (de),a
                ; below the picture, what comes into sight
                call    kt_whole
                call    kt_back
                ld      e,(ix + KB_ROW)
                ld      a,(CRTCNT)
                call    kt_times        ; A = the lines of all rows
                ld      d,a
                ld      b,e
                ld      a,(CNSDFG)
                or      a
                ld      a,d
                jr      z,kt_scroll_new
                push    de              ; the key line goes along
                call    kt_whole
                ld      a,d
                call    kt_line
                ld      (ix + KB_DY),a
                ld      a,d
                sub     e
                call    kt_line
                ld      (ix + KB_SY),a
                ld      (ix + KB_SY + 1),0
                xor     a
                ld      (ix + KB_SX),a
                ld      (ix + KB_SX + 1),a
                ld      (ix + KB_NY),e
                ld      a,VDP_COPY
                call    kt_run
                pop     de
                jr      kt_scroll_strip
kt_scroll_new:
                call    kt_lines
kt_scroll_strip:                        ; and below the rows
                ld      a,224
                ld      b,4
                bit     3,e
                jr      z,kt_scroll_below
                ld      a,212
                ld      b,e
kt_scroll_below:
                call    kt_lines
                ; the picture
                ld      hl,RG8SAV + 23 - 8
                ld      a,(hl)
                add     a,e
                ld      d,a
                ld      c,23
                call    kt_reg
                pop     bc              ; B = the text rows
                push    bc
                ld      a,(CNSDFG)
                or      a
                jr      z,kt_scroll_text
                ld      a,b             ; where the key line was
                dec     a
                push    bc
                push    de
                call    kt_times
                ld      b,e
                call    kt_lines
                pop     de
                pop     bc
kt_scroll_text:
                ; the text, from the last row up
                call    kt_text_line
                ld      a,b
                dec     a
                ld      b,a
                push    af
                jr      z,kt_scroll_last
kt_scroll_row:                          ; row B + 1 to row B
                ld      a,KT_BAND - 1
                add     a,b
                call    kt_line
                ld      (ix + KB_DY),a
                inc     a
                sub     e
                ld      (ix + KB_SY),a
                ld      a,VDP_COPY
                call    kt_op
                djnz    kt_scroll_row
kt_scroll_last:
                pop     af
                add     a,KT_BAND
                call    kt_line
                ld      (ix + KB_DY),a
                ld      (ix + KB_CLR),' '
                ld      a,VDP_FILL
                call    kt_op
                pop     bc
                jp      kt_op_wait      ; the next letter goes into this line; openMSX can put a blank over it otherwise

; Command: one line of page 0, as wide as the text's bytes.
kt_text_line:
                xor     a
                ld      (ix + KB_SX),a
                ld      (ix + KB_SX + 1),a
                ld      (ix + KB_SY + 1),a
                ld      (ix + KB_DX),a
                ld      (ix + KB_DX + 1),a
                ld      (ix + KB_DY + 1),a
                ld      (ix + KB_NX + 1),a
                ld      (ix + KB_NY + 1),a
                ld      (ix + KB_NY),1
                ld      a,(LINLEN)
                add     a,a
                ld      (ix + KB_NX),a
                ret

; A = A * E, for E = 8 or 16.
kt_times:
                add     a,a
                add     a,a
                add     a,a
                bit     4,e
                ret     z
                add     a,a
                ret

; A = the line in the page of line A of the picture.
kt_line:
                push    hl
                ld      hl,RG8SAV + 23 - 8
                add     a,(hl)
                pop     hl
                ret

; B lines from line A of the picture on: the background, in both pages. They can go on at the page's top.
kt_lines:
                push    de
                push    bc
                call    kt_line
                ld      d,a
                push    de
                call    kt_whole
                pop     de
                call    kt_back
                pop     bc
                push    bc
                ld      a,d
                neg                     ; up to the page's end
                jr      z,kt_lines_all
                cp      b
                jr      nc,kt_lines_all
                ld      e,a
                ld      (ix + KB_DY),d
                ld      (ix + KB_NY),e
                ld      a,b
                sub     e
                ld      b,a
                ld      d,0
                ld      a,VDP_FILL
                call    kt_run
kt_lines_all:
                ld      (ix + KB_DY),d
                ld      (ix + KB_NY),b
                ld      a,VDP_FILL
                call    kt_run
                pop     bc
                pop     de
                ret

; One row from the text address HL to DE, for ESC L and ESC M: the text and its picture.
kt_copy_line:
                push    af
                push    hl
                push    de
                push    bc
                call    kt_flush
                call    kt_text_line
                call    kt_row_of
                ld      b,a             ; B = from
                ex      de,hl
                call    kt_row_of
                ld      c,a             ; C = to
                push    bc
                add     a,KT_BAND
                call    kt_line
                ld      (ix + KB_DY),a
                ld      a,b
                add     a,KT_BAND
                call    kt_line
                ld      (ix + KB_SY),a
                ld      a,VDP_COPY
                call    kt_op
                call    kt_whole
                pop     bc
                ld      e,(ix + KB_ROW)
                ld      a,c
                call    kt_times
                call    kt_line
                ld      (ix + KB_DY),a
                ld      a,b
                call    kt_times
                call    kt_line
                ld      (ix + KB_SY),a
                ld      (ix + KB_NY),e
                ld      a,VDP_COPY
                call    kt_run
                pop     bc
                pop     de
                pop     hl
                pop     af
                ret

; A = the row, from 0, of the text address HL.
kt_row_of:
                push    hl
                call    kt_seven
                jr      nz,kt_row_of_line
                add     hl,hl
kt_row_of_line:
                ld      a,h
                ld      hl,RG8SAV + 23 - 8
                sub     (hl)
                sub     KT_BAND
                pop     hl
                ret

;--------------------------------
; The dots

; The character E at cell A of the cursor's row.
kt_narrow:
                ld      d,a
                ld      a,e
                or      a
                jr      z,kt_narrow_blank
                cp      ' '
                jr      z,kt_narrow_blank
                call    kt_letter
                jr      c,kt_narrow_blank
                push    de
                push    hl
                ld      de,KB_DOTS
                call    kt_place
                ex      de,hl
                pop     hl
                ld      bc,16
                ldir
                pop     de
                ld      a,d
                ld      b,1
                jp      kt_put
kt_narrow_blank:
                ld      a,d
                ld      b,1
                jp      kt_erase

; HL = the 16 bytes of the character A; carry: there is none.
kt_letter:
                sub     $20
                ret     c
                cp      $61             ; $20-$80
                jr      c,kt_letter_there
                sub     $81
                ret     c
                add     a,$61
                cp      $A0             ; $A1-$DF
                jr      c,kt_letter_there
                sub     $BD             ; $FD, $FE
                ret     c
                cp      2
                ccf
                ret     c
                add     a,$A0
kt_letter_there:
                ld      l,a
                ld      h,0
                add     hl,hl
                add     hl,hl
                add     hl,hl
                add     hl,hl
                push    de
                ld      de,kt_letters
                add     hl,de
                pop     de
                or      a
                ret

; The kanji DE (Shift-JIS) at cell A and the next one.
kt_wide:
                push    af
                ld      a,e
                cp      $FD
                ccf
                jr      c,kt_wide_none
                cp      $40
                jr      c,kt_wide_none
                ld      b,d
                ld      c,e
                call    kj_to_jis
                call    kt_font
kt_wide_none:
                pop     de
                ld      a,d             ; the carry stays
                jr      c,kt_wide_blank
                ld      b,2
                jp      kt_put
kt_wide_blank:
                ld      b,2
                jp      kt_erase

; The 16 lines of the JIS character BC from the font ROM to KB_DOTS; carry: it has none.
kt_font:
                ld      a,b
                cp      $21
                ret     c
                cp      $75
                ccf
                ret     c
                cp      $28
                jr      c,kt_font_row
                cp      $30             ; $28-$2F are not in the font
                ret     c
kt_font_row:
                sub     $20
                ld      l,a
                add     a,a
                add     a,l
                ld      l,a
                ld      h,0
                add     hl,hl
                add     hl,hl
                add     hl,hl
                add     hl,hl
                add     hl,hl           ; 96 to a row
                ld      a,c
                sub     $20
                ld      e,a
                ld      d,0
                ld      a,b
                cp      $30
                jr      c,kt_font_number
                ld      d,-512 / 256    ; 512 fewer from row $30 on
kt_font_number:
                add     hl,de
                ld      c,$D8           ; level 1
                bit     4,h
                jr      z,kt_font_port
                ld      c,$DA
kt_font_port:
                out     (c),l
                add     hl,hl
                add     hl,hl
                inc     c
                out     (c),h
                ld      de,KB_DOTS
                call    kt_place
                call    kt_font_half
kt_font_half:                           ; eight lines: the left bytes, then the right ones
                push    hl
                call    kt_font_side
                pop     hl
                inc     hl
                call    kt_font_side
                dec     hl
                ret
kt_font_side:
                ld      b,8
kt_font_byte:
                in      a,(c)
                ld      (hl),a
                inc     hl
                inc     hl
                djnz    kt_font_byte
                or      a
                ret

;--------------------------------
; A command for one or more cells: DX, DY, NX, NY. A = the cell, B = how many.
kt_rect:
                push    de
                push    hl
                dec     a
                add     a,(ix + KB_MARGIN)
                call    kt_width_of
                ld      (ix + KB_DX),l
                ld      (ix + KB_DX + 1),h
                ld      a,b
                call    kt_width_of
                ld      (ix + KB_NX),l
                ld      (ix + KB_NX + 1),h
                ld      e,(ix + KB_ROW)
                ld      (ix + KB_NY),e
                ld      (ix + KB_NY + 1),0
                ld      a,(CSRY)
                dec     a
                call    kt_times
                call    kt_line
                ld      (ix + KB_DY),a
                ld      (ix + KB_DY + 1),0
                pop     hl
                pop     de
                ret

; HL = the dots of A cells. Changes DE.
kt_width_of:
                ld      l,a
                ld      h,0
                add     hl,hl
                ld      d,h
                ld      e,l
                add     hl,hl
                bit     3,(ix + KB_CW)
                jr      z,kt_width_six
                ld      d,h
                ld      e,l
kt_width_six:
                add     hl,de
                ret

; The command A as it stands, and again in page 1 for the odd lines of an interlaced picture.
kt_run:
                call    kt_op
                bit     3,(ix + KB_ROW)
                ret     z
                inc     (ix + KB_SY + 1)
                inc     (ix + KB_DY + 1)
                ld      a,(ix + KB_OP)
                call    kt_op
                dec     (ix + KB_SY + 1)
                dec     (ix + KB_DY + 1)
                ret
kt_op:
                ld      (ix + KB_OP),a
                ld      (ix + KB_ARG),0
                push    hl
                push    de
                push    bc
                call    kt_op_wait
                ld      de,KB_CMD
                call    kt_place
                di
                ld      a,32
                out     ($99),a
                ld      a,$80 + 17
                out     ($99),a
                ei
                ld      bc,15 * 256 + $9B
                otir
                pop     bc
                pop     de
                pop     hl
                ret

; Waits until the VDP has done its command. Changes AF.
kt_op_wait:
                di
                ld      a,2
                out     ($99),a
                ld      a,$80 + 15
                out     ($99),a
                push    hl
                pop     hl
                in      a,($99)
                rrca
                ld      a,0
                out     ($99),a
                ld      a,$80 + 15
                out     ($99),a
                ei
                jr      c,kt_op_wait
                ret

;--------------------------------
; Draws KB_DOTS, 16 lines of B bytes, from cell A of the cursor's row on, in FORCLR on BAKCLR.
kt_put:
                call    kt_rect
                ld      (ix + KB_BYTES),b
                call    kt_colours
                ld      e,(ix + KB_BYTES)
                ld      d,0
                push    de
                ld      de,KB_DOTS
                call    kt_place
                pop     de
                bit     3,(ix + KB_ROW)
                jr      nz,kt_put_twice
                ld      e,d             ; no lines to skip
                jr      kt_put_page
kt_put_twice:                           ; the even lines, then the odd ones in page 1
                push    hl
                push    de
                call    kt_put_page
                pop     de
                pop     hl
                add     hl,de
                inc     (ix + KB_DY + 1)
; KB_ROW lines from HL on, and DE bytes further after each. The VDP gets two bytes for four dots, from KB_TABLE.
kt_put_page:
                push    hl
                push    de
                exx
                pop     de
                pop     hl
                exx                     ; HL' = the dots, DE' = to skip
                call    kt_op_wait
                ld      de,KB_DX
                call    kt_place
                di
                ld      a,36
                out     ($99),a
                ld      a,$80 + 17
                out     ($99),a
                ei
                ld      bc,8 * 256 + $9B
                otir                    ; DX to NY: next is R#44, for the first byte
                ld      de,KB_TABLE
                call    kt_place
                ld      d,l             ; H, D = the table
                ld      a,(ix + KB_ROW)
                ld      iyl,a
                ld      a,(ix + KB_BYTES)
                ld      iyh,a
                exx
                ld      a,(hl)
                inc     hl
                exx
                bit     3,(ix + KB_CW)
                jr      z,kt_put_six
                ld      e,a
                call    kt_put_start
                jr      kt_put_low
kt_put_line:
                exx
                add     hl,de
                exx
                ld      a,(ix + KB_BYTES)
                ld      iyh,a
kt_put_byte:
                exx
                ld      a,(hl)
                inc     hl
                exx
                ld      e,a
                and     $F0
                rrca
                rrca
                rrca
                or      d
                ld      l,a
                outi
                outi
kt_put_low:
                ld      a,e
                and     $0F
                add     a,a
                or      d
                ld      l,a
                outi
                outi
                dec     iyh
                jr      nz,kt_put_byte
                dec     iyl
                jr      nz,kt_put_line
                ret

kt_put_six:                             ; the same with six dots of the eight
                call    kt_squeeze
                call    kt_put_start
                jr      kt_put_six_low
kt_put_six_line:
                exx
                add     hl,de
                exx
                ld      a,(ix + KB_BYTES)
                ld      iyh,a
kt_put_six_byte:
                exx
                ld      a,(hl)
                inc     hl
                exx
                call    kt_squeeze
                ld      a,e
                and     $F0
                rrca
                rrca
                rrca
                or      d
                ld      l,a
                outi
                outi
kt_put_six_low:
                ld      a,e
                and     $0C
                add     a,a
                or      d
                ld      l,a
                outi
                dec     iyh
                jr      nz,kt_put_six_byte
                dec     iyl
                jr      nz,kt_put_six_line
                ret

; The first four dots, of E. The first two are the command's colour, and the command starts with them.
kt_put_start:
                ld      a,e
                and     $F0
                rrca
                rrca
                rrca
                or      d
                ld      l,a
                outi
                xor     a
                out     ($9B),a
                ld      a,VDP_SEND
                out     ($9B),a
                di
                ld      a,$80 + 44
                out     ($99),a
                ld      a,$80 + 17
                out     ($99),a
                ei
                outi
                ret

; KB_TABLE for the colours of now: for each four dots two bytes. HL is lost.
kt_colours:
                ld      a,(FORCLR)
                call    kt_colour
                ld      d,a
                call    kt_back
                ld      e,a             ; the background, two dots
                xor     d
                ld      d,a             ; what changes for a dot that is set
                ld      l,(ix + KB_COLOURS)
                ld      h,(ix + KB_COLOURS + 1)
                or      a
                sbc     hl,de
                ret     z               ; it is there
                ld      (ix + KB_COLOURS),e
                ld      (ix + KB_COLOURS + 1),d
                ld      b,d
                ld      c,e
                ld      de,KB_TABLE
                call    kt_place
                ex      de,hl
                xor     a
kt_colours_lp:
                push    af
                ld      h,a
                call    kt_colours_two
                call    kt_colours_two
                pop     af
                add     a,$10
                jr      nz,kt_colours_lp
                ret
kt_colours_two:                         ; H's high two bits: a byte to DE
                rlc     h
                sbc     a,a
                ld      l,a
                rlc     h
                sbc     a,a
                xor     l
                and     $0F
                xor     l
                and     b
                xor     c
                ld      (de),a
                inc     de
                ret

; E = A's eight dots as six, in the high bits: the first two and the last two before the free column become one. Changes L.
kt_squeeze:
                ld      e,a
                add     a,a
                or      e
                and     $80
                ld      l,a
                ld      a,e
                add     a,a
                and     $70
                or      l
                ld      l,a
                ld      a,e
                add     a,a
                or      e
                and     $04
                add     a,a
                or      l
                ld      l,a
                ld      a,e
                add     a,a
                add     a,a
                and     $04
                or      l
                ld      e,a
                ret

kt_letters:
                incbin  "kanji8.bin"

KANJI_SCREEN:   equ     1
                include "chput.asm"
                include "inlin.asm"
