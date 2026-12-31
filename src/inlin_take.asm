; C-BIOS line editor: what a character of the screen is, and its way into BUF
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

; Parts of inlin.asm; with BASIC in the ROM it stands among BASIC's code, where there is room.

; C if the character at the cursor is not one of a word: a digit, a letter, 134 to 159 or 166 to 255. In the kanji screen
; both cells of every kanji are, whatever kanji it is, and the free cell at a row's end where a kanji did not fit.
; Changes: AF, HL
; Evidence: probes/basic/answers/wordchars.out, probes/programs/random_basic/typed/kanji.json
inlin_wordc:
        IF DEFINED KANJI_SCREEN
                call    kt_kind
                or      a
                ret     nz
                call    rd_curs
                or      a
                ret     z               ; the free cell
        ELSE
                call    rd_curs
        ENDIF
                cp      '0'
                ret     c
                cp      '9'+1
                ccf
                ret     nc              ; a digit
                and     $DF             ; lower case to upper case; 160 and up to 128 and up
                cp      'A'
                ret     c
                cp      'Z'+1
                ccf
                ret     nc
                cp      134
                ret

; Enter's part: the character goes into BUF.
; A graphic character, 1 to 31, takes two places: 1 and its code + 64. Character 0 takes none; in the kanji screen it is the
; cell where a kanji did not fit.
; Input    : A - the character; BC - where it goes; D - how many places are left
; Output   : BC, D - for the next one; Z when BUF is full
; Registers: AF, H
; Evidence : evidence/graphline_probe.out
inlin_take:
                or      a
                jr      nz,inlin_take_char
                or      d               ; NZ
                ret
inlin_take_char:
                cp      ' '
                jr      nc,inlin_take_put
                add     a,64
                ld      h,a
                dec     d
                ret     z               ; no room for the two
                ld      a,1
                ld      (bc),a
                inc     bc
                ld      a,h
inlin_take_put:
                ld      (bc),a
                inc     bc
                dec     d
                ret
