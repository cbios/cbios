; C-BIOS line editor: a character of the screen on its way into BUF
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

; Part of inlin.asm's Enter; with BASIC in the ROM it stands among BASIC's code, where there is room.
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
