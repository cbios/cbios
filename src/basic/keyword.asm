; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; keyword.asm -- the keyword table (basic/kwpack.inc, generated from basic/kwtable.inc by tools/gen_kwtable.py) read both ways:
; a word in a line to its token, and a token to its word for LIST.
;
; CLEAN-ROOM: original code and an own table format. The keywords and their tokens are the public MSX-BASIC ones.

; --- match_kw: does a keyword start at (HL)? -------------------------------
; in:  HL = source position
; out: CF set   -> A = its token as the table has it (a function: bit 7 clear), HL past it
;      CF clear -> no keyword, HL as it was; A = 0 if there is a letter
; The first keyword that fits is taken, so a longer one stands before the word it starts with (basic/kwtable.inc).
; DE is kept; A, BC change. The table's layout: tools/gen_kwtable.py.
match_kw:
                ld      a,(hl)
                and     $DF                 ; a capital, if it is a letter
                sub     'A'
                cp      26
                ret     nc                  ; every keyword starts with a letter
                add     a,'A'
                call    H_CRUS              ; a word may start here: A = its first letter
                sub     'A'
                push    de
                ex      de,hl               ; DE = the source
                ld      hl,kwpack
                ld      b,0
                or      a
                jr      z,mk_first
mk_group:
                ld      c,(hl)              ; past the group of an earlier letter
                add     hl,bc
                dec     a
                jr      nz,mk_group
mk_first:
                inc     hl
                inc     de
                ld      a,(de)
                and     $DF
                ld      c,a                 ; C = the second letter, a capital: it rules out most words at once
                dec     de
mk_word:
                ld      a,(hl)
                or      a
                jr      z,mk_none
                xor     c
                add     a,a
                jr      nz,mk_skip
                push    de                  ; [the word's first letter]
mk_letter:
                inc     de
                ld      a,(de)
                call    upcase
                or      a
                jp      m,mk_differs
                xor     (hl)
                inc     hl
                jr      z,mk_letter
                add     a,a                 ; $80: equal, and the keyword's last letter
                jr      z,mk_hit
                dec     hl
mk_differs:
                pop     de
mk_skip:
                bit     7,(hl)
                inc     hl
                jr      z,mk_skip
                inc     hl                  ; past the token
                jr      mk_word
mk_hit:
                ld      a,(hl)
                pop     hl
                inc     de
                ex      de,hl
                pop     de
                scf
                ret
mk_none:
                ex      de,hl
                pop     de
                ret                         ; CF clear

; --- kw_text: the keyword with the token A, as the table has it (a function: bit 7 clear), at DE. A byte that is no
; keyword's token gives nothing. HL and BC are kept.
kw_text:
                push    hl
                push    bc
                ld      c,a
                ld      hl,kwpack
                ld      b,'A'-1
kwt_group:
                inc     hl                  ; past the group's size
                inc     b                   ; B = its letter
kwt_word:
                ld      a,(hl)
                or      a
                jr      nz,kwt_look
                inc     hl
                ld      a,b
                cp      'Z'
                jr      nz,kwt_group
                jr      kwt_done
kwt_look:
                push    hl
kwt_last:
                bit     7,(hl)
                inc     hl
                jr      z,kwt_last
                ld      a,(hl)
                inc     hl
                cp      c
                jr      z,kwt_found
                pop     af
                jr      kwt_word
kwt_found:
                pop     hl
                ld      a,b
                call    lb_char
kwt_put:
                ld      a,(hl)
                and     $7F
                call    lb_char
                bit     7,(hl)
                inc     hl
                jr      z,kwt_put
kwt_done:
                pop     bc
                pop     hl
                ret
