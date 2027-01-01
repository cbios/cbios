; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; errtext.asm -- the texts of the errors, one list, and the walk that finds one.
; The list, its order and the hook are as on the reference machines: a code past the list, 26 to 49 and 60 up, has
; the text of 23. The disk ROM's codes, 60 to 71, print through H.ERRP. Without a disk ROM the MSX2 has texts for six of them.
; CLEAN-ROOM: our own code. The texts were read off the reference's screen (`ERROR n`), the hook's registers
; measured at the hook. Evidence: evidence/errtext_probe.py, docs/msgexact-msx1-characterization.md.

; The words that come back in the texts, by their place in et_words.
EW_ERROR        equ     1
EW_OUTOF        equ     2
EW_WITHOUT      equ     3
EW_VERFLOW      equ     4
EW_ILE          equ     5
EW_TRING        equ     6
EW_UNDEFINED    equ     7
EW_FUNCTION     equ     8
EW_BADFILE      equ     9
EW_FILENOT      equ     10
EW_IRECT        equ     11
EW_UMBER        equ     12
EW_ER           equ     13
EW_T            equ     14
EW_IN           equ     15
EW_AL           equ     16
EW_LE           equ     17
EW_ILLEGAL      equ     18

; NLONLY is a published cell: bit 7 leaves all files open (LOAD and RUN with ,R), bit 0 file 0 (a load is going on).
; Evidence: evidence/nlonly_probe.out.
; fch_close_all -- close every open channel (flushing OUTPUT ones), unless NLONLY says not to; bare CLOSE enters at fch_close_any. Used by bare
; CLOSE and by MAXFILES (which reinitialises the channel table). Guard HL caller-
; side (CALSLT). Clobbers everything.
fch_close_all:
                ld      a,(NLONLY)
                rla
                ret     c
fch_close_any:
                ld      a,(MAXF)            ; from the last down to 1, as on the references: that is the order in which their last sectors
fcla_lp:                                    ; get a place on the disk. Evidence: evidence/closeorder_probe.out.
                or      a
                jr      nz,fcla_one
                ld      a,(NLONLY)
                rra
                ret     c                   ; file 0 is being loaded, and PTRFIL stays: a LOAD in ASCII stores a line and reads on
                xor     a
                jp      fch_do_close_ch
fcla_one:
                push    af
                call    fch_do_close_ch
                pop     af
                dec     a
                jp      p,fcla_lp
                ret

; --- KILL "name" -- delete a file -------------------------------------------
; The body is `hk_kill` in disk.rom, reached through H_KILL. The hook is called the
; way MS-BASIC does: HL = the text past the token, A = its first byte (CHRGTR's).
; The disk ROM does the rest: the names (FRMEVL / FRESTR), the errors (ERROR), the
; exit (NEWSTT). A claimed cell never returns here; an unclaimed one is a bare `ret`,
; so with no disk ROM the verb answers ERR 5 before any filename is evaluated.
; See basic/PROVENANCE.md §KILL.
; --- NAME "old" AS "new" -- rename a file -----------------------------------
; The body is `hk_name` in disk/kernel.asm, reached through H_NAME, with the same
; hook protocol as KILL. The disk ROM looks the OLD file up first, then evaluates
; the NEW name (`NAME"X.DAT"AS 5` is ERR 53 with the old file absent, ERR 13 with it
; present; docs/spec-basic-dkname.md). See basic/PROVENANCE.md §NAME.
; Evidence: evidence/nameexist_probe.py@75c35e018, evidence/sweep_tranche65.py@75c35e018.

; et_find: HL = text number A, from 1, of the list whose first 0 HL is at. Clobbers A, B.
et_find:
                ld      b,a
et_skip:
                ld      a,(hl)
                inc     hl
                or      a
                jr      nz,et_skip
                djnz    et_skip
                ret

ex_print_using:
                inc     hl                      ; past USING
                call    req_operand
                call    str_eval
                rst     $08
                db      ';'
                push    hl
                ld      hl,(STRPTR)
                ex      (sp),hl                 ; [the format]
                xor     a
                push    af                      ; [the format][state]
pu_again:
                push    hl                      ; [the format][state][cursor]
                ld      b,0
pu_resume:                                      ; B = what is left of the format, 0 for all of it
                ld      hl,4
                add     hl,sp
                ld      a,(hl)
                inc     hl
                ld      h,(hl)
                ld      l,a
                ld      a,b
                or      a
                ld      a,(hl)                  ; its length
                jr      nz,pu_from
                ld      b,a
pu_from:
                sub     b
                call    pu_deref_body
                add     a,l
                ld      l,a
                jr      nc,pu_scan
                inc     h
pu_scan:
                ld      a,b
                or      a
                jp      z,pu_end
                push    hl
                push    bc
; A number's field? D = num_fmt's format, E and C = its columns and places, B = what is left.
                ld      de,$8000
                ld      c,e
                ld      a,(hl)
                cp      '+'
                jr      nz,pu_first
                ld      de,$8801
                call    pu_next
pu_first:
                cp      '#'
                jr      z,pu_digits
                cp      '.'
                jr      nz,pu_twice
                call    pu_next                 ; .#
                cp      '#'
                jr      nz,pu_nonumber
                inc     c
                jr      pu_places
pu_twice:                                       ; ** $$ **$
                cp      '*'
                jr      z,pu_star
                cp      PU_CURRENCY
                jr      nz,pu_nonumber
                call    pu_next
                cp      PU_CURRENCY
                jr      nz,pu_nonumber
                inc     e
                jr      pu_dollar
pu_star:
                call    pu_next
                cp      '*'
                jr      nz,pu_nonumber
                set     5,d
                inc     e
                inc     e
                call    pu_next
                cp      PU_CURRENCY
                jr      nz,pu_columns
pu_dollar:
                set     4,d
                jr      pu_digits
pu_comma:
                set     6,d
pu_digits:
                inc     e
                call    pu_next
pu_columns:
                cp      '#'
                jr      z,pu_digits
                cp      ','
                jr      z,pu_comma
                cp      '.'
                jr      nz,pu_carets
pu_places:
                inc     c
                call    pu_next
                cp      '#'
                jr      z,pu_places
pu_carets:                                      ; ^^^^
                push    hl
                push    bc
                ld      c,4
pu_caretlp:
                cp      '^'
                jr      nz,pu_nocarets
                call    pu_next
                dec     c
                jr      nz,pu_caretlp
                ex      (sp),hl
                ld      c,l                     ; the places again
                pop     hl
                pop     af
                inc     d
                jr      pu_sign
pu_nocarets:
                pop     bc
                pop     hl
pu_sign:                                        ; a sign behind, if there is none in front
                bit     3,d
                jr      nz,pu_width
                call    pu_char
                cp      '-'
                jr      z,pu_behind
                cp      '+'
                jr      nz,pu_width
                set     3,d
pu_behind:
                set     2,d
                dec     b
                jr      pu_width
pu_nonumber:
                pop     bc
                pop     hl
                push    hl
                push    bc
                ld      a,(hl)
                ld      de,1                    ; D = 0: a string, E = its columns
                cp      '!'
                jr      z,pu_string
                dec     e                       ; 0: as long as it is
                cp      PU_WHOLE
                jr      z,pu_string
                cp      PU_FIELD
                jr      nz,pu_literal
pu_blanks:
                inc     e
                call    pu_next
                cp      ' '
                jr      z,pu_blanks
                inc     e
                cp      PU_FIELD
                jr      z,pu_string
pu_literal:
                pop     bc
                pop     hl
                ld      a,(hl)
                rst     $18
                inc     hl
                dec     b
    IF MODEL_MSX = MODEL_MSXTR
                jp      pu_half                 ; in the kanji mode with its second half
    ELSE
                jp      pu_scan
    ENDIF
pu_string:
                dec     b
pu_width:
                jp      pu_field

; DRAW and PLAY's parts here
    IF NOT DEFINED MSX2_BASIC
MCL_PART        defl    1
                include "basic/mcl.asm"
    ELSE
MCL_PART        defl    29
                include "basic/mcl.asm"
    ENDIF
