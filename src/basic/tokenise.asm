; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; tokenise.asm -- a typed line, or a line of a text file, into the form a program is stored in; and the keyword table
; that LIST reads the other way.
;
; CLEAN-ROOM: original code. What a line becomes was observed from outside, in the published KBUF ($F41F) of the
; VG-8020 and other references (docs/lnref-msx1-characterization.md, docs/spec-basic-linemax.md, evidence/crunchflow_probe.out); the tokens
; are those of basic/sysvars.inc. No disassembly.

; --- tokenise: HL = the text, 0-terminated, DE = its line's number; the tokens go to KBUF (TOKBUF). A line ends with three zeros, the end byte
; and a link of 0. An error is raised at once: 25, Line buffer overflow, past TOKMAX_BODY bytes; 6 for a number that
; is too big. Clobbers all.
; DONUM says what a digit is, with the reference's own values: 0 = it starts a number, 1 = it starts a line number (behind
; GOTO and such, up to the statement's end, whatever stands between), $FF = it goes on a name. Blanks do not change it.
; DORES is 1 while DATA is copied, else 0.
tokenise:
                xor     a
                call    H_CRUN
                ld      de,TOKBUF
tk_state0:
                xor     a
                ld      (DORES),a
tk_state:
                ld      (DONUM),a
tk_loop:
                ; Between two looks a line grows by 255 bytes at most, which the room behind KBUF takes (basic/sysvars.inc, TOKBUFSZ).
                ; Evidence: evidence/tokovf_probe.out.
                ld      a,d
                cp      high (TOKBUF+TOKMAX_BODY+1)
                jr      nc,tk_far
tk_look:
                ld      a,(hl)
                cp      'A'
                jr      nc,tk_letter
                or      a
                jp      z,tk_end           ; the three zeros (basic/files.asm)
                cp      ' '+1
                jp      c,tk_control        ; a blank too; basic/field.asm
                cp      '"'
                jp      z,tk_string
                cp      QUOTE_REM
                jp      z,tk_apos
                cp      '&'
                jp      z,tk_base
                cp      '.'
                jr      z,tk_digit
                sub     '0'
                cp      10
                jr      c,tk_digit
; A mark. The operators have tokens, `?` is PRINT and `_` is CALL's short form.
tk_mark:
                ld      a,(hl)
                push    hl
                ld      hl,op_chars+8
                ld      bc,9
                cpdr                        ; C = its place
                pop     hl
                jr      nz,tk_noop
                ld      a,c
                add     a,GT_TOKEN
                cp      GT_TOKEN+8          ; `\`: AND's token stands there
                jr      nz,tk_put
                ld      a,IDIV_TOKEN
                jr      tk_put
tk_letter:
                call    match_kw            ; at every letter: `SCORE` is SC, OR and E
                jp      c,tk_keyword
                or      a
                jr      nz,tk_mark          ; no letter
                inc     hl
                call    H_NOTR              ; HL behind the letter
                dec     hl
                ld      a,(hl)
                and     $DF                 ; a capital
                ld      (de),a
                inc     de
                inc     hl
                ld      a,$FF
                jr      tk_state
tk_far:
                ld      a,e
                sub     low (TOKBUF+TOKMAX_BODY+1)
                ld      a,d
                sbc     a,high (TOKBUF+TOKMAX_BODY+1)
                jr      c,tk_look
                ld      a,25
tk_error:
                jp      raise_error
tk_noop:
                cp      '?'
                jr      nz,tk_noprint
                inc     hl
                ld      a,PRINT_TOKEN
                jp      tk_word
tk_noprint:
                cp      '_'
                jp      z,tk_callname
                cp      COLON
                jp      nz,tk_raw           ; basic/island-0b18.asm
                ldi
                jp      tk_state0
tk_plain:                                   ; the character as it is
                ld      a,(hl)
tk_put:
                ld      (de),a
                inc     de
                inc     hl
tk_past:                                    ; a name ends here, a list of line numbers does not
                ld      a,(DONUM)
                inc     a
                jp      z,tk_state
tk_again:
                jp      tk_loop
tk_digit:
                ld      a,(DONUM)
                inc     a
                jr      z,tk_copy           ; part of a name
                dec     a
                jr      z,tk_number
                ld      a,(hl)
                cp      '.'
                jr      z,tk_copy           ; `GOTO .5` is a point and line 5
                push    de
                call    lineno_read
                ld      a,LINENO_TOKEN
                jr      tk_word2
tk_blank:
                ld      (hl),' '
tk_copy:
                ldi
                jr      tk_again
tk_string:                                  ; leaves DONUM alone: in `A"x"5` the 5 still goes on the name
                ldi
                ld      a,(hl)
                or      a
                jr      z,tk_again
                cp      '"'
                jr      nz,tk_string
                jr      tk_copy
tk_base:                                    ; `&H` and `&O`; `&B` and a bare `&` stay as they are
                push    hl
                inc     hl
                call    nr_char
                pop     hl
                ld      b,HEX_TOKEN
                cp      'H'
                jr      z,tk_basenum
                ld      b,OCT_TOKEN
                cp      'O'
                ld      a,'&'
                jr      nz,tk_put
tk_basenum:
                push    de
                push    bc                  ; [the token]
                call    num_base
                jr      c,tk_error
                pop     af
tk_word2:                                   ; a token and the two bytes of DE; [where they go]
                ld      b,d
                ld      c,e
                pop     de
                ld      (de),a
                inc     de
                ld      a,c
                ld      (de),a
                inc     de
                ld      a,b
                jr      tk_last
tk_number:
                push    de
                call    num_read
                jp      c,tk_error
                rst     $28
                jp      m,tk_int
                pop     de
                push    hl
                add     a,3                 ; its type is its size
                ld      c,a
                ld      b,0
                rrca
                add     a,SNG_TOKEN-2       ; 4 and 8: SNG_TOKEN and DBL_TOKEN
                ld      (de),a
                inc     de
                ld      hl,DAC
                ldir
                pop     hl
tk_numdone:
                jr      tk_past
tk_int:
                ld      a,d
                or      a
                ld      a,INT2_TOKEN
                jr      nz,tk_word2
                ld      c,e
                pop     de
                ld      a,INT1_TOKEN
                ld      (de),a
                ld      a,c
                cp      10
                jr      nc,tk_int1
                add     a,INT_DIGIT_BASE
                dec     de
tk_int1:
                inc     de
tk_last:
                ld      (de),a
                inc     de
                jr      tk_numdone
    IF DBL_TOKEN != SNG_TOKEN+2
                db      THE_TOKEN_OF_A_REAL_NUMBER_IS_MADE_FROM_ITS_SIZE
    ENDIF

tk_keyword:
                push    af
                call    H_ISRE              ; A = the token as the table has it, HL behind the word
                pop     af
                or      a
                jp      m,tk_word
                or      $80
                ex      de,hl
                ld      (hl),PEEK_PREFIX    ; a function: $FF and its second byte
                inc     hl
                ld      (hl),a
                inc     hl
                ex      de,hl
                jr      tk_other
tk_word:
                push    af
                dec     hl
                call    H_NTFN              ; HL = the word's last letter
                inc     hl
                pop     af
                cp      ELSE_TOKEN          ; stored as a `:` and its token
                jr      nz,tk_wordput
                ld      a,COLON
                ld      (de),a
                inc     de
                ld      a,ELSE_TOKEN
tk_wordput:
                ld      (de),a
                inc     de
                cp      REM_TOKEN
                jr      z,tk_remark
                cp      DATA_TOKEN
                jr      z,tk_data
                cp      CALL_TOKEN
                jr      z,tk_name
                push    hl
                ld      hl,tk_lntab
                ld      bc,TK_LNN
                cpir
                pop     hl
                ld      a,1
                jr      z,tk_state_j
tk_other:
                xor     a
tk_state_j:
                jp      tk_state
; The words that take line numbers: all the reserved words were tried on the VG-8020 (docs/lnref-msx1-characterization.md, 1.1).
tk_lntab:       db      GOTO_TOKEN,GOSUB_TOKEN,THEN_TOKEN,RESTORE_TOKEN,RUN_TOKEN,RESUME_TOKEN,LIST_TOKEN
                db      RETURN_TOKEN,ERL_TOKEN,ELSE_TOKEN,LLIST_TOKEN,DELETE_TOKEN,AUTO_TOKEN,RENUM_TOKEN
TK_LNN          equ     $ - tk_lntab

tk_apos:                                    ; `'` is stored as `:`, REM and its own mark
                ex      de,hl
                ld      (hl),COLON
                inc     hl
                ld      (hl),REM_TOKEN
                inc     hl
                ld      (hl),APOS_MARK
                inc     hl
                ex      de,hl
                inc     hl
tk_remark:                                  ; the rest of the line as it is
                ld      a,(hl)
                or      a
                jr      z,tk_other
                ldi
                jr      tk_remark
tk_data:                                    ; as it is, up to a `:` that is not in quotes
                ld      a,1
                ld      (DORES),a
                ld      c,a                 ; bit 0 clear: in quotes
tk_datalp:
                ld      a,(hl)
                or      a
                jr      z,tk_other
                cp      '"'
                jr      nz,tk_datanq
                inc     c
tk_datanq:
                cp      COLON
                jr      nz,tk_dataput
                bit     0,c
                jr      nz,tk_other
tk_dataput:
                ld      (de),a
                inc     de
                inc     hl
                jr      tk_datalp
; CALL's name, up to a `(`, a `:` or the end: no keywords in it, capitals, and the characters $21 to $2F and from $80 on left out
; (docs/spec-basic-cname.md).
tk_callname:
                call    H_NTFN              ; HL = the word's last letter
                ldi                         ; the `_`
tk_name:
                ld      a,(hl)
                or      a
                jr      z,tk_other
                jp      m,tk_nameskip
                cp      COLON
                jr      z,tk_other
                cp      '('
                jr      z,tk_other
                cp      ' '
                jr      z,tk_nameput
                cp      '0'
                jr      c,tk_nameskip
tk_nameput:
                call    upcase
                ld      (de),a
                inc     de
tk_nameskip:
                inc     hl
                jr      tk_name

; The operators in the order of their tokens, GT_TOKEN on; the last, `\`, has IDIV_TOKEN.
op_chars:       db      '>','=','<','+','-','*','/','^','\'
    IF EQ_TOKEN != GT_TOKEN+1 || LT_TOKEN != GT_TOKEN+2 || PLUS_TOKEN != GT_TOKEN+3 || MINUS_TOKEN != GT_TOKEN+4 || STAR_TOKEN != GT_TOKEN+5 || DIV_TOKEN != GT_TOKEN+6 || POW_TOKEN != GT_TOKEN+7
                db      OP_CHARS_IS_IN_THE_ORDER_OF_THE_TOKENS
    ENDIF
