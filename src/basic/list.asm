; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; list.asm -- LIST and LLIST, and the text of a stored line, which SAVE ,A writes too.
;
; LIST walks the stored lines and prints each one: its number, a blank, its text, CR LF. list_body makes the text in BUF, from
; the tokens tokenise.asm writes, and it goes out through pchar like any other text.
;
; Clean-room: original code. What LIST shows is the public MSX-BASIC language reference's; how a number is written and where a
; long line is cut was measured on the VG-8020 and the NMS 8250 (evidence/listlong_probe.out). No disassembly.
;
; Line-range arguments (docs/spec-basic-listrange.md, measured in
; docs/listrange-msx1-characterization.md):
;
;   LIST          the whole program        LIST n-m      lines n..m
;   LIST n        line n only              LIST n-       line n to the end
;   LIST -m       the start up to line m
;
; These are not DELETE's range rules, though the two verbs share an argument
; grammar. LIST has no high-end existence check, no reversal check and no range
; error: `LIST 20-35`, `LIST 30-20` and `LIST 10-65529` list what is in range (or
; nothing) with ERR 0, where DELETE raises ERR 5. An absent high end is 65535, so
; `LIST 20-` lists to the end of the program (`DELETE 20-` means 20-0 and raises).
;
; ex_list, ex_llist: HL on the token. The range is prg_range's (basic/linerange.asm). A Syntax error there comes before the printer is
; chosen, or the message of an `LLIST 10,20` in a program would go to it. LIST ends the line and the program, but CONT still goes on.
ex_llist:
                ld      a,1
                jr      exl_entry
ex_list:
                xor     a
exl_entry:
                push    af                  ; [0 = the screen, 1 = the printer]
                call    H_LIST
                call    prg_range           ; HL = the first line, BC = the last number
                pop     af
                ld      (PRTFLG),a          ; (the prompt puts the screen back)
                call    list_walk
                jp      repl

; list_all: the whole program, for SAVE ,A.
list_all:
                ld      hl,(TXTTAB)         ; the program's start (a cartridge's is TEXT+1)
                ld      bc,$FFFF
; --- list_walk: the lines from HL on up to number BC, each as its number, a blank, its text and CR LF, through pchar: on the screen for
; LIST, on the printer for LLIST (PRTFLG), into file 0 for SAVE ,A (PTRFIL).
list_walk:
                ld      e,(hl)
                inc     hl
                ld      d,(hl)
                inc     hl
                ld      a,d
                or      e
                ret     z                   ; the program's end
                push    de                  ; [the next line]
                push    bc                  ; [the last number]
                ld      e,(hl)
                inc     hl
                ld      d,(hl)
                inc     hl
                ld      a,c
                sub     e
                ld      a,b
                sbc     a,d
                jr      c,lst_stop          ; the lines stand in order
                push    hl                  ; [its text]
                ; `.` is the last line listed, by LIST and by SAVE ,A (docs/spec-basic-dotline.md, 2; measured on the CF-3300).
                ld      (DOT),de
                call    list_num
                ld      a,' '
                rst     $18
                pop     hl
                call    list_body
                call    print_msg
                pop     bc
                pop     hl
                jr      list_walk
lst_stop:
                pop     bc
                pop     de
                ret

; --- list_num: DE as a line number, without blanks. ln_div_entry: the same for HL.
ln_div_entry:
                ex      de,hl
list_num:
                call    line_text
                jp      print_string

; --- list_body: the stored text at HL as it is listed, in BUF; out: HL = BUF, 0 at its end. No line lists longer than 255
; characters: the rest is left out, as on the references. Clobbers all.
; Evidence: evidence/listlong_probe.out.
list_body:
                ld      de,LINEBUF
                ld      c,0                 ; bit 0: in quotes; bit 1: in DATA; bit 2: behind REM. All three are listed as they are
lb_loop:
                ld      a,(hl)
                inc     hl
                or      a
                jr      z,lb_end
                cp      '"'
                jr      nz,lb_noquote
                ld      a,c
                xor     1
                ld      c,a
                ld      a,'"'
                jr      lb_put
lb_noquote:
                cp      COLON
                jr      nz,lb_nocolon
                bit     0,c
                jr      nz,lb_put
                res     1,c
lb_nocolon:
                inc     c
                dec     c
                jr      nz,lb_put
                or      a
                jp      m,lb_token
                cp      COLON
                jr      z,lb_colon
                cp      ' '
                jr      nc,lb_put
                cp      OCT_TOKEN
                jr      nc,lb_number
lb_put:
                call    lb_char
                jr      lb_loop
lb_end:
                ld      (de),a
                ld      hl,LINEBUF
                ret
lb_colon:                                   ; the `:` in front of ELSE is not listed, nor `:` and REM where `'` was typed
                ld      a,(hl)
                cp      ELSE_TOKEN
                jr      z,lb_loop
                cp      REM_TOKEN
                jr      nz,lb_iscolon
                inc     hl
                ld      a,(hl)
                dec     hl
                cp      APOS_MARK
                jr      nz,lb_iscolon
                inc     hl
                inc     hl
                ld      c,4
                ld      a,QUOTE_REM
                jr      lb_put
lb_iscolon:
                ld      a,COLON
                jr      lb_put
lb_token:
                cp      PEEK_PREFIX
                jr      nz,lb_hook
                ld      a,(hl)              ; a function
                inc     hl
                and     $7F
lb_hook:
                push    bc
                ld      b,d
                ld      c,e
                call    H_BUFL              ; A = the token, HL behind it, BC = the place in BUF, as on the references
                pop     bc
                or      a
                jp      m,lb_word
lb_text:
                call    kw_text
                jr      lb_loop
lb_word:
                cp      DATA_TOKEN
                jr      nz,lb_nodata
                set     1,c
lb_nodata:
                cp      REM_TOKEN
                jr      nz,lb_norem
                set     2,c
lb_norem:
                cp      GT_TOKEN
                jr      c,lb_text
                cp      IDIV_TOKEN
                ld      b,'\'
                jr      z,lb_operator
                cp      AND_TOKEN
                jr      nc,lb_text          ; AND to MOD are words
                push    hl
                add     a,low (op_chars-GT_TOKEN)
                ld      l,a
                adc     a,high (op_chars-GT_TOKEN)
                sub     l
                ld      h,a
                ld      b,(hl)
                pop     hl
lb_operator:
                ld      a,b
                jr      lb_put
; A number: its value is read as an expression reads it, and its text made as PRINT makes it.
lb_number:
                push    de
                push    bc
                dec     hl
                push    af
                call    set_factyp2
                pop     af
                push    af
                call    ev_const            ; DE, or DAC and FACTYP; HL behind it
                pop     af
                push    hl                  ; [the text]
                cp      LINENO_TOKEN
                jr      z,lb_line
                jr      nc,lb_value
                cp      LINEADDR_TOKEN
                jr      z,lb_address
                ld      bc,'H'*256+$0F
                cp      HEX_TOKEN
                jr      z,lb_radix
                ld      bc,'O'*256+$07
lb_radix:
                ex      de,hl
                push    bc
                call    radix_text
                pop     bc
                ex      de,hl
                dec     hl
                ld      (hl),b
                dec     hl
                ld      (hl),'&'
                jr      lb_numtext
lb_address:                                 ; a line that ran: the address of the line before it stands here
                inc     de
                inc     de
                inc     de
                ex      de,hl
                ld      e,(hl)
                inc     hl
                ld      d,(hl)
lb_line:
                call    line_text
                dec     hl
                jr      lb_numtext
lb_value:
                ld      a,(FACTYP)
                push    af
                call    num_text
                pop     af
                cp      2
                jr      z,lb_numtext
; A double ends in `#`, a single in `!` if it shows no point; one with an exponent in neither.
                cp      8
                ld      bc,'E'*256+'#'
                jr      z,lb_suffix
                ld      bc,'.'*256+'!'
lb_suffix:
                push    hl
lb_suffixlp:
                inc     hl
                ld      a,(hl)
                cp      b
                jr      z,lb_nosuffix
                cp      'E'
                jr      z,lb_nosuffix
                or      a
                jr      nz,lb_suffixlp
                ld      (hl),c
                inc     hl
                ld      (hl),a
lb_nosuffix:
                pop     hl
lb_numtext:
                pop     ix                  ; the text
                pop     bc
                pop     de
                ld      a,(hl)
                cp      ' '
                jr      z,lb_ntskip         ; the blank in front of a positive number
lb_ntlp:
                call    lb_char
lb_ntskip:
                inc     hl
                ld      a,(hl)
                cp      ' '+1
                jr      nc,lb_ntlp
                push    ix
                pop     hl
                jp      lb_loop

; --- lb_char: A at DE, if there is room; DE on. Every other register is kept.
lb_char:
                push    hl
                ld      hl,-(LINEBUF+255)
                add     hl,de
                pop     hl
                ret     c
                ld      (de),a
                inc     de
                ret
