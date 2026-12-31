; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; island-font.asm -- island 1: BASIC code in C-BIOS's padding before the font (pad_font..$1BBE).
; CLEAN-ROOM: original code, placed in C-BIOS's padding (cbios/src/main.asm places it).

; --- LEFT$(a$,n), RIGHT$(a$,n), MID$(a$,p[,n]), entered with HL on the token -------------
; str_args: A = the row. `(a$,n`, and then the function: E = n, 0..255, [the word that keeps a$ (str_hold) while the numbers are evaluated].
str_args:
                push    af                  ; [the row]
                rst     $10
                rst     $08
                db      '('
                call    ev_logic
                rst     $08
                db      ','                 ; before the look at the type
                call    str_only
                push    hl
                call    str_hold
                ex      (sp),hl
                call    ev_byte
                pop     bc
                pop     af
                push    bc                  ; [a$]
                jp      ev_disp
; str_fitted: the `)`; HL = the descriptor of BC's a$, A = its length, E = n or the length if that is less.
; The text behind the `)` is on the stack, for the caller to take off.
str_fitted:
                rst     $08
                db      ')'
                ex      (sp),hl
                push    hl
                ld      h,b
                ld      l,c
                call    str_resolve
                ld      a,(hl)
                cp      e
                ret     nc
                ld      e,a
                ret
str_fn_left:
                pop     bc
                call    str_fitted
                xor     a
                jr      str_cut
str_fn_right:
                pop     bc
                call    str_fitted
                sub     e                   ; the start = the length - the count
str_cut:                                    ; A = the start, E = the count
                ld      d,a
                call    str_piece
                jp      sfi_done
; a p past the end gives ""; without n, all the rest.
str_fn_mid:                                 ; E = p, from 1; [a$]
                ld      a,e
                or      a
                jr      z,err_illegal
                push    de                  ; [a$][p]
                call    sfm_count
                rst     $08
                db      ')'
                ld      c,e                 ; C = n
                pop     de
                ex      (sp),hl             ; [the text]
                call    str_resolve
                dec     e                   ; E = the 0-based start
                ld      a,(hl)
                sub     e                   ; A = what is left from there
                jr      nc,sfm_left
                add     a,e                 ; past the end: the start is the length,
                ld      e,a
                xor     a                   ; and nothing is left
sfm_left:
                cp      c
                jr      c,sfm_all           ; less than n is left: all of it
                ld      a,c
sfm_all:
                ld      c,a
                ld      a,e
                ld      e,c
                jr      str_cut
sfm_count:                                  ; E = n behind its `,`; none: 255, never less than what is left
                ld      e,$FF
                ld      a,(hl)
                cp      ','
                ret     nz
                rst     $10
                call    ev_byte             ; a call: the stack is the references' here too
                ret

; ctl_reset -- no FOR and no GOSUB: SAVSTK is at the stack's bottom, the zero word under STKTOP that ends every search,
; as on the references. No FN call is running either. Out: HL = 0, A = 0.
ctl_reset:
                ld      hl,(STKTOP)
                xor     a
                dec     hl
                ld      (hl),a
                dec     hl
                ld      (hl),a
                ld      (SAVSTK),hl
; fn_none -- no FN call is running (the string collector walks PRMSTK's chain). Out: HL = 0. A stays.
fn_none:
                ld      hl,0
                ld      (PRMSTK),hl
                ld      (PRMLEN),hl
                ret

; list_next: behind an item of a statement's list. Z: a comma, and HL behind it. NZ: the statement ends here. Anything else
; is a Syntax error in the statement itself, so that RESUME runs it again. Evidence: probes/basic/answers/listend.bas.
list_next:
                call    skip_comma
                ret     z
                dec     hl
                rst     $10
                jr      nz,err_syntax
                inc     a                   ; 0 or `:`: NZ
                ret

; --- raise_now: A = an ERR number -> raise it. Errors are raised where they are found, so of two faults in a statement the
; first is the one reported (docs/spec-basic-penderr.md).
; VALTYP ($F663) is what machine code in H.ERRO reads at the error: the type of
; whatever the reference last evaluated (8 after `/`, SQR / LOG and (-x)^frac; 3 after
; ASC(""); 2 after `\` and 0^-1). raise_now8 sets it first, to 8.
; Evidence: evidence/herro_run2.out.
;
; The errors that many places raise, by name. Behind each number stands the first byte of an `ld hl,nn`, which takes the
; next `ld a,n` as its operand, so A keeps the number it came in with.
err_ill_0:                                  ; back when A is not 0
                or      a
                ret     nz
err_illegal:
                ld      a,5                 ; Illegal function call
                db      $21
err_syntax:
                ld      a,2                 ; Syntax error
                db      $21
err_type:
                ld      a,ERRNO_TYPEMM      ; Type mismatch
                db      $21
err_overflow:
                ld      a,6                 ; Overflow
                db      $21
err_div0:
                ld      a,11                ; Division by zero
                db      $21
err_formula:
                ld      a,16                ; String formula too complex
                db      $21
err_missop:
                ld      a,ERRNO_MISSOP      ; Missing operand
                jr      raise_now
raise_now8:
                ld      hl,FACTYP
                ld      (hl),8              ; a double, as the reference leaves it
raise_now:                                  ; MKS$ of the disk ROM has that ROM in page 1, so through CALLF: the main
                rst     $30                 ; ROM is in slot 0. raise_error does not come back
                db      0
                dw      raise_error

; --- heap_reset: the string space empty, no temporaries ----------------------
; Called by mem_boot and vars_reset. Clobbers HL.
heap_reset:
                ld      hl,(MEMSIZ)
                ld      (FRETOP),hl
                ld      hl,TEMPPOOL         ; empty pool: TEMPPT at its base
                ld      (TEMPPT),hl
                ret

; --- pu_deref_body: HL = a [len:1][ptr:2] descriptor address -> HL = its current
; body address (the ptr tail dereferenced). The shared "[len][ptr] -> bytes" reader
; for every page-1 string consumer (print_strval, PRINT USING string fields, LSET/RSET,
; CVI). Preserves every register except HL. Preserving A is load-bearing:
; ex_print_using's format copy keeps the format length in A across this call as the
; ldir count. See docs/spec-print-hash-using.md.
pu_deref_body:
                push    af                  ; keep the caller's A (the format length)
                inc     hl
                ld      a,(hl)              ; ptr-lo
                inc     hl
                ld      h,(hl)              ; ptr-hi
                ld      l,a                 ; HL = body
                pop     af
                ret

                include "basic/initext.asm"
                include "basic/title.asm"
                include "basic/math-rnd.asm"
    IF NOT DEFINED MSX2_BASIC
                include "basic/linefill.asm"
    ENDIF

; --- pure-data blocks in the font island ---------------
; Read only by absolute `ld` sites.
in_msg:         db      " in ",0
brk_msg:        db      "Break",0

    IF $ > $1BBF
                db      ISLAND_BEFORE_FONT_OVERRAN_1BBF__IT_WOULD_OVERWRITE_THE_FONT
    ENDIF
; DRAW and PLAY's parts here
    IF NOT DEFINED MSX2_BASIC
CIRCLE_PART     defl    8
                include "basic/circle.asm"
MCL_PART        defl    1
                include "basic/mcl.asm"
    ELSE
MCL_PART        defl    22
                include "basic/mcl.asm"
MCL_PART        defl    26
                include "basic/mcl.asm"
    ENDIF
    IF NOT DEFINED MSX2_BASIC
MCL_PART        defl    20
                include "basic/mcl.asm"
MCL_PART        defl    26
                include "basic/mcl.asm"
                include "inlin_take.asm"  ; the line editor's
    ELSE
MCL_PART        defl    11
                include "basic/mcl.asm"
MCL_PART        defl    27
                include "basic/mcl.asm"
    IF MODEL_MSX = MODEL_MSXTR
MCL_PART        defl    40
                include "basic/mcl.asm"
    ELSE
                include "inlin_take.asm"  ; the line editor's
    ENDIF
    ENDIF
