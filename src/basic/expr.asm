; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; expr.asm -- the expression evaluator.
;
; Evaluates an expression from the crunched token stream (spec-tokens-statements.md
; §3/§4): numeric constants arrive as their MSX-BASIC tokens ($11+n digit, $0F+byte,
; $1C+word, $0C+word for &H, and the floating-point constant forms) and are decoded
; here; operators and function names are tokens, '(' ')' stay verbatim.
;
; Values are typed. The result type is left in FACTYP (integer, single, double or
; string). Integers are 16-bit, floating-point values live in the FAC registers
; (basic/float.asm, basic/float-arith.asm), and strings are handled by
; basic/str-engine.asm. Operands of mixed type are coerced as the operator requires.
;
; Entry points: `eval` (HL = cursor in; DE = value, HL advanced past the expression),
; `inc_eval` (step past one byte, then eval), `ev_logic` (a full expression inside another
; one) and `ev_pw` (`^` only: the operand of a unary minus).
;
; Precedence, tightest first, is handled by one operator-precedence loop (the table
; and the way it keeps its operator stack are described below):
;     ^  >  unary -  >  * /  >  \  >  MOD  >  + -  >  relational  >  NOT
;        >  AND  >  OR  >  XOR / EQV  >  IMP
; Relationals compare numbers or strings and yield -1 (true) or 0 (false).
;
; Factors (ev_f and its arms) are: numeric constants, variables and array elements,
; parenthesised expressions, unary minus, user functions (ev_fn), the reserved
; variables ERR, ERL, CSRLIN and TIME, VARPTR, BASE, and the function tokens behind
; the $FF prefix (ev_f_ff: PEEK, VPEEK, INP, STICK, STRIG, PAD, PDL, POS, LPOS, EOF,
; LOF, LOC, FRE, CVI / CVS / CVD, ABS, SGN, INT, FIX,
; CINT, CSNG, CDBL, SQR, LOG, EXP). udiv16 (16-bit divide)
; are at the end of the file.
;
; Clean-room: original code. POKE/PEEK *semantics* from the public MSX-BASIC
; language reference; the evaluator algorithm is our own. No disassembly.
;
; The text pointer is HL, as in the references. While an operator is looked at it waits in
; TEMP2, their own cell for it (evidence/evalcell_probe.out).

; --- inc_eval: `inc hl` then eval, as one call ---------------------------
; A handler that steps past its own token and evaluates what follows saves 1 B per
; site with `call inc_eval` over `inc hl` / `call eval`. inc_eval falls through into
; eval, so eval's `ret` returns to inc_eval's caller. Invariant: nothing may fall into
; eval from above; this is the first code in expr.asm and the file included before it
; ends in an unconditional `ret`.
inc_eval:
                inc     hl

; --- eval: HL = cursor in -> DE = value, HL advanced past the expression -----
; A string is Type mismatch. Clobbers A, BC, DE, IX.
eval:
                call    ev_arg
; num_only: the value in hand is a number, or Type mismatch. Out: GETYPR's flags, M an integer, NC a double. Keeps BC, DE, HL.
num_only:
                rst     $28
                ret     nz
                jp      err_type   ; a string where a number is needed

evabs_float:
                ld      a,(FAC)
                and     $7F
                ld      (FAC),a
                ret

; --- ex_ff_stmt: the `$FF <selector>` statement fork ---
; A statement that starts with a two-byte function token: STRIG arms the STRIG trap, MID$ is the
; string-assignment form, INTERVAL is a compound of two. Anything else is a Syntax error, and so is a
; token that starts no statement (`THEN`, `=`). In: HL on the token, C = it. All go on with HL right
; behind the selector: the `(` of STRIG and MID$ must stand there, with no blank between.
ex_ff_stmt:
                inc     c
                jp      nz,err_syntax
                inc     hl                  ; -> the selector byte
                ld      a,(hl)
                inc     hl
                cp      STRIG_TOKEN         ; STRIG(n) ON|OFF|STOP
                jp      z,ex_strig_stmt
                cp      MIDD_TOKEN          ; MID$(v$,n[,m]) = x$
                jp      z,ex_mid_stmt
                call    iv_match            ; INTERVAL ON|OFF|STOP
                jp      z,ex_interval
                jp      ff_ext              ; basic/expr.asm

; DRAW and PLAY's parts here
    IF NOT DEFINED MSX2_BASIC
CIRCLE_PART     defl    3
                include "basic/circle.asm"
    ELSE
CIRCLE_PART     defl    3
                include "basic/circle.asm"
    ENDIF
; --- str_eval: a string expression at HL ------------------------------------
; out: STRPTR -> its descriptor, HL past it; a number is Type mismatch.
; str_eval_next (basic/interp.asm) steps past a delimiter first.
str_eval:
                call    eval_any
str_only:                                   ; FACTYP must say string
                rst     $28
                ret     z
                jp      err_type

; --- the precedence climber: one loop for every binary level ----------------
; Precedence, tightest first (arithmetic from the language reference §13.3, the logical
; half as measured on the VG-8020: every ordered pair, bare and both parenthesisations):
;
;     ^  >  unary -  >  * /  >  \  >  MOD  >  + -  >  relational  >  NOT
;        >  AND  >  OR  >  XOR == EQV  >  IMP
;
; All binary levels are left-associative. XOR and EQV cannot be told apart by any
; expression (mutually associative), so EQV is simply placed looser. Relationals chain
; left-associatively (`1 = 0 = 0` is `(1 = 0) = 0` = -1). AND OR XOR EQV IMP MOD \ are
; strict int16 on both sides; + - * / ^ and the relationals keep the typed-operand frame.
; Evidence: docs/logicops-vg8020-characterization.md §6 (relational chaining, the logical levels).
;
; Operator-precedence parsing with the operator stack on the machine stack:
;   * the caller pushes a SENTINEL whose code says the loosest level it accepts, then
;     the loop parses an operand (`call ev_f`) and looks the next token up in cl_lvtab;
;   * an operator that binds tighter than the top entry is SHIFTED: its left operand
;     (and, for the typed ops, the FAC frame) goes on the stack under a one-word entry
;     [code | id], and the next operand is parsed;
;   * otherwise the top is REDUCED (its leaf applied to the frame below it and the
;     operand in hand) and the same token is looked at again; at the sentinel the
;     token is the caller's and the loop returns.
; The code byte (H) is 2 x the level, so the comparison is one `cp`; a sentinel's is odd
; (2 x the level below the loosest it accepts, + 1), so no operator at or below it ever
; reduces it, and `rra` tells it from an operator.
; The entry's low byte (L): + - * / ^ AND OR XOR EQV IMP MOD \ their id (token - GT_TOKEN,
; 3..14; cl_leaf has those from 8); a relational $10 | its requested relation
; bits (1 <, 2 =, 4 >), + $20 when its left operand is a string.
;
; An operand is a number (FACTYP 2, 4, 8: DE / FAC) or a string (FACTYP 3: STRPTR -> its
; descriptor). `+` joins two strings at once, one operand at a time, whatever waits on the stack; a comparison keeps
; its left string as one word (str_hold) and checks the types when it is reduced; any
; other operator on a string is Type mismatch, before its right side is evaluated.
; What waits on the stack is what waits there on the references, to the byte, since FRE(0) shows it: `(` 6, NOT and
; unary minus 6, a function's argument 10, AND OR XOR EQV IMP MOD \ 8, + - * / ^ 8 and the left operand's width
; (2, 4 or 8), a comparison 10 and that width.
; Evidence: evidence/frestack_probe.out, docs/spec-basic-frelive.md.
; Evidence: probes/basic/basic_probe_logicops.py, evidence/evalslope_after.out,
;   evidence/evalslope_typed.out, evidence/stackcorrupt_r84.out.
CL_IMP          equ     2                   ; the codes, 2 x the level (loosest 1)
CL_EQV          equ     4
CL_XOR          equ     6
CL_OR           equ     8
CL_AND          equ     10
CL_REL          equ     14
CL_ADD          equ     16
CL_MOD          equ     18
CL_IDIV         equ     20
CL_MUL          equ     22
CL_POW          equ     26                  ; (24 is unary minus's level: ev_pw)

; --- entry points: push the sentinel, then the operand ----------------------
; ev_logic: a full expression, FACTYP being 2. ev_arg: the same, whatever FACTYP is. ev_pw: `^` only -- unary minus's operand, so -2^2 = -4
; and 2^-3^2 = 2^-(3^2) fall out.
ev_pw:
                ld      b,CL_POW-1          ; only `^` joins
                push    bc                  ; [sentinel]
                jr      cl_opnd
ev_arg:
                call    set_factyp2         ; a one-digit constant does not say it is an integer
ev_logic:
                ld      b,1                 ; every level joins (IMP is 2)
                push    bc                  ; [sentinel]
; the next operand. NOT is one of them (basic/files.asm: evnf_not).
cl_opnd:
                dec     hl                  ; the hook has HL one before the expression, for CHRGTR
                call    H_FRME
                inc     hl
                call    ev_f                ; DE / FAC / STRPTR = the operand
                call    skip_spaces
                ld      (TEMP2),hl          ; the text waits there, as on the references, so that HL is free
cl_after:
                ld      hl,(TEMP2)
                ld      a,(hl)              ; A = the next token
                ld      b,0                 ; B = its code; 0: not an operator
                sub     GT_TOKEN            ; every binary operator is $EE..$FC
                cp      IDIV_TOKEN-GT_TOKEN+1
                jr      nc,cl_cmp
                ld      c,a                 ; C = its id
                ld      hl,cl_lvtab
                add     hl,bc
                ld      b,(hl)
                cp      PLUS_TOKEN-GT_TOKEN
                jr      nz,cl_cmp
                rst     $28                 ; GETYPR; Z: a string and `+` are joined with the next operand before anything
                jr      z,cl_join           ; that waits is worked out: `1+"X"+` is Missing operand
cl_cmp:                                     ; B = the incoming code, C = its id
                pop     hl                  ; HL = the top entry
                ld      a,h
                cp      b
                jp      c,cl_shift          ; the top binds looser: shift
                ld      c,l
                ld      hl,(TEMP2)
                rra
                ; sentinel test: every operator entry pushed by cl_shift / cl_sh_int / cl_sh_rel
                ; has an even code (cl_lvtab), the caller's sentinel an odd one, so this ret is
                ; taken exactly at the routine's entry depth
                ret     c                   ; the sentinel: the token is our caller's
; --- reduce the top entry: its routine is under it, then the left operand; the right one is in hand
                ret                         ; the routine (cl_red_op, cl_red_int or cl_red_str); what is under its operand is where it returns
; + - * / ^ and a comparison of two numbers, C = the entry's low byte: the left operand comes off the stack as
; cl_shift put it there. Two integers go to op_int in HL and DE; any other pair to op_dbl as doubles, the left one in
; DAC, the right one in ARG, B = the left one's type.
; Evidence: evidence/operands_probe.out.
cl_red_num:
                pop     af                  ; A = the left operand's type
                cp      2
                jr      nz,crn_real
                ld      a,(FACTYP)
                cp      2
                pop     hl
                jp      z,op_int
                                            ; an integer and a real number
                ld      b,2
                push    bc
                push    hl
                call    op_right
                pop     de
                ld      hl,DAC
                call    dbl_int
                pop     bc
                jr      crn_dbl
crn_real:
                ld      b,a
                push    bc
                call    op_right
                pop     bc
                pop     hl
                ld      (DAC),hl
                pop     hl
                ld      (DAC+2),hl
                ld      hl,0                ; a single's last four bytes
                ld      d,h
                ld      e,h
                bit     3,b
                jr      z,crn_sgl
                pop     hl
                pop     de
crn_sgl:
                ld      (DAC+4),hl
                ld      (DAC+6),de
crn_dbl:
                jp      op_dbl
; --- cl_lhs_str: a string left operand is shifted, B and C the incoming code and id --------
cl_lhs_str:
                call    set_factyp2         ; for the next operand (A = 2)
                ld      a,b
                cp      CL_ADD
                jr      c,cls_rel
                jp      err_type
                ; `+`: join with one operand, now. The result is again the operand in hand.
                ; A NOT there takes the rest as its own operand and the left string is
                ; forgotten, as on the VG-8020 (`A$+NOT 2` is -3).
cl_join:
                call    set_factyp2
                ld      hl,(TEMP2)
                rst     $10
                cp      NOT_TOKEN
                jp      z,cl_opnd
                push    hl
                call    str_hold            ; HL = the word that keeps the left string
                ex      (sp),hl
                call    ev_f
                call    skip_spaces
                ld      (TEMP2),hl
                call    str_only
                pop     hl
                call    str_resolve
                ex      de,hl               ; DE = the left string
                ld      hl,(STRPTR)         ; HL = the operand
                call    str_join            ; STRPTR = the result; FACTYP stays 3
                jp      cl_after
cls_rel:                                    ; [cl_after][op_rel2][the word that keeps it][cl_red_str][entry]
                push    bc
                call    str_hold
                pop     bc
                push    hl
                ld      hl,cl_red_str
                jp      cl_sh_entry

; blk_dev -- the device of the file whose block is at HL (+4): A = 0 GRP:, 1 CRT:, 2 LPT:, 3 CAS:, with CF set;
; anything else is a disk's (4 .. 12) or another ROM's ($14 on) and CF is clear. The rest is kept.
blk_dev:
                push    hl
                inc     hl
                inc     hl
                inc     hl
                inc     hl
                ld      a,(hl)
                pop     hl
                add     a,4                 ; $FC GRP:, $FD CRT:, $FE LPT:, $FF CAS:
                cp      4
                ret
                include "basic/math-steps.asm"
; MS-BASIC's $4AFF, which a disk ROM calls (CALBAS) at the end of LFILES, COPY, BLOAD and BSAVE: PTRFIL and PRTFLG := 0,
; A = 0, Z, NC, nothing else changed (measured: evidence/xdiskentries_regs.out).
; text_line: the text at HL, up to its 0, and a new line. Not as a string: no H.FRET
text_line:
                ld      a,(hl)
                inc     hl
                or      a
                jp      z,print_crlf
                rst     $18
                jr      text_line
                ds      $4AFF - $, $00
; out_scr -- PRINT goes to the screen again, and no file is in use: PRTFLG and PTRFIL := 0. A = 0, the rest kept.
; The hook still sees both, as on the references.
out_scr:
                call    H_FINP              ; $4AFF
                jp      scr_plain           ; basic/cload.asm
; two strings: the word that keeps the left one is on the stack
cl_red_str:
                call    str_only            ; the right side must be one too
                pop     hl
                call    str_two
                jp      str_cmp_bits        ; A = the actual relation bit; BC kept
ms_blkptr:                                  ; PTRFIL := HL = file A's block; A = its mode, Z = closed
                call    ms_get
                ld      (PTRFIL),hl
                ret

clear_1:                                    ; what goes before the layout can change: the files are closed where they are
                call    H_CLEA
                call    clear_2
; what clears the variables closes the files too, and then NLONLY is 0 again, unless a load is going on
fch_clear:
                call    fch_close_all
                ld      hl,NLONLY
                ld      a,(hl)
                and     1
                ret     nz
                ld      (hl),a
                ret

; DRAW and PLAY's parts here
    IF NOT DEFINED MSX2_BASIC
CIRCLE_PART     defl    11
                include "basic/circle.asm"
    ELSE
MCL_PART        defl    34
                include "basic/mcl.asm"
MCL_PART        defl    33
                include "basic/mcl.asm"
    ENDIF
; --- shift: B = the incoming code, C = its id, HL = the top (it goes back) --
; On the stack, the first pushed first: cl_after, where the operator's result goes; op_rel2 for a comparison, which turns
; the relation found into -1 or 0; the left operand; the routine that reduces it; the entry.
cl_shift:
                push    hl
                ld      hl,cl_after
                push    hl
                ld      a,c
                cp      AND_TOKEN-GT_TOKEN
                jr      nc,cl_sh_int
                cp      PLUS_TOKEN-GT_TOKEN
                jr      c,cl_sh_rel
                rst     $28                 ; GETYPR; Z: strings are joined
                call    nz,H_NTPL
; the left operand under its type: 4 bytes for an integer, 6 for a single, 10 for a double. FACTYP := 2.
; Evidence: evidence/arithnest_run.out.
cl_sh_val:
                ld      a,(FACTYP)
                cp      2
                jr      nz,csv_fac
                push    de
                push    af
csv_num:
                ld      hl,cl_red_op
cl_sh_entry:
                push    hl
                push    bc                  ; [entry]
                ld      hl,(TEMP2)
                inc     hl                  ; past the operator
                jp      cl_opnd
csv_fac:
                cp      3
                jp      z,cl_lhs_str
                cp      5
                jr      c,csv_sgl           ; single: FAC+0..3 only
                ld      hl,(FAC+6)
                push    hl
                ld      hl,(FAC+4)
                push    hl
csv_sgl:
                ld      hl,(FAC+2)
                push    hl
                ld      hl,(FAC+0)
                push    hl
                push    af
                call    set_factyp2
                jr      csv_num
cl_sh_int:
                ; AND OR XOR EQV IMP MOD \: strict int16 -- the lhs is converted now and
                ; FACTYP reset, so a float does not leak into the rhs.
                push    bc                  ; the conversion clobbers HL and C
                call    H_NTPL
                call    fac_to_int_strict
                pop     bc
                push    de
                ld      hl,cl_red_int
                jr      cl_sh_entry
cl_sh_rel:
                ; rel := arith { relop arith }; the compound forms (<=, >=, <>, also all three)
                ; arrive as single tokens and are merged; one of them twice is a Syntax error. A comparison yields
                ; -1 / 0, a signed compare for int16, a float compare after
                ; widening for any float (spec §10.1: `40000=40000!` is -1).
                ld      hl,op_rel2
                push    hl
                call    relop_id            ; B = its bit
                ld      c,b
                ld      hl,(TEMP2)
csr_more:
                rst     $10
                call    relop_bit           ; another relop?
                jr      nc,csr_go
                ld      a,c
                xor     b
                cp      c
                jr      c,csr_go            ; there already: left to the operand, where it is a Syntax error
                ld      c,a                 ; merge the relation bits
                ld      (TEMP2),hl
                jr      csr_more
csr_go:
                set     4,c                 ; C = $10 | the bits
                ld      b,CL_REL
                jr      cl_sh_val

; cl_leaf (each operator's leaf by id) is pure data read only by `ld hl,cl_leaf-6`; it
; lives in basic/field.asm.


lg_go:          push    bc
                ; BC = a cl_leaf row of cl_red_int's, through lg_apply: AND OR XOR EQV IMP
                ret                         ; jump to (BC); the leaf rets to us

lg_xor:         xor     e
                ret
ev_f_pos:                                   ; unary '+': consume it, the operand is the next factor
                inc     hl                  ; falls into ev_f
; --- ev_f: factor ----------------------------------------------------------
; Decodes the crunched tokens: constant tokens carry their binary value; '(' / ')' stay
; verbatim; PEEK is $FF $97; a bare upcased letter is a variable; unary minus is MINUS_TOKEN.
ev_f:
                call    stk_guard           ; refuses to recurse below the stack floor
                call    skip_spaces
                ; A name (`A`..`Z`, upper case in the crunched text) and a one-digit token ($11..$1A) are the commonest.
ev_const:                                   ; LIST reads its numbers here: A = the token at HL
                cp      INT_DIGIT_BASE
                jp      c,ec_low
                cp      INT_DIGIT_BASE+10
                jp      c,ev_f_digit
                cp      'A'
                jr      c,ec_mark
                cp      'Z'+1
                jp      c,ev_f_name
                or      a
                call    m,ev_hook           ; a token
                cp      MINUS_TOKEN         ; unary minus
                jp      z,ev_f_neg
                cp      PEEK_PREFIX         ; $FF -> PEEK / VPEEK / INP function token
                jp      z,ev_f_ff
                cp      PLUS_TOKEN          ; unary plus
                jr      z,ev_f_pos          ; handled just above ev_f
                sub     USR_TOKEN           ; $DD USR .. $ED POINT: in ev_optab
                cp      POINT_TOKEN-USR_TOKEN+1
                jp      c,ev_f_tok
                ld      a,(hl)
ec_mark:
                cp      '('
                jr      z,ec_evh
                cp      '"'
                jr      nz,ec_low
ec_evh:
                call    ev_hook
                cp      '('
                jp      z,ev_f_paren
                jp      str_eval_lit
                ; FRMEVL, the MS-BASIC expression evaluator entry, for code outside BASIC (a
                ; Disk BASIC handler evaluates its arguments through it). zb_frmevl
                ; (basic/files.asm) returns the reference's DAC / VALTYP shapes.
                ; $4C5F: `=` and then an expression, for a disk ROM's LSET and RSET.
KEY_PART        defl    2
                include "basic/key.asm"
; trace_line is described where it is used: basic/program.asm.
trace_line:
                push    hl                  ; guard the token cursor
                ld      a,'['
                rst     $18
                ld      hl,(CURLIN)
                call    ln_div_entry
                ld      a,']'
                rst     $18
                pop     hl
                ret
; ff_ext -- a statement that starts with a function's token and is none of BASIC's: an extension may have it. A = the
; token's second byte, HL behind it.
ff_ext:
                call    H_ISMI
                jp      err_syntax
                ds      $4C5F - $, $00
                rst     $08                 ; SYNCHR
                db      EQ_TOKEN
                jp      zb_frmevl
                ds      $4C64 - $, $00
frmevl_ent:     jp      zb_frmevl           ; fixed address $4C64
ec_low:
                ; $0B..$0E are one family in the crunched stream: a token followed by a 2-byte
                ; little-endian value ($0B &O, $0C &H, $0D line address, $0E line number). $0E is needed because
                ; `IF ERL=100` puts a line-number reference inside an ordinary expression.
                ; Evidence: docs/spec-basic-lnref.md §3.2;
                ; docs/lnref-msx1-characterization.md §1.3.
                cp      OCT_TOKEN           ; below $0B -> not a 2-byte literal
                jp      c,ev_f_nonlet_far
                cp      INT1_TOKEN          ; $0B..$0E -> 2-byte LE value; $0F -> 1-byte value
                jr      c,ev_f_word
                jr      z,ev_f_byte
                cp      INT2_TOKEN          ; $1C -> 2-byte LE value
                jr      z,ev_f_word
                cp      SNG_TOKEN           ; $1D -> single float literal (basic/float.asm)
                jr      z,ev_f_float
                cp      DBL_TOKEN           ; $1F -> double float literal
                jr      z,ev_f_float
                cp      CON_TOKEN           ; a number CHRGTR has read for code outside BASIC
                jp      z,ev_f_con
                call    is_letter           ; a lower-case letter: DRAW's and PLAY's strings
                jp      nc,ev_f_nonlet_far  ; an ASCII number, `&`, NOT, or a missing operand
ev_f_name:
                call    var_name_key        ; BC = key, HL past the (multi-char) name
                cp      DEFTBL_STR
                jp      z,ev_f_svar         ; a string variable or element (basic/strvar.asm)
                call    arr_at
                ; Evidence: docs/archive/spec-basic-arrays.md §9.4/§10.
                jp      z,ev_f_arr          ; array element: a '(' right after a plain name is a subscript,
                                            ; never a function call (ev_f reaches here only for a plain letter)
                push    hl
                call    var_load_fac        ; FAC/FACTYP=type, DE=int16
                pop     hl
                ret
; --- evnl_digits: a factor that is not a letter -- a number in plain text, or missing ---
; A number is plain text where the tokeniser takes it for part of a name (`OPEN"X"AS 1`), as `&B101`, and in a DRAW or
; PLAY string (`O=A(1.6);`). The references read it with the reader VAL has: a fraction, an exponent and a type character too.
; Evidence: evidence/rawnum_probe.out.
evnl_digits:
                sub     '0'
                cp      10
                jr      nc,evnl_miss
evnl_fin:
                call    val_read            ; it ends at a character that cannot be in it
                ret     nc
                jp      raise_now8          ; Overflow, or a bare `&`
evnl_miss:
                ; Reached only from ev_f's is_letter failure, with A = the offending byte
                ; (is_letter restores it). A factor was required and what is here cannot start
                ; one.
; Evidence: docs/spec-basic-missop.md §5/§13 (Missing operand at every such slot, both references).

                ; Missing operand (ERR 24) is for an empty slot: end of line or ':'. Anything
                ; else sitting there is a syntax error (`X=*5`, `X=TO`, `X=PRINT`). `X=ELSE`
                ; is the empty case: ELSE is tokenised as `:ELSE`, so the slot sees a colon.
                ; Evidence: docs/spec-basic-missopbound.md (measured on both references).
                call    req_operand         ; end of line or statement: Missing operand
                jp      err_syntax          ; something is here

; --- stk_guard: the evaluator's stack floor -----------------------------------
; Called first in ev_f, which every unbounded expression recursion passes through (a
; parenthesis, a function argument, a unary minus, NOT, each operand after a pending
; operator).
; in: nothing. out: returns (CF set) while SP is more than STK_EVAL_RESERVE above
; STREND (the first free byte above the arrays). Clobbers BC and F.
;
; Why: the machine stack descends from the pool's frontier into the free gap, and the
; other floor (FOR_ROOM, GOSUB_ROOM) is tested only when a frame is pushed,
; not while an expression recurses. Deep nesting (20 parentheses reach 756 B below the
; frontier, 32 nested ABS 1332 B) would overwrite an array DIM'd to the edge. The
; VG-8020 checks as it recurses and raises Out of memory at 24 nested ABS.
;
; A refusal raises Out of memory; the raise resets SP, so nothing is unwound.
;
; The reserve (STK_EVAL_RESERVE, basic/sysvars.inc) need hold
; only what runs below a factor that passed, the deepest leaf (a transcendental) plus an interrupt.
; Evidence: evidence/stackcorrupt_run.out, evidence/stackhw_run.out.
stk_guard:
                push    hl
                ld      hl,(STREND)
                ld      bc,STK_EVAL_RESERVE-2
                add     hl,bc               ; HL = floor + reserve; CF = 0 (STREND is far below $FF80)
                sbc     hl,sp               ; CF iff SP is above it: room to recurse
                pop     hl
                ret     c
                jp      out_of_memory
; --- ev_f_errfn / ev_f_erlfn: ERR / ERL -> DE --------------------------------
; Single-byte value tokens with no operand bytes: read a RAM cell, widen to DE, step one
; Evidence: docs/spec-basic-error-handling-s2a-packet.md §3/(f).
; token; eval's FACTYP=2 on entry already gives these the right numeric domain.
ev_f_errfn:                                 ; ERR -> ERRFLG (1 B) widened to DE
                ld      a,(ERRFLG)
ev_ret_step:                                ; shared tail of ev_f_digit and ev_f_byte: DE = A, step past the token
                ld      e,a
                xor     a
ev_ret_high:                                ; E = the low byte, A = the high one
                ld      d,a
                inc     hl
                ret
ev_f_erlfn:                                 ; ERL -> ERRLIN (word), widened to FAC
                ; 0..65535, 65535 for a typed line: a single, as every unsigned answer
                ld      de,(ERRLIN)
                jr      ev_f_uword
; Evidence: docs/spec-basic-time.md §3.2.
; ev_f_time: TIME, JIFFY as an unsigned word; shares ev_f_uword with ERL. `ld de,(JIFFY)`
; is two byte reads and the timer ISR can tick between them ($00FF seen as $01FF), so
; interrupts are off around it.
; Evidence: docs/cursor-vg8020-characterization.md §2 (measured on the VG-8020).
; ev_f_csrlin: CSRLIN, the 0-based cursor row (CSRY is 1-based). A bare pseudo-variable
; with no argument, so `CSRLIN(0)` is CSRLIN followed by a separate parenthesised item
; and prints both. set_factyp2 marks the result an int: a factor that returns int16
; in DE must also set FACTYP, or a float left in FAC by a previous operand leaks into
; its type.
ev_f_csrlin:
                ld      a,(CSRY)
                dec     a
                ld      e,a                 ; a signed byte: -1 with the cursor above the screen
                rla
                sbc     a,a
                jr      ev_ret_high
ev_f_time:
                di
                ld      de,(JIFFY)
                ei
ev_f_uword:                                 ; DE = 0..65535 -> a single
                inc     hl
                push    hl
ev_uint_sng:                                ; the text is on the stack
                call    uint_sng
                pop     hl
                ret

; constant decoders --------------------------------------------------------
ev_f_digit:                                 ; $11..$1A -> value 0..9 (A = the token:
                sub     INT_DIGIT_BASE      ; ev_f's cp chain leaves it there)
                jr      ev_ret_step
ev_f_byte:                                  ; $0F,<byte>
                inc     hl
                ld      a,(hl)
                jr      ev_ret_step
ev_f_word:                                  ; $0C/$1C,<word LE>
                inc     hl
                ld      e,(hl)
                inc     hl
                ld      d,(hl)
                inc     hl                  ; past the token and its word
                ret

; --- ev_f_float: SNG_TOKEN/DBL_TOKEN factor -> FAC/FACTYP ------
; Copies the token's 4 (single) / 8 (double) value bytes into FAC, sets FACTYP
; (4/8).
ev_f_float:                                 ; A = SNG_TOKEN ($1D) / DBL_TOKEN ($1F)
    IF DBL_TOKEN-SNG_TOKEN != 2
                db      EV_F_FLOAT_NEEDS_DBL_TOKEN_EQ_SNG_TOKEN_PLUS_2
    ENDIF
                sub     SNG_TOKEN-2         ; 2 / 4
                add     a,a                 ; 4 / 8: FACTYP AND the value byte count
                inc     hl                  ; past the token
                jp      vlf_value

; --- ev_f_pos: unary plus is the identity ----------------------------
; Consumes the token and re-enters ev_f: the operand is just the next factor.
; (Unary minus calls ev_pw instead, because `^` binds tighter than negation:
; -2^2 = -4.) `A=++1` re-enters repeatedly; HL advances past a token each time,
; so the recursion is bounded by the line. It is the identity on a string too.
; Evidence: unary plus measured on both references, all ten rows agree.

; ---------------------------------------------------------------------------------------
; --- set_errflg: A = an ERR code -> call H.ERRO, then ERR := the code -------
; The VG-8020 calls the published error hook H.ERRO ($FFB1) once on every error --
; trapped or not, from ERROR or BASIC itself -- before ERR is stored, with E = the code,
; and takes the code back from E (a hook doing `ld e,5` turns ERROR 7 into Illegal
; function call). Every site that records an error calls this instead of storing
; ERRFLG directly. The editor rejects that print a fixed message (line too large,
; line-buffer overflow, CONT at the prompt) keep that message even if a hook rewrites E.
; Out: A = the (possibly rewritten) code. Clobbers DE.
; Evidence: evidence/catalias_design.md, evidence/herro_probe.py@75c35e018, evidence/strspace_run5.out.
set_errflg:
                ld      e,a
                call    H_ERRO              ; RET unless something hooked it
                ld      a,e
                ; A Device I/O error (19) waits for Ctrl-STOP to be released: the tape BIOS
                ; returns at the press with the key down, and the run loop polls the key's
                ; level, so an ON ERROR handler entered with it down would break at its first
                ; statement, where the VG-8020 runs it. Done here, which every raise
                ; passes. F is preserved.
                ; Evidence: probes/tape/bios_probe_tapdiff.py, evidence/caswbrk_hold_tap.out.
                push    af
                cp      19
                call    z,brk_release
                pop     af
                ld      (ERRFLG),a
                ret

fn_eof:                                     ; EOF(n): -1 at end of the input file n
                ; The disk ROM says whether the file's next byte is the end (fat_io_eof, H.EOF), asked with its
                ; block: PTRFIL stays what it is, as on the references (a PRINT#1,EOF(2) goes on in file 1).
                call    fn_chan             ; 5 / 59 / 52
                call    fch_mode_class      ; device/cassette channels have no length
                ; An open device channel is a function-domain error, not a syntax one:
                ; `OPEN"CRT:"FOR OUTPUT AS#1:A=EOF(1)` is ERR 5. A tape opened FOR
                ; INPUT answers EOF on the CF-3300 (0, 0, then -1 after the last line).
                ; Evidence: evidence/eofcas_run.out.
                ld      c,4
                call    ext_fn              ; a cartridge's file answers itself, and so do the screens, the printer and the tape
                ; A disk channel answers EOF only when it is open FOR INPUT:
                ; OUTPUT, APPEND and RANDOM are Bad file mode (61), trappable (CF-3300).
                ; A = the mode, INPUT = 1. INPUT$'s own 61
                ; raise is the tail.
                ; Evidence: evidence/eofmode_run.out.
                dec     a
                jp      nz,gp_bfm
                call    fat_io_eof          ; H.EOF: DAC+2 = -1 at the end (a Ctrl-Z next
                                            ; counts), else 0. Only mode 1 gets here
                ld      a,(FAC+3)
                add     a,a                 ; CF = at the end
                sbc     a,a
                inc     a                   ; Z iff at the end
                ld      de,0
                ret     nz                  ; bytes remain -> not EOF -> 0
                dec     de                  ; all delivered -> EOF -> -1 ($FFFF)
                ret

; ni_take -- A = the file's next byte; CF = the end. Keeps BC and HL.
ni_take:
                push    hl
                push    bc
                call    arl_getbyte
                pop     bc
                pop     hl
                ret

; --- gosub_push: a GOSUB frame, for GOSUB and for a trap -----------------------
; As on the references (docs/control-stack.md): [GOSUB token][trap entry:2][CURLIN:2][where to go on:2], 7 bytes right
; under the frame before it, on the machine stack.
;   IN:  HL = where to go on, a `:` or an end byte; CURLIN = the line; DE = the entry of the trap, 0 for GOSUB.
;   OUT: CF set = no room, nothing done. CF clear = pushed, and the stack starts anew under the frame.
;        BC kept. Clobbers A, DE, HL, IX.
gosub_push:
                push    hl
                push    de
                ld      de,GOSUB_ROOM
                call    frame_room
                pop     de
                pop     hl
                ret     c
                pop     ix                  ; the way back
                ld      sp,(SAVSTK)
                push    hl
                ld      hl,(CURLIN)
                push    hl
                push    de
                ld      a,GOSUB_TOKEN
                push    af
                inc     sp
                ld      (SAVSTK),sp         ; (CF is still clear)
                jp      (ix)

evfn_flt:
                pop     af
                jp      flt_neg             ; float: the sign lives in FAC

; --- the operand tokens ---------------------------------------------------------
; Each has an arm in ev_optab (basic/str-engine.asm), entered with A = the row. An arm leaves
; an integer in DE under FACTYP 2, a float in FAC under 4 or 8, or a string at STRPTR under 3.
; The functions of one argument, SGN .. MKD$, are entered with the argument as eval leaves it, and the text waits on the stack
; for them (fn_back): here is the one place that reads it. The others get the text in HL, on their own token. Every one of them costs the same stack, 10 bytes, as on the references.
; Evidence: evidence/frestack_probe.out.
ev_f_tok:                                   ; A = its place from USR on, HL on it
                add     a,EV_FF_N           ; its row follows the functions'
                jr      ev_disp
ev_f_ff:
                inc     hl                  ; skip the $FF prefix
                ld      a,(hl)              ; the function selector byte
                sub     LEFTD_TOKEN         ; the first of them
                cp      EV_FF_N
                jp      nc,err_syntax       ; no function: Syntax error
                cp      SGN_TOKEN-LEFTD_TOKEN
                jp      c,str_args          ; LEFT$, RIGHT$ and MID$ read their own, and come to ev_disp then
                push    af
                rst     $10
                call    ev_f_paren
                pop     af
                push    hl
                ld      hl,fn_back
                push    hl
ev_disp:                                    ; keeps DE and HL
                push    hl
                ld      l,a
                ld      h,0
                add     hl,hl
                ld      bc,ev_optab
                cp      EV_FF_N
                call    c,fn_hooks
                add     hl,bc
                ld      c,(hl)
                inc     hl
                ld      b,(hl)
                pop     hl
                push    bc
                ret                         ; to the arm
fn_back:
                pop     hl
                ret
; $4D86, which programs made from BASIC call: the routine at HL, with every register as it is. Evidence: evidence/cartentry_probe.py.
                ds      $4D86 - $, $00
basicint_4d86:
                jp      (hl)

; Evidence: evidence/uplus_probe.py@75c35e018.
ev_f_neg:
                inc     hl
                call    ev_pw               ; DE = operand (`^` binds tighter
                                            ; than unary minus: -2^2=-4 and
                                            ; 2^-3^2=2^-(3^2) fall out)
                push    hl
                ld      bc,fn_back
                push    bc                  ; HL comes back there
                call    neg_de_hl           ; HL = 0 - operand. P/V is set only for
                                            ; the int16 operand $8000, which is its
                                            ; own negation: 0-(-32768) = +32768 is
                                            ; out of range
                push    af                  ; carry P/V across the FACTYP read --
                                            ; `cp 2` overwrites it with parity
                ex      de,hl
                rst     $28
                jp      z,err_type
                jp      p,evfn_flt
                pop     af
                ret     po                  ; int, no overflow -> DE is the answer
                jp      sng_32768           ; int $8000: the true value is +32768,
                                            ; which fits no int16: a single
                                            ; (measured: docs/fixpoint8000-msx1-sweep.md §4.6)

; get_byte2 -- get_byte_arg, and the value in hand is an integer.
get_byte2:
                call    get_byte_arg
                jp      set_factyp2

; DRAW and PLAY's parts here
    IF NOT DEFINED MSX2_BASIC
SCREEN_PART     defl    5
                include "basic/screenmsx1.asm"
    ENDIF
fn_peek:
                call    fac_to_int_addr
                ld      a,(de)
                jr      ev_ret_e
; POS and LPOS: the screen's and the printer's column, from 0. The argument is a dummy of either type: POS(-1) and POS("A")
; answer, an error inside it is raised. TTYPOS is BASIC's own column: CLS and SCREEN leave it alone, WIDTH clears it.
; Evidence: evidence/screencsr_measure.out, docs/lptverb-msx1-characterization.md §3.
fn_pos:
                ld      a,(TTYPOS)
                jr      ev_ret_e
fn_lpos:
                ld      a,(LPTPOS)
                jr      ev_ret_e
fn_vpeek:
    IF DEFINED MSX2_BASIC
                call    num_only
                jp      p,fvp_sub
                ld      (DAC+2),de          ; an integer goes in DAC as well
fvp_sub:
                ld      ix,$0175
                call    $015F               ; EXTROM: the byte to DAC, VALTYP
                jp      usr_value
    ELSE
                call    get_vram_arg        ; DE = 0..16383, as VPOKE
                ex      de,hl
                call    RDVRM
                jr      ev_ret_e
    ENDIF
; STICK(n) and STRIG(n), over the BIOS entries GTSTCK and GTTRIG, which keep no register.
; Evidence: docs/spec-basic-input-devices.md §5/§6, docs/spec-traps-t2-strig.md §4.
; DI/EI: reading triggers 1..4 latches PSG register 15 and then reads 14, and the
; VBLANK ISR calls GTTRIG too (the STRIG event poll). A frame interrupt between
; this call's latch and its read would be answered by the ISR's own selection.
fn_stick:                                   ; 0 = centred, else 1..8 clockwise
                ld      b,3                 ; 0 the cursor keys, 1 and 2 the ports
                call    fn_max
                di
                call    GTSTCK
                ei
                jr      ev_ret_e
fn_strig:                                   ; 0 not pressed, -1 pressed
                ld      b,5                 ; 0 the space bar, 1..4 the buttons
                call    fn_max
                di
                call    GTTRIG
                ei
fn_truth:                                   ; $00 / $FF -> 0 / -1
                ld      e,a
                ld      d,a
                jp      set_factyp2
fn_inp:
                call    fac_to_int_addr
                ld      b,d
                ld      c,e                 ; BC = port (in (a),(c) reads from BC)
                in      a,(c)
ev_ret_e:                                   ; the answer is A, 0..255
                ld      e,a
                ld      d,0
                jp      set_factyp2
                include "basic/keyword.asm"
                include "basic/math-exp.asm"
; Fixed entry $4EF8: some machine-code programs `ret` into this address of the
; reference's BIOS area and rely on its behaviour: one stack word taken, DE and HL
; swapped, A = NOT(A - C) with SUB-then-CPL flags, BC / IX / IY kept, no work-area
; cell written (measured black-box on the VG-8020).
; Evidence: evidence/biosint2_probe.py@75c35e018.
                ds      $4EF8 - $, $00
basicint_4ef8:
                ex      de,hl
                sub     c
                cpl
                ret
; CLOSE [[#]n [,[#]n ...]]
ex_close:
                jr      z,cls_all
cls_next:
                dec     hl
                rst     $10
                call    file_num
                push    hl
                jr      z,cls_done          ; CLOSE #0 does nothing
                call    fch_check_nz
                call    fch_do_close_ch
cls_done:
                pop     hl
                call    skip_comma
                jr      z,cls_next
                ret
cls_all:                                    ; every file closed, HL kept
                push    hl
                call    fch_close_any
                pop     hl
                ret

; isc_slow -- ISCNTC and CKCNTC, and the run loop between two statements, with INTFLG not 0 (iscntc, basic/biosfnk.asm, is the
; front). 3 is CTRL-STOP: the break below. Anything else is STOP: the pause, which another STOP ends, and then A = 4 and INTFLG 0, or
; CTRL-STOP, and then the break. BC, DE, HL kept; interrupts on.
; Evidence: evidence/stopinput_a.out, evidence/brkcont_probe.out.
isc_slow:
                cp      3
                call    nz,stop_pause       ; A = 4 (resumed, INTFLG 0) or 3 (CTRL-STOP)
                cp      3
                ret     nz
                jp      rp_break

; --- list_num: DE as a line number, without blanks. ln_div_entry: the same for HL.
ln_div_entry:
                ex      de,hl
list_num:
                call    line_text
                jp      print_string

; --- ex_on: ON <expr> GOTO/GOSUB <line>[,<line>...] -------------------------
; Evaluates expr (1-based index N). Finds the Nth branch target in the
; comma-separated $0E list and branches (GOTO) or calls (GOSUB) to it.
; N=0 or N > count of targets falls through to the next statement.
; Source: public MSX-BASIC language reference (ON...GOTO/GOSUB semantics).
ex_on:
                cp      ERROR_TOKEN         ; ON ERROR GOTO / GOTO 0
                jp      z,ex_on_error       ; (not an <expr> ON...GOTO/GOSUB list)
                call    ms_ongotp
                jp      c,ex_on_expr
                ld      a,b                 ; B = how many lines its list may have, C = where in TRPTBL the first goes
                add     a,a
                add     a,b
                add     a,low (ZTRAP+1)
                ld      b,c
                ld      c,a
; ON KEY / STRIG / STOP / SPRITE / INTERVAL GOSUB: each line goes into its event's entry of TRPTBL, and an empty place
; in the list clears one.
; Evidence: docs/spec-traps-t3-key.md, docs/spec-traps-t2-strig.md.
                rst     $10
                rst     $08
                db      GOSUB_TOKEN
one_lp:
                dec     hl
                rst     $10
                push    bc
                ld      de,0
                call    is_lref
                jr      nz,one_put
                call    lref_bc
                push    hl
                call    goto_find
                ex      de,hl
                pop     hl
one_put:
                pop     bc
                push    hl
                ld      h,high ZTRAP
                ld      l,c
                ld      (hl),e
                inc     hl
                ld      (hl),d
                inc     hl
                inc     hl
                ld      c,l
                pop     hl
                call    list_next
                ret     nz
                djnz    one_lp
                jp      err_syntax          ; one line too many

; DRAW and PLAY's parts here
    IF NOT DEFINED MSX2_BASIC
MCL_PART        defl    11
                include "basic/mcl.asm"
    ELSE
CIRCLE_PART     defl    5
                include "basic/circle.asm"
    ENDIF
fn_lof:                                     ; LOF(n): length of open input file n
                ; The size comes from the disk ROM's H.LOF, which answers it from the
                ; file's FCB (+16..19), every disk mode alike.
                ; Evidence: measured on the CF-3300 (LOF is a double: PUT#1,300 then LOF(1) prints 76800).
                ; The result is a DOUBLE carrying the whole 32-bit size, not its low
                ; 16 bits: a 65280-byte file must read 65280 rather than -256, and
                ; LOF(1)/7 prints 14 significant digits. The handler leaves it in DAC.
                ; Evidence: evidence/loftype_probe.py@75c35e018.
                call    fn_chan
                ld      c,6                 ; din_len's op 6: LOF
ev_ff_field:                                ; C = the din_len's op (6 LOF, 8 LOC)
                call    fch_mode_class      ; device/cassette channels have no length
                call    ext_fn
                ld      (FAC+2),de          ; DAC+2 = the file number (fch_check's), VALTYP 2:
                call    set_factyp2         ; MS-BASIC's shape, where a disk ROM's handler reads
                                            ; it (the NMS 1200's, through CONINT at $521F)
                ld      a,c                 ; HL = the block (ext_fn)
                call    din_len             ; H.LOF / H.LOC: DAC = the value, a double
                jp      fac_is_dbl

fn_loc:                                     ; LOC(n)
                ; LOC is the disk ROM's H.LOC in every mode: the random record of the
                ; file's FCB (+33..35), the last GET / PUT record of a random file, the
                ; bytes read into the record for an input file (256 after the first line
                ; of a 1,293 B one) and the bytes written in whole records for an output
                ; one. A double at every value, as LOF.
                ; Evidence: evidence/AE_outfam_acc.out (row eofloc).
                call    fn_chan
                ld      c,8                 ; din_len's op 8: LOC
                jr      ev_ff_field
; --- VARPTR(#n): the address of file n's block, #0's too, open or not. HL on the `#` ------
; Fixed-stride blocks (ms_blk); the base is machine-specific, as the variable form's is. A number past MAXFILES is 52.
varptr_chan:
                inc     hl
                call    eval_byte_arg
                push    hl
                or      a
                call    nz,fch_check_nz     ; before the `)` is looked for
                call    ms_blk              ; HL = file A's block
                ex      de,hl
                pop     hl
                jp      vptr_close
; --- MKI$ MKS$ MKD$ CVI CVS CVD: the disk ROM's work, through a hook each -----------------------
; The hook gets the argument as it is, of any type, as on the references: VALTYP, and at DAC+2 the integer or the string's descriptor, or
; the float in DAC. The disk ROM looks at the type and the length.
; Its handler leaves by the function exit, which drops the word under its call frame and returns to the next one, with the
; answer in DAC and its type in VALTYP. Without a disk ROM the hook returns, and each of them is Illegal function call.
; Evidence: docs/archive/disk/disk-basic-hooks.md, "Entry", "The three exits", "A string result"; evidence/mkcv_type.out.
fn_mki:         ld      l,low H_MKI
                jr      fn_mk
fn_mks:         ld      l,low H_MKS
                jr      fn_mk
fn_mkd:         ld      l,low H_MKD
                jr      fn_mk
fn_cvi:         ld      l,low H_CVI
                jr      fn_mk
fn_cvs:         ld      l,low H_CVS
                jr      fn_mk
fn_cvd:         ld      l,low H_CVD
fn_mk:
                ld      h,high H_MKI
                rst     $28
                jp      p,fmk_go
                ld      (DAC+2),de          ; an integer
fmk_go:
                ld      de,fmk_back
                push    de                  ; where the function exit returns
                ld      de,err_illegal
                push    de                  ; the word it drops
                jp      (hl)                ; H_MKI, H_MKS, H_MKD, H_CVI, H_CVS or H_CVD
; --- FRE(n) / FRE(s$): free memory -----------------------------------
; The argument is a dummy; its type chooses: a string asks for the free string space, collecting garbage first, a number
; for what is free between the variables and the stack. That is the live stack: a bracket, a waiting operator or a function
; around FRE is missing from the answer. Our evaluator holds what the references' does, so the stack pointer is all it takes.
; Evidence: docs/spec-basic-frelive.md, evidence/frestack_probe.out.
fn_fre:
                rst     $28
                jr      z,fre_pool
                ld      hl,2                ; what waits here and not on the references
                add     hl,sp
                ld      de,(STREND)
fre_done:
                or      a
                sbc     hl,de
                jp      uhl_sng
fre_pool:
                call    fn_str
                call    str_gc
                ld      hl,(FRETOP)
                ld      de,(STKTOP)
                jr      fre_done

fn_pad:                                     ; PAD(n): touch panel read
    IF VDP = TMS99X8
                ld      b,8                 ; 4 * the device + 0..3
    ELSE
                ld      b,20                ; and the light pen and the mice (evidence/padrange2.out)
    ENDIF
                call    fn_max
                push    af
                call    GTPAD
                pop     bc
                ; Sense (0/4) and button (3/7) are $00/$FF, 0/-1 in BASIC as STRIG's; X (1/5) and Y (2/6) are 0..255.
                ld      c,a
                ld      a,b
                inc     a
                and     2
                ld      a,c
                jp      z,fn_truth
                jp      ev_ret_e

; =============================================================================
; Evidence: docs/spec-basic-math-pack.md §9.
; ABS/SGN/INT/FIX/CINT/CSNG/CDBL: thin wrappers over basic/float-arith.asm and
; basic/dacmath.asm.
; =============================================================================

; --- instr_search: the place of one string in another ------------------------------
; in:  HL = the descriptor of the string searched, DE = of the one looked for,
;      C = the first place to try, 1..255.
; out: HL = the place, 1 = the first character, or 0. An empty string is found at C if the
;      other one has a character there. Clobbers A, B, C, D, E, A'.
instr_search:
                ld      a,(hl)
                sub     c
                jr      c,is_zero           ; it ends before place C
                inc     a
                ld      b,a                 ; B = the characters from place C on
                call    pu_deref_body
                ld      a,(de)
                or      a
                jr      z,is_empty
                push    hl                  ; [the first character's address]
                ex      af,af'              ; A' = the length looked for
                ld      a,b
                ld      b,0
                add     hl,bc
                dec     hl
                ex      de,hl               ; DE = place C
                sub     (hl)
                jr      c,is_none
                inc     a
                ld      c,a                 ; BC = the places left to try
                inc     hl
                ld      a,(hl)
                inc     hl
                ld      h,(hl)
                ld      l,a
                ex      de,hl               ; HL = place C, DE = the characters looked for
is_scan:
                ld      a,(de)
                cpir                        ; the next place with its first character
                jr      nz,is_none
                push    hl
                push    de
                push    bc
                ex      af,af'
                ld      b,a
                ex      af,af'
                jr      is_next
is_cmp:
                ld      a,(de)
                cp      (hl)
                jr      nz,is_differ
                inc     hl
is_next:
                inc     de
                djnz    is_cmp
                pop     bc
                pop     de
                pop     hl                  ; HL = one past the place
                pop     de
                or      a
                sbc     hl,de
                ret
is_differ:
                pop     bc
                pop     de
                pop     hl
                ld      a,b
                or      c
                jr      nz,is_scan
is_none:
                pop     hl
is_zero:
                ld      hl,0
                ret
is_empty:
                ld      l,c
                ld      h,a
                ret

; --- fn_abs: ABS(x) -> |x|, same FACTYP as x ---
; Int path: magnitude; -32768's fits no int16 and is a single (int_pos). Float path: clear FAC's
; sign bit in place (0's is already clear); FACTYP untouched.
fn_abs:
                call    num_only
                jp      p,evabs_float
                ex      de,hl
                call    abs16
                ex      de,hl
                jp      int_pos             ; basic/float-arith.asm
; --- fn_sgn: SGN(x) -> -1/0/+1, always int (FACTYP:=2) ---
fn_sgn:
                call    num_only
                jp      m,evsgn_int
                ld      a,(FAC)             ; a real: 0 for zero, else its sign in bit 7
                ld      d,a
                ld      e,a
evsgn_int:
                ld      a,d
                or      e
                jr      z,evsgn_done
                ld      a,d
                rla
                sbc     a,a
                ld      d,a                 ; $FFFF or 1
                or      1
                ld      e,a
evsgn_done:
                jp      set_factyp2

; --- fn_fix: FIX(x) -> truncate toward 0, same FACTYP as x ---
; Never needs INT's adjustment.
fn_fix:
                call    num_only
                ret     m
                call    dac_dbl
                jp      fp_trunc            ; FACTYP stays the argument's

; CINT, CSNG and CDBL are the conversions themselves (ev_optab): fac_to_int_strict, fac_to_sng, fac_to_dbl.
; CINT truncates toward 0 (CINT(2.9) = 2, CINT(-32768.6) = -32768), as \, MOD, AND and NOT take their operands.
; Evidence: docs/concepts/numbers.md (the strict int16 domain).

                include "basic/math-pow.asm"
; cl_lvtab: the evaluator's precedence code of each binary operator, indexed by
; token - GT_TOKEN ($EE..$FC), read once per operand with an absolute
; `ld hl,cl_lvtab`. The CL_* codes are defined at the climber above.
cl_lvtab:
                db      CL_REL              ; $EE >
                db      CL_REL              ; $EF =
                db      CL_REL              ; $F0 <
                db      CL_ADD              ; $F1 +
                db      CL_ADD              ; $F2 -
                db      CL_MUL              ; $F3 *
                db      CL_MUL              ; $F4 /
                db      CL_POW              ; $F5 ^
                db      CL_AND              ; $F6 AND
                db      CL_OR               ; $F7 OR
                db      CL_XOR              ; $F8 XOR
                db      CL_EQV              ; $F9 EQV
                db      CL_IMP              ; $FA IMP
                db      CL_MOD              ; $FB MOD
                db      CL_IDIV             ; $FC integer division
; fn_max: A = E = the argument, below B; else Illegal function call.
fn_max:
                push    bc
                call    get_byte_arg
                pop     bc
                cp      b
                ret     c
                jp      err_illegal
; $517A: DAC to the type in A (2 integer, 4 single, 8 double), for a disk ROM's MKI$ / MKS$ / MKD$.
; fn_hooks: a function, A = its row, HL = 2 x A, its argument is there; LEFT$, RIGHT$ and MID$ have their first number in E, and it goes in A
fn_hooks:
    IF MODEL_MSX != MODEL_MSXTR
                cp      SQR_TOKEN-LEFTD_TOKEN
                call    nc,H_OKNO           ; on a turbo R it is MSX-MIDI's
    ENDIF
                cp      SGN_TOKEN-LEFTD_TOKEN
                jp      nc,H_FING
                ld      a,e
                jp      H_FING
; del_do: DELETE's work: the text from DE on to HL. First the Ok, on the line there is, then the lines go, as on the references.
del_do:
                push    hl
                push    de
                call    repl_out
    IF DEFINED MSX2_BASIC
                call    txt_mode
                call    prompt_line
    ELSE
                call    prompt
    ENDIF
                pop     de
                pop     hl
                call    prg_cut
                call    prg_changed
                jp      repl_quiet
                ds      $517A - $, $00
                jp      ms_docnv

                include "basic/pubent-getbyt.inc"

; --- ev_f_varptr: VARPTR(<var>) -> address of the variable's value field ---
; Returns the address of the 2-byte value cell in zerobas's own variable table
; (VARTAB), not the reference ROM's variable-area address (a documented divergence,
; PROVENANCE.md): a loader stub that pokes through VARPTR sees a valid, writable
; 16-bit cell.
;
; An unset scalar is `Illegal function call` (measured on the VG-8020 and the CF-3300), so the scalar path
; finds and never allocates. The array-element form is untouched: `VARPTR(A(1))`
; still auto-dims on read, as ev_f_arr and the references do.
ev_f_varptr:
                rst     $10
                rst     $08
                db      '('
                ; A bare `VARPTR` / `VARPTR(` or a non-variable argument is Syntax
                ; error (2) on both references.
                cp      '#'
                jp      z,varptr_chan
                call    is_letter           ; the argument must be a variable name
                jp      nc,err_syntax
                ; VARPTR(A$) must return the string descriptor address ([len][ptr],
                ; entry+3 of the stride-6 string-scalar layout), not a numeric entry.
                call    vnk_paren           ; BC = the name, HL past it; Z: `(` follows
                jr      z,vptr_arr          ; an element, made by reading it as in a plain expression
                push    hl
                call    var_find_typed      ; FIND, never allocate. NC = not set
                ex      de,hl               ; DE = the value-field address
                pop     hl
                jr      nc,vptr_unset       ; unset -> Illegal function call
vptr_close:
                call    set_factyp2         ; the name or a subscript has left its own type in FACTYP
                rst     $08                 ; without its `)` a Syntax error
                db      ')'
                ret
vptr_arr:
                ; HL is still the cursor at '(' (nothing since var_name_key has touched
                ; it), BC = key.
                push    bc                  ; a word as the references hold: FRE(0) in a subscript counts the stack
                call    ary_op0_vt          ; HL = cursor past ')', DE = elem addr; a bad
                                            ; subscript raises (subscript out of range,
                                            ; illegal function call, syntax error)
                pop     bc
                jr      vptr_close
vptr_unset:
                ; Unset scalar: the reference answers Illegal function call.
                ; Evidence: docs/spec-basic-evferr.md §7.
                ; The closing ')' is checked first: `A=VARPTR(B` with B unset is ERR 2
                ; on both references, which resolve the scalar only once the form is
                ; known to be well formed. The array arm differs on purpose: its
                ; out-of-range subscript is evaluated while parsing, so
                ; `DIM Z(2):A=VARPTR(Z(9)` is ERR 9 and outranks the missing ')'.
                call    vptr_close
                jp      err_illegal

; nf_carry -- the rounding of a number's text (basic/numtext.asm): 9.99 has become 10.
nf_carry:
                ld      hl,FO_DIG
                ld      (hl),1
                ld      e,1
                ld      a,(NF_FORM)
                rra
                jr      c,nf_carryexp
                inc     d
                jp      nf_write
nf_carryexp:
                ld      hl,NF_EXP
                inc     (hl)
                jp      nf_write                ; basic/numwrite.asm


