; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; vars.asm -- variable names, typed variable access, and variable reset.
;
; What is here: the variable-name scan (var_name_key reads a name and its type
; suffix into a two-character key plus a type; is_ident_cont); a statement's target and
; its stores (ptr_get, tgt_parse, str_target_parse, inp_store); deftbl_lookup;
; parse_lineno; and the reset (clear_vars).
;
; The variable table's layout and its search are in basic/varfind.asm and basic/varwalk.inc.
;
; Names are significant to two characters (public MSX-BASIC language reference):
; `name0` is the first letter, `name1` the second name char (letter or digit) or 0 for
; a single-char name. Any 3rd+ name characters and a trailing type suffix
; (`% ! # $`) are consumed but do not enter the key, so e.g. `SCORE`, `SC` and `SCX`
; all map to key (`S`,`C`); the type comes from the suffix, else from the per-letter
; DEFtbl.
;
; Clean-room: original code. Variable *semantics* (2
; significant characters, default 0) follow the public MSX-BASIC language
; reference; the table layout is our own choice (see PROVENANCE.md). No
; disassembly.
;
; Numeric variables are typed: a variable's identity is (name0, name1, resolved
; type), the type coming from the suffix (`%` 2 int, `!` 4 single, `#` 8 double)
; or else the per-letter DEFtbl default. `A`, `A%`, `A!`, `A#` are up to 4 distinct
; entries, stored as variable-width entries [name0:1][name1:1][type:1][value: 2/4/8].
; The chain is program text -> scalars -> arrays -> free -> string heap;
; var_find_typed and var_alloc_or_find search and extend it (basic/varfind.asm).

; --- is_ident_cont: skip spaces at (HL), then CF set iff an ident-cont char --
; A cursor scan, not a predicate on A.
;   in:  HL = cursor.
;   out: HL on the first non-space byte, A = that byte, CF set iff it is a
;        letter 'A'..'Z'/'a'..'z' or a digit '0'..'9'.
; A space inside a variable name is insignificant (as on the VG-8020 and CF-3300):
; `AB=7 : PRINT A B` reads the variable AB, `NEXT A B` closes a `FOR AB` loop, and
; `A B$` keys as `AB$`. The skip lives in this one routine so every variable
; reference shares it. The space stays in the stored line; only the parser ignores it
; (docs/spec-basic-namspc.md).
; The character set is unchanged: `.` is not accepted here (the tokeniser and
; executor charsets differ, see PROVENANCE.md), so `B .5` stays a Syntax error.
; skip_spaces is called only on a space or below.
is_ident_cont:
                ld      a,(hl)
                cp      ' '+1
                call    c,skip_spaces       ; A = the first other byte, HL on it
                cp      '0'
                jr      c,iic_letter
                cp      '9'+1
                ret     c
iic_letter:
                jp      is_letter

; --- lineno_read: the line number at HL -> DE; HL behind its last digit, blanks between them passed over. It takes no digit
; that would make it more than 65529 (LINENO_CEIL). BC is kept, A changes.
lineno_read:
                ld      de,0
lnr_next:
                push    hl
                ld      hl,-LINENO_ACC_STOP
                add     hl,de
                pop     hl
                ret     c
                push    hl                  ; its end, if no digit follows
                dec     hl
                rst     $10
                sub     '0'
                cp      10
                jr      nc,lnr_end
                inc     hl
                ex      (sp),hl
                call    de_x10
                pop     hl
                jr      lnr_next
lnr_end:
                pop     hl
                ret

; --- parse_lineno: a stored line's own number -> DE, HL at the line's text. One blank behind the number belongs to it, not behind
; line 0; with nothing but blanks behind it the line has no text. AUTO's `*` is not part of the line either.
parse_lineno:
                call    lineno_read
                push    hl
                call    skipsp_test
                pop     bc
                ret     z                   ; HL on the line's 0
                ld      h,b
                ld      l,c
                ld      a,(AUTFLG)
                cp      '*'
                jp      nz,pl_blank
                cp      (hl)
                jp      nz,pl_blank
                inc     hl
                jp      pl_blank

                include "basic/linerefs.asm"

                include "basic/read.asm"
CIRCLE_PART     defl    1
                include "basic/circle.asm"
; DRAW and PLAY's parts here
    IF NOT DEFINED MSX2_BASIC
MCL_PART        defl    3
                include "basic/mcl.asm"
    ELSE
MCL_PART        defl    26
                include "basic/mcl.asm"
    ENDIF
; var_name_key's first instructions, for the room behind the pin
var_name_key:
                call    H_PTRG
                ld      a,(hl)
                and     $DF                 ; a letter: upper case
                ld      b,a                 ; name0
                jr      vnk_rest
                ds      $4601 - $, $00
newstt:
                jp      newstt_go

; --- var_name_key: parse a variable name at (HL) -> key in BC ---------------
; in:  HL = cursor at the first name char (guaranteed a letter).
; out: B = name0 (upcased), C = name1 (upcased letter / digit, or 0). HL is
;      advanced past the whole name + any type-suffix char. Clobbers A.
; The name may contain spaces at any position; on the no-suffix path HL comes back
; past the name's trailing spaces too (the skip in is_ident_cont runs before
; vnk_more decides the name has ended). Behind a type suffix nothing is skipped, so
; tgt_parse's own skip_spaces is still needed for `A$ (1)`.
; In the crunched stream a name's letters are already upcased and its digits are
; kept verbatim (see the tokeniser's identifier path), so this walks plain ASCII.
vnk_rest:
                inc     hl
                ld      c,0                 ; name1 default (single-char name)
                call    is_ident_cont       ; skips spaces first
                jr      nc,vnk_suffix       ; so `A B` gives name1 = 'B'
                call    upcase              ; a digit stays as it is
                ld      c,a                 ; name1
                inc     hl
vnk_more:
                call    is_ident_cont       ; skip any 3rd+ name chars
                jr      nc,vnk_suffix       ; and spaces between them
                inc     hl
                jr      vnk_more
; vnk_suffix: resolve the type into (VARTYPE) (sysvars.inc). `%` `!` `#` `$` are eaten;
; with no suffix HL stays on the following char.
vnk_suffix:
                ld      a,(hl)
                sub     '!'
                cp      5
                jr      nc,vnk_default
                push    hl
                add     a,low vnk_types
                ld      l,a
                ld      h,high vnk_types
                ld      a,(hl)
                pop     hl
                inc     hl
                or      a
                jr      nz,vnk_type
                dec     hl                  ; a `"` is no suffix
vnk_default:
                call    deftbl_lookup       ; the DEFtbl default for name0 (B); BC, DE and HL kept
vnk_type:
                ld      (VARTYPE),a
                ret
; The types of `!`, `"`, `#`, `$`, `%`. `$` gives what a DEFSTR letter has, so every reader handles both the same way.
    IF (low $) > 251
                ds      256 - (low $), $00
    ENDIF
vnk_types:      db      4,0,8,DEFTBL_STR,2
    IF (high vnk_types) != (high (vnk_types+4))
                db      VNK_TYPES_CROSS_A_PAGE
    ENDIF

                ; CHRGTR ($4666), MS-BASIC's published text walker (MSX2 Technical Handbook, ch.2),
                ; for code outside BASIC. Body: basic/files.asm.
; DRAW and PLAY's parts here
    IF NOT DEFINED MSX2_BASIC
MCL_PART        defl    2
                include "basic/mcl.asm"
    ELSE
MCL_PART        defl    28
                include "basic/mcl.asm"
    ENDIF
                ds      $4666 - $, $00
chrgtr_ent:     jp      chrgtr              ; $4666

; ===========================================================================
; The target of a statement: a variable or an array element, found or made once, before the value is worked out,
; as the references do (evidence/progflow_probe.out: PTRGET comes first in LET, FOR, READ, SWAP, MID$). Its address stays
; good until the store: working out a value makes no variable, and an array it makes goes behind the others.

; --- ptr_get: the variable or array element named at HL, made if it does not exist ---
; in:  HL = the name's first letter.
; out: DE = its value (a string: its descriptor), A = its type, HL past the reference and the blanks behind it.
; Clobbers BC, IX.
ptr_get:
                call    vnk_paren           ; BC = the name, (VARTYPE) = its type; Z: `(` follows
                jr      z,ptg_ary
ptg_scalar:                                 ; FOR's, which takes no element: BC, (VARTYPE) as var_name_key leaves them
                push    hl
                call    var_alloc_or_find
                ex      de,hl
                pop     hl
                jr      ptg_type
ptg_ary:
                call    ary_op0_vt          ; makes the array on its first use
ptg_type:
                ld      a,(VARTYPE)
                ret

; --- tgt_parse: ptr_get for a target that is filled later: (TGT_ADDR) = its value, (VARTYPE) = its type.
tgt_parse:
                call    ptr_get
                ld      (TGT_ADDR),de
                ret

; --- str_target_parse: tgt_parse for a string target; any other is Type mismatch.
str_target_parse:
                call    tgt_parse
                cp      DEFTBL_STR
                ret     z
                jp      err_type

; --- inp_store: the number val_read gave (FACTYP; DE or DAC) into (TGT_ADDR), a target of type (VARTYPE).
inp_store:
                ld      hl,(TGT_ADDR)
                ld      a,(VARTYPE)
                jp      var_store_val

                include "basic/math-consts.inc"

; MS-BASIC's "unsigned HL to single precision" location ($46FF): DAC := HL (0..65535) as a single,
; VALTYP 4. A disk ROM's LOF / LOC (the NMS 1200's) builds a file's size through it (CALBAS).
; Measured on the reference: evidence/AE_nmscalbas_ref.out. IX and ARG are kept, as there: the NMS 1200 calls it
; twice with one IX (CALBAS's address), and its LOF keeps a product in ARG between the two.
                ds      $46FF - $, $00
ms_uhl_ent:                                 ; $46FF
                jp      uhl_sng             ; (basic/float-arith.asm)
; trap_init: reset the whole ZTRAP table + all bookkeeping to zero -- every trap
; OFF, no handler, no pending, counters/gates clear. Called at cold boot (before
; any statement runs) and at RUN, so garbage RAM can never look like a phantom
; armed trap. The first fill clears
; FNKFLG..ONGSBF (TRAPPEND is ONGSBF, $FBD8, just past FNKFLG, 10 B): every KEY(n)
; is OFF after RUN, so FNKFLG must not divert a key. Clobbers A, BC, DE, HL.
trap_init:
                ld      hl,FNKFLG
                ld      bc,TRAPPEND-FNKFLG  ; FNKFLG..ONGSBF (= TRAPPEND), 11 B
                call    ti_fill
                ld      hl,ZTRAP
                ld      bc,ZTRAP_NENT*ZTRAP_ENTSZ-1
                jr      ti_fill
    IF TRAPPEND != FNKFLG+10
                db      TRAP_INIT_ASSUMES_ONGSBF_RIGHT_AFTER_FNKFLG
    ENDIF

; $4756, MS-BASIC's "a number 0..32767" (a disk ROM's OPEN ,LEN=)
KEY_PART        defl    1
                include "basic/key.asm"
; DRAW and PLAY's parts here
    IF NOT DEFINED MSX2_BASIC
MCL_PART        defl    29
                include "basic/mcl.asm"
    ELSE
MCL_PART        defl    6
                include "basic/mcl.asm"
    ENDIF
                ds      $4756 - $, $00
                jp      ms_posint
; --- usr_fcerr: $475A, the published "Illegal function call" entry ----------------
; Every USRTAB vector holds this address at power-on
; (read with PEEK on the VG-8020), so an un-DEF'd USR raises error 5;
; machine code may also call it. Pinned at $475A.
                ds      $475A - $, $00
usr_fcerr:
                jp      err_illegal

; ti_fill -- BC+1 bytes from HL := 0 (trap_init's). Clobbers BC, DE, HL.
ti_fill:
                ld      (hl),0
                ld      d,h
                ld      e,l
                inc     de
                ldir
                ret

; ary_erase: BC = the name, (VARTYPE) = the type. The array goes and the ones after it move down; none by that name
; is Illegal function call. Clobbers A, BC, DE, HL.
ary_erase:
                call    ary_find
                jp      nc,err_illegal
                push    hl
                inc     hl
                inc     hl
                inc     hl
                call    ary_after
                ex      de,hl               ; DE = what follows
                ld      hl,(STREND)
                or      a
                sbc     hl,de
                ld      b,h
                ld      c,l                 ; BC = its length
                ex      de,hl
                pop     de
                ld      a,b
                or      c
                jr      z,arye_end
                ldir
arye_end:
                ld      (STREND),de
                ret

; --- deftbl_lookup: resolve a name's DEFtbl default type ---------------------
; in:  B = upcased name0 letter ('A'..'Z'). out: A = DEFTBL[B-'A'] (2 int / 4
; single / 8 double / DEFTBL_STR string). Preserves BC, DE, HL. The one home of
; the unsuffixed-name -> default-type rule, for var_name_key's no-suffix
; path. B must be a letter.
; DEFTBL's 26 bytes sit in one page (guard below), so only L is computed.
deftbl_lookup:
                push    hl
                ld      h,high DEFTBL
                ld      a,b
                add     a,low DEFTBL - 'A'
                ld      l,a
                ld      a,(hl)
                pop     hl
                ret
                include "basic/linestore.asm"
    IF (high DEFTBL) != (high (DEFTBL+25))
                db      DEFTBL_LOOKUP_ASSUMES_DEFTBL_IN_ONE_PAGE
    ENDIF

; --- string-variable store (own-design; see PROVENANCE.md) -----------------
; String scalars are entries in the same chain as numeric scalars and arrays
; (docs/spec-basic-arrays-slice4c-string-scalar-unification.md §3c).
; The type is part of the name, so `A` and `A$` are independent.

; --- str_get_key: BC = key -> HL = descriptor [len][ptr] ---------------------
; Read-only: op=4 (SCALAR_FIND) never inserts, so a read never creates an unset
; variable. Returns HL -> STR_EMPTY (a len-0 descriptor) on a miss, so the
; caller always has a printable/copyable value. Clobbers A, B, C, D, E, H, L.
str_get_key:
                call    var_find_typed      ; CF and HL = the descriptor, or unset
                ret     c
                ld      hl,STR_EMPTY        ; len-0 descriptor (uninitialised = "")
                ret

; --- clear_vars: empty the numeric AND string tables (called at INIT / RUN) --
; Resets the control-flow frames, event traps, DEFtbl, RND state and string heap.
; The variables go too: it ends in vars_reset.
; Clobbers A, BC, HL.
clear_vars:
                call    H_CLEA
                ; Disarm the event traps too: an armed ON INTERVAL trap does not
                ; fire after CLEAR on the VG-8020. trap_init already runs on cold boot and RUN, so this adds NEW
                ; and CLEAR and is idempotent on the others.
                ; Evidence: evidence/clrarm_probe.py.
                call    trap_init
                ; Evidence: docs/spec-basic-direct-ctrl.md §4.
                ; Empty the FOR and GOSUB frame stacks. There are exactly four
                ; call sites (cold boot in interp.asm init, RUN, NEW, CLEAR) and
                ; the VG-8020 resets on all four: a live direct-mode FOR frame
                ; does not survive NEW or CLEAR but does survive the end of the
                ; typed line. One call empties the whole pool from STKTOP
                ; down, which CLEAR has moved before it comes here
                ; (docs/control-stack.md §1).
                call    ctl_reset           ; HL = 0
                ; CLEAR in direct mode, then CONT, is `Can't CONTINUE` on the
                ; VG-8020 and the CF-3300. Every caller ends the CONT resume
                ; point, so it is dropped here once (NEW keeps its own store
                ; because LOAD reaches new_prog without passing through here).
                ld      (OLDTXT),hl
                ld      hl,DEFTBL           ; reset every letter's default type
                ld      b,26                ; to DOUBLE (8) -- DEFINT/SNG/DBL/STR are
                call    H_LOPD
                ld      a,8                 ; re-established by re-running their statements
cv_deftbl:                                  ; (RUN clears here first, then the program's
                ld      (hl),a              ;  DEF lines run); consulted by var_name_key
                inc     hl                  ;  at every variable reference
                djnz    cv_deftbl
                ld      hl,RND_S0_PACKED    ; RND begins again
                ld      de,RND_SEED
                ld      bc,7
                ldir
                ; ERR and ERL stay: NEW, CLEAR and RUN leave them as the references do.
                ; At the start VARTAB is not set yet; new_prog sets it and comes back to vars_reset.
                jp      vars_reset

; --- RND_S0_PACKED: the RND power-on/reset seed -------------------------------
; (recovered black-box from the VG-8020, §15.1.)
; S0=40649651372358 as 7 bytes of packed BCD (2 digits/byte, MSD-first, the
; nibble convention of arga_pack_fac's FAC-mantissa packing). Pure data, used
; only by clear_vars.
RND_S0_PACKED:  db      $40,$64,$96,$51,$37,$23,$58
