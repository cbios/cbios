; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; kwtable.inc — the keyword -> token crunch table (extracted from interp.asm).
; ===========================================================================
; Clean-room: the tokens are ORACLE-SOURCED, not lifted -- each was read off a
; live VG-8020 by crunching the keyword and observing the bytes the machine
; stored (probes/basic/basic_probe_crunch.py, byte-identity verified). The
; table's layout is this project's own. Nothing here is derived from a
; disassembly or byte-copy of any reference ROM. Basis: basic/PROVENANCE.md.
; ===========================================================================
; Entry layout: [klen][UPPERCASE chars][tlen][token...], terminated by a 0 length byte.
; Tokens are oracle-sourced (spec-tokenise.md, spec-tokens-statements.md). PEEK is a
; two-byte function token ($FF $97).
;
; tools/gen_kwtable.py makes basic/kwpack.inc from this list, the packed table the main ROM holds. match_kw and kw_text
; (basic/keyword.asm) read that both ways, so one entry here serves a typed line and LIST.
;
; match_kw compares the whole table keyword against the input and takes the first entry
; that matches: no longest-match, no word-boundary check. Table order is therefore free
; except where one keyword is a prefix of another; those entries must come longer first
; (DEFINT/DEF, ERROR/ERR, LOCATE/LOC, see the notes at each).
; ===========================================================================
kwtable:
                db      5,"BLOAD",1,BLOAD_TOKEN
                ; BSAVE, SAVE: tokens locked to the VG-8020 (MSX2 TH Table 2.20). match_kw anchors at
                ; the current input position, so SAVE never matches inside "BSAVE" and order is free.
                db      5,"BSAVE",1,BSAVE_TOKEN
                db      4,"SAVE",1,SAVE_TOKEN
                ; FILES (list the directory): $B7, VG-8020 (MSX2 TH Table 2.20).
                db      5,"FILES",1,FILES_TOKEN
                ; LFILES, FILES' printer twin (docs/spec-basic-lfiles.md): $BB, VG-8020. "LFILES" contains "FILES" and sits after it;
                ; that is harmless because match_kw is not a substring search: at the 'L' the FILES entry
                ; does not match and the scan goes on to this one. Without this entry LFILES crunches as
                ; the variable `L` plus the FILES token.
                ;
                ; LFILES does not arm line-number mode (its argument is a quoted filespec), so it needs
                ; no branch_lineno arm.
                db      6,"LFILES",1,LFILES_TOKEN
                ; MERGE (merge an ASCII program from disk): $B6, VG-8020 (MSX2 TH Table 2.20).
                db      5,"MERGE",1,MERGE_TOKEN
                ; Sequential file-channel verbs, VG-8020 tokens (MSX2 TH Table 2.20): OPEN $B0,
                ; INPUT $85, LINE $AF, CLOSE $B4.
                db      4,"OPEN",1,OPEN_TOKEN
                db      5,"INPUT",1,INPUT_TOKEN
                db      4,"LINE",1,LINE_TOKEN
                db      5,"CLOSE",1,CLOSE_TOKEN
                ; PUT is the random-access PUT statement; it is also OUTPUT's second half (OUT+PUT).
                ; FIELD/LSET/RSET (random-access records): $B1/$B8/$B9 on the VG-8020.
                db      3,"PUT",1,PUT_TOKEN
                db      3,"GET",1,GET_TOKEN
                db      5,"FIELD",1,FIELD_TOKEN
                db      4,"LSET",1,LSET_TOKEN
                db      4,"RSET",1,RSET_TOKEN
                ; File-info functions, $FF-prefixed: EOF $FF $AB, LOF $FF $AD, DSKF $FF $A6.
                db      3,"EOF",2,PEEK_PREFIX,EOF_TOKEN
                db      3,"LOF",2,PEEK_PREFIX,LOF_TOKEN
                db      4,"DSKF",2,PEEK_PREFIX,DSKF_TOKEN
                ; Direct sector access: single-byte tokens, measured from the VG-8020's own program
                ; text (`A$=DSKI$(0,7):DSKO$ 0,7` crunches to 41 24 EF EA 28 .. 3A D1 20 ..). Neither is
                ; a prefix of another entry.
                db      5,"DSKI$",1,DSKI_TOKEN               ; $EA, function only
                db      5,"DSKO$",1,DSKO_TOKEN               ; $D1, statement only
                db      4,"COPY",1,COPY_TOKEN                ; $D6 (oracle crunch), prefixes nothing longer
                ; Random-access conversions: $FF-prefixed function tokens, VG-8020. The '$' is part of
                ; the keyword (MKI$ returns a string); CVI returns a number.
                db      4,"MKI$",2,PEEK_PREFIX,MKI_TOKEN
                db      3,"CVI",2,PEEK_PREFIX,CVI_TOKEN
                ; The float siblings MKS$/MKD$/CVS/CVD. Without entries `MKS$(1.5)` is not tokenised
                ; as a keyword and parses as the string array `MKS$(1)`.
                db      4,"MKS$",2,PEEK_PREFIX,MKS_TOKEN
                db      4,"MKD$",2,PEEK_PREFIX,MKD_TOKEN
                db      3,"CVS",2,PEEK_PREFIX,CVS_TOKEN
                db      3,"CVD",2,PEEK_PREFIX,CVD_TOKEN
                ; KILL (delete), NAME (rename): $D4 / $D3, VG-8020 (MSX2 TH Table 2.20).
                db      4,"KILL",1,KILL_TOKEN
                db      4,"NAME",1,NAME_TOKEN
                ; SET / IPL / CMD are reserved words in plain MSX BASIC (the diskless VG-8020 reserves
                ; them too, measured), so they belong in the base table, not behind a disk switch. The
                ; statement is the hook an extension takes, Illegal function call without one. SET cannot shadow
                ; LSET/RSET/PSET/PRESET because the match starts at the current text position, which for
                ; those is L, R or P.
                db      3,"SET",1,SET_TOKEN
                db      3,"IPL",1,IPL_TOKEN
                db      3,"CMD",1,CMD_TOKEN
                ; ATTR$ is the same class but a function: its handler is an `ev_f` arm, not a
                ; stmt_table row.
                db      5,"ATTR$",1,ATTR_TOKEN
                ; MAXFILES = MAX ($CD) + FILES ($B7): two reserved words, like OUTPUT = OUT+PUT. Only
                ; MAX is added; the tokeniser crunches "MAXFILES" to $CD $B7 by matching MAX then FILES.
                db      3,"MAX",1,MAX_TOKEN
                ; CSAVE: $9A, single-byte statement token (VG-8020, MSX2 TH Table 2.20); the filename
                ; stays verbatim ASCII.
                db      5,"CSAVE",1,CSAVE_TOKEN
                ; Cassette load keywords (VG-8020, MSX2 TH Table 2.20).
                db      5,"CLOAD",1,CLOAD_TOKEN
                db      4,"LOAD",1,LOAD_TOKEN
                db      4,"POKE",1,POKE_TOKEN
                db      4,"PEEK",2,PEEK_PREFIX,PEEK_TOKEN
                db      3,"REM",1,REM_TOKEN
                ; Control flow (spec-controlflow.md; MSX2 TH Table 2.20).
                db      4,"GOTO",1,GOTO_TOKEN
                ; `GO TO` with exactly one space is GOTO's token on the VG-8020 (a typed `10 GO TO 20`
                ; stores $89 then the space, also after THEN); two spaces, `GO SUB` and a bare `GO` are
                ; Syntax errors there. Must stay after "GOTO" so LIST's scan (kw_text) finds
                ; GOTO's own name first.
                ; Evidence: probes/basic/spec/kgosub.py.
                db      5,"GO TO",1,GOTO_TOKEN
                db      5,"GOSUB",1,GOSUB_TOKEN
                db      6,"RETURN",1,RETURN_TOKEN
                db      2,"IF",1,IF_TOKEN
                db      4,"THEN",1,THEN_TOKEN
                db      4,"ELSE",2,COLON,ELSE_TOKEN
                db      3,"FOR",1,FOR_TOKEN
                db      2,"TO",1,TO_TOKEN
                db      4,"STEP",1,STEP_TOKEN
                db      4,"NEXT",1,NEXT_TOKEN
                db      4,"DATA",1,DATA_TOKEN
                db      4,"READ",1,READ_TOKEN
                db      7,"RESTORE",1,RESTORE_TOKEN
                db      3,"RUN",1,RUN_TOKEN
                db      3,"NEW",1,NEW_TOKEN
                db      3,"END",1,END_TOKEN
                db      4,"STOP",1,STOP_TOKEN
                db      2,"ON",1,ON_TOKEN
                ; CONT: $99, VG-8020 (MSX2 TH Table 2.20).
                db      4,"CONT",1,CONT_TOKEN
                db      5,"PRINT",1,PRINT_TOKEN
                db      5,"USING",1,USING_TOKEN
                db      4,"CALL",1,CALL_TOKEN
                db      3,"LET",1,LET_TOKEN
                ; CLEAR [<strings>][,<himem>] (MSX2 TH Table 2.20).
                db      5,"CLEAR",1,CLEAR_TOKEN
                ; DEF USR / USR + screen verbs (MSX2 TH Table 2.20).
                ;
                ; DEFINT has its own single-byte token, $AC (DEFINT_TOKEN, basic/sysvars.inc), as the
                ; VG-8020: `20 DEFINT 10` crunches to `<AC> <0F><0A>` (docs/lnref-msx1-characterization.md
                ; §4). ex_deftype (basic/usr.asm) serves all four DEF<type> rows and hands the cursor to
                ; the range-list parser, which recovers the type from the
                ; statement token one byte below the cursor; $AB..$AE are contiguous, so it indexes a
                ; 4-byte type-code table directly.
                ;
                ; DEFINT, DEFSTR, DEFSNG and DEFDBL must all precede the plain "DEF" row. match_kw takes
                ; the first match, so "DEF" tried first would match the first 3 characters of
                ; "DEFINT A-Z", emit DEF_TOKEN and leave "INT A-Z" to be mis-tokenised through the INT
                ; function keyword ($FF $85).
                ;
                ; DEFSNG/DEFDBL/DEFSTR do not collide that way (there is no bare SNG/DBL/STR keyword: CSNG
                ; and CDBL need a leading 'C', STR$ a trailing '$'). Their rows are there for the argument
                ; bytes: letters copied after a bare "DEF" are name letters, so the name goes on and the
                ; tokeniser is still inside an identifier when it reaches what follows. A whole-word row
                ; leaves no name open (todo-staleness-sweep-2026-08.md §4.11).
                db      6,"DEFINT",1,DEFINT_TOKEN
                ; DEFSTR/DEFSNG/DEFDBL: $AB/$AD/$AE, VG-8020 (docs/lnref-msx1-characterization.md
                ; §4). Without rows `20 DEFSTR 10` stored its argument as ASCII "10" (31 30), because the
                ; copied S,T,R kept the name open; the reference stores the int literal `0f 0a`, as
                ; DEFINT does. One row each fixes both the token byte and the argument behind it.
                db      6,"DEFSTR",1,DEFSTR_TOKEN
                db      6,"DEFSNG",1,DEFSNG_TOKEN
                db      6,"DEFDBL",1,DEFDBL_TOKEN
                db      3,"DEF",1,DEF_TOKEN
                db      3,"USR",1,USR_TOKEN
                ; FN crunches to one token ($DE) with the function name left as plain ASCII behind it,
                ; as USR leaves its number. Position is free: "FN" is a prefix of nothing in this table
                ; and nothing here is a prefix of "FN".
                ; The match runs at every position (no word boundary), so `FNA` crunches $DE 'A' and `AFN`
                ; crunches 'A' $DE, as the VG-8020; that is why FN is a reserved word.
                db      2,"FN",1,FN_TOKEN
                db      4,"LIST",1,LIST_TOKEN
                ; Editor verbs LLIST, DELETE, AUTO, RENUM: tokens from the VG-8020's own crunch emission
                ; (docs/spec-basic-kwgap4.md §2 R-K1, docs/lnref-msx1-characterization.md §4).
                ;
                ; Position is free: none is a prefix of another entry or has one as a prefix (DEF/DELETE
                ; diverge at char 3, REM/RENUM at char 3, LIST/LLIST at char 2). Without the entries the
                ; words were found one or two positions late (DE+LET+E, AU+TO, L+LIST).
                ;
                ; Each also needs its branch_lineno arm: all four arm line-number mode on the reference,
                ; so an entry alone turns `20 DELETE 10` from "no token" into "token, wrong argument".
                db      5,"LLIST",1,LLIST_TOKEN
                db      6,"DELETE",1,DELETE_TOKEN
                db      4,"AUTO",1,AUTO_TOKEN
                db      5,"RENUM",1,RENUM_TOKEN
                ; LPRINT: $9D, VG-8020 (docs/spec-basic-lptverb.md). Without an entry it crunched as a
                ; stray L plus the PRINT token (`L<91>`).
                ;
                ; Unlike the four editor verbs, LPRINT does not arm line-number mode: `20 LPRINT 10`
                ; stores the argument as the numeric literal `<0F><0A>`, not as `$0E,lo,hi`, so it needs
                ; no branch_lineno arm.
                ;
                ; Position is free: the match is full-keyword and LPRINT is no prefix of, nor has as a
                ; prefix, any entry (LPRINT/LPOS diverge at char 3, LPRINT/LLIST at char 2).
                db      6,"LPRINT",1,LPRINT_TOKEN
                db      3,"CLS",1,CLS_TOKEN
                db      6,"SCREEN",1,SCREEN_TOKEN
                db      5,"COLOR",1,COLOR_TOKEN
                db      5,"WIDTH",1,WIDTH_TOKEN
                db      3,"KEY",1,KEY_TOKEN
                db      3,"OFF",1,OFF_TOKEN
                ; Memory / I-O access (VG-8020, MSX2 TH Table 2.20). VPOKE/OUT: single-byte statement
                ; tokens; VPEEK/INP: $FF-prefixed function tokens; VARPTR/BASE: single-byte function
                ; tokens.
                db      5,"VPOKE",1,VPOKE_TOKEN
                db      5,"VPEEK",2,PEEK_PREFIX,VPEEK_TOKEN
                db      4,"WAIT",1,WAIT_TOKEN
                db      3,"OUT",1,OUT_TOKEN
                db      3,"INP",2,PEEK_PREFIX,INP_TOKEN
                db      6,"VARPTR",1,VARPTR_TOKEN
                db      4,"BASE",1,BASE_TOKEN
                ; Logical / bitwise operators and MOD (MSX2 TH Table 2.20).
                db      3,"AND",1,AND_TOKEN
                db      2,"OR",1,OR_TOKEN
                db      3,"XOR",1,XOR_TOKEN
                db      3,"NOT",1,NOT_TOKEN
                db      3,"MOD",1,MOD_TOKEN
                ; EQV/IMP: tokens measured from the VG-8020's own crunch emission. Neither shares a
                ; prefix with an existing keyword, so order is free. EQV does collide with the float
                ; exponent marker: an `E` in front of `Q` (or `L`, for ELSE) is not a marker
                ; (basic/number.asm nr_nopoint, docs/spec-basic-expkw.md).
                db      3,"EQV",1,EQV_TOKEN
                db      3,"IMP",1,IMP_TOKEN
                ; Cursor / PRINT cluster. "TAB(" and "SPC(" carry the '(' inside the keyword, as the
                ; VG-8020 tokenises them; that is why a variable named TAB stays a variable. "POS" shares
                ; no 3-char prefix with an existing entry, and CSRLIN's "CS" lead is not a keyword.
                db      6,"CSRLIN",1,CSRLIN_TOKEN
                db      3,"POS",2,PEEK_PREFIX,POS_TOKEN
                ; LPOS, POS's printer twin: same $FF alphabet and two-byte shape, so it sits here and
                ; not beside LPRINT. LPOS is the function $FF $9C, LPRINT the statement $9D, and $9C is
                ; also OUT_TOKEN in the statement alphabet (basic/sysvars.inc); crossing the two tables
                ; makes each word answer the other's verb.
                ; The entry must exist: without it LPOS crunches as the variable `L` plus the function
                ; `POS`, which is not an error and quietly prints two numbers
                ; (docs/lptverb-msx1-characterization.md §6).
                db      4,"LPOS",2,PEEK_PREFIX,LPOS_TOKEN
                db      4,"TAB(",1,TAB_TOKEN
                db      4,"SPC(",1,SPC_TOKEN
                ; --- string engine ------------------------------------------------
                ; Core string functions, all $FF-prefixed two-byte function tokens. Selector bytes
                ; black-box captured from the VG-8020 crunch and cross-checked against MSX2 TH Table 2.20.
                ; The '$' is part of the keyword for LEFT$/RIGHT$/MID$/STR$/CHR$ (like MKI$). match_kw and
                ; kw_text both read this table, so an entry here wires both the crunch and LIST. None
                ; shares a 2-char prefix with an existing keyword, so order is free.
                db      3,"LEN",2,PEEK_PREFIX,LEN_TOKEN      ; $FF $92
                db      5,"LEFT$",2,PEEK_PREFIX,LEFTD_TOKEN  ; $FF $81
                db      6,"RIGHT$",2,PEEK_PREFIX,RIGHTD_TOKEN; $FF $82
                db      4,"MID$",2,PEEK_PREFIX,MIDD_TOKEN    ; $FF $83
                db      4,"STR$",2,PEEK_PREFIX,STRD_TOKEN    ; $FF $93
                db      3,"VAL",2,PEEK_PREFIX,VAL_TOKEN      ; $FF $94
                db      3,"ASC",2,PEEK_PREFIX,ASC_TOKEN      ; $FF $95
                db      4,"CHR$",2,PEEK_PREFIX,CHRD_TOKEN    ; $FF $96
                ; --- string functions --------------------------------------------
                ; HEX$/OCT$/SPACE$: $FF-prefixed, same shape as the verbs above. STRING$/INSTR:
                ; single-byte reserved-word tokens ($E3/$E5), not $FF-prefixed. All five locked to the
                ; VG-8020 crunch and MSX2 TH Table 2.20. match_kw compares the full keyword, so "STRING$"
                ; never matches the "STR$" entry (or vice versa).
                db      4,"HEX$",2,PEEK_PREFIX,HEXD_TOKEN    ; $FF $9B
                db      4,"OCT$",2,PEEK_PREFIX,OCTD_TOKEN    ; $FF $9A
                ; BIN$ / FRE: tokens measured off the VG-8020's own crunch output
                ; (docs/kwsweep-msx1-coverage.md). FRE takes an argument of either type.
                db      4,"BIN$",2,PEEK_PREFIX,BIND_TOKEN    ; $FF $9D
                db      3,"FRE",2,PEEK_PREFIX,FRE_TOKEN      ; $FF $8F
                db      6,"SPACE$",2,PEEK_PREFIX,SPACED_TOKEN; $FF $99
                db      7,"STRING$",1,STRING_TOKEN           ; $E3
                db      5,"INSTR",1,INSTR_TOKEN               ; $E5
                ; --- INKEY$ -------------------------------------------------------
                ; Single-byte token ($EC) with the '$' part of the keyword (VG-8020 capture:
                ; `a$=inkey$` -> 41 24 EF EC, no separate $24; `print inkey$` -> 91 20 EC). No keyword is
                ; a prefix of "INKEY$" (INPUT/INSTR diverge at char 3). kw_text gives $EC as
                ; "INKEY$" for LIST.
                db      6,"INKEY$",1,INKEY_TOKEN              ; $EC
                ; --- math functions -----------------------------------------------
                ; docs/spec-basic-math-pack.md §9.3. ABS/SGN/INT/FIX/CINT/CSNG/CDBL: $FF-prefixed function
                ; tokens in the same contiguous function table as LEN/VAL/HEX$ (MSX2 TH Table 2.20),
                ; black-box captured from the VG-8020 crunch. None shares a keyword prefix with an
                ; existing entry (INT/INPUT/INSTR/INKEY$ and CINT/CSNG/CDBL vs CVI/CLS diverge by the 2nd
                ; char).
                db      3,"ABS",2,PEEK_PREFIX,ABS_TOKEN        ; $FF $86
                db      3,"SGN",2,PEEK_PREFIX,SGN_TOKEN        ; $FF $84
                db      3,"INT",2,PEEK_PREFIX,INT_TOKEN        ; $FF $85
                db      3,"FIX",2,PEEK_PREFIX,FIX_TOKEN        ; $FF $A1
                db      4,"CINT",2,PEEK_PREFIX,CINT_TOKEN      ; $FF $9E
                db      4,"CSNG",2,PEEK_PREFIX,CSNG_TOKEN      ; $FF $9F
                db      4,"CDBL",2,PEEK_PREFIX,CDBL_TOKEN      ; $FF $A0
                ; --- SQR ----------------------------------------------------
                ; docs/spec-basic-math-pack.md §10.1. $FF-prefixed function token, MSX2 TH Table 2.20,
                ; black-box captured from the VG-8020 crunch. No prefix collision.
                db      3,"SQR",2,PEEK_PREFIX,SQR_TOKEN         ; $FF $87
                ; --- ATN ----------------------------------------------------
                ; docs/mathpack.md §2. $FF-prefixed function token, MSX2 TH
                ; Table 2.20, black-box captured from the VG-8020 crunch. No prefix collision.
                db      3,"ATN",2,PEEK_PREFIX,ATN_TOKEN         ; $FF $8E
                ; --- EXP / LOG ----------------------------------------------
                ; docs/mathpack.md §2. $FF-prefixed function tokens, MSX2 TH
                ; Table 2.20, black-box captured from the VG-8020 crunch. No prefix collision.
                db      3,"EXP",2,PEEK_PREFIX,EXP_TOKEN         ; $FF $8B
                db      3,"LOG",2,PEEK_PREFIX,LOG_TOKEN         ; $FF $8A
                ; --- SIN / COS / TAN ----------------------------------------
                ; docs/mathpack.md §2. $FF-prefixed function tokens, MSX2 TH
                ; Table 2.20, black-box captured from the VG-8020 crunch. No prefix collision.
                db      3,"SIN",2,PEEK_PREFIX,SIN_TOKEN         ; $FF $89
                db      3,"COS",2,PEEK_PREFIX,COS_TOKEN         ; $FF $8C
                db      3,"TAN",2,PEEK_PREFIX,TAN_TOKEN         ; $FF $8D
                ; --- RND ----------------------------------------------------
                ; docs/mathpack.md §2. $FF-prefixed function token, MSX2 TH
                ; Table 2.20, black-box captured from the VG-8020 crunch. No prefix collision.
                db      3,"RND",2,PEEK_PREFIX,RND_TOKEN         ; $FF $88
                ; --- DIM ------------------------------------------------------
                ; docs/archive/spec-basic-arrays.md §5. Single-byte statement token ($86, not $FF-prefixed),
                ; black-box VG-8020 crunch capture + MSX2 TH Table 2.20. No prefix collision.
                db      3,"DIM",1,DIM_TOKEN                     ; $86
                ; --- ERASE ----------------------------------------------------
                ; docs/spec-basic-arrays-slice2-erase.md §2. Single-byte statement token ($A5, not
                ; $FF-prefixed), black-box VG-8020 crunch capture + MSX2 TH Table 2.20. No prefix
                ; collision.
                db      5,"ERASE",1,ERASE_TOKEN                 ; $A5
                ; --- ERROR / ERR / ERL ----------------------------------------
                ; docs/spec-basic-error-handling-s2a-packet.md §1. Single-byte tokens, black-box VG-8020
                ; crunch capture + MSX2 TH Table 2.20 cross-check. "ERR" is a prefix of "ERROR" and
                ; match_kw returns the first match, so ERROR's entry must precede ERR's or "ERROR" would
                ; crunch to ERR_TOKEN + verbatim "OR". ERL shares no prefix with either; its position is
                ; free.
                db      5,"ERROR",1,ERROR_TOKEN                 ; $A6 (statement)
                db      3,"ERR",1,ERR_TOKEN                     ; $E2 (value token)
                db      3,"ERL",1,ERL_TOKEN                     ; $E1 (value token)
                ; --- TIME -----------------------------------------------------
                ; docs/spec-basic-time.md §1.1. Single-byte token, black-box VG-8020 crunch capture +
                ; MSX2 TH Table 2.20 cross-check. No prefix collision in either direction, so order is
                ; free. The greedy match is what the VG-8020 does: `A=TIMES` crunches to TIME + verbatim
                ; "S", `A=TIME$` to TIME + "$", `A=ATIME` to "A" + TIME; only a plain `TI` stays a
                ; variable.
                ; Evidence: probes/basic/basic_probe_time.py.
                db      4,"TIME",1,TIME_TOKEN                   ; $CB (factor AND lvalue)
                ; --- RESUME ---------------------------------------------------
                ; docs/spec-basic-error-handling-s2b-packet.md §2. Single-byte statement token ($A7),
                ; black-box VG-8020 crunch capture + MSX2 TH Table 2.20 cross-check. No prefix
                ; collision.
                db      6,"RESUME",1,RESUME_TOKEN                ; $A7
                ; --- SOUND ----------------------------------------------------
                ; docs/spec-basic-audio-play.md. Single-byte statement token ($C4), black-box VG-8020
                ; crunch capture ("sound 1,255" -> C4 20 12 2C 0F FF 00) + MSX2 TH Table 2.20
                ; cross-check. No prefix collision.
                db      5,"SOUND",1,SOUND_TOKEN                  ; $C4
                ; --- PLAY -----------------------------------------------------
                ; docs/spec-basic-audio-play-slice2a.md. Single-byte statement token ($C1, black-box
                ; VG-8020 crunch capture). No prefix collision (PRINT/POKE/PEEK share only "P").
                db      4,"PLAY",1,PLAY_TOKEN                    ; $C1
                ; --- BEEP -----------------------------------------------------
                ; docs/spec-basic-audio-beep.md. Single-byte statement token ($C0, black-box VG-8020
                ; crunch capture), no argument. No prefix collision.
                db      4,"BEEP",1,BEEP_TOKEN                    ; $C0
                ; --- PSET / PRESET / POINT ------------------------------------
                ; docs/spec-basic-graphics-g2.md. PSET/PRESET statement tokens and POINT function token,
                ; single-byte, verified black-box on the VG-8020 (stored-line crunch). PSET and PRESET
                ; differ at the 2nd char (no prefix overlap); POINT shares no full keyword with
                ; POKE/POS/PRINT.
                db      4,"PSET",1,PSET_TOKEN                    ; $C2
                db      6,"PRESET",1,PRESET_TOKEN                ; $C3
                db      5,"POINT",1,POINT_TOKEN                  ; $ED
                ; --- CIRCLE ---------------------------------------------------
                ; docs/spec-basic-graphics-g4.md §7/§11.1. CIRCLE is a new single-byte statement token
                ; (unlike LINE, which reuses LINE=$AF). No prefix collision.
                db      6,"CIRCLE",1,CIRCLE_TOKEN                ; $BC
                ; --- PAINT ----------------------------------------------------
                ; docs/archive/spec-basic-graphics-g5.md §7. PAINT is a new single-byte statement token
                ; (sysvars.inc PAINT_TOKEN=$BF), black-box crunch-pinned. No prefix collision.
                ; Evidence: evidence/g5_paint_notes.md.
                db      5,"PAINT",1,PAINT_TOKEN                  ; $BF
                ; --- DRAW -----------------------------------------------------
                ; docs/spec-basic-graphics-g6.md §3. DRAW is a new single-byte statement token
                ; (sysvars.inc DRAW_TOKEN=$BE), black-box crunch-pinned. No prefix collision.
                ; Evidence: evidence/g6_draw_notes.md.
                db      4,"DRAW",1,DRAW_TOKEN                    ; $BE
                ; --- SPRITE ---------------------------------------------------
                ; docs/spec-basic-graphics-g7.md §1. SPRITE is one reserved word ($C7) behind the whole
                ; sprite surface: `SPRITE$(n)` (the `$` is separate ASCII), `PUT SPRITE`, and
                ; `SPRITE ON|OFF|STOP`. No prefix collision.
                db      6,"SPRITE",1,SPRITE_TOKEN                ; $C7
                ; --- VDP ------------------------------------------------------
                ; docs/spec-basic-graphics-g8.md §2. VDP joins BASE (above) as a single-byte function
                ; token; the assignment form `VDP(n)=v` uses the same token, dispatched as a statement.
                db      3,"VDP",1,VDP_TOKEN                      ; $C8
                ; --- input devices --------------------------------------------
                ; docs/spec-basic-input-devices.md §3. Two-byte $FF-prefixed function tokens, same row
                ; shape as EOF/LOF/DSKF above. No prefix collision with an existing keyword (STICK/STRIG
                ; share only "ST" with each other and with STEP/STOP/STR$).
                db      5,"STICK",2,PEEK_PREFIX,STICK_TOKEN      ; $FF $A2
                db      5,"STRIG",2,PEEK_PREFIX,STRIG_TOKEN      ; $FF $A3
                db      3,"PDL",2,PEEK_PREFIX,PDL_TOKEN          ; $FF $A4
                db      3,"PAD",2,PEEK_PREFIX,PAD_TOKEN          ; $FF $A5
                ; --- the missing class (docs/spec-basic-missing-class.md §3.1) ---
                ; Three of these collide by value with the $FF-prefixed STICK/STRIG/PDL rows above
                ; ($A2/$A3/$A4 in a different namespace). That is correct and measured. The crunch
                ; direction is safe: match_kw compares the full keyword and these share no prefix with
                ; anything (MOTOR vs MERGE/MID$/MKI$/MAX, LOCATE vs LOF/LSET/LINE; TRON/TROFF only with
                ; each other, and taking the first full match makes that pair order-free). It is the
                ; LIST that has to keep the namespaces apart.
                db      6,"LOCATE",1,LOCATE_TOKEN                ; $D8
                db      3,"LOC",2,PEEK_PREFIX,LOC_TOKEN    ; $FF $AC
                                                    ; LOC goes after LOCATE, never before: match_kw takes the first prefix match, and
                                                    ; "LOC" ahead of "LOCATE" crunched LOCATE as LOC+ATE.
                db      4,"FPOS",2,PEEK_PREFIX,FPOS_TOKEN  ; $FF $A7
                db      4,"SWAP",1,SWAP_TOKEN                    ; $A4
                db      5,"TROFF",1,TROFF_TOKEN                  ; $A3
                db      4,"TRON",1,TRON_TOKEN                    ; $A2
                db      5,"MOTOR",1,MOTOR_TOKEN                  ; $CE
                db      0
