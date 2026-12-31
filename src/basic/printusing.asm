; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; printusing.asm -- PRINT USING format$; value [;|, value]... [;|,]
;
; CLEAN-ROOM: own design from the public language reference and black-box measurement: evidence/pufout_probe.out (what each format
; gives the number's writer), evidence/usingmany_probe.out, probes/basic/basic_probe_pusing.py.
;
; The format is read from left to right. What is no field is printed as it stands; a field takes the next value:
;   # . , + - ** $$ **$ ^^^^     a number: pu_number makes num_fmt's format byte and counts of it (basic/numtext.asm)
;   !                            the string's first character
;   \  \                         as many characters as this is long, blanks between the two
;   &                            the whole string
; With values left the format starts again. Without, the text up to the next field is still printed. A format without a field is an
; Illegal function call, after its text; no value at all is a Missing operand. PRINT and LPRINT come here, and PRINT# with its file
; in PTRFIL.
;
; On the stack while the format is read: the format's descriptor, the state, the token cursor. A value can move strings, so the
; place in the format is what is left of it (B), counted back from its end.
; The state: 0 no value yet, 1 the values are over, 2 a separator behind the last one.

; A Japanese machine has its own three characters: & around a field, @ for the whole string, and the yen sign (the code of \ elsewhere)
; for the currency (evidence/usingregion.out).
    IF LOCALE_BASIC = LOCAL_BASIC_JP
PU_FIELD        equ     '&'
PU_WHOLE        equ     '@'
PU_CURRENCY     equ     $5C
    ELSE
PU_FIELD        equ     $5C
PU_WHOLE        equ     '&'
PU_CURRENCY     equ     '$'
    ENDIF

