; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; aliases-early.inc -- label ALIASES that must be defined before any use.
; ===========================================================================
; Clean-room: own code. The `equ` lines here were moved verbatim from the files each
; comment names; nothing here is derived from a disassembly or byte-copy of any
; reference ROM. Basis: basic/PROVENANCE.md.
; ===========================================================================
; pasmo 0.5.3 (the Debian / Ubuntu version) assembles in two passes and evaluates
; an alias `X equ lbl` in pass 1, before `lbl` exists, so it is 0 then. In pass 2
; every use of X above its equ line still reads that 0, and 0.5.3 silently built a
; main ROM with 13 jump and pointer operands of $0000. pasmo 0.5.5 resolves it. So these aliases are included
; right after sysvars.inc, above every use. (Plain forward references to labels are
; fine on both versions; only an alias of a label defined later bites.)
; A new alias used above its own definition needs the same treatment; the CI build
; with pasmo 0.5.3, checked against the committed images, catches one that does not.
; Each comment names the file the alias came from.
; ===========================================================================
; (eoi_err5, ON INTERVAL=0's ERR 5, is not here either: basic/trapstmt.asm
; jumps to err_illegal itself.)
                                ; (from basic/interp.asm)
                                ; (from basic/graphics.asm)
; (strig_illegal, STRIG(n) / KEY(n)'s ERR 5, is not here either.)
