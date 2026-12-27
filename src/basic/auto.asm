; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; auto.asm -- AUTO [<first>][,[<step>]].
;
; CLEAN-ROOM: original code from docs/spec-basic-editverb.md and evidence/autocells_probe.out. No disassembly.

; AUTO is a state of the prompt: from here on it writes the numbers (auto_num, basic/program.asm). `AUTO` alone starts at 10, `AUTO ,5`
; at 0; a comma without a step keeps the last one.
ex_auto:
                ld      de,0
                call    prg_num
                push    de                  ; [first]
                push    af
                cp      ','
                jr      z,exa_step
                ld      de,10
                pop     af
                pop     bc
                jr      c,exa_set
                ld      c,e
                jr      exa_set
exa_step:
                pop     af
                ld      de,(AUTINC)
                call    prg_next
                pop     bc
exa_set:
                call    prg_step
                ld      (AUTLIN),bc
                ld      (AUTINC),de
                ld      a,' '
                ld      (AUTFLG),a
                jp      repl_quiet          ; no prompt
