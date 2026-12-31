; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; play.asm -- the PLAY(n) function (ev_f_play, true while the voices asked about sound). The PLAY statement is in
; basic/mcl.asm; its music is played by C-BIOS's player (cbios/src/player.asm).
;
; CLEAN-ROOM: own code, from black-box measurements (docs/spec-basic-playfn.md). No disassembly.

pl_fn_mask:
                db      $FF                 ; n=0 -> ANY voice, or a player of an extension (bit 7)
                db      1,2,4               ; n=1..3 -> voice A/B/C
