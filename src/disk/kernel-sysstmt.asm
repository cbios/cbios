; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
; Part of zerobas-disk, included by driver.asm in front of the $461D pin (build with `pasmo -I disk`).
; CLEAN-ROOM: own code; the behaviour is the CF-3300's, measured (disk/kernel-basent.asm hk_system).

; sys_stmt -- CALL SYSTEM, reached from the header's STATEMENT handler (stmt_hdl).
; In: stmt_hdl's frame (text pointer pushed), PROCNM = the name. On a match jumps to the CALL SYSTEM
; body (hsy_end, disk/kernel-basent.asm) with HL = the text after the name; otherwise CF = 1 (not ours).
sys_stmt:
                ld      de,hsy_name         ; "SYSTEM",0
                call    nm_cmp
                jr      z,ss_yes
sh_no:                                      ; (also disk/fat.asm's `pop hl / scf / ret` exit)
                pop     hl
                scf
                ret
ss_yes:
                pop     hl                  ; the text after the name
                jp      hsy_end
