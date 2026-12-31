; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
;
; nisrc.inc -- the lookup of a file's block: ms_blk and ms_get. Included by basic/files.asm.
; CLEAN-ROOM: own code.

; ms_blk -- HL = file A's block, the word at (FILTAB) + 2*A, as MS-BASIC finds it; A = the mode byte at it,
; flags `and a`'s. BC kept. MS-BASIC's $6A6D contract (basic/files.asm ms_filidx).
ms_blk:
                push    bc
                ld      l,a
                ld      h,0
                add     hl,hl
                ld      bc,(FILTAB)
                add     hl,bc
                ld      a,(hl)
                inc     hl
                ld      h,(hl)
                ld      l,a
                pop     bc
                ld      a,(hl)
                and     a
                ret

; ms_get -- ms_blk for a file that is about to be used, as on the references: an open one on a drive goes through H.GETP, with the
; block under the return word: a disk ROM drops both and returns to our caller, HL = the block, A = the mode, CF clear. Any other
; device: the same with CF set. DE = 4.
; Evidence: disk/docs/hooks/H.GETP.md, evidence/hooksweep.py.
ms_get:
                call    ms_blk
                ret     z
                push    hl
                ld      de,4
                add     hl,de
                ld      a,(hl)
                cp      9
                call    c,H_GETP
                pop     hl
                ld      a,(hl)
                or      a
                scf
                ret
