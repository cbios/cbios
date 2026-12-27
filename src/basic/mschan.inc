; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
;
; mschan.inc -- main's calls of MS-BASIC's channel hooks for a disk file (OPEN's H.NOFO and H.NULO), and the file
; ms_blk, the file block lookup, is in basic/nisrc.inc. Included by basic/files.asm.
; CLEAN-ROOM: own code; the hooks' registers and frames are this project's measurements
; (docs/archive/disk/disk-basic-hooks.md), the cells' addresses the MSX2 Technical Handbook's.

ms_blkptr:                                  ; PTRFIL := HL = file A's block; A = its mode, Z = closed
                call    ms_blk
                ld      (PTRFIL),hl
                ret

