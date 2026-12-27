; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
;
; mschan-in.inc -- a byte from a disk's or a cartridge's file (file_unget, basic/fileitem.asm, gives one back). Included by basic/field.asm, in the pad
; in front of a pin.
; CLEAN-ROOM: own code; the hooks' registers and frames are this project's measurements
; (docs/archive/disk/disk-basic-hooks.md), the cells' addresses the MSX2 Technical Handbook's.

din_inds:
                push    hl
                push    de
                push    bc
                call    H_INDS
                jp      err_illegal          ; nobody there
