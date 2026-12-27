; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
;
; kernel.asm -- bank 1 of the ROM: the DOS 2 kernel. INIT copies it to a mapper segment; it runs there, in page 0, with its data in page 2.
; Behaviour: the Function Specification 2.20, and kernel 2.20 as measured (evidence/dos2k_devices_220.out, dos2k_map_220_zb.out).

        include "equates.inc"
        include "resident.inc"          ; the addresses of resident.asm, written by build.py
        include "tables.inc"
        include "data.inc"

        org 0
        ret
        ds 0024h - $
        jp enaslt               ; a disk driver may call it: the BIOS is not in page 0 then
        ds 0038h - $
        jp r_int
        ds 0066h - $
        retn
        ds K_BDOS - $
        jp kbdos
        jp allseg_k
        jp freseg_k
        jp kinit
        jp k_prompt
japan:  or a                    ; K_JAPAN. Carry: a Japanese machine
        ret

        include "calls.asm"
        include "mapper.asm"
        include "handles.asm"
        include "device.asm"
        include "path.asm"
        include "dates.asm"
        include "disk.asm"
        include "fat.asm"
        include "dir.asm"
        include "names.asm"
        include "files.asm"
        include "direct.asm"
        include "fcb.asm"
        include "format.asm"
        include "ramdisk.asm"
        include "console.asm"
        include "lineedit.asm"
        include "process.asm"
        include "system.asm"
        include "messages.asm"
kend:
        end
