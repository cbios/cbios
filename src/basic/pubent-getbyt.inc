; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
;
; pubent-getbyt.inc -- GETBYT ($521C), and the CLOSE entries that fill the pad in front of it
; Included at the one source point where the fixed address falls; the code in front of the entry fills its pad.
; CLEAN-ROOM: own code; the entry's address and contract are the MSX2 Technical Handbook's (App. 2).

; ms_close_a -- CLOSE of file A for a disk ROM ($6B24's routine): H.NTFL in BASIC's frame, as fdcc_disk calls it. HL kept: NTFL hands back the word under the block.
ms_close_a:
                push    hl
                call    ms_blkptr
                ld      de,msc0_back
                ex      de,hl
                ex      (sp),hl
                ret     z                   ; not open: nothing to close, and its block says nothing about a device
                ex      de,hl               ; HL = the block, DE = the caller's HL
                call    blk_ext
                ld      a,2
                jp      c,ext_call
                push    de
                push    hl
                ld      a,(hl)              ; the mode
                call    H_NTFL              ; a disk ROM drops this frame and returns to msc0_back
; (ms_close_a sits here for room.)

; GETBYT ($521C), MS-BASIC's "evaluate a byte" (MSX2 Technical Handbook, App. 2), for code outside BASIC: HL =
; the text; out: A = E = the value 0..255, HL past the expression, Z at the statement's end (CHRGTR's flags for
; the character at HL). Out of range: Illegal function call.
                include "basic/linerange.asm"
; $520F, "evaluate an integer": HL = the text; out: DE = the value, -32768..32767, HL past it, A and F as CHRGTR's there.
; The MSX2's sub-ROM calls it. Evidence: evidence/mainentry_probe.out (the same on MSX1).
; ems_bad -- MID$'s position is behind the end of the string to change (ex_mid_stmt): the new text is given back first.
ems_bad:
                call    fn_str
                jp      err_illegal
                ds      $520F - $, $00
                call    eval_int16_checked
                dec     hl
                rst     $10
                ret
dskf_hook:
                call    H_DSKF              ; a disk ROM leaves past our `call`; unclaimed (RETs) it returns:
                jp      err_illegal          ; no disk ROM -> Illegal function call
                ; (The range rule -- 5 for a value that is not a byte, 62 for a byte that is no drive -- lives
                ; with the body, disk/kernel-rdblk.asm hk_dskf.)

                ds      $521B - $, $00
                rst     $10                 ; $521B: past the next character first (a disk ROM's FIELD)
                ds      $521C - $, $00
getbyt_ent:     jp      ms_getbyt           ; fixed address $521C
; CONINT ($521F), GETBYT's second half: DAC -> A = E = a byte 0..255, D = 0, else Illegal function call
; (Overflow past int16). A disk ROM's LOF / LOC (the NMS 1200's) takes the file number through it.
; Measured on the reference: evidence/AE_nmscalbas_ref.out.
                ds      $521F - $, $00
conint_ent:     jp      conint_body         ; fixed address $521F (basic/interp.asm)
