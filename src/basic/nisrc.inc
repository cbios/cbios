; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
;
; nisrc.inc -- the byte source of INPUT #'s item reader (file_item, basic/fileitem.asm); ms_blk, a file's block; and
; DEF USR's usr_setslot (basic/usr.asm), for room. Included by basic/files.asm.
; CLEAN-ROOM: own code.

; ni_take -- A = the file's next byte; CF = the end. Keeps BC and HL.
ni_take:
                push    hl
                push    bc
                call    arl_getbyte
                pop     bc
                pop     hl
                ret
; ms_blk -- HL = file A's block, the word at (FILTAB) + 2*A, as MS-BASIC finds it; A = the mode byte at it,
; flags `and a`'s. BC kept. MS-BASIC's $6A6D contract (basic/files.asm ms_filidx).
ms_blk:
                push    bc
                add     a,a
                ld      c,a
                ld      b,0
                ld      hl,(FILTAB)
                add     hl,bc
                ld      a,(hl)
                inc     hl
                ld      h,(hl)
                ld      l,a
                pop     bc
                ld      a,(hl)
                and     a
                ret

; --- usr_setslot: USRTAB[A] = DE -------------------------------------------
; Clobbers A, HL. (Caller guards the token cursor.)
;
; The index add is 8-bit: the index is 0..9 (usr_index clamps it to the
; digit tokens), so the offset is 0..18, and USRTAB's low byte $9A + 18 = $AC stays
; inside the page. H is left as USRTAB's own (ev_usr has the same sequence). The
; assert below fails the build if USRTAB moves to a low byte above $ED.
    IF (low USRTAB) + 18 > 255
                db      USRTAB_TOO_CLOSE_TO_A_PAGE_END__8BIT_SLOT_INDEX_WOULD_CARRY
    ENDIF
usr_setslot:
                add     a,a                 ; index * 2 (0..18)
                ld      hl,USRTAB
                add     a,l                 ; low byte only -- cannot carry (assert)
                ld      l,a                 ; HL = slot address
                ld      (hl),e
                inc     hl
                ld      (hl),d
                ret
