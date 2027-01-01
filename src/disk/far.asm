; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
; Part of zerobas-disk, included in parts, FAR_PART, where the ROM has room (build with `pasmo -I disk`).
; The drives C: and D: of a later disk ROM, which leaves its drives and slot in DRVTBL ($FB21) and its parameter blocks
; in DPBLIST ($F355) at its INIT: this ROM keeps the file system and calls the other one's driver.
; CLEAN-ROOM: the published entries $4010 / $4013 and what the references hand each other there, black box
; (evidence/fardrive_calls.out, evidence/fardrive_ref.out); own code.

    IF FAR_PART = 0
; drv_aged -- dsk_aged for the selected drive. A later ROM answers it itself (DSKCHG: B = 1 unchanged); it asks for the
; diskette of D: when its one drive holds C:'s. Cy = 1: the disk may have changed. Clobbers all but IX, IY.
drv_aged:
                call    dpb_ptr             ; HL = its DPB, A = the drive
                call    own_drv
                jp      c, dsk_aged
                inc     hl
                ld      c, (hl)             ; the media ID
                dec     hl
                ld      b, 0
                call    dtag_clr            ; that ROM may read into ($F34D) = FAT_MBUF
                push    ix
                ld      ix, $4013
                scf
                call    far_call
                pop     ix
                ret     c
                dec     b
                ret     z
                scf
                ret
; wrseq_rd -- page-1 worker entry $4775: BDOS $14 SEQREAD. SEQWRITE's is $477D; each entry is
; its own branch (no register at entry tells the direction; callwatch, black-box). Reached
; from the RAM kernel with DE = IY = $DA40, and from bdos_entry ($F37D) with the caller's FCB.
; IX = the FCB (DE at entry, kept across the body). SEQREAD positions itself from the FCB on
; every call: srd_pos (kernel.asm) walks to record R = EX * 128 + CR and loads its sector
; unless DBUF_TAG says SECTOR_BUF holds it, so no iterator survives between calls and a call
; in between (FSIZE, SFIRST, another file's read) cannot leave a stale buffer. The size-0
; test is srd_pos's "R x 128 >= size". On a delivered record the write-back is CR / EX :=
; R + 1 (fcb_next) and A = $00; B = 0, as the kernel mirrors H := B,
; L := A. On end of file A = $01 and the FCB is untouched. $F306 is left untouched.
; Evidence: probes/disk/dosl/d3copy.asm, evidence/bdosfcb_run3.out.
wrseq_rd:                                   ; $4775: BDOS $14 SEQREAD
                call    fcb_ix              ; IX = the FCB, its drive
                push    de
                call    srd_pos             ; Cy: end of file (or unreadable): nothing changes
                call    nc, bsr_have        ; the record to the DTA; A = 0, Cy = 0
                pop     ix                  ; IX = the FCB (POP keeps the flags)
                ld      a, 1
                ret     c
                call    fcb_next            ; CR / EX := R + 1
                xor     a                   ; A = $00 delivered
                ld      b, a
                ret
mpd_ret:
                push    af
                call    mpd_scan
                pop     af
                ret
; far_call -- the entry IX of the disk ROM the selected drive belongs to: A = the unit there, interrupts off, Cy, BC, DE, HL
; as they are (DSKFMT: D = the unit, A = the choice given in E); out as it answers, interrupts as they were. IY kept.
far_call:
                push    iy
                ex      af, af'
                call    di_get
                push    af
                ld      a, (DSK_CURDRV)
                call    far_unit
                ld      iyl, a
                ld      a, ixl
                cp      $1C
                jr      nz, fcl_go
                ld      d, iyl              ; DSKFMT: the unit in D, the choice (E) in A
                ld      iyl, e
fcl_go:
                ex      af, af'
                ld      a, iyl
                call    CALSLT
                ex      af, af'
                push    hl
                ld      hl, HOOK_SLOT       ; P1_BLIT gives page 1 back to this ROM again
                ld      (WA_SEG_ROM + 2), hl
                pop     hl
                pop     af
                jp      po, fcl_out
                ei
fcl_out:
                ex      af, af'
                pop     iy
                ret
; ed_find -- reads the target key; A = its distance from the current template position in bytes (1..), 0 and Z when it is
; not in the rest of the template. A graphic character is found by both its bytes, any other key by one. Keeps BC, DE, HL.
ed_find:
                call    innoe_hold
                cp      $01
                call    z, ed_second        ; Cy: a graphic character, A its second byte
                push    bc
                push    hl
                push    de
                ld      c, a
                sbc     a, a
                ld      d, a                ; D = $FF for a graphic character, else 0
                ld      b, 0
ef_lp:
                inc     b
                ld      a, b
                cp      e
                jr      nc, ef_none         ; past the template's end
                inc     hl
                ld      a, (hl)
                cp      c
                jr      nz, ef_lp
                dec     hl
                ld      a, (hl)
                inc     hl
                dec     a                   ; 0: $01 before it
                and     d
                jr      nz, ef_lp
                ld      a, b
                add     a, d                ; the distance of its first byte
                jr      z, ef_lp            ; the current character itself
                db      $06                 ; ld b, n: skips the `xor a` (B is popped)
ef_none:        xor     a
                pop     de
                pop     hl
                pop     bc
                ret
    ENDIF
    IF FAR_PART = 1
; far_unit -- A = a drive: out A = its number within its interface, IYh = that one's slot. BC, DE, HL, IX kept.
far_unit:
                push    hl
                ld      hl, DRVTBL_S
fun_lp:
                cp      (hl)
                jr      c, fun_hit
                sub     (hl)
                inc     hl
                inc     hl
                jr      fun_lp
fun_hit:
                inc     hl
                ld      (WA_SEG_ROM + 2), hl ; $F36E gives page 1 back to that ROM for the call (P1_BLIT's `ld a, (HOOK_SLOT)`)
                ld      h, (hl)
                push    hl
                pop     iy
                pop     hl
                ret
; phyd_ent -- H.PHYD: DSKIO for a drive of the whole machine; C: and D: are a later ROM's.
phyd_ent:
                push    af
                call    own_drv
                jr      nc, phd_far
                pop     af
                jp      DSKIO_ENTRY         ; refuses a drive the machine does not have
phd_far:
                inc     a
                call    dsel_keep           ; selected; what waits for the other drive is written first
                pop     af
                call    inval_wr            ; a write: the FAT image may not be the disk's any more
                jp      fio_regs
; bv_wr -- bld_vram's pass for BSAVE ,S: HL bytes of VRAM into the buffer at DE, then to the file.
bv_wr:
                ld      b,h
                ld      c,l
                pop     hl                  ; the VRAM address
                push    hl
                push    bc
                call    $0059               ; LDIRMV: BC bytes VRAM HL -> DE
                pop     hl
                push    hl
                ld      de,(SAVEND)
                call    wr_blk              ; raises on a failed write
                jp      bv_adv
    ENDIF
    IF FAR_PART = 2
    ENDIF
    IF FAR_PART = 3
    ENDIF
    IF FAR_PART = 4
    ENDIF
    IF FAR_PART = 5
    ENDIF
    IF FAR_PART = 6
; stk_move -- the stack from SP to its top HL goes to end at the top DE. Nothing when that is 256 bytes or more: then HL is
; not its top. Clobbers AF, BC, DE, HL.
; lr_stk -- lr_abs with HIMEM = HL, and the stack goes down with it: it has to stay below STKTOP, which a kernel of MSX-DOS 2
; counts on at H.RUNC when it takes more memory itself.
BOOT_STKTOP     equ     $F0A0               ; STKTOP during the ROM scan, before a disk ROM's claim: every MSX measured
    ENDIF
    IF FAR_PART = 7
    ENDIF
    IF FAR_PART = 8
    ENDIF
    IF FAR_PART = 9
    ENDIF
    IF FAR_PART = 10
    ENDIF
    IF FAR_PART = 11
    ENDIF
    IF FAR_PART = 12
    ENDIF
    IF FAR_PART = 13
    ENDIF
    IF FAR_PART = 14
    ENDIF
    IF FAR_PART = 15
    ENDIF
    IF FAR_PART = 16
    ENDIF
    IF FAR_PART = 17
fch_end:
                ld      hl, HOOK_SLOT
                ld      (WA_SEG_ROM + 2), hl ; as after far_call
                scf
fch_out:
                pop     hl
                ld      (DSK_CURDRV), hl
                ld      a, '2'
                ei
                ret
    ENDIF
