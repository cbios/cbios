; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
; Part of zerobas-disk, included by disk.asm (build with `pasmo -I disk`).
; The sector engine and the BDOS front door: dskio (the $4010 DSKIO entry), the WD2793
; drivers (fdc_*), bdos_entry (hands the function number to bdos_tab in kernel.asm), the
; DTA cells, calbak (the one inter-slot call back into the main ROM's page 1) and
; install_p1blit (the page-1 mover).
; DSKCHG, GETDPB and DSKFMT are elsewhere: dskchg_body and dskfmt_body (kernel.asm),
; getdpb (fat.asm), gdp_ext (runtime.asm).
; CLEAN-ROOM: every constant, address and algorithm here traces to a public source
; or a black-box oracle probe; nothing is derived from disassembly. See zerobas's disk/PROVENANCE.md.

; --- Disk entry-point handlers ---------------------------------------------

; dskio — DSKIO, the sector read / write (the $4010 entry and H.PHYD's target). Contract:
; disk/docs/bios/DSKIO.md; the MSX2 TH interface, PROVENANCE.md §FDC / §DSKIO interface. One
; physical drive: the drive number is not looked at; the media byte sets the seating (below).
dskio:
                push    iy                  ; the transfer's register base (dskio_route); the caller's back at the end
                ; The media byte (C) decides the seating -- bit 0 two sides, bit 1 eight
                ; sectors a track -- as on both references, which read a single-sided disk
                ; past its first tracks. A C below $F8 is not a media ID: our own FAT layer
                ; passes 0 for the mounted disk's (fat_geom_read records it), so the last
                ; one stays.
                push    af                  ; Cy = the direction
                ld      a, c
                cp      $F8
                jr      c, dskio_keep
                ld      (DSK_MEDIA), a
dskio_keep:
                ; One setup for both directions (no `ld` touches the flags); a zero count
                ; leaves by the loop head's own test.
                ld      a, b
                ld      (FDC_CNT), a
                ld      (FDC_LSEC), de
                ld      (FDC_DEST), hl
                call    dbt_clr         ; any transfer invalidates the sequential-read data-buffer tag
                                        ; (A is dead until the pop)
                ld      a, h
                add     a, a            ; NC: the buffer starts below $8000
                call    nc, xb_inst     ; the transfer block to XFER when the page-2 window opens
                pop     af              ; Cy = the direction
                jr      c, dskio_write
                ; --- read path ---
dskio_next:
                call    dskio_head      ; count 0: leaves DSKIO; else C/D/E = CHS, HL = dest
                call    dskio_route     ; IY; Cy: through FAT_MBUF
                jr      nc, dskio_rd
                call    fdc_read_phys   ; into FAT_MBUF
                jr      c, dr_err
                ld      hl, FAT_MBUF
                ld      de, (P1_DEST)
                ld      bc, 512
                call    P1_BLIT         ; to the buffer, page 1 RAM
                jr      dr_bump
dskio_rd:
                call    fdc_read_phys
                jr      c, dr_err
dr_bump:
                call    dskio_next_hl   ; HL = the buffer + 512; advance for the next sector
                jr      dskio_next
; dskio_head -- the loop head for both directions. Count left: C = sector, D = track,
; E = side (lsec_chs), HL = FDC_DEST, return. Count 0: drops the loop's return and leaves
; DSKIO through dskio_err with A = 0 and F from `or a` on 0 (Z, NC, PE); FDC_CNT = 0
; gives B = 0.
dskio_head:
                ld      a, (FDC_CNT)
                or      a
                jr      z, dh_none
                ld      hl, (FDC_LSEC)
                call    lsec_chs        ; C = sector, D = track, E = side
                ld      hl, (FDC_DEST)  ; (the track >= 80 test is the read path's)
                ret
; dr_err -- a failed READ: record not found (8) answers 2 (NOT READY), as the CF-3300's DSKIO does for a sector
; missing from its track, IDs of another cylinder and a cylinder past the disk (sectors 1440 / 2000 of a 720 KB
; disk); every other code as the FDC gave it. A WRITE keeps 8, as there. Cy set on the way out.
; Evidence: disk/docs/bios/DSKIO.md, scratchpad/AE_dskiocyl1.out.
dr_err:
                cp      8
                scf
                jr      nz, dskio_err
                ld      a, 2            ; NOT READY (Cy kept)
                jr      dskio_err
dh_none:
                inc     sp
                inc     sp              ; drop the loop's return (flags kept): DSKIO ends
dskio_err:
                push    af              ; save error code + carry
                ld      a, MOTOR_FRAMES ; the motor goes off MOTOR_FRAMES interrupts on (ms_timi)
                ld      (MOTOR_CNT), a
                ld      a, (FDC_CNT)
                ld      b, a            ; B = sectors not transferred
                pop     af
                pop     iy
                ret                     ; Cy still set, A = error code (dh_none: A = 0, NC)
; --- write path -------------------------------------------------------------
; Mirrors the read loop: each logical sector -> CHS via lsec_chs, then fdc_write_phys.
; Entered from dskio's shared setup, Cy = 1.
dskio_write:
                call    dskio_head      ; count 0: leaves DSKIO; else C/D/E = CHS, HL = dest
                call    dskio_route     ; IY; Cy: through FAT_MBUF
                jr      nc, dw_go
                ld      de, FAT_MBUF
                ld      bc, 512
                call    P1_BLIT         ; the source to FAT_MBUF, page 1 RAM
                call    dskio_head      ; C / D / E again; HL = FAT_MBUF
dw_go:
                call    fdc_write_phys
                jr      c, dskio_err
                call    dskio_verify    ; VERIFY on: the sector is read back; Cy its error
                jr      c, dskio_err
                call    dskio_next_hl   ; HL = the source + 512; advance for the next sector
                jr      dskio_write

; fdc_read_phys — read one physical sector into (HL).
;   in:  D = track, E = side (0/1), C = sector (1..9), HL = buffer
;   out: Cy = 0 ok, HL advanced 512; Cy = 1 error, A = DSKIO error code
; Selects drive A + side + motor, then seeks and reads, retrying once via a
; restore if the first attempt fails (recovers a stale Track register).
fdc_read_phys:
                call    fdc_prep        ; DI, select, two attempts
fdc_rp_attempt:
                call    fdc_seek        ; seek to target track
                ; issue read-sector and transfer the data
                ld      a, c
                ld      (FDC_SECTOR), a
                ld      hl, (FDC_DEST)  ; reload buffer start each attempt
                ld      a, CMD_READ
                call    fdc_xfer
                jr      nc, fdc_io_done ; success: Cy = 0, HL = buffer + 512
                ; failure: A = error code, Cy = 1
                call    fdc_again       ; last try: ends at fdc_io_done; else restored
                jr      fdc_rp_attempt

; fdc_prep: interrupts masked (fdc_di_save), drive A + side (E bit 0) + motor, no settle
; wait (the drive reports ready itself; a wait here costs the next sector's slot), FDC_TRY = 2, DSK_STAMP := JIFFY. fdc_seek: seek to track D, wait. fdc_again: A / Cy =
; a failed attempt's result; with a try left, recalibrate and return (the caller
; re-attempts); on the last, drop the caller's return and end the transfer through
; fdc_io_done with that result.
fdc_prep:
                call    fdc_di_save     ; mask interrupts across the transfer
                xor     a
                ld      (MOTOR_CNT), a  ; no switch-off while the drive works
                ld      a, CTRL_DRIVE_A + CTRL_MOTOR
                bit     0, e
                jr      z, fdc_pp_nos
                or      CTRL_SIDE
fdc_pp_nos:
                ld      (FDC_CTRL), a
                ld      a, 2
                ld      (FDC_TRY), a    ; up to two attempts
                ld      hl, (JIFFY)     ; the clock DSKCHG reads; every sector
                ld      (DSK_STAMP), hl ; command starts here (HL is free: both
                ret                     ; callers reload it from FDC_DEST)
fdc_again:
                push    af
                ld      a, (FDC_TRY)
                dec     a
                ld      (FDC_TRY), a
                jr      z, fdc_ag_last
                pop     af
                                            ; falls into fdc_restore: recalibrate; the caller retries
; fdc_restore — recalibrate the head to track 0 (Type I restore).
fdc_restore:
                ld      a, CMD_RESTORE
fdc_cmd:                                ; (fdc_seek's command store too)
                ld      (FDC_STATUS), a
                ; fall through to fdc_wait_ready

; fdc_wait_ready — wait for the WD2793 to finish (BUSY clear).
fdc_wait_ready:
                call    fdc_settle      ; let BUSY assert before polling
fdc_wr_loop:
                ld      a, (FDC_STATUS)
                bit     0, a            ; BUSY?
                jr      nz, fdc_wr_loop
                ret
fdc_ag_last:
                pop     af              ; the error code + carry
                inc     sp
                inc     sp              ; drop the caller's return: the transfer ends
fdc_io_done:
                push    af              ; preserve result (A error code + Cy)
                ld      a, (FDC_IFF)
                or      a
                jr      z, fdc_iod_x    ; caller had interrupts masked: leave masked
                ei                      ; restore the caller's enabled interrupts
fdc_iod_x:
                pop     af
                ret

; page0_ram_out — restore the original page-0 mapping (BIOS ROM back in page 0).
page0_ram_out:
                ld      a, (BOOT_SV_SEC)
                call    sltt_set            ; $FFFF and its mirror
                ld      a, (BOOT_SV_A8)
                out     ($A8), a
; wa_stub — the no-op body for the $F368 segment-switch hooks (RET; see build_wa_table).
; It is page0_ram_out's own RET: keep this label on a bare `ret`.
wa_stub:
                ret
; bld_mark -- BLOAD's first byte: $FE, or the file is closed and the statement is Bad file mode (61), as on
; the reference (scratchpad/AE_binio_ref.out). The bytes come through the FAT stream (fat_io_find from the
; start; the channel's open has found the file), not the channel: per byte it is short enough that a
; sector's bytes are taken before the next sector passes the head. IX = the row.
bld_mark:
                call    fat_io_find
                call    fat_io_getbyte
                cp      $FE
                ret     z
                ld      a,61
                jp      msn_fail            ; the block closed, then the error
; hkd_chr -- CHRGTR ($4666, through CALBAS): HL past blanks to the next byte, A = it.
hkd_chr:
                ld      ix, $4666
                jp      hkd_calbas
; dskio_next_hl -- HL := P1_DEST + 512, the next sector's buffer; on to dskio_bump.
dskio_next_hl:
                ld      hl, (P1_DEST)
                inc     h
                inc     h
                jp      dskio_bump

                ds      $436C - $, $00      ; pad up to the pinned canonical entry
k_436C:
                jp      fdel_body           ; $436C: BDOS $13 FDEL canonical entry
; --- install_hook: write one 5-byte CALLF stub into a hook slot ---
; (MSX2 TH §2) The stub is `RST 30H ; slot byte ; addr-lo ; addr-hi ; RET`, as in all 35 hook
; slots of the CF-3300 (oracle; disk/docs/overview/basic-hooks.md).
; in:  HL = hook address (a RAM cell in $FD9A..$FFE7); DE = target address in THIS ROM
; out: HL advanced past the stub. A = the slot byte (ibh_lp reloads it).
install_hook:
                ld      (hl), $F7           ; +0: RST 30h (CALLF)
                inc     hl
                ld      a, (HOOK_SLOT)      ; +1: this ROM's slot byte
                ld      (hl), a
                inc     hl
                call    st_de_inc           ; +2 / +3: the target
                ld      (hl), $C9           ; +4: RET
                ret
; dout_slot0 -- HL = slot 0, 37 B below channel 1's FCB slot: the disk claim + 62 - 37, the
; claim being HIMEM as this ROM set it -- CLAIM_D (GETWRK_AREA - N, so a foreign claim N
; moves it, as on the CF-3300) + the boot's offset, DISK_HIMEM's or, with one logical drive
; (DRVCNT 1: CTRL held at power-on), CTRL_HIMEM's. Clobbers A, DE.
dout_slot0:
                ld      hl, (CLAIM_D)
                ld      de, DISK_HIMEM - GETWRK_AREA + 62 - 37
                ld      a, (DRVCNT)
                dec     a
                jr      nz, dso_add
                ld      de, CTRL_HIMEM - GETWRK_AREA + 62 - 37
dso_add:
                add     hl, de
                ret
fmt_echo:
                ld      e,a
                jp      conout_emit_e
                ds      $4392 - $, $00      ; pad remainder up to the next canonical entry
k_4392:
                jp      fren_wild           ; $4392: BDOS $17 FREN canonical entry
; fcf_zero -- fat_count_free's DE := 0 exit.
fcf_zero:
                ld      de, 0
                ret
; dta_put_cnt -- dta_put, then RDBLK_CNT := RDBLK_CNT - 1.
; Evidence: scratchpad/AE_dc_padwatch.out.
dta_put_cnt:
                call    dta_put             ; a page-1 DTA under MSX-DOS too
                ld      hl, (RDBLK_CNT)
                dec     hl
                ld      (RDBLK_CNT), hl
                ret

; fdc_write_phys — write one physical sector from (HL).
;   in:  D = track, E = side (0/1), C = sector (1..9), HL = buffer
;   out: Cy = 0 ok, HL advanced 512; Cy = 1 error, A = DSKIO error code
; The write twin of fdc_read_phys: selects drive A + side + motor, seeks to the
; target track, then issues the WD2793 Write Sector command (CMD_WRITE = $A0,
; single record) and feeds the 512-byte payload to the data register on DRQ.
; Retries once via a restore if the first attempt fails (recovers a stale Track
; register after a reset), exactly like the read path. A genuine write-protected
; disk is reported up front (no retry) by fdc_write_data's status check.
fdc_write_phys:
                call    fdc_prep        ; DI, select, two attempts
fdc_wp_attempt:
                call    fdc_seek        ; seek to target track
                ; An EMPTY drive must fail a write the way it fails a read: the seek's
                ; type-I status carries NOT READY (docs/spec-basic-diskerr.md).
                call    fdc_wp_chkrdy   ; CY, A=2 when the drive is not ready
                jr      c, fdc_io_done
                ; issue write-sector and transfer the data
                ld      a, c
                ld      (FDC_SECTOR), a
                ld      hl, (FDC_DEST)  ; reload buffer start each attempt
                ld      a, CMD_WRITE
                call    fdc_xfer
                jp      nc, fdc_io_done ; success: Cy = 0, HL = buffer + 512
                ; failure: A = error code, Cy = 1
                ; A = 0 is write-protect. `inc a / dec a` tests A = 0 and leaves Cy alone
                ; (`cp 0` would clear the carry and report a failed write as success).
                ; Evidence: scratchpad/errkeep2_run3.out, scratchpad/wptrace_probe.py.
                inc     a
                dec     a               ; Z iff A = 0 (write protected); Cy KEPT
                jp      z, fdc_io_done
                call    fdc_again       ; last try: ends at fdc_io_done; else restored
                jr      fdc_wp_attempt

; fdc_settle — short busy-wait (~0.9 ms) for command latency / motor spin-up.
fdc_settle:
                push    bc
                ld      b, 0            ; 256 iterations
fdc_st_loop:
                djnz    fdc_st_loop
                pop     bc
                ret

; drv_select's text (kernel.asm).
dsl_text_1:     db      "Insert diskette for drive ",0
dsl_text_2:     db      ":",13,10,"and strike a key when ready",0     ; the wait comes before the CR LF
dsl_text_nl:    db      13,10,0
; wroe_ext -- WRBLK's chain extension (wroe_need_extend, kernel.asm): the new cluster's EOC
; mark and the link from the previous cluster. Both only dirty the RAM image; the FAT goes
; out once, at the end of the WRBLK call (rrnd_finish -> img_flush), as the CF-3300.
;   out: HL = the new cluster; Cy = 1 disk full / I/O (A = the code)
; Evidence: scratchpad/fdclog7_1108.out.
wroe_ext:
                ld      hl, (WRBLK_PREVCLUS) ; from the chain's last cluster
                call    fat_alloc_cluster   ; HL = the new cluster, its EOC in the image
                ret     c
                ld      de, (WRBLK_PREVCLUS)
                ld      a, d
                or      e
                ret     z                   ; the file's first cluster: nothing to link (Cy = 0)
                push    hl
                ex      de, hl              ; HL = the previous cluster, DE = the new one
wroe_link:                                  ; (fac_claim's tail too)
                call    fat_write_fat_entry ; link it (in the image)
                pop     hl
                ret
; fcb_setrec -- +32 CR := HL AND $7F, +12 EX := HL >> 7 (IX = the FCB; HL kept, A
; clobbered). SEQREAD's and SEQWRITE's write-backs call it with HL = R + 1.
fcb_setrec:
                ld      a, l
                and     $7F
                ld      (ix+32), a
                ld      a, l                ; A = low byte of HL >> 7 = H << 1 | L's bit 7:
                rla                         ; two rotates, not a 7-step shift of a saved HL
                ld      a, h                ; (HL kept; neither caller tests a flag)
                rla
                ld      (ix+12), a
                ret
; div_hl_bc -- DE := HL / BC by subtraction (HL ends one BC past the remainder, Cy set);
; wrblk_shrink's. Clobbers A, BC, HL.
div_hl_bc:
                ld      de, 0
dhb_lp:
                or      a
                sbc     hl, bc
                ret     c
                inc     de
                jr      dhb_lp
; f83_chk -- CF = A is not allowed in a name: below $20, or one of bn_badchars (fcbname-body.inc).
f83_chk:
                cp      ' '
                ret     c
                push    bc
                push    hl
                ld      hl, f83_bad
                ld      bc, 10
                cpir
                pop     hl
                pop     bc
                scf
                ret     z
                or      a
                ret
; wrseq_flush -- WRSEQ's fat_flush_data_sector, held: DBUF_DIRTY $FFFF asks ffds_haveclus to keep the sector.
; Cy = 1 comes only from before that point (no cluster: disk full / the FAT entry), with $FFFF left -- then
; nothing is held and the tag is stale. Cy kept (dbt_clr and the stores keep the flags); A is bsw_full's to set.
; wrseq_hold -- the same with HL as the tag: $FFFF holds the sector, 0 writes it (dout_write: a channel's
; first half-sector record is held, the second writes the whole sector).
wrseq_flush:
                ld      hl, $FFFF
wrseq_hold:
                ld      (DBUF_DIRTY), hl
                call    fat_flush_data_sector
                ret     nc
                ld      hl, 0
                ld      (DBUF_DIRTY), hl
                jp      dbt_clr
                ds      $4462 - $, $00      ; pad up to the pinned FOPEN dir-fill entry
                jp      fopen_fill_body     ; real FOPEN dir-fill (fat.asm)
; dta_put -- store A at (RDBLK_DST) and advance it: the block reads' one store. A DTA in
; page 1 is RAM under this ROM, so a plain `ld (hl),a` would write into the ROM; a page-1
; byte goes through P1_BLIT with page 1 = RAM. P1_DEST is dskio's bounce word, idle while
; a block read copies out of the buffer.
;   in: A = the byte   out: RDBLK_DST advanced   clobbers A, BC, DE, HL
; Evidence: scratchpad/p1dta_run.out, scratchpad/starsh2_p1.out.
dta_put:
                ld      hl, (RDBLK_DST)
                ld      c, a
                ld      a, h
                and     $C0
                cp      $40
                ld      a, c
                jr      nz, dp_plain        ; not page 1: a plain store
                ex      de, hl              ; DE = the destination
                call    blit1               ; the shared one-byte P1_BLIT (bsr_have's)
                ex      de, hl              ; HL = past the destination
                jr      dp_done
dp_plain:
                ld      (hl), a
                inc     hl
dp_done:
                ld      (RDBLK_DST), hl
                ret
; install_p1blit -- put P1_BLIT in the fixed area, every host.
install_p1blit:
                ld      hl, p1_blit_tmpl
                ld      de, P1_BLIT
                ld      bc, p1_blit_end - p1_blit_tmpl
                ldir
                ret
; wrseq_rd -- page-1 worker entry $4775: BDOS $14 SEQREAD. SEQWRITE's is $477D; each entry is
; its own branch (no register at entry tells the direction; callwatch, black-box). Reached
; from the RAM kernel with DE = IY = $DA40, and from bdos_entry ($F37D) with the caller's FCB.
; IX = the FCB (DE at entry, kept across the body). SEQREAD positions itself from the FCB on
; every call: srd_pos (kernel.asm) walks to record R = EX * 128 + CR and loads its sector
; unless DBUF_TAG says SECTOR_BUF holds it, so no iterator survives between calls and a call
; in between (FSIZE, SFIRST, another file's read) cannot leave a stale buffer. The size-0
; test is srd_pos's "R x 128 >= size". On a delivered record the write-back is CR / EX :=
; R + 1 (fcb_setrec) and A = $00; B = 0 (bsr_borrow's djnz), as the kernel mirrors H := B,
; L := A. On end of file A = $01 and the FCB is untouched. $F306 is left untouched.
; Evidence: probes/disk/dosl/d3copy.asm, scratchpad/bdosfcb_run3.out.
wrseq_rd:                                   ; $4775: BDOS $14 SEQREAD
                call    fcb_ix              ; IX = the FCB, its drive
                push    de
                call    srd_pos             ; Cy: end of file (or unreadable): nothing changes
                call    nc, bsr_have        ; the record to the DTA; A = 0, Cy = 0
                pop     ix                  ; IX = the FCB (POP keeps the flags)
                ld      a, 1
                ret     c
                call    fcb_rec
                inc     hl
                call    fcb_setrec          ; CR / EX := R + 1
                xor     a                   ; A = $00 delivered
                ret
; rh_check -- read_sector's first act (basic/fat-prim-body.inc). The sector a PUT left
; unwritten in FAT_MBUF (RND_HSEC) is either the one being read INTO FAT_MBUF -- then the
; buffer already holds it and read_sector returns at once, CF = 0 -- or it is written out
; first (rh_flush, fat.asm) and the read goes on. A failed write returns read_sector's CF / A
; to its caller.
;   in DE = the sector, HL = the destination. Keeps DE, HL.
rh_check:
                push    hl
                ld      hl, (RND_HSEC)
                ld      a, h
                or      l
                jr      z, rhc_go           ; nothing held
                sbc     hl, de              ; (CF = 0)
                jr      nz, rhc_flush       ; another sector
                pop     hl
                push    hl
                ld      a, h
                cp      high FAT_MBUF
                jr      nz, rhc_flush
                ld      a, l
                cp      low FAT_MBUF
                jr      nz, rhc_flush
                pop     hl                  ; a HIT: FAT_MBUF holds it already
                xor     a                   ; CF = 0, A = 0 (DSKIO's success)
                jr      rhc_drop            ; past read_sector itself (inc sp keeps the flags)
rhc_flush:
                call    rh_flush
rhc_go:
                pop     hl
                ret     nc                  ; on to the read
rhc_drop:
                inc     sp
                inc     sp                  ; a failed write: read_sector's caller
                ret                         ; gets its CF and A
; CALBAS helpers for hk_dski / hk_dsko
hkd_frm:                                    ; FRMEVL ($4C64) at HL (fb_fstr's too)
                ld      ix, $4C64
hkd_calbas:
                call    $0159               ; CALBAS
                ei                          ; C-BIOS's CALSLT returns DI: the clock runs during the I/O
                ret
; gdp_ext -- the $4016 GETDPB entry: getdpb with DSK_STAMP kept (a GETDPB does not restart
; DSKCHG's count on either reference; getdpb's boot-sector read stamps it via fdc_prep).
; Every register and flag getdpb returns is returned (ex (sp) / ld / pop keep F).
gdp_ext:
                push    hl
                ld      hl, (DSK_STAMP)
                ex      (sp), hl            ; [the stamp], HL = the caller's
                call    getdpb
                ex      (sp), hl            ; HL = the stamp, [getdpb's HL]
                ld      (DSK_STAMP), hl
                pop     hl
                ret

; choice — CHOICE, the format menu. Contract: disk/docs/bios/CHOICE.md. The text is choice_txt
; (kernel-date.asm), the CF-3300's as a program is handed it (oracle): 82 bytes, CR LF first,
; ",double track" with no space, CR LF CR LF last.
choice:
                ld      hl, choice_txt
                ret


; mtoff — MTOFF. Contract: disk/docs/bios/MTOFF.md (MSX2 TH). Clears the National control latch:
; deselects the drive and drops the motor line.
mtoff:
                xor     a
                ld      (FDC_CTRL), a
                ret

; bdos_entry — BDOS dispatcher (written into the SYSTEM sysvar by INIT).
; CP/M-compatible calling convention (MSX2 TH, MSX-DOS BDOS conventions):
;   in:  C = call number, DE = FCB pointer (for FCB calls)
;   out: A = result
; Every function goes through ONE table, bdos_tab (kernel.asm); one not in it answers
; A = $FF. The table scan hands the handler DE, C and the caller's HL; A and B are the
; scan's -- every handler loads them before use. The file state lives in the caller's FCB,
; as MSX-DOS keeps it. See disk/PROVENANCE.md §BDOS interface.
bdos_entry:
                ld      a, c
                jp      bdos_more2          ; bdos_tab's scan (kernel.asm)

; dta_init -- INIT: both DTA cells start at $0000, as both references' $F23D before any
; SETDTA: BDOS_DTA (read by this ROM's sequential bodies) and DOS_DTAPTR (read by the
; kernel's random and block bodies, which reseed BDOS_DTA from it). DSKRST sets $0080
; (dta_80), as the CF-3300.
; Evidence: scratchpad/AE_dskrst_dta.out, scratchpad/bdosfcb_run1.out.
dta_init:
                ld      hl, 0
dta_set:
                ld      (BDOS_DTA), hl
                ld      (DOS_DTAPTR), hl
                ret
; bdos_open ($0F) -- open the file named in the FCB (bdos_tab's row).
;   in:  DE = FCB pointer
;   out: A = $00 opened / $FF not found or I/O error (MSX2 TH, BDOS conventions)
; The FCB is filled as the kernel's FOPEN fills it -- +14..31, size, first cluster, the
; cluster cache, +24 / +25 -- so the kernel's random and block bodies work on a file opened
; from BASIC, as on the CF-3300. IX is clobbered. The body is fopen_fill_body (fat.asm).

; bdos_seqread ($14) — read the next 128-byte record into the DTA (BDOS_DTA).
; The stream is bounded by the true file size: the final partial record is delivered whole,
; n real bytes followed by zeros, with code $00; EOF ($01) comes on the NEXT read.
;   out: A = $00 record delivered / $01 end-of-file (MSX2 TH, BDOS conventions)
; Partial-record zero-fill: observed on real MSX-DOS 1.03 as a black box, on a 1500-byte
; file: the last record is 92 real bytes + 36 bytes of $00 (with the DTA pre-filled with $FF
; the tail still returns $00, so MSX-DOS zero-fills), code $00; the following read returns
; $01. The CP/M FCB sequential-I/O record model (MSX2 TH) supplies the record framing.
; --- hkn_stamp: overwrite the located dir entry's 8.3 name, IN THIS ROM ------
; The dir-entry layout is FAT12's published one (the 8.3 name is the entry's first 11 bytes
; -- docs/archive/disk/spec-diskbasic-verbs.md, DIRENT_* in disk/equates.inc); read_sector /
; write_sector take DE = logical sector, HL = buffer (basic/fat-prim-body.inc).
; Clean-room: our own FAT12 engine throughout; no reference ROM byte is read.
;
;   in : FWR_DIRSEC / FWR_DIROFF -- where this ROM's fat_find found the old entry
;        (hk_name); DISK_FCB_NAME -- the new 8.3 name
;   out: CF = 0 stamped, CF = 1 a DSKIO failure (DISKOP_ERR carries the code)
; The bare FWR_DIRSEC / FWR_DIROFF are this ROM's own cells (BDOS_DIRSEC / BDOS_DIROFF, not
; main's aliased imports), and the buffer is FAT_DBUF, never FSECTOR_BUF: the wrong spelling
; assembles cleanly and reads or writes the wrong place.
; Evidence: probes/disk/disk_probe_bdos.py, tools/gen_resident_abi.py.
hkn_stamp:
                ld      de,(FWR_DIRSEC)
                call    rs_dbuf
                ret     c
                ld      hl,FAT_DBUF
                ld      de,(FWR_DIROFF)
                add     hl,de               ; HL -> the entry in the buffer
                ex      de,hl               ; DE -> its 11-byte name field
                ld      hl,DISK_FCB_NAME    ; source = the new 8.3 name, typed case:
                call    cpy_up11            ; the entry is upper case
                ld      de,(FWR_DIRSEC)
                jp      wsb_hl              ; HL = FAT_DBUF, write_sector: its CF is our answer
; fmt_sec -- one sector of the track: sync, the ID mark ($F5 writes A1), C H R (set per
; track by fmt_track) N = 2, the CRC ($F7), gap 2, sync, the data mark, 512 fill bytes, the
; CRC, gap 3. 14 runs; read by address (dskfmt_body).
fmt_sec:
                db      12, $00, 3, $F5, 1, $FE, 3, $00, 1, $02, 1, $F7, 22, $4E
                db      12, $00, 3, $F5, 1, $FB, 0, $40, 0, $40, 1, $F7, 80, $4E  ; data fill $40: the CF-3300's
set_rr:
                ld      (ix+33), l
                ld      (ix+34), h
                ret
; cr_chkdir_f -- FCLOSE writes the held WRSEQ sector, then the entry (cr_chkdir, kernel.asm).
cr_chkdir_f:
                call    dbuf_flush
                jp      cr_chkdir
; op_lfiles -- A := DISKOP_OP; Z when it is DISKOP_SEL_LFILES.
op_lfiles:
                ld      a,(DISKOP_OP)
                cp      DISKOP_SEL_LFILES
                ret
; rr_at_size: Z = an FCB row's random record (+33..35) has reached its size (+16..18): 24 bits, a
; floppy file never reaches +19. din_fill's "the end" and din_fetch's last-record test. IX = the row.
; Clobbers A.
rr_at_size:
                ld      a, (ix+33)
                cp      (ix+16)
                ret     nz
                ld      a, (ix+34)
                cp      (ix+17)
                ret     nz
                ld      a, (ix+35)
                cp      (ix+18)
                ret
                ds      $4558 - $, $00      ; anchor the canonical address
                ret                         ; $4558: a COMMAND.COM-load kernel entry, no body: returns at once
; fmt_key / fmt_echo -- FORMAT's key read / echo.
fmt_key:
                ld      hl,(FDC_DEST)
jp_hl:                                      ; bdos_dskio's call into the handler
                jp      (hl)
; --- MSX-DOS-1 kernel FCLOSE-finaliser entry: $456F (disk/docs/bdos/FCLOSE.md, Kernel entry) ---
; The RAM kernel implements the FCB write tier (FMAKE/WRSEQ/FCLOSE) itself and calls three
; page-1 canonical worker entries for it. This one, the FCLOSE finaliser, runs our own
; bdos_close (cheap no-op for a read-close, flush + fat_dir_update for a dirty
; write-close); only the call-target address was pinned black-box (ret = $D88A dispatcher
; class, DE = IY = $DA40 kernel FCB pointer), no stock algorithm decoded.
; bget_w -- DE := the FAT stream's next two bytes (low first) plus BLOAD's offset.
bget_w:
                call    fat_io_getbyte
                push    af
                call    fat_io_getbyte
                pop     de
                ld      e,d
                ld      d,a
                ld      hl,(BSV_ARG)
                add     hl,de
                ex      de,hl
                ret
                ds      $456F - $, $00      ; pad up to the pinned $456F FCLOSE-finaliser entry
k_456F:                                     ; $456F: BDOS $10 FCLOSE canonical entry
; bdos_close: FCLOSE's body.
bdos_close:
                call    fcb_drv             ; the FCB's drive
; close_read -- FCLOSE of a file written since FOPEN / FMAKE. The CF-3300 writes the FCB's
; own date and time (+20 / +22) into the entry at FCLOSE, and every write stamps the current
; date into the FCB first (a date poked after the write reaches the entry, one poked before
; it is overwritten by the write, an unwritten close writes nothing; measured on the CF-3300
; as a black box). So a plain write dates the file today, and COMMAND.COM's COPY, which sets
; the source's date in the FCB after its last write, keeps it. The FCB says whether a write
; happened (+24's 40h cleared, fcb_mark_written).
; cr_chkdir has just written the entry's size and first cluster through fat_dir_update,
; whose sector is still in FAT_MBUF at FWR_DIROFF: the FCB's time and date go there and the
; sector goes back (fdir_wrback). One exit for all three ends, A := 0 - carry: the
; `add hl, de` of 24 to an FCB address leaves the carry clear for "not written", and
; cr_chkdir's failure and fdir_wrback's I/O error both come with it set.
;   in: DE = the FCB; out: A = $00 ok / $FF I/O error
; Evidence: probes/bios/spec/xbfile5.asm, probes/disk/disk_probe_dosdate.py, scratchpad/XB5_cf.out.
close_read:
                ld      hl, 24
                add     hl, de              ; Cy = 0
                bit     6, (hl)
                jr      nz, cr_end          ; not written since FOPEN: nothing to do (A 0)
                call    cr_chkdir_f         ; the entry must carry the FCB's name (the held WRSEQ sector goes out first);
                                            ; then the size + first cluster; HL = +25
                jr      c, cr_end           ; (A $FF)
                dec     hl
                dec     hl
                dec     hl                  ; HL = the FCB + 22 (its time)
                ex      de, hl
                ld      hl, (FWR_DIROFF)
                ld      bc, FAT_MBUF + 22
                add     hl, bc              ; HL = the entry + 22 (its time)
                ex      de, hl
                call    ldi2                ; entry +22..23 := FCB +22..23, the time
                dec     hl
                dec     hl
                dec     hl
                dec     hl                  ; HL = the FCB + 20
                call    ldi2                ; entry +24..25 := FCB +20..21, the date
                call    fdu_write           ; the one entry write, then the FAT; Cy = an I/O error
cr_end:
                sbc     a, a                ; A = $00, or $FF with the carry
                ret
; blit1 -- ONE byte, A, to (DE) through P1_BLIT (page 1 = RAM), DE advanced. P1_DEST is
; dskio's bounce word, idle here. Clobbers A, BC, HL.
blit1:
                ld      (P1_DEST), a
                ld      hl, P1_DEST
                ld      bc, 1
                jp      P1_BLIT

; rdblk_rs -- RDBLK_REQ := HL (the requested record count); RDBLK_RECSIZE := the FCB's (DE)
; record size at +14..15, 0 -> 128 (MSX-DOS block I/O). Shared with k47b2_body.
rdblk_rs:
                ld      (RDBLK_REQ), hl
                ld      hl, 14
                add     hl, de
                ld      a, (hl)
                inc     hl
                ld      h, (hl)
                ld      l, a                ; HL = the FCB's record size
                ld      a, h
                or      l
                jr      nz, rrs_st
                ld      hl, RECSIZE         ; 0 -> 128
rrs_st:
                ld      (RDBLK_RECSIZE), hl
                ret
; cc_basic -- ^C at a $F37D line input under Disk BASIC: to READYR ($409B), the BASIC ROM's
; published warm start (MSX2 TH ch. 2), in the main ROM's slot (EXPTBL's first byte -- an
; expanded slot 0 too). Never returns: READYR rebuilds the stack and prints the prompt.
cc_basic:
                ld      iy, (EXPTBL - 1)    ; IYh = the main ROM's slot
                ld      ix, $409B           ; READYR
                jp      CALSLT
; rnd_loc -- the row's random record +33..36 := GP_RECNO (32 bits; out: DE = row+33). LOC is
; the row's random record, where the CF-3300's FCB keeps it (+33 = 2 after `GET#1,2`), read
; unsigned by main's LOC and by the bare GET / PUT form. ms_dget sets it to n - 1 before the
; I/O and to n after it succeeds, as the CF-3300 (PUT #1,1E9: Disk full, LOC 999999999;
; PUT 5 then GET 9: Input past end, LOC 8). The record's own k = n - 1 is therefore what
; frnd_off reads during the I/O.
; IX = the row. Clobbers BC, HL.
rnd_loc:
                push    ix
                pop     hl
                ld      bc, 33
                add     hl, bc
                push    hl
                ex      de, hl
                ld      hl, GP_RECNO
                ld      c, 4
                ldir
                pop     de                  ; DE = row+33 (CF = 0: add's)
                ret
; swr_grow -- the record (FCB record R) ended past the file's bytes in its sector: the pad
; starts at its end (HL, BDOS_WRBUFLEN), and the size becomes (R + 1) * 128 (BDOS_WRBYTES,
; 3 bytes: a 720 KB disk; byte 3 stays the FCB's 0). Never called for a record inside the
; file, whose size stands. Clobbers A, DE, HL.
swr_grow:
                ld      (BDOS_WRBUFLEN), hl
                call    swr_r
                inc     hl
                xor     a
                call    hl_shr1
                rra                         ; H:L:A = (R + 1) * 128
                ld      (BDOS_WRBYTES), a
                ld      (BDOS_WRBYTES + 1), hl
                ret
; dpb_ptr -- HL = the mounted drive's DPB: drive A at (DPBLIST) ($F195), B 21 bytes above ($F1AA),
; the CF-3300's two 21-byte DPBs. The drive is DSK_CURDRV (0 A:, 1 B:), set by dsel_bdos / drv_select
; from the operation's drive; not DK_FCB_DRV, whose numbering is 0 = default / 1 A: / 2 B:.
; Trashes F, DE.
dpb_ptr:
                ld      hl, (DPBLIST)
                ld      a, (DSK_CURDRV)
                or      a
                ret     z
                ld      de, 21
                add     hl, de
                ret
; --- MSX-DOS-1 kernel FMAKE-worker entry: $461D (disk/docs/bdos/FMAKE.md, Kernel entry) ---
; The RAM kernel's BDOS $16 FMAKE handling calls this page-1 entry with the convention
; bdos_create already expects (DE = FCB pointer, FCB+1 = 11-byte 8.3 name; pinned black-box,
; ret = $D88A dispatcher class, DE = IY = $DA40), so the body is a direct tail call.
                include "kernel-sysstmt.asm"  ; sys_stmt: CALL SYSTEM under another BASIC
; wrblk_off24 -- WRBLK_REC (24 bits) := RR x RS, its low three bytes: the same product.
wrblk_off24:
                call    wmr_core
                ld      (WRBLK_REC), hl
                ld      a, e
                ld      (WRBLK_REC + 2), a
                ret
; fdc_wp_chkrdy -- the write path's NOT READY test. Out: Cy and A = 2 when not ready, else NC.
fdc_wp_chkrdy:
                ld      a, (FDC_STATUS)
                and     ST_NOTRDY
                ret     z
                ld      a, 2
                scf
                ret
                ds      $461D - $, $00      ; pad up to the pinned $461D FMAKE-worker entry
k_461D:                                     ; $461D: BDOS $16 FMAKE canonical entry
; bdos_create_body ($16) -- FMAKE. Contract: disk/docs/bdos/FMAKE.md (the oracle's entry
; fields). Mounts the volume, then finds or makes a root-directory slot for the fresh entry.
bdos_create_body:                       ; [bdos_create, bdos_create_failpop) — ends in ret
                call    fcb_drv         ; the FCB's drive
                push    de              ; FCB across fat_mount
                call    fat_mount
                pop     hl              ; HL = FCB (pop leaves the flags alone)
                jp      c, bsw_err      ; A = $FF
                call    fcb_clear_tail  ; FCB +16..31 := 0 (HL kept)
                push    hl
                inc     hl              ; HL = FCB+1 = 8.3 name
                call    fat_dir_create  ; find/make a dir slot, write the entry
                pop     hl              ; HL = FCB (pop leaves the flags alone)
                jp      c, bsw_err                  ; A = $FF
                call    fmake_fcb_fill  ; FCB +20..21, +24, +25
                ; SEQWRITE derives its state per call (swr_pos): no cursor reset here.
                xor     a                   ; A = $00 success
                ret

; rdblk_getbyte — deliver the next byte of the open file in A, refilling
; SECTOR_BUF from the cluster chain when exhausted and decrementing BDOS_BYTESLEFT.
;   out: Cy = 0 ok (A = byte) / Cy = 1 chain ended (caller guards with BYTESLEFT).
; Uses RDBLK_BUFPOS (0..512). Clobbers A + flags only (works through HL/DE/C via the
; helper, which the caller does not rely on across the call).
; BUFPOS < 512 is H < 2 (unsigned), and HL stays the position on both arms (the
; refill's 0 goes straight into the `inc`/store, not through the cell).
rdblk_getbyte:
                ld      hl, (RDBLK_BUFPOS)
                ld      a, h
                cp      2
                jr      c, rgb_have         ; BUFPOS < 512 -> a byte is buffered
                call    fat_read_file_sector ; refill SECTOR_BUF with the next sector
                ret     c                   ; chain ended -> Cy = 1
                ld      hl, 0
rgb_have:
                inc     hl
                ld      (RDBLK_BUFPOS), hl  ; advance for next time
                dec     hl                  ; HL = the byte's index
                call    hl_plus_dbuf    ; HL += SECTOR_BUF
                ld      c, (hl)             ; C = the file byte
                ; BDOS_BYTESLEFT -= 1 (4-byte LE): the borrow rides the carry (DEC E leaves
                ; it alone). Every caller saves or reloads DE, which now ends with E = 0.
                ld      hl, BDOS_BYTESLEFT
                ld      e, 4
                scf
rgb_dec:
                ld      a, (hl)
                sbc     a, 0
                ld      (hl), a
                inc     hl
                dec     e
                jr      nz, rgb_dec
                ld      a, c                ; A = the byte
                or      a                   ; Cy = 0 success
                ret

; bdos_close ($10) — close the file; its body is in disk/kernel.asm, and closes through close_read.
;   out: A = $00 ok / $FF error (MSX2 TH, BDOS conventions)
; Every FCLOSE closes from its own FCB (close_read): nothing written since FOPEN / FMAKE
; (+24 bit 6) -> nothing to do; else the entry gets +16..19 / +26 / the date and time.
; SEQWRITE writes through, so nothing is buffered, and there is no write mode.

