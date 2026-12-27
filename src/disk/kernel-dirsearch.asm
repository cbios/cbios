; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
; Part of zerobas-disk, included by disk.asm in layout order (build with `pasmo -I disk`).
; Directory search (SFIRST / SNEXT), GETALLOC and the FCB-close bodies.
; CLEAN-ROOM: every constant, address and algorithm here traces to a public source
; or a black-box oracle probe; nothing is derived from disassembly. See zerobas's disk/PROVENANCE.md.

; ===== runtime directory search (BDOS SFIRST $11 / SNEXT $12) =============
; sfirst_body / snext_body / dirscan_match: the bodies behind the $4FB8 (SFIRST) / $5006 (SNEXT) page-1 kernel
; entries. They walk our own root directory (fat_mount, then the same sector / entry loops as fat_find), match
; each 8.3 name against the search-FCB pattern (`?` = any one character), copy the found entry (drive byte +
; 32-byte image) to the runtime DTA, and keep the scan position in BDOS_SRCHIDX so SNEXT resumes where the
; prior call stopped. Return A=$00 found / A=$FF exhausted (flags irrelevant to the caller;
; tier2-m19-spec.md §2.4).
;
; Black-box contract (tier2-m19-spec.md §2/§4, call-sequence captures):
;   - entry DE -> the kernel's search-FCB copy: drive byte at +0, 11-byte 8.3 name pattern at +1..+11
;     (DIR issues all-? and lists every entry) (§2.3/§4.5).
;   - the runtime DTA base is the kernel's current-DTA pointer, the work-area word DOS_DTAPTR ($F23D),
;     read fresh each call (§4.1). It receives one drive byte (current drive + 1) then the entry (§4.4).
;   - no attribute filter except the volume label (dirscan_match skips it, as the CF-3300): every other
;     non-$E5, non-$00 entry, subdirectories ($10) included, is returned; COMMAND.COM's formatter does the
;     "nn files" count (§4.4/§7).
; CLEAN-ROOM: our own dir walk over our own fat_* layer and the published FCB / directory-entry /
; SFIRST-SNEXT contract; the stock routine's internals were never decoded, only entry/exit registers, call
; counts and one-sided DATA reads of our own memory. See docs/tier2-m19-spec.md.

; setdta_cache_body: the $5058 kernel SETDTA-time entry. Stores the new DTA pointer into DOS_DTAPTR ($F23D),
; so the SFIRST/SNEXT bodies read the runtime DTA from a fixed cell. Reached from the fixed $5058 veneer
; (jp setdta_cache_body).
; CLEAN-ROOM: our own DE->$F23D store plus the observed entry DE=DTA / write-$F23D contract; no stock
; routine internals decoded. See docs/tier2-m19-spec.md.
;   in:  DE = new DTA pointer ; out: ($F23D) := DE ; all registers preserved


; sfirst_body: BDOS SFIRST ($11): find the first matching root-dir entry.
;   in:  DE -> search FCB (name pattern at DE+1) ; out: A=$00 found / $FF none
; SFIRST is "from the start, then SNEXT". The index is reset before the mount, so a SFIRST whose mount fails
; leaves it reset; fat_mount and the DTA copy do not read it.
snx_full:
                call    fat_mount           ; no image: the full mount
                jr      c, ds_none          ; disk error -> no entry
snx_go:
                ; falls through

; dirscan_match: walk the root dir from the entry behind BDOS_SRCHIDX; on the first entry matching the pattern (name_cmp,
; `?` = any) copy its drive byte + 32-byte image to the DTA, leave its index in BDOS_SRCHIDX, return
; A=$00. On a $00 end-mark, past the root, or a read error, return A=$FF. Each entry comes from fr_entry by
; its index, which reads a root sector only when it changes; FAT_DIRSEC is cleared first (snext_body); a
; sector held across calls is served by the read cache's tag (DIR_TAG), as the references read it once.
dirscan_match:
                ld      hl, BDOS_SRCHIDX
                inc     (hl)
                ld      hl, (BDOS_SRCHIDX)  ; a byte
                ld      h, 0
                call    fr_entry            ; HL = the entry in FAT_MBUF; Cy: past the root, or the read failed
                jr      c, dsm_past
                ld      a, (hl)
                or      a
                jr      z, dsm_end          ; $00 = end of directory -> exhausted
                cp      $E5
                jr      z, dirscan_match    ; deleted entry -> skip
                push    hl                  ; Z if the 8.3 name matches the pattern and attr_hl lets the entry
                call    nc_ptr              ; by: the volume label is not a file (the CF-3300's SFIRST
                pop     hl                  ; "????????.???" skips it), nor a hidden / system one unless the
                jr      nz, dirscan_match   ; FCB asked for them
                call    dsm_last            ; a real entry matched: the search stopped there (DLOC steps 4, 5);
                jr      dsm_found           ; sf_dev's made-up device entry does not pass here
dsm_end:
                call    dsm_last            ; the end mark: the search stopped there (FILES on an empty disk:
                                            ; $00, evidence/MSTATE_cf.out)
dsm_past:
                ld      hl, BDOS_SRCHIDX
                dec     (hl)                ; another SNEXT ends here again
; ds_none: no (more) matching entry: A $FF, carry set, HL $00FF. Both references set the carry on every $FF
; answer (disk/docs/bdos/SFIRST.md, Errors); HL $00FF is the CF-3300's after an SFIRST that finds nothing.
; fren_miss is FOPEN's miss exit (clr_f306, scf, A $FF).
; Evidence: evidence/AE_carry_sfirst.out.
ds_none:
                ld      hl, $00FF
fren_miss:
                call     clr_f306   ; dispatcher-flag rule
                scf
frm_ff:
                ld      a, $FF
                ret
; sf_dev -- SFIRST's first act: the scan starts at entry 0. A device name (dev_name: CON, AUX, NUL, LST, PRN,
; whatever the extension) is found here, as the CF-3300 finds it: A 0 and the DTA from a made-up entry -- the
; name, a blank extension, the device code where the attribute goes (the DTA's +13), today's date, zeros --
; through dsm_found, with the index 0, so SNEXT goes on past it. The search FCB is not written.
; Evidence: evidence/DEVNX3_run1.out (COMMAND.COM's COPY CON X searches its source first:
; evidence/COPYCON_bdoswatch.out).
sf_dev:
                ld      a, $FF
                ld      (BDOS_SRCHIDX), a
                call    dev_name            ; Z: a device; HL = its row's end in dev_tab, C
                ret     nz
                pop     af                  ; the body's return: answered here
                ld      a, c
                add     a, $FA
                push    af                  ; the device code
                push    hl
                call    dtag_clr            ; the entry is built over FAT_MBUF
                ld      hl, FAT_MBUF
                ld      bc, 31
                xor     a
                ld      (BDOS_SRCHIDX), a
                call    fill                ; the entry := 32 zeros
                ld      hl, FAT_MBUF + 3
                ld      b, 8
sfd_sp:
                ld      (hl), ' '
                inc     hl
                djnz    sfd_sp              ; +3..10 blanks; HL = +11
                pop     de                  ; DE = the row's end
                pop     af
                ld      (hl), a             ; +11 the device code
                ex      de, hl
                dec     hl
                dec     hl
                dec     hl
                ld      de, FAT_MBUF
                ld      c, 3                ; (B = 0)
                ldir                        ; +0..2 the name
                call    date_fat_word
                ld      (FAT_MBUF + 24), de ; +24..25 the date
                ld      hl, FAT_MBUF
dsm_found:
                ld      de, (DOS_DTAPTR)    ; DE = runtime DTA base
                ld      a, d
                and     $C0
                cp      $40
                jr      nz, dsm_fcb
                ; Into page 1, the RAM under this ROM, the CF-3300 writes the raw directory entry at DTA+1, +0 untouched.
                ; Evidence: evidence/srchfcb_ref.out.
                inc     de
                ld      bc, 32
                call    P1_BLIT
                jr      dsm_done
dsm_fcb:
                ; HL = matched 32-byte directory entry. Build the runtime DTA as the MSX-DOS SFIRST/SNEXT
                ; "found FCB" (drive + unopened FCB), matching stock in every field COMMAND.COM's DIR reads
                ; (name, attribute, time, date, first cluster, size). Layout pinned black-box against stock's
                ; DTA and a readwatch of the DIR formatter's DTA reads (§4.4):
                ;   DTA[0]      = drive (the searched drive + 1)
                ;   DTA[1..11]  = entry[0..10]  (11-byte 8.3 name)
                ;   DTA[12]     = 0  (FCB extent/EX)
                ;   DTA[13]     = entry[11]     (attribute)
                ;   DTA[14]     = 0, DTA[15] = 0
                ;   DTA[16..32] = entry[15..31] (raw: the CF-3300 copies 15..21 too)
                ; The attribute must be at DTA[13]: that is what lets DIR filter volume-label / subdir entries
                ; and count "nn files"; a verbatim raw entry (attribute at DTA[12]) breaks the filter.
                ; CLEAN-ROOM: our own field copy from our own dir walk into the published FCB-result layout.
                push    hl                  ; save entry ptr
                push    de                  ; save DTA base
                ; zero DTA[0..32] (33 bytes) so all gap/unset fields are $00.
                ld      h, d
                ld      l, e                ; HL = DTA base = DE
                ld      bc, 32
                xor     a
                call    fill
                pop     de                  ; DE = DTA base
                pop     hl                  ; HL = matched dir entry
                ; DTA[0] = the searched drive + 1: the FCB's, or the current one for drive code 0. The mount
                ; above selected it into DSK_CURDRV (0 A:, 1 B:), so `B>` with an FCB naming A: gives 1, as
                ; the CF-3300 does; COMMAND.COM runs a program by opening this entry.
                ld      a, (DSK_CURDRV)
                inc     a
                ld      (de), a
                inc     de                  ; DE = DTA+1
                ; DTA[1..11] = entry[0..10] (name)
                call    ldir_11             ; HL = entry+11, DE = DTA+12
                ; DTA[12] stays 0; DTA[13] = entry[11] (attr)
                inc     de                  ; DE = DTA+13
                ldi                         ; entry[11] = attribute; HL = entry+12, DE = DTA+14
                ; DTA[14] stays 0; DTA[16..32] = entry[15..31]: the CF-3300 copies entry[15..21] raw too
                ; (a PC-made disk's creation / access dates; DIR never reads them). Both pointers walk on
                ; from where ldir_11 left them.
                ; Evidence: probes/disk/dosl/d4dir.asm, evidence/dosl_d4_3.out.
                inc     hl
                inc     hl
                inc     hl                  ; HL = entry+15
                inc     de
                inc     de                  ; DE = DTA+16
                ld      bc, 17
                ldir                        ; -> DTA[16..32]
                ld      hl, -4
                add     hl, de              ; the size, DTA +29
                call    rec_cnt
                ld      hl, (DOS_DTAPTR)
                ld      bc, 15
                add     hl, bc
                ld      (hl), a             ; +15 = the record count
dsm_done:
                xor     a                   ; A = $00 = found
                ret



; --- relocated bodies (tier2-m24-fclose-multicluster-spec.md §6) --

; xb_inst -- copy the transfer block to XFER. Clobbers BC, DE, HL.
xb_inst:
                call    put_block
                dw      xb_end - xb_blk, XFER
; xb_blk .. xb_end, the transfer block, is position-independent: inside it only `jr` / `djnz`, and the absolute `call`s of xb_ram are
; made at XFER, where nothing else runs them. The same bytes move a sector from this ROM (xb_go, IY = FDC_STATUS)
; and, copied to XFER ($EF95, xb_inst) for a buffer in pages 0-1, through the page-2 window (IY = FDC_STATUS +
; $4000). Both references move such a sector with code in that page-3 area, page 1 RAM and the interface in page
; 2, and switch both pages with ENASLT. Evidence: evidence/AE_pagecase_ram.out, evidence/AE_pagecase_slotw.out.
xb_blk:
; xb_ram -- (at XFER only) page 2 := this ROM (its registers at $BFxx), page 1 := the RAM, both with ENASLT ($0024:
; the BIOS's under BASIC, BR_ENASLT's page-3 switch under MSX-DOS); xb_go with C = 0 (no windows: an interrupt's
; slot restore would undo the switch); then page 1 := this ROM, page 2 := the RAM. In: B = the command, HL = the
; buffer. Clobbers every register but IX; IY = FDC_STATUS + $4000.
                push    hl
                push    bc
                ld      a, (HOOK_SLOT)
                ld      h, $80
                call    $0024               ; page 2 := this ROM
                pop     bc
                pop     hl
                call    WA_SEG_RAM          ; page 1 := the RAM
                ld      c, 0                ; masked: page 1 is not this ROM (IY: dskio_route's)
                call    XFER + (xb_go - xb_blk)
                call    WA_SEG_ROM          ; page 1 := this ROM
                ld      a, (RAMAD0 + 2)
                ld      h, $80
                jp      $0024               ; page 2 := the RAM
; xb_go -- the data phase of the command B just issued (CMD_READ or CMD_WRITE): 512 bytes from / to (HL), HL past them.
; Ends at the 512th byte or when the command ends first (the status then says why). IY = the registers (+0 status,
; +3 data). C = 0: interrupts stay off. Else the wait for the FIRST byte lets a pending interrupt in after 256 looks at the
; status, 4.4 ms: the next sector on the track has come by then (4.2 ms), so a run of sectors is never disturbed. An interrupt
; that meets the first byte costs the sector and a turn of the disk. On an MSX2 it takes 2 ms, on an MSX1 mostly 0.6. So on
; an MSX1 it is let in every 4.4 ms, as keys are read at each third one only, and else once: the CF-3300 lets
; interrupts in while it waits, the NMS 8250 does not. A byte has to be taken within 32 us (114 T-states) of its DRQ: a look and
; the way to the byte take 109. Clobbers A - E but keeps IX, IY.
; Evidence: evidence/diskwait_probe.out, evidence/fdcseq_win_diag.out, evidence/fdcdi_full.out.
xb_go:
                ld      e, 2                ; two 256-byte halves
                ld      a, b
                ld      b, 0                ; djnz 0 -> 256 iterations
                cp      CMD_WRITE           ; Cy: a read, kept until the first byte
                inc     c
                dec     c
                jr      z, xb_masked
xb_poll:
                ld      a, (iy+0)
                bit     1, a                ; DRQ?
                jr      z, xb_none
                jr      nc, xbw_byte
xbr_byte:
                ld      a, (iy+3)
                ld      (hl), a
                inc     hl
                djnz    xbr_wait
                dec     e
                ret     z
xbr_wait:
                ld      a, (iy+0)
                bit     1, a                ; DRQ?
                jr      nz, xbr_byte
                bit     0, a                ; BUSY?
                jr      nz, xbr_wait
                ret                         ; ended without a DRQ
xb_none:
                dec     c
                jr      nz, xb_poll
                bit     0, a                ; BUSY?
                ret     z                   ; ended without a DRQ
                ei
                nop                         ; a pending interrupt is taken here
                di
                ld      a, ($002D)          ; the generation: with C not 0 page 0 is the BIOS
                ld      d, a
                inc     d
                dec     d
                jr      z, xb_poll          ; an MSX1 (Cy as it was)
xb_masked:
                jr      c, xbr_wait
xbw_wait:
                ld      a, (iy+0)
                bit     1, a                ; DRQ?
                jr      nz, xbw_byte
                bit     0, a                ; BUSY?
                jr      nz, xbw_wait
                ret
xbw_byte:
                ld      a, (hl)
                ld      (iy+3), a
                inc     hl
                djnz    xbw_wait
                dec     e
                jr      nz, xbw_wait
                ret
xb_end:

; dskio_route -- where this sector's 512 bytes at HL go. Keeps BC, DE, HL; P1_DEST := HL.
;   pages 2-3: IY = FDC_STATUS (from this ROM), Cy = 0;
;   wholly in pages 0-1: IY = FDC_STATUS + $4000 (through XFER), Cy = 0;
;   across $8000: IY = FDC_STATUS, FDC_DEST := FAT_MBUF, Cy = 1 (the caller moves the
;   bytes with P1_BLIT).
dskio_route:
                ld      (P1_DEST), hl
                ld      iy, FDC_STATUS
                ld      a, h
                add     a, a
                ccf
                ret     nc                  ; pages 2-3
                call    gate
                jr      nz, drt_g           ; behind another disk ROM XFER is not ours
                ld      a, l
                add     a, $FF              ; Cy: L <> 0
                ld      a, h
                adc     a, 0                ; the buffer's last byte is below $8000 iff this is below $7F
                cp      $7F
                ccf                         ; Cy: across $8000
                call    c, dtag_clr         ; the bounce overwrites FAT_MBUF
                jr      c, drt_bnc
                ld      iy, FDC_STATUS + $4000
                ret
drt_g:
                ld      a, h
                cp      $3E
                ccf
                ret     nc                  ; wholly in page 0
drt_bnc:
                push    hl
                ld      hl, (SECBUF)        ; = FAT_MBUF; the first disk ROM's own buffer
                ld      (FDC_DEST), hl
                pop     hl
                scf
                ret
; bdos_seqwrite_body: bdos_seqwrite (tier2-m26-spec.md); disk/fat.asm's bdos_seqwrite is a 3-byte `jp` thunk
; to here, so the body stays clear of the canonical $30 WRABS dispatch address $4720. No external code jumps
; into bsw_ok/bsw_full/bsw_err/wrbytes_add_recsize's middle.
; Evidence: evidence/diskngram.py.
bdos_seqwrite_body:
                ; The writer's state comes from this FCB, per call, as WRBLK's (wrblk_fcbstate + wrblk_seek): a
                ; mount if never mounted, the entry from +25; then swr_pos
                ; (disk/driver.asm) walks to sector n. Nothing of a writer survives in BDOS_WR* between calls:
                ; two FMAKE'd writers alternate, and a BASIC disk operation in between rewrites FWR_*
                ; harmlessly.
                ; No write mode: the CF-3300 takes SEQWRITE on an FCB that FOPEN opened, and writes at the FCB's
                ; record R (EX * 128 + CR), not at the size. The record goes to sector n = R >> 2 at
                ; (R AND 3) * 128; the sector is read first when it holds file bytes, and the size becomes
                ; max(size, (R + 1) * 128).
                call    wrblk_fcbstate      ; IX = the FCB (wrseq_body)
                jp      c, bsw_err          ; the mount failed
                call    swr_pos
                ld      hl, (FAT_CURCLUS)
                ld      (BDOS_WRCLUS), hl
                ld      a, (FAT_CLUSSEC)
                ld      (BDOS_WRSECIDX), a  ; SPC when n starts a cluster not yet chained
                ; HL = BDOS_WRBUFLEN := the file's bytes in sector n
; swr_have -- BDOS_WRBUFLEN := HL := the file's bytes in sector n (WRBLK_CURSEC, swr_pos's):
; 512 before the size's sector, size AND 511 in it, 0 past it. bdos_seqwrite_body reads the
; sector first when it is not 0 (the record may land among file bytes: SEQWRITE writes at the
; FCB's record). Clobbers A, DE.
                ld      hl, (FAT_FILESIZE + 1)
                call    hl_shr1             ; HL = size >> 9
                ld      de, (WRBLK_CURSEC)  ; DE = n
                or      a
                sbc     hl, de
                ld      hl, 0
                jr      c, sh_set           ; n past the size's sector: 0
                ld      h, 2
                jr      nz, sh_set          ; before it: 512
                ld      hl, (FAT_FILESIZE)
                ld      a, h
                and     1
                ld      h, a                ; in it: size AND 511
sh_set:
                ld      (BDOS_WRBUFLEN), hl
                ; Eager disk-full onset (tier2-m34-wrseq-diskfull-spec.md §3.1): at a sector start that would
                ; need a NEW cluster, confirm one is available before buffering/counting this record, as
                ; ffds_nopad_body's own needs-a-new-cluster test does, so the real allocation (at flush time)
                ; never fails after we have answered A=$00.
                ld      a, h                ; HL = BDOS_WRBUFLEN (just stored)
                or      l
                jr      nz, bsw_mid         ; mid-sector: cluster already validated
                ld      hl, (BDOS_WRCLUS)
                ld      a, h
                or      l
                jr      z, bsw_first        ; no cluster yet (fresh file)
                call    spc_a
                dec     a
                ld      hl, BDOS_WRSECIDX
                cp      (hl)
                jr      nc, bsw_m34_buffer  ; sector index < sectors per cluster: room in the current cluster
bsw_m34_needclus:
                call    fat_have_free_cluster ; Cy=0 a $000 cluster exists; Cy=1 none
                jr      nc, bsw_m34_buffer
bsw_full:                                   ; disk full before any buffering: A = 1, Cy = 1 on every way in
                ld      a, $01
                ret
                ; The FIRST cluster is claimed at record 0, not at the first sector flush: the CF-3300's FCB has
                ; +26 / +28 from its first SEQWRITE. The flush then finds BDOS_WRCLUS set and BDOS_WRSECIDX 0
                ; (FMAKE's) and writes into it. No free cluster: A = 1 before any buffering.
                ; Evidence: evidence/bdosfcb_run5.out.
bsw_first:
                ld      hl, 0               ; a new file: from cluster 2
                call    fat_alloc_cluster   ; HL = the cluster, marked end-of-chain
                jr      c, bsw_full
                ld      (BDOS_WRFIRST), hl
                ld      (BDOS_WRCLUS), hl
                jr      bsw_m34_buffer
                ; The writer keeps nothing in the shared buffer between calls: a record buffered here would be
                ; overwritten by another file's RDBLK (SECTOR_BUF is everyone's). Every record is written
                ; through; a mid-sector record re-reads the sector as far as it is written (dout_write's
                ; pattern); BDOS_WRBUFLEN is "bytes of this sector on disk".
                ; Evidence: evidence/seqmix_run1.out.
bsw_mid:
                call    dout_secread        ; (FWR_CLUS, FWR_SECIDX) -> FAT_DBUF
                jr      c, bsw_full
bsw_m34_buffer:
                ; copy RECSIZE bytes DTA -> SECTOR_BUF + (R AND 3) * 128 (the record's place in sector n, not
                ; the size's)
                call    swr_r               ; HL = R
                ld      a, l
                and     3
                rra                         ; (Cy = 0 from the `and`, as srl's)
                ld      h, a
                ld      a, 0
                rra
                ld      l, a                ; HL = (R AND 3) * 128
                call    dta_rec_w           ; DE = SECTOR_BUF + the record's end (a new sector first writes the held one)
                ex      de, hl
                ld      de, -SECTOR_BUF
                add     hl, de              ; HL = the record's end in the sector
                ld      de, (BDOS_WRBUFLEN)
                ex      de, hl
                or      a
                sbc     hl, de              ; CF: the record ends past the file's bytes in
                ex      de, hl              ; sector n -- exactly when the file grows
                call    c, swr_grow         ; (HL = the record's end in the sector)
                ; the sector is held, not written: the CF-3300 writes it when the writes leave it, at FCLOSE,
                ; DSKRST or WRBLK. Full or not (the pad zeros the rest).
                call    wrseq_flush
                jr      c, bsw_full         ; disk full / write error
                ; (no post-write fix-up: the next call re-derives BDOS_WRBUFLEN and BDOS_WRSECIDX)
bsw_ok:
                xor     a                   ; A = $00 success
                ret


rdrnd_body:
                call    fcb_ix              ; IX = kernel FCB-copy pointer, its drive
                ld      a, (ix+33)          ; CR := r0 MOD 128 first: the CF-3300 sets it
                and     $7F                 ; past the end of the file too (A = 1)
                ld      (ix+32), a
                call    rrnd_position
                jp      c, rrnd_eof
                call    bsr_have            ; A = $00 record delivered
                jr      wrrnd_ok            ; CR, EX and the cluster fields, as WRRND / WRZER

wrrnd_body:
                call    dev_wr128           ; IX = kernel FCB-copy pointer, its drive (a device: answered there)
                ld      (ix+14), 0          ; +14 := 0, as RDRND's rdrnd_ex does: the CF-3300 clears it on an in-file WRRND too
                                            ; Evidence: evidence/bdosfcb_run2.out.
                call    rrnd_position
                jr      c, wrrnd_ext        ; past EOF: wrrnd_ext grows the file (WRBLK's machinery)
                ; SECTOR_BUF holds the record's sector (srd_pos loaded it, or found it there): the caller's
                ; record goes over its place, and the sector is held, not written. As the CF-3300, which
                ; issues no FDC command for a WRRND inside the file: the held sector goes out when another
                ; one is needed (dbuf_chk), or at FCLOSE / DSKRST, like WRSEQ's and WRBLK's.
                ; Evidence: evidence/WRRND_fdc.out.
                call    dta_from_dos
                ld      hl, (RDBLK_BUFPOS)
                call    dta_rec             ; the caller's record -> its place in SECTOR_BUF
                call    frs_head            ; DE = the sector (srd_pos found it: Cy = 0)
                call    dbuf_hold           ; held
                call    fcb_mark_written    ; +20..23 date/time, +24's 40h cleared
                call    wrrnd_extend        ; the size grows when the record ends past it (a size
                                            ; that is not a whole number of records)
wrrnd_ok:                                   ; (RDRND's and WRZER's success too)
                call    rdrnd_ex            ; CR / EX from RR, +14 := 0, +28..31 the record's cluster
wrrnd_zero:                                 ; (RDRND's success exit too)
                jp      fw_hl0              ; A = HL = 0, $F306 := 0, an `xor a`'s flags: rrnd_finish's own result for these
; wrrnd_ext: WRRND / WRZER past the end of the file. rrnd_position refuses there, yet the CF-3300 writes it.
; WRBLK already grows a file from the FCB's own state (wrblk_fcbstate / wroe_ext) and leaves the sectors an
; extension skips unwritten, which is WRRND's face on the CF-3300 (the disk's bytes kept). So: one record
; of 128 bytes by wrblk_body -- FCB +14..15 := 0 for it (WRBLK's 128 default), +14 left 0 after and +15 put
; back, as the CF-3300 leaves them -- with RR put back after (WRBLK advances it, WRRND does not), then
; WRRND's own success tail; a failure keeps WRBLK's A (1 full, 2 I/O). IX = the FCB copy (wrrnd_body set it).
; Evidence: probes/disk/wrzer.asm, evidence/bdosx9_stock.out, evidence/wrzer_stock3.out, evidence/WRRND_fdc.out.
wrrnd_ext:                                  ; (a record past 1 MB: wrblk_huge answers
                push    ix                  ; disk full, A = 1, passed on below)
                pop     de                  ; DE = the FCB copy (wrblk_body's input)
                ld      h, (ix+15)
                push    hl                  ; +15
                xor     a
                ld      (ix+14), a
                ld      (ix+15), a          ; record size 0 = 128
                call    get_rr
                push    hl                  ; RR (r0 / r1: the record WRRND names)
                ld      hl, 1
                call    wrblk_body          ; A = 0 ok / 1 disk full / 2 I/O
                pop     hl
                call      set_rr          ; RR as it was
                pop     hl
                ld      (ix+15), h          ; +15 as it was
                or      a
                jr      z, wrrnd_ok
                ld      h, 0                ; a refused WRRND answers as the CF-3300's:
                ld      l, a                ; HL = A (L 1 on a full disk; an I/O error's L is unmeasured)
                ld      a, (ix+33)          ; and CR := r0 as on success
                ld      (ix+32), a
                ld      a, l                ; (F: the `or a`'s still)
                jp      rrnd_finish
