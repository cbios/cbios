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

; getalloc_body: the $505D kernel GETALLOC-time entry (disk/docs/bdos/ALLOC.md).
; BDOS $1B GETALLOC: return the volume's allocation geometry.
;
; Counts the $000 (free) entries of clusters 2..(rawTotal-1) with fcf_count (basic/fat-prim-body.inc, DSKF's
; count) over the RAM image the mount just loaded.
;
; It clears the dispatcher's HL-passthrough flag ($F306) before `ret`, loading the final A value after the
; clear: otherwise the kernel's common BDOS-exit path overwrites our HL with a mirror of our own A/BC.
;
; Any FDC read error takes the fail-safe exit (A=0 BC=$0200 DE=0 HL=0), as fat_total_clusters' own
; "report no free space" error posture.
;
; CLEAN-ROOM: our own FAT scan (fat_mount + fcf_count over the image) + the published GETALLOC A/BC/DE/HL
; contract (map.grauw.nl MSX-DOS BDOS functions) + the black-box-pinned $F306 dispatcher-flag semantics (no
; stock code decoded).
;   out (success): A=sectors per cluster BC=$0200 DE=total data clusters
;                  HL=free-cluster count ; ($F306):=$00
;                  IX = the drive's DPB ($F195 A:, $F1AA B:, as the CF-3300), IY = its FAT image
;                  ($E595 A:, $DF94 B:, as the CF-3300; img_base)
;   out (fail-safe): A=0 BC=$0200 DE=0 HL=0
getalloc_body:
                ld      a, (DRVCNT)
                cp      e
                sbc     a, a                     ; a drive the machine does not have: A = $FF, nothing read, as both
                ret     c                        ; references (evidence/AE_xdrvb.out)
                ; Under MSX-DOS the drive E names (0 the current, 1 A, 2 B) is the operation's: fat_mount selects
                ; it (B's diskette is asked for on one drive, as the CF-3300 does), as fcb_drv does. Under BASIC
                ; the cell is its parser's: left alone.
                in      a, ($A8)
                and     3
                jr      z, ga_mnt
                ; Evidence: evidence/AE_getalloc_b_scr.out.
                ld      a, e
                ld      (DK_FCB_DRV), a
ga_mnt:
                call    fat_mount               ; geometry -> FAT_* scratch, the FAT -> its image
                jr      c, ga_fail
                call    dpb_ptr                 ; HL = the drive's DPB
                push    hl
                call    img_base                ; IY := its FAT image (the published contract)
                push    de
                pop     iy
                ld      bc, $FFFF               ; no limit
                call    fcf_count               ; DE = free clusters
                ex      de, hl                  ; HL := free-cluster count (final)
                call    fat_total_clusters      ; DE := rawTotal
                dec     de
                dec     de                       ; DE := total data clusters (final)
                call     clr_f306   ; clear the dispatcher's HL-passthrough flag
                call    spc_a         ; A := sectors/cluster (final)
                pop     ix                       ; IX := the drive's DPB
                jr      ga_bc
ga_fail:
                call     clr_f306   ; as the success path (A = 0 already forces free_bytes = 0)
                ld      d, a                     ; DE = HL = 0 from clr_f306's A = 0
                ld      e, a
                ld      h, a
                ld      l, a
ga_bc:
                ld      bc, $0200                ; BC := bytes/sector
                or      a                        ; Cy = 0 (A = 0 on the failure path)
                ret

; sfirst_body: BDOS SFIRST ($11): find the first matching root-dir entry.
;   in:  DE -> search FCB (name pattern at DE+1) ; out: A=$00 found / $FF none
; SFIRST is "cursor := 0, then SNEXT". The cursor is reset before the mount, so a SFIRST whose mount fails
; leaves it at 0; fat_mount and the DTA copy do not read it.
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
sfirst_body:
                call    sf_dev              ; scan cursor := entry 0; a device name is found there
                ; falls into snext_body

; snext_body: BDOS SNEXT ($12): resume from BDOS_SRCHIDX, find the NEXT match.
;   in:  DE -> search FCB (name pattern at DE+1) ; out: A=$00 found / $FF exhausted
snext_body:
                call    fcb_drv             ; the search's drive (SNEXT's DE is the search FCB, as SFIRST's)
                inc     de                  ; DE -> the 11-byte 8.3 pattern (FCB+1)
                ld      (FAT_NAMEPTR), de   ; dirscan_match compares against this
                ld      hl, (BDOS_SRCHIDX)  ; 0: SFIRST (sf_dev), which mounts as any call: past the 1 s
                ld      a, h                ; window the CF-3300 reads the media sector and the FAT again
                or      l
                jr      z, snx_full
                ld      a, (DK_FCB_DRV)     ; SNEXT: the drive select first (the swap prompt, as fat_mount's)
                call    dsel_bdos
                ld      a, (IMG_ST)         ; then a mount SFIRST left loaded is kept, however old: the CF-3300
                rrca                        ; and the VG-8020 read no media sector between a DIR's root sectors,
                jr      nc, snx_full        ; 2.7 s apart (evidence/AE_dirsnext.out)
                call    dpb_geo             ; the geometry cells from the DPB, Cy = 0
                jr      snx_go
snx_full:
                call    fat_mount           ; no image: the full mount
                jr      c, ds_none          ; disk error -> no entry
snx_go:
                ld      hl, 0
                ld      (FAT_DIRSEC), hl    ; no root sector held: fr_entry reads the first one
                ; fall through: BDOS_SRCHIDX already points at the next entry.

; dirscan_match: walk the root dir from BDOS_SRCHIDX; on the first entry matching the pattern (name_cmp,
; `?` = any) copy its drive byte + 32-byte image to the DTA, set BDOS_SRCHIDX := match-index + 1, return
; A=$00. On a $00 end-mark, past the root, or a read error, return A=$FF. Each entry comes from fr_entry by
; its index, which reads a root sector only when it changes; FAT_DIRSEC is cleared first (snext_body); a
; sector held across calls is served by the read cache's tag (DIR_TAG), as the references read it once.
dirscan_match:
                call    srch_entry          ; HL = the entry in FAT_MBUF; Cy: past the root, or the read failed
                jr      c, ds_none
                ld      a, (hl)
                or      a
                jr      z, dsm_end          ; $00 = end of directory -> exhausted
                cp      $E5
                jr      z, dsm_skip         ; deleted entry -> skip
                push    hl                  ; Z if the 8.3 name matches the pattern and attr_hl lets the entry
                call    nc_ptr              ; by: the volume label is not a file (the CF-3300's SFIRST
                pop     hl                  ; "????????.???" skips it), nor a hidden / system one unless the
                jr      z, dsm_hit          ; FCB asked for them
dsm_skip:
                call    dsm_bump            ; BDOS_SRCHIDX += 1 (advance past this one)
                jr      dirscan_match
dsm_end:
                call    dsm_last            ; the end mark: the search stopped there (FILES on an empty disk:
                jr      ds_none             ; $00, evidence/MSTATE_cf.out)
dsm_hit:
                call    dsm_last            ; a real entry matched: the search stopped there (DLOC steps 4, 5);
                jr      dsm_found           ; sf_dev's made-up device entry does not pass here
; dsm_last -- DIR_LAST := the scan cursor's entry. Trashes A.
dsm_last:
                ld      a, (BDOS_SRCHIDX)
                ld      (DIR_LAST), a
                ret
; sf_dev -- SFIRST's first act: the scan cursor := entry 0. A device name (dev_name: CON, AUX, NUL, LST, PRN,
; whatever the extension) is found here, as the CF-3300 finds it: A 0 and the DTA from a made-up entry -- the
; name, a blank extension, the device code where the attribute goes (the DTA's +13), today's date, zeros --
; through dsm_found, which leaves the cursor at 1, so SNEXT goes on past it. The search FCB is not written.
; Evidence: evidence/DEVNX3_run1.out (COMMAND.COM's COPY CON X searches its source first:
; evidence/COPYCON_bdoswatch.out).
sf_dev:
                ld      hl, 0
                ld      (BDOS_SRCHIDX), hl
                call    dev_name            ; Z: a device; HL = its row's end in dev_tab, C
                ret     nz
                pop     af                  ; the body's return: answered here
                ld      a, c
                add     a, $FA
                push    af                  ; the device code
                push    hl
                call    dtag_clr            ; the entry is built over FAT_MBUF
                ld      hl, FAT_MBUF
                ld      de, FAT_MBUF + 1
                ld      bc, 31
                ld      (hl), b
                ldir                        ; the entry := 32 zeros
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
                ld      bc, 3
                ldir                        ; +0..2 the name
                call    date_fat_word
                ld      (FAT_MBUF + 24), de ; +24..25 the date
                ld      hl, FAT_MBUF
dsm_found:
                call    dsm_p1_pre          ; fill a scratch, blit it after (dsm_p1_post)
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
                ld      de, (DOS_DTAPTR)    ; DE = runtime DTA base
                push    de                  ; save DTA base
                ; zero DTA[0..32] (33 bytes) so all gap/unset fields are $00.
                ld      h, d
                ld      l, e                ; HL = DTA base = DE
                ld      (hl), 0
                inc     de                  ; DE = DTA+1
                ld      bc, 32
                ldir                        ; propagate the $00 across DTA[1..32]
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
                call    dsm_p1_post         ; the 33 bytes to the real DTA
                call    dsm_bump            ; BDOS_SRCHIDX := match-index + 1
                xor     a                   ; A = $00 = found
                ret



; --- relocated bodies (tier2-m24-fclose-multicluster-spec.md §6) --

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
; xb_go -- the data phase of the command B just issued (bit 5: a write): 512 bytes from / to (HL), HL past them.
; Ends at the 512th byte or when the command ends first (the status then says why). IY = the registers (+0 status,
; +3 data). C <> 0: the wait for the FIRST byte opens interrupt windows, two status reads per window -- a 2DD byte
; must be taken within 32 us of its DRQ. Clobbers A, B, E.
; Evidence: evidence/fdcseq_win_diag.out, evidence/fdcdi_full.out.
xb_go:
                ld      e, 2                ; two 256-byte halves
                bit     5, b
                ld      b, 0                ; djnz 0 -> 256 iterations
                jr      nz, xb_wr
                inc     c
                dec     c
                jr      z, xbr_wait         ; no windows
xbr_poll:
                ld      a, (iy+0)
                bit     1, a
                jr      nz, xbr_byte        ; the first DRQ: take the byte at once
                bit     0, a
                ret     z                   ; ended without a DRQ
                ld      a, (iy+0)
                bit     1, a
                jr      nz, xbr_byte
                ei
                nop                         ; a pending interrupt is taken here
                di
                jr      xbr_poll
xbr_wait:
                ld      a, (iy+0)
                bit     1, a                ; DRQ?
                jr      nz, xbr_byte
                bit     0, a                ; BUSY?
                jr      nz, xbr_wait
                ret                         ; ended without a DRQ
xbr_byte:
                ld      a, (iy+3)
                ld      (hl), a
                inc     hl
                djnz    xbr_wait
                dec     e
                jr      nz, xbr_wait
                ret
xb_wr:
                inc     c
                dec     c
                jr      z, xbw_wait
xbw_win:
                ei
                nop                         ; a pending interrupt is taken here
                di
                ld      a, (iy+0)
                bit     1, a
                jr      nz, xbw_byte        ; the first DRQ
                bit     0, a
                jr      nz, xbw_win
                ret                         ; ended without a DRQ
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

; xb_inst -- copy the transfer block to XFER. Clobbers BC, DE, HL.
xb_inst:
                ld      hl, xb_blk
                ld      de, XFER
                ld      bc, xb_end - xb_blk
                ldir
                ret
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
                ld      a, l
                add     a, $FF              ; Cy: L <> 0
                ld      a, h
                adc     a, 0                ; the buffer's last byte is below $8000 iff this is below $7F
                cp      $7F
                ccf                         ; Cy: across $8000
                jr      c, drt_bnc
                ld      iy, FDC_STATUS + $4000
                ret
drt_bnc:
                call    dtag_clr            ; the bounce overwrites FAT_MBUF
                push    hl
                ld      hl, FAT_MBUF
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
                call    swr_have            ; HL = BDOS_WRBUFLEN := the file's bytes in sector n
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


; fdel_body: MSX-DOS-1 kernel FDEL ($13), the body of canonical entry $436C.
; Contract: disk/docs/bdos/FDEL.md.
; CLEAN-ROOM. One walk of the root (fat_find, then ff_resume after each match), as both references (evidence/AE_dirkeepdos.out, DKD): each entry that matches
; the name gets $E5, its sector is written at once, and only then is its
; chain freed in the FAT image, so a refused write (Abort) leaves the FAT untouched (evidence/AE_wpdel.out); the
; walk goes on to the end for more matches, and the FAT goes out once after it. Entry: DE = the kernel's FCB copy
; (IX from fcb_ix, the name at IX+1). A miss -- nothing matched, no disk, or a read error before any match --
; answers $FF as SFIRST's (ds_none); a read error after a match ends the walk there. A failed write: A = 2.
; fat_find keeps its own rules: the name with `?`, and attr_hl's (the label, hidden and system entries).
; Evidence: probes/disk/dosl/d5rendel.asm, evidence/dosl_d5_2.out.
fdel_body:
                call    fcb_mount           ; IX = kernel FCB-copy pointer (DE kept)
                jp      c, ds_none
                call    ff_ix               ; the first match: HL = it, B = the entries left in its sector
                jp      c, ds_none          ; none: A $FF, carry set, HL $00FF, as the CF-3300
fdx_lp:
                call    fdx_del             ; $E5, the sector written, the chain freed (disk/driver.asm)
                jp      c, fren_ioerr       ; clr_f306, CF, A = 2
                call    ff_resume           ; the walk goes on past it (disk/kernel.asm)
                jr      nc, fdx_lp
                jp      fdx_end             ; the FAT once (disk/pageenv.asm)



; rrnd_position / rdrnd_body / wrrnd_body: MSX-DOS 1 RDRND ($21) and WRRND ($22), the bodies of the
; canonical entries $4788 / $4793. Entry: DE = the kernel's copy of the FCB (IX once fcb_ix / dev_wr128 ran);
; the random record is +33..34 (r0, r1).
;
; rrnd_position is SEQREAD's positioner (srd_pos) entered with the random record instead of EX * 128 + CR:
; from the FCB's own size, chain start and running cluster, no directory or FAT re-read. Cy = 1: the record
; starts at or past the end of the file (or the disk is unreadable). Cy = 0: SECTOR_BUF holds the record's
; sector, BDOS_RECIDX its place in it, BDOS_BYTESLEFT what the file has from it on. RDRND then delivers it as
; SEQREAD does (bsr_have); WRRND writes over it and holds the sector, or, past the end, grows the file
; through WRBLK (wrrnd_ext).
;
; Exit: A = 0, HL = 0 on success. Both set CR := r0 MOD 128 and EX := RR >> 7, as the references do.
rrnd_position:
                call    dta_from_dos
                call    get_rr              ; HL = the record (r0 / r1)
                jp      srd_hl


rdrnd_body:
                call    fcb_ix              ; IX = kernel FCB-copy pointer, its drive
                ld      a, (ix+33)          ; CR := r0 MOD 128 first: the CF-3300 sets it
                and     $7F                 ; past the end of the file too (A = 1)
                ld      (ix+32), a
                call    rrnd_position
                jr      c, rrnd_eof
                call    bsr_have            ; A = $00 record delivered
                jr      wrrnd_ok            ; CR, EX and the cluster fields, as WRRND / WRZER
rrnd_eof:
                ld      hl, 1               ; past the end of the file: A = HL = 1, as the CF-3300
                ld      a, l
                jr      rrnd_finish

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
                ld      a, (BDOS_RECIDX)
                ld      h, a
                ld      l, 0
                call    hl_shr1             ; HL = BDOS_RECIDX * 128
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
rrnd_finish:                                ; shared tail: dispatcher-flag rule, preserve A and HL
                ; No FAT write-back here: the CF-3300 writes no FAT sector during WRBLK / WRRND / WRZER calls,
                ; only at FCLOSE. zerobas's FAT is a whole RAM image, so its write-back is FCLOSE's
                ; (close_read -> fdu_write -> img_flush). clr_f306 touches A / F only.
                ; Evidence: evidence/AE_fdcseq_calls.out.
                push    af
                call     clr_f306
                pop     af
                ret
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
                jr      rrnd_finish
