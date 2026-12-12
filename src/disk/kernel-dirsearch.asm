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
;   - no attribute filter except the volume label (dsm_entloop skips it, as the CF-3300): every other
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
;   out (success): A=(FAT_SECPERCLUS) BC=$0200 DE=total data clusters
;                  HL=free-cluster count ; ($F306):=$00
;   out (fail-safe): A=0 BC=$0200 DE=0 HL=0
getalloc_body:
                ; Under MSX-DOS the drive E names (0 the current, 1 A, 2 B) is the operation's: fat_mount selects
                ; it (B's diskette is asked for on one drive, as the CF-3300 does), as fcb_drv does. Under BASIC
                ; the cell is its parser's: left alone.
                in      a, ($A8)
                and     3
                jr      z, ga_mnt
                ; Evidence: scratchpad/AE_getalloc_b_scr.out.
                ld      a, e
                ld      (DK_FCB_DRV), a
ga_mnt:
                call    fat_mount               ; geometry -> FAT_* scratch, the FAT -> its image
                jr      c, ga_fail
                ld      bc, $FFFF               ; no limit
                call    fcf_count               ; DE = free clusters
                ex      de, hl                  ; HL := free-cluster count (final)
                call    fat_total_clusters      ; DE := rawTotal
                dec     de
                dec     de                       ; DE := total data clusters (final)
                call     clr_f306   ; clear the dispatcher's HL-passthrough flag
                ld      a, (FAT_SECPERCLUS)      ; A := sectors/cluster (final)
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
; Evidence: scratchpad/AE_carry_sfirst.out.
ds_none:
                ld      hl, $00FF
fren_miss:
                call     clr_f306   ; dispatcher-flag rule
                scf
frm_ff:
                ld      a, $FF
                ret
sfirst_body:
                ld      hl, 0
                ld      (BDOS_SRCHIDX), hl  ; scan cursor := entry 0
                ; falls into snext_body

; snext_body: BDOS SNEXT ($12): resume from BDOS_SRCHIDX, find the NEXT match.
;   in:  DE -> search FCB (name pattern at DE+1) ; out: A=$00 found / $FF exhausted
snext_body:
                call    fcb_drv             ; the search's drive (SNEXT's DE is the search FCB, as SFIRST's)
                inc     de                  ; DE -> the 11-byte 8.3 pattern (FCB+1)
                ld      (FAT_NAMEPTR), de   ; dirscan_match compares against this
                call    fat_mount           ; (re)parse BPB -> FAT_FIRSTROOT/FAT_FIRSTDATA
                jr      c, ds_none          ; disk error -> no entry
                ; fall through: BDOS_SRCHIDX already points at the next entry.

; dirscan_match: walk the root dir from BDOS_SRCHIDX; on the first entry matching the pattern (name_cmp,
; `?` = any) copy its drive byte + 32-byte image to the DTA, set BDOS_SRCHIDX := match-index + 1, return
; A=$00. On a $00 end-mark or all sectors scanned, return A=$FF. The sector cursor is rebuilt from
; BDOS_SRCHIDX alone (idx>>4 = sectors to skip; idx&15 = entry-in-sector), so FAT_DIRSEC/FAT_DIRREM are
; never kept across calls (§4.3/§4.4).
dirscan_match:
                ; sectorsToSkip = BDOS_SRCHIDX >> 4  (16 entries per 512-B sector)
                ld      hl, (BDOS_SRCHIDX)
                ld      b, 4
dsm_shr:
                call    hl_shr1
                djnz    dsm_shr             ; HL = idx >> 4 = sector offset
                push    hl                  ; kept for DIRREM below
                ; FAT_DIRSEC := FAT_FIRSTROOT + sectorOffset
                ld      de, (FAT_FIRSTROOT)
                add     hl, de
                ld      (FAT_DIRSEC), hl
                ; FAT_DIRREM := FAT_ROOTSECS - sectorOffset
                call    fat_rootsecs        ; HL = root sectors
                pop     de                  ; DE = sector offset
                or      a
                sbc     hl, de
                jr      z, ds_none          ; already past the last root sector
                jr      c, ds_none          ; (defensive) offset beyond root
                ld      (FAT_DIRREM), hl
dsm_secloop:
                call    dir_ldm             ; HL = FAT_MBUF, the sector read; Cy: none left, or an FDC error
                jr      c, ds_none          ; -> exhausted (no entry)
                ; start entry-in-sector = BDOS_SRCHIDX & 15; HL = FAT_MBUF + entry*32
                ld      a, (BDOS_SRCHIDX)
                and     $0F
                ld      c, a                ; C = entry index within this sector
                ld      b, a                ; (Z from the `and $0F`: the loads keep it)
                jr      z, dsm_athl
dsm_addent:
                ld      de, 32
                add     hl, de
                djnz    dsm_addent
dsm_athl:
                ld      a, 16
                sub     c
                ld      b, a                ; B = entries left in THIS sector (16-C)
dsm_entloop:
                ld      a, (hl)
                or      a
                jr      z, ds_none          ; $00 = end of directory -> exhausted
                cp      $E5
                jr      z, dsm_skip         ; deleted entry -> skip
                push    hl                  ; the volume label (attr bit 3) is not a file: the CF-3300's
                push    bc                  ; SFIRST "????????.???" skips it
                call    nc_ptr              ; Z if the 8.3 name matches the pattern; then HL = entry+11
                jr      nz, dsm_nm
                bit     3, (hl)             ; a match that is the label is skipped
dsm_nm:
                pop     bc
                pop     hl
                jr      z, dsm_found
dsm_skip:
                ld      de, 32
                add     hl, de              ; next 32-byte directory entry
                call    dsm_bump            ; BDOS_SRCHIDX += 1 (advance past this one)
                djnz    dsm_entloop
                ; sector done: advance FAT_DIRSEC, dec FAT_DIRREM, next sector.
                call    dir_nextsec         ; FAT_DIRSEC += 1, FAT_DIRREM -= 1
                jr      dsm_secloop
dsm_found:
                call    dsm_p1_pre          ; fill a scratch, blit it after (dsm_p1_post)
                ; HL = matched 32-byte directory entry. Build the runtime DTA as the MSX-DOS SFIRST/SNEXT
                ; "found FCB" (drive + unopened FCB), matching stock in every field COMMAND.COM's DIR reads
                ; (name, attribute, time, date, first cluster, size). Layout pinned black-box against stock's
                ; DTA and a readwatch of the DIR formatter's DTA reads (§4.4):
                ;   DTA[0]      = drive (current drive + 1)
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
                ; DTA[0] = drive (current drive + 1)
                ld      a, (CURDRV_CELL)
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
                ; Evidence: probes/disk/dosl/d4dir.asm, scratchpad/dosl_d4_3.out.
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
; 2, and switch both pages with ENASLT. Evidence: scratchpad/AE_pagecase_ram.out, scratchpad/AE_pagecase_slotw.out.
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
                ld      a, (RAMAD0 + 1)
                ld      h, $40
                call    $0024               ; page 1 := the RAM
                pop     bc
                pop     hl
                ld      c, 0                ; masked: page 1 is not this ROM (IY: dskio_route's)
                call    XFER + (xb_go - xb_blk)
                ld      a, (HOOK_SLOT)
                ld      h, $40
                call    $0024               ; page 1 := this ROM
                ld      a, (RAMAD0 + 2)
                ld      h, $80
                jp      $0024               ; page 2 := the RAM
; xb_go -- the data phase of the command B just issued (bit 5: a write): 512 bytes from / to (HL), HL past them.
; Ends at the 512th byte or when the command ends first (the status then says why). IY = the registers (+0 status,
; +3 data). C <> 0: the wait for the FIRST byte opens interrupt windows, two status reads per window -- a 2DD byte
; must be taken within 32 us of its DRQ. Clobbers A, B, E.
; Evidence: scratchpad/fdcseq_win_diag.out, scratchpad/fdcdi_full.out.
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
                push    hl
                ld      hl, FAT_MBUF
                ld      (FDC_DEST), hl
                pop     hl
                scf
                ret
; bdos_seqwrite_body: bdos_seqwrite (tier2-m26-spec.md); disk/fat.asm's bdos_seqwrite is a 3-byte `jp` thunk
; to here, so the body stays clear of the canonical $30 WRABS dispatch address $4720. No external code jumps
; into bsw_ok/bsw_full/bsw_err/wrbytes_add_recsize's middle.
; Evidence: scratchpad/diskngram.py.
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
                ld      a, (BDOS_WRSECIDX)
                ld      hl, FAT_SECPERCLUS
                cp      (hl)
                jr      c, bsw_m34_buffer   ; room in current cluster -> no new one
bsw_m34_needclus:
                call    fat_have_free_cluster ; Cy=0 a $000 cluster exists; Cy=1 none
                jr      nc, bsw_m34_buffer
bsw_full:                                   ; disk full before any buffering: A = 1, Cy = 1 on every way in
                ld      a, $01
                ret
                ; The FIRST cluster is claimed at record 0, not at the first sector flush: the CF-3300's FCB has
                ; +26 / +28 from its first SEQWRITE. The flush then finds BDOS_WRCLUS set and BDOS_WRSECIDX 0
                ; (FMAKE's) and writes into it. No free cluster: A = 1 before any buffering.
                ; Evidence: scratchpad/bdosfcb_run5.out.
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
                ; Evidence: scratchpad/seqmix_run1.out.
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
; CLEAN-ROOM. fdel_one finds and deletes the first match; fdel_body repeats it until none is left.
; Entry is a kernel-side FCB copy pointed to by DE (drive byte + 11-byte 8.3 name, zero-filled tail), the
; same +1 name-field convention as fren_body. fdel_one (a) frees the file's FAT12 chain (every cluster zeroed
; in EVERY on-disk FAT copy, via fat_next_cluster/fat_write_fat_entry): stock frees both clusters of a
; 2-cluster scratch file, so a bare $E5 stamp alone would leak the chain (black-box on-disk forensics);
; (b) only THEN stamps the directory entry's first byte $E5 and persists it. Order matters:
; fat_next_cluster/fat_write_fat_entry both use SECTOR_BUF as scratch, clobbering the dirent fat_find first
; located, so the chain-free walk runs before re-locating the entry (a second fat_find). IX holds the
; FCB-copy pointer across every helper call in this body (none of them touch IX), so the name pointer for
; the second fat_find is just IX+1 again.
; A deleted entry is $E5 and no longer matches, so the repeat ends. $FF only when the first pass finds
; nothing; an I/O error (2) is passed through.
; Evidence: probes/disk/dosl/d5rendel.asm, scratchpad/dosl_d5_2.out.
fdel_body:
                push    de
                call    fdel_one
                pop     de
                inc     a                   ; a miss ($FF) answers as SFIRST's: A $FF, carry set, HL $00FF, as the CF-3300
                jp      z, ds_none
                dec     a                   ; A again, Z iff 0, Cy kept
                ret     nz                  ; an I/O error
fdel_more:
                push    de
                call    fdel_one
                pop     de
                or      a
                jr      z, fdel_more        ; another one gone
                cp      $FF
                ret     nz                  ; an I/O error: A = 2, as fdel_one left it
                jr      fdel_ok             ; the success tail (clr_f306, HL = 0), shared with fdel_relocate
fdel_one:
                call    fcb_ix              ; IX = kernel FCB-copy pointer (held throughout), its drive
                call    mnt_find            ; FAT_FIRSTCLUS/FAT_FILESIZE set (a miss -> fren_miss)
                ld      hl, (FAT_FIRSTCLUS) ; (0 for a zero-length file: nothing to free)
                call    fat_free_chain      ; zero every link in every FAT copy (Microsoft FAT spec sec 3.2)
                jr      nc, fdel_relocate
fdel_ioerr:
                jp      fren_ioerr          ; clr_f306, CF, A = 2
fdel_relocate:
                ; SECTOR_BUF now holds FAT-sector content (clobbered by the chain walk above, or untouched
                ; for a zero-length file): re-run fat_find for a fresh dirent pointer + FAT_DIRSEC.
                call    mf_find             ; (a miss -> fren_miss)
                ld      (hl), $E5           ; CP/M delete marker (Microsoft FAT spec sec 3.1)
                ld      de, (FAT_DIRSEC)
                call    fws_mbuf            ; the entry is in FAT_MBUF
                jr      c, fdel_ioerr
                call    img_flush           ; the freed chain, after the entry
                jr      c, fdel_ioerr       ; (the CF-3300's order: the directory, then the FAT)
fdel_ok:                                    ; (fdel_body's success exit too)
                jp      fw_hl0              ; $F306 := 0, A = HL = 0



; rrnd_position / rrnd_sector / rdrnd_body / wrrnd_body: MSX-DOS-1 kernel RDRND ($21) / WRRND ($22),
; the bodies of canonical entries $4788/$4793 (tier2-m26-spec.md §2.3). CLEAN-ROOM. Entry is the same
; kernel FCB-copy convention as fdel_body/rdabs_body/wrabs_body: DE -> a 37-byte scratch copy of the FCB;
; copy+33 = the FCB random-record field r0 (BDOS $18 SETRND / direct FCB poke). r0 and r1 (copy+33 / +34:
; records 0..65535, more than a 720 KB disk holds) position the record.
;
; rrnd_position seeds the sequential-read iterator (FAT_CURCLUS/FAT_CLUSSEC/BDOS_RECIDX/BDOS_BYTESLEFT/
; BDOS_DTA) to point at record r0, reusing fat_open + repeated fat_read_file_sector calls (each reads
; exactly one more sector and advances the cluster chain as needed) rather than a dedicated fast-seek.
; rdrnd_body then reuses bdos_seqread for the transfer. wrrnd_body cannot reuse wrseq_body/bdos_seqwrite:
; that engine is append-oriented (a 512-byte-flush model for a file opened by FMAKE) and wrong for
; overlaying 128 bytes mid-file into a file opened for READ by FOPEN, so it is a small read-modify-write
; body: overlay the DTA's 128 bytes into the sector rrnd_position already loaded into SECTOR_BUF, then
; persist via write_sector. fat_read_file_sector does not expose the absolute sector number it just read,
; so rrnd_sector mirrors frs_mul_body's formula (firstData + (cluster-2)*secPerClus + clussec) from the
; post-call state: fat_read_file_sector always finishes with FAT_CURCLUS advanced to the sector it read
; and FAT_CLUSSEC incremented by exactly one past it, so `FAT_CLUSSEC - 1` recovers the clussec of the
; sector just read.
;
; Register contract (capture, tier2-m26-spec.md §2.3): entry A=$25 B=$00 C=$00 DE=$DA40 (FDEL-dispatcher
; class, not RDABS's: C is not the function number); exit A=$00 H=$00 L=$00 on success. Stock's one clear
; random-op FCB side effect: CR (user FCB+32, mirrored at copy+32) := r0's low byte post-call, reproduced
; here explicitly (copy+32 := copy+33) as a per-call random-op effect.
rrnd_position:
                call    get_rr              ; HL = the record (r0 / r1)
rrnd_pos_hl:                                ; srd_pos: HL = the record
                ; The whole record (r0 / r1) positions it: r0 alone sent records past 255 to RR mod 256.
                ; Held on the stack across mount / find / open (all clobber the registers).
                ; Evidence: probes/bios/spec/xrrnd1.asm, scratchpad/XRRND1_run1.out.
                push    hl                  ; [rec]
                call    dta_from_dos
                                            ; BDOS_DTA := DOS_DTAPTR (the kernel's real SETDTA only touches DOS_DTAPTR)
                ; Find THIS FCB's file first: fat_open alone is primed from FAT_FIRSTCLUS/FAT_FILESIZE, i.e.
                ; whatever the LAST fat_find found, so two FCBs read alternately with RDRND would both read
                ; the last-found file.
                call    fat_mount
                jr      c, rrnd_pos_drop    ; unreadable disk -> both callers' Cy path
                call    ff_ix               ; the 8.3 name at IX+1; Cy=0 found -> FAT_FIRSTCLUS/FAT_FILESIZE set
                jr      c, rrnd_pos_drop    ; no such file -> both callers' Cy path
                ; The chain and the size come from the FCB, not the directory: the entry is only rewritten at
                ; FCLOSE, so after WRRND / WRBLK / WRZER grew an open file the directory still holds its old
                ; size and RDRND of a record just written would answer "past the end" (A = 1), where the
                ; CF-3300 reads it. The FCB's +26 and +16..19 are kept current by every write
                ; (wrblk_fcb_keep, wrrnd_extend) and filled by FOPEN.
                ; Evidence: probes/disk/dosl/d6rand.asm, scratchpad/dosl_d6_2.out.
                call    fcb_fatst
                call    fat_open            ; reset iterator to file start (FAT_FIRSTCLUS)
                pop     hl                  ; HL = rec
                ld      a, l
                and     3                   ; A = record-in-sector, kept on the stack across
                push    af                  ; the seek loop (fat_read_file_sector clobbers all)
                push    hl                  ; [recsec][rec]
                ; BDOS_BYTESLEFT := FAT_FILESIZE - rec * 128, 24 bits (rec * 128 = C:HL)
                ld      c, h
                srl     c                   ; C = rec >> 9, the product's top byte
                ld      b, 0
                call    hl_x128             ; HL = (rec * 128) AND $FFFF
                ld      de, (FAT_FILESIZE)
                ex      de, hl
                or      a
                sbc     hl, de
                ld      (BDOS_BYTESLEFT), hl
                ld      hl, (FAT_FILESIZE + 2)
                sbc     hl, bc              ; the borrow carried; Cy: rec is past EOF
                jr      nc, rrnd_pos_left
                ld      hl, 0
                ld      (BDOS_BYTESLEFT), hl
rrnd_pos_left:
                ld      (BDOS_BYTESLEFT + 2), hl
                pop     bc
                srl     b
                rr      c
                srl     b
                rr      c
                inc     bc                  ; BC = rec >> 2, the sector in the file, + 1
rrnd_pos_loop:
                push    bc
                call    fat_read_file_sector
                pop     bc
                jr      c, rrnd_pos_drop    ; seek ran off the end of the chain
                dec     bc
                ld      a, b
                or      c
                jr      nz, rrnd_pos_loop
                pop     af                  ; A = record-in-sector; F = the `and 3`'s: Cy = 0 ok
                ld      (BDOS_RECIDX), a
                ret
rrnd_pos_drop:
                pop     hl
                ret                         ; Cy kept


rdrnd_body:
                call    fcb_ix              ; IX = kernel FCB-copy pointer, its drive
                ld      a, (ix+33)          ; CR := r0 MOD 128 first: the CF-3300 sets it
                and     $7F                 ; past the end of the file too (A = 1)
                ld      (ix+32), a
                call    rrnd_position
                jr      c, rrnd_eof
                call    bdos_seqread_body        ; A=$00 record delivered / $01 EOF
                or      a
                jr      nz, rrnd_finish     ; EOF from seqread -- pass A through, HL untested
                jr      wrrnd_ok            ; CR, EX and the cluster fields, as WRRND / WRZER
rrnd_eof:
                ld      a, $01              ; positioned past end-of-file
                jr      rrnd_finish

wrrnd_body:
                call    fcb_ix              ; IX = kernel FCB-copy pointer, its drive
                ld      (ix+14), 0          ; +14 := 0, as RDRND's rdrnd_ex does: the CF-3300 clears it on an in-file WRRND too
                                            ; Evidence: scratchpad/bdosfcb_run2.out.
                call    rrnd_position
                jr      c, wrrnd_ext        ; past EOF: wrrnd_ext grows the file (WRBLK's machinery)
                ; SECTOR_BUF now holds the target sector (loaded by rrnd_position's seek
                ; loop) -- overlay the caller's DTA record into it at BDOS_RECIDX*RECSIZE.
                ld      a, (BDOS_RECIDX)
                ld      h, a
                ld      l, 0
                call    hl_shr1             ; HL = BDOS_RECIDX * 128
                call    dta_rec             ; the caller's record -> its place in SECTOR_BUF
                call    rrnd_sector         ; DE = absolute logical sector to persist
                call    wr_sbuf
                jr      c, wrrnd_ioerr
                push    ix
                pop     hl
                call    fcb_mark_written    ; +20..23 date/time, +24's 40h cleared
                call    wrrnd_extend        ; grow ix+16..19 + the on-disk dirent if this
                                            ; write landed past the previous end-of-file
                jr      c, wrrnd_ioerr
wrrnd_ok:                                   ; (RDRND's and WRZER's success too)
                ld      a, (ix+33)          ; CR (copy+32) := r0 MOD 128 (the references hold 28 where the raw low byte is 156)
                and     $7F
                ld      (ix+32), a
                call    rdrnd_ex            ; +12 EX := RR >> 7, +14 := 0, +28..31 the record's cluster
wrrnd_zero:                                 ; (RDRND's success exit too)
                jp      fw_hl0              ; A = HL = 0, $F306 := 0, an `xor a`'s flags: rrnd_finish's own result for these
wrrnd_ioerr:
                ld      a, 2                ; generic FDC I/O error (fdc_read_data convention)
rrnd_finish:                                ; shared tail: dispatcher-flag rule, preserve A and HL
                ; No FAT write-back here: the CF-3300 writes no FAT sector during WRBLK / WRRND / WRZER calls,
                ; only at FCLOSE. zerobas's FAT is a whole RAM image, so its write-back is FCLOSE's
                ; (close_read -> fdu_write -> img_flush). clr_f306 touches A / F only.
                ; Evidence: scratchpad/AE_fdcseq_calls.out.
                push    af
                call     clr_f306
                pop     af
                ret
; wrrnd_ext: WRRND / WRZER past the end of the file. rrnd_position refuses there, yet the CF-3300 writes it.
; WRBLK already grows a file from the FCB's own state (wrblk_fcbstate / wroe_ext) and leaves the sectors an
; extension skips unwritten, which is WRRND's face on the CF-3300 (the disk's bytes kept). So: one record
; of 128 bytes by wrblk_body -- FCB +14..15 := 0 (WRBLK's 128 default; the CF-3300 leaves 0 there) -- with
; RR put back after (WRBLK advances it, WRRND does not), then WRRND's own success tail; a failure keeps
; WRBLK's A (1 full, 2 I/O). IX = the FCB copy (wrrnd_body set it).
; Evidence: probes/disk/wrzer.asm, scratchpad/bdosx9_stock.out, scratchpad/wrzer_stock3.out.
wrrnd_ext:                                  ; (a record past 1 MB: wrblk_huge answers
                push    ix                  ; disk full, A = 1, passed on below)
                pop     de                  ; DE = the FCB copy (wrblk_body's input)
                xor     a
                ld      (ix+14), a
                ld      (ix+15), a          ; record size 0 = 128
                call    get_rr
                push    hl                  ; RR (r0 / r1: the record WRRND names)
                ld      hl, 1
                call    wrblk_body          ; A = 0 ok / 1 disk full / 2 I/O
                pop     hl
                call      set_rr          ; RR as it was
                or      a
                jr      z, wrrnd_ok
                ld      h, 0                ; a refused WRRND answers as the CF-3300's:
                ld      l, a                ; HL = A (L 1 on a full disk; an I/O error's L is unmeasured)
                push    af                  ; and CR := r0 as on success
                ld      a, (ix+33)
                ld      (ix+32), a
                pop     af
                jr      rrnd_finish
