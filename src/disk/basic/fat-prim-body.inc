; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; fat-prim-body.inc — the FAT12 primitive/sector layer (shared body).
;
; docs/spec-evict-diskfile-cluster.md §11 (Phase 1). This is the CALSLT-pure,
; coarse (per-sector/cluster/directory) FAT12 engine BELOW the byte-stream
; cursor: physical sector I/O (dskio_calslt/read_sector/write_sector), mount,
; directory search (fat_find/name_cmp), cluster-chain walk (fat_open/
; fat_advance/fat_next_cluster/fat_read_file_sector), free-cluster allocation
; and FAT12 write-back (fat_alloc_cluster/fat_write_fat_entry -- the image, written
; back by disk/kernel.asm's img_flush since D-COPYSLOW step 3 S3 -- fat_total_clusters/fat_count_free/
; fat_flush_data_sector), and directory create/update (fat_dir_create/
; fat_dir_update). The BYTE-GRANULAR fat_io_* cursor (fat_io_open..
; fat_io_close) is NOT part of this file — it stays main-ROM-resident in both
; builds (spec §11's "why the cursor must not move now": the ARL_GETBYTE
; polymorphic RAM vector points at it, and that vector is only valid while the
; owning code is mapped in). `fat_delete` is ALSO primitive-layer (spec §11's
; table), but it sits AFTER the cursor in the original file, so it lives in
; the separate basic/fat-delete-body.inc (kept out of THIS file to preserve the
; original byte order — primitives, then cursor, then fat_delete; see that file's
; own header).
;
; Home (the format-body.inc / pu-render.inc pattern,
; docs/spec-evict-call-format.md, docs/spec-evict-printusing.md):
;   * (retired) lean 16 KB cart, inline at this
;     file's original position (right after the file header, before the
;     fat_io_* cursor) — byte-identical to the pre-eviction build (this file
;     is a pure relocation of that exact code, nothing added/removed/
;     reordered).
;   * sub-ROM PAGE-1 tenant (sub/fatprim.asm, repack): fatprim_tenant reads
;     a DISKOP_OP selector byte (RAM) and jumps to the requested primitive
;     below, with HL/DE intact (the primitive's own real inputs). Every
;     primitive's Cy/Z/register outputs are marshalled back through the
;     DISKOP result block (RAM) by a small tenant-side wrapper in
;     sub/fatprim.asm, because Cy cannot ride back through subrom_call/
;     CALSLT (spec §4/§11, the `sub/format.asm` "Cy cannot ride back" rule).
;     `write_sector`/`dskio_calslt` below ARE the tenant's sub-local CALSLT
;     copy (this file is included there wholesale, so no separate
;     duplication is needed the way `sub/format.asm` needed one for
;     write_sector alone — here the primitive/sector layer BEING MOVED
;     already starts at dskio_calslt).
;
; 🗑️ 2026-10-19 (D-ROMSIZE step 1): THE SUB-ROM HALF OF THAT STORY IS OVER. Every
; fatprim row that reached a primitive is retired (sub/fatprim.asm); BSAVE's disk
; write, then BLOAD's disk load -- the last two callers -- moved to disk.rom, and
; sub/fatprim.asm no longer includes this file. Its ONE home is disk.rom
; (disk/kernel.asm, D-FATENG Option 2), so the `IF DISK_BUILD` / `IF SUB_BUILD`
; gates it carried are gone and every line below is disk.rom's.
;
; Clean-room: our own code, extracted verbatim from basic/fat.asm (see that
; file's header for the full FAT12/DSKIO provenance / oracle citations).

; ===========================================================================
; Physical-sector primitives — the ONLY routines that differ from disk.asm.
; They CALSLT the disk ROM's standard DSKIO entry ($4010) across slots, with the
; MSX2-TH register convention (A=drive, B=#sectors, C=media, DE=first logical
; sector, HL=buffer, CY=direction). DISKSLOT (the INIT-scan capture) is the slot;
; the target address is the FIXED $4010 offset (NOT the SYSTEM-vector bdos_entry).
; ===========================================================================

; dskio_calslt — issue one DSKIO call across slots to the in-slot disk ROM.
;   in:  A=drive, B=#sectors, C=media descriptor, DE=first logical sector,
;        HL=transfer buffer, CY=direction (clear=read / set=write).
;   out: CY=0 ok; CY=1 error (A=DSKIO error code, B=sectors not transferred).
; CALSLT clobbers IX/IY and (per its contract) the register file, but it preserves
; the direction CY into DSKIO and returns DSKIO's result CY (see file header).
; The slot word is built in RAM (CALSLT reads the slot from IYh): we reuse the
; INIT-scan CALSLT word SCAN_IY ($E0D9), dead once the REPL runs, exactly as
; bdos_call did. DSKIO_ENTRY = $4010 is the disk-ROM interface table's DSKIO offset
; (MSX2 TH §5; header is 16 bytes so the table starts at +$10).
; 🏗️ D-FATENG Option 2: the CROSS-SLOT half is omitted from disk.rom, which
; reaches the drive LOCALLY. Gating it out keeps DISKSLOT / SCAN_IY -- basic-core
; cells the disk ROM does not define -- out of that assembly.
; 🔴 BUT THE ERROR MAPPING BELOW IS **NOT** GATED OUT ANY MORE, AND THAT WAS A
; REAL DEFECT, NOT A TIDY-UP (D-DPLMOVE, spec-diskcode-eviction.md §6.6o). It
; used to sit inside the ELSE arm, so `disk.rom` mapped no DSKIO failure to an
; MSX ERR code and wrote no DISKOP_ERR. It did not matter while every disk-ROM
; verb reached the drive by calling BACK into main's engine -- `hk_dpload` is the
; first that does not, and at an EMPTY DRIVE `LOAD"X"` printed `load error`
; instead of raising ERR 70, because main's `disk_error` raises what is in
; DISKOP_ERR and nothing had put anything there. One `l.load` row went red
; against twelve green siblings.
; 🗑️ 2026-10-19 (D-ROMSIZE step 1): disk.rom is this file's ONLY home now, so the
; `IF DISK_BUILD` / `ELSE` around the next routine is gone with its ELSE arm --
; the CROSS-SLOT dskio_calslt (CALSLT to DISKSLOT's $4010 through SCAN_IY, with
; D-BLDI's "give a caller that ran with interrupts on its EI back after each
; sector": scratchpad/verbclock_run.out). Its last callers were the sub-ROM BLOAD
; tenant's disk reads, which disk.rom's hk_dpbload does now -- with `ei` at its
; entry and the driver keeping the caller's state per sector (fdc_di_save), the
; same TIME behaviour by another road (D-LOADDI).
; read_sector / fatprim_write_sector and the two buffers' entries -- HERE, in front of
; dskio_calslt, so the read path FALLS INTO it (the comments further down say what each
; entry promises). 💰 D-DISKREREAD (2026-11-26): both directions share `ld bc,$0100`
; (B = 1 sector, C = 0 = not a media ID, D-SIDES / D-SIDEWRITE) and fall into the DSKIO
; call instead of each loading B/C/A and `jr dskio_calslt`, 8 B.
fws_mbuf:                                    ; D-DISKROMHOST step 2b: the 3 sites' `ld      hl, FAT_MBUF`, in front
                ld      hl, FAT_MBUF
fatprim_write_sector:
                xor     a               ; drive 0 (ignored)
                scf                     ; Cy = 1 = WRITE direction (MSX2 TH DSKIO)
                jr      rw_go           ; (ld bc leaves Cy alone)
; 💰 D-DISKROMHOST step 2b (2026-11-24): the two buffers' own entries, in front -- `ld hl,<buf>`
; + `call read_sector` stood at 15 sites (8 FAT_DBUF, 7 FAT_MBUF); they call / jump here now.
rs_mbuf:
                ld      hl, FAT_MBUF    ; the metadata buffer
                jr      read_sector
rs_dbuf:
                ld      hl, FAT_DBUF    ; the data buffer; falls into read_sector
read_sector:
                call    rh_check        ; D-PUTCACHE: a held PUT sector -- served or
                                        ; written out first (disk/driver.asm)
read_sector_nh:                         ; D-LOADHOLD: past the check (frs_to's entry)
                call    dbuf_chk        ; D-WPFILE (a) S4: WRSEQ's held sector -- served, or written first
                xor     a               ; drive 0 (ignored); also Cy = 0 = read
rw_go:
                ld      bc, $0100       ; B = one sector; C = 0: not a media ID -> DSKIO keeps the
                                        ; mounted disk's (D-SIDES; fat_geom_read records it). 🔴
                                        ; D-SIDEWRITE (2026-11-10): the write's C was $F9 once, which
                                        ; DSKIO seats by -- a write to a SINGLE-SIDED disk landed on
                                        ; another sector. Falls into dskio_calslt: returns to our
                                        ; caller with DSKIO's CY (and the DISKOP_ERR mapping, §6.6o)
dskio_calslt:
                call    bdos_dskio          ; LOCAL (D-DISKVE: through DISKVE's handler); no slot to cross, and the
                                            ; inter-slot call disappears with it
                                            ; (the `jr dc_result` to the next line went
                                            ; to D-DISKCARVE6, 2026-11-17: 2 B)
dc_result:
                ; D-DISKERR (docs/spec-basic-diskerr.md): DSKIO's error byte (published:
                ; 0 write protected, 2 not ready, 4 CRC, 6 seek, 8 record not found,
                ; 10 write fault, 12 other) becomes the MSX ERR code the verb raises --
                ; 70 `Disk offline`, 68 `Disk write protected`, else 69 `Disk I/O
                ; error` -- and a successful transfer clears it, so a later non-DSKIO
                ; failure in the same verb keeps its own face.
                jr      c,dc_fail
                xor     a
                ld      (DISKOP_ERR),a      ; CY clear: no code pending
                ret
dc_fail:
                push    af
                ld      c,69                ; anything else -> Disk I/O error
                cp      2
                jr      nz,dcf_nr
                inc     c                   ; not ready (2) -> 70 Disk offline
dcf_nr:
                or      a
                jr      nz,dc_map
                dec     c                   ; write protected (0) -> 68 Disk write protected
dc_map:
                ld      a,c
                ld      (DISKOP_ERR),a
                pop     af
                scf
                ret

; read_sector — read one logical sector into a buffer via cross-slot DSKIO.
;   in:  DE = logical sector number, HL = buffer
;   out: Cy = 0 ok, Cy = 1 error (A = DSKIO error code)
; Ported from disk.asm read_sector; the body is identical except the tail call now
; goes through dskio_calslt (cross-slot $4010) instead of the local dskio.

; 🏗️ D-FATENG Option 2: THE ONLY PLACE THE TWO HOMES DIFFER. Assembled into
; disk.rom the primitive reaches its OWN DSKIO by a plain local call; assembled
; into sub.rom (or main) it must CALSLT across to whatever disk ROM holds the
; slot. Everything else in this file is identical on both sides, which is what
; makes one source possible at all. (2026-10-19: there is one home left, disk.rom
; -- BLOAD's disk load followed BSAVE's write there and the sub-ROM's copy went --
; so the difference, and dskio_calslt's gate, are gone.)
; ⚠️ ONE LABEL, CONDITIONAL ONLY ON THE DIFFERING INSTRUCTION. The first cut
; put a whole `read_sector:` in each arm, and `check_dead_code` does not read
; `IF/ELSE` -- it kept one arm's span, lost `dskio_calslt`'s only reacher, and
; reported it plus dc_fail/dc_map as 47 B of dead code in [sub]. With the label
; outside, the span carries BOTH `jp` edges and the graph stays honest on both
; sides.
; 💰 D-DISKROMHOST step 2b (2026-11-24): the two buffers' own entries, in front -- `ld hl,<buf>`
; + `call read_sector` stood at 15 sites (8 FAT_DBUF, 7 FAT_MBUF); they call / jump here now.
; (rs_mbuf / rs_dbuf / read_sector / read_sector_nh: moved in front of dskio_calslt,
; D-DISKREREAD 2026-11-26 -- they fall into it now.)

; write_sector — write one logical sector from a buffer via cross-slot DSKIO.
;   in:  DE = logical sector number, HL = buffer (512 bytes)
;   out: Cy = 0 ok, Cy = 1 error (A = DSKIO error code)
; Ported from disk.asm write_sector; identical body, cross-slot tail call.
; NAMED fatprim_write_sector (not write_sector): sub/format.asm (retired
; 2026-11-11) DID define its own private write_sector (FORMAT's sub-local CALSLT write
; path, with its own FMT_RESULT stash) in the SAME sub.rom assembly as
; this tenant (sub/fatprim.asm) -- pasmo has one flat global namespace, so
; the two cannot share the name. (The retired lean cart aliased `write_sector equ
; fatprim_write_sector` right after this include, in basic/fat.asm, so every
; external call site — field.asm/files.asm's `call write_sector` —
; is unaffected; the repack build's resident shim (basic/fat.asm) is
; independently named `write_sector` already (a different code path, no
; collision there). Zero-byte rename either way (EQU never emits bytes).
; (fatprim_write_sector: disk.rom only since 2026-10-19, and the name still
; matters there -- disk/kernel.asm has a `write_sector` of its own.)
; (fws_mbuf / fatprim_write_sector: in front of dskio_calslt with the read entries,
; D-DISKREREAD 2026-11-26.)

; ===========================================================================
; FAT12 READ layer (ported verbatim from disk.asm §FAT12 layer).
; Sources: Microsoft FAT filesystem specification (BPB, FAT, directory) +
; ECMA-107 (geometry). All algorithms unchanged from disk.asm.
; ===========================================================================

; fat_mount — derive FAT12 geometry into scratch: from the media ID in the FAT's
; first byte (D-MEDIAID, disk/fat.asm fat_media -- what both references do), or,
; with no media ID there, from the boot sector's BPB.
;   out: Cy = 0 ok (geometry valid, the DPB filled, the FAT image loaded -- img_load,
;        D-COPYSLOW step 3 S1), Cy = 1 error (FDC error / not 512 B per sec / a FAT of
;        0 or over 3 sectors)
; 🔨 D-COPYSLOW step 3 S2 (2026-12-01): THE CF-3300'S 2-SECOND SKIP FIRST. mnt_keep (disk/kernel.asm) selects
; the drive (dsel_bdos: the swap prompt, which invalidates the image) and, when IMG_ST says A's image is loaded
; and the last sector command is under 2 s old (DSKCHG's own rule), refills the geometry cells from drive A's
; DPB and returns Cy = 0: NO READ AT ALL (M2: the CF's mount within the window reads nothing; past it, the media
; sector, then the whole image). Otherwise it has invalidated the image (IMG_ST bit 0 := 0, so any failure below
; leaves it invalid) and the full mount runs as S1's. fat_geom_read no longer selects the drive. The skip joins
; at fm_keep: FAT_ALLOCHINT gets its per-operation reset on both paths.
; 🔨 D-COPYSLOW step 3 S3 (2026-12-01): a DIRTY image (IMG_ST bit 7) survives the full mount -- mnt_keep clears
; bit 0 only, and img_load then skips the image read: the media sector and the geometry only (M2: the CF-3300's
; mount past the 2 s window with a dirty image reads the media sector and keeps the image).
fat_mount:
                call    mnt_keep        ; drive select; Cy = 0: kept, the cells refilled
                jr      nc, fm_keep     ; (a `jr` reaches: D-DISKCARVE 2026-12-02)
                call    fat_geom_read   ; FAT_MBUF = BPB fields (disk/fat.asm)
                ret     c
                ; require 512 bytes per sector ($0200 LE) — matches FAT_MBUF
                ; D-DISKREREAD (2026-11-26): one word load and `xor 2 / or l`, 4 B
                ld      hl, (FAT_MBUF + BPB_BYTSPERSEC)
                ld      a, h
                xor     2
                or      l
                jp      nz, fat_mount_bad   ; must be $0200 = 512 (S2: a `jr` no longer reaches)
                ld      a, (FAT_MBUF + BPB_SECPERCLUS)
                ld      (FAT_SECPERCLUS), a
                ld      c, a                ; D-DISKREREAD (2026-11-26): C = SPC for fm_div, kept from
                                            ; here (nothing below touches C, hl_x32 included), 3 B
                ld      hl, (FAT_MBUF + BPB_RSVDSECCNT)
                ld      (FAT_FATSTART), hl  ; first FAT sector = reserved sectors
                ; first root sector = reserved + numFATs * secPerFAT
                ld      a, (FAT_MBUF + BPB_NUMFATS)
                ld      (FAT_NUMFATS), a    ; cache for the write path's FAT sync
                ld      b, a
                ld      de, (FAT_MBUF + BPB_FATSZ16)
                ld      (FAT_SECPERFAT), de ; cache for per-copy sector stride
                ; D-DISKREREAD (2026-11-26): HL still holds RSVDSECCNT (= FAT_FATSTART), so
                ; accumulate onto it instead of from 0 and re-adding FATSTART, 8 B
fm_fatacc:
                add     hl, de
                djnz    fm_fatacc           ; HL = reserved + numFATs * secPerFAT
                ld      (FAT_FIRSTROOT), hl
                push    hl                  ; D-DISKREREAD: kept for FIRSTDATA below
                ; root sectors = (rootEnts*32 + 511) / 512  (512 B per sector)
                ld      hl, (FAT_MBUF + BPB_ROOTENTCNT)
                call    hl_x32              ; HL = rootEnts * 32 -- D-DISKREREAD (2026-11-26):
                                            ; the shared x32 (disk/driver.asm: HL and flags only), 2 B
                ld      de, 511
                add     hl, de
                ld      e, h
                srl     e                   ; DE = HL >> 9 (== H >> 1, < 256) = root sectors
                ld      d, 0                ; (not kept: fat_rootsecs)
                ; first data sector = firstRoot + rootSecs
                pop     hl                  ; D-DISKREREAD (2026-11-26): FIRSTROOT from the stack, 3 B
                add     hl, de
                ld      (FAT_FIRSTDATA), hl
                ; 🔴 D-WCACHE W1 (docs/spec-diskwcache.md): THE CLUSTER COUNT, ONCE, HERE.
                ; fat_total_clusters used to re-read the boot sector for it on every
                ; call -- one READ per cluster a sequential write allocates
                ; (scratchpad/fdcseq_run.out: `R0/1` before every allocation). The boot
                ; sector is in FAT_MBUF now, and only this routine writes the geometry,
                ; so the count is as trustworthy across calls as FAT_FIRSTDATA. It
                ; lives where FAT_ROOTSECS did: that one is FIRSTDATA - FIRSTROOT.
                ex      de, hl              ; DE = first data sector
                ld      hl, (FAT_MBUF + 19) ; total sectors 16-bit (BPB +19)
                or      a
                sbc     hl, de              ; HL = data sectors
                ld      de, 2               ; DE accumulates 2 + dataSectors / secPerClus (D-DISKREREAD
                                            ; 2026-11-26: the +2 up front, not two `inc de` after, 2 B;
                                            ; C = SPC since the top, 3 B)
                ; 🔴 D-FATODDGEO (2026-11-26): FLOOR(data sectors / SPC), as the FAT spec counts clusters. The
                ; loop stopped only when the remainder hit EXACTLY 0: a count that is not a multiple of SPC
                ; (5 with SPC 2: 5, 3, 1, $FFFF, ...) wrapped and, with an even SPC, never reached 0 -- the mount
                ; HUNG. 3 B shorter. B = 0 on exit, as the djnz above left it.
                ld      b, 0                ; BC = SPC
                or      a                   ; Cy = 0; it stays 0 on every pass that loops
fm_div:
                sbc     hl, bc
                jr      c, fm_divdone       ; fewer than SPC left: a partial cluster is no cluster
                inc     de
                jr      fm_div
fm_divdone:                                 ; DE = + 2 (first data cluster is 2) already
                ld      (FAT_TOTCLUS), de
                call    dpb_mnt             ; D-COPYSLOW 2.4b-1b: the mounted drive's DPB (disk/kernel.asm)
                call    img_load            ; D-COPYSLOW step 3 S1 (below); S2: before the resets, which
                ret     c                   ; the skip shares from fm_keep (a failure: as before, Cy = 1)
fm_keep:
                ; (FAT_DEFER's reset -- "no FAT write deferred", D-WCACHE W3a -- went with the cell, D-COPYSLOW
                ; step 3 S3: a dirty image is IMG_ST bit 7, and a mount keeps it -- M2)
                ; 🔴 M30's hint RESET, and it must live here once the swap lands.
                ; It currently sits in fat_mount_tail (disk/kernel.asm) -- which a
                ; call-graph walk shows the swap ORPHANS, because the body's
                ; fat_mount replaces the routine that reaches it. Porting the READ
                ; and the ADVANCE without this would leave the hint climbing
                ; monotonically and never restarting: allocation would walk off the
                ; end of the volume and report the disk full while free clusters
                ; remained. fat_mount runs exactly once at the start of every BDOS
                ; file operation and always precedes any fat_alloc_cluster, so
                ; resetting on the SUCCESS path gives the hint per-operation
                ; lifetime with no free-invalidation surface
                ; (tier2-m30-alloc-hint-spec.md §2/§3.2).
                ; (D-COPYSLOW step 3 S2: these resets now follow the DPB and the image load -- a refused
                ; or failed load leaves them as they were until the next successful mount: the failing operation
                ; ends there, and FAT_SECPERCLUS = 0 sends the mount-skipping paths back through a mount.)
                xor     a                   ; (M30's FAT_ALLOCHINT := 2 is gone, D-COPYSLOW step 3 S5 / Q4)
                ret                         ; A = 0, Cy = 0 (the `xor a`)
; img_load -- 🔨 D-COPYSLOW step 3 S1 (2026-12-01): the disk's whole FAT, copy 0, into FAT_IMG at EVERY
; mount, after the geometry and the DPB (Joost's Q2 ruling, "Eager, as the CF": its mount reads the media
; sector, then the FAT sectors 2, 3, 4 -- AE_dosops.out Q5, AE_m2_dirty.out). ONE DSKIO call of SECPERFAT
; sectors, as the CF issues them back to back: the driver's dskio takes a count (its loop is per sector
; anyway), and dskio_calslt is the engine's own way in (bdos_dskio: DISKVE's Retry / Ignore / Abort under
; MSX-DOS; dc_result's DISKOP_ERR mapping). Not through read_sector: no PUT-held sector can be one of these
; (rh_check's case), and the media read just above already went through it. A FAT of 0 or over 3 sectors is
; REFUSED here, as a bad geometry (M4: the CF-3300 never reads one; AE_m4_bigfat.out). Any failure zeroes
; FAT_SECPERCLUS, so the paths that skip the mount when the geometry is there (wrblk_fcbstate, k47b2_seek)
; mount again rather than use an image that does not hold this disk's FAT -- a write-back would put it on
; the disk. Out: A = 0 / Cy = 0 as fat_mount always returned; Cy = 1 refused / the read failed.
; 🔨 D-COPYSLOW step 3 S2 (2026-12-01): a CALL now (fat_mount's resets follow it, shared with the skip), and
; on success IMG_ST bit 0 := 1, drive A or B (D-DRVBIMAGE step 1, 2026-12-02: B's was left 0, uncached) --
; mnt_keep may then skip the next mount within dsk_aged's window (60 interrupts). IMG_ST bit 0 is already 0 here (mnt_keep cleared it before
; the full mount), so a failure needs no clear of its own.
; 🔨 D-COPYSLOW step 3 S3 (2026-12-01): a DIRTY image (bit 7) is not read over -- the geometry is checked as
; before, then the read is skipped and the image kept (M2, AE_m2_dirty.out: the CF-3300's mount past 2 s with
; a dirty image reads the media sector only). Only drive A's image is ever dirty (drive B writes through, and a
; swap flushes and drops it first: img_inval), so the kept image is this drive's. Bit 0 is SET (no longer
; stored), so bit 7 survives.
img_load:
                ld      hl, (FAT_SECPERFAT)
                dec     hl                  ; 1..3 -> 0..2
                ld      a, h
                or      a
                jr      nz, fat_mount_bad
                ld      a, l
                cp      3
                jr      nc, fat_mount_bad   ; 0, or more than 3 sectors
                inc     a
                ld      b, a                ; B = SECPERFAT sectors
                ld      a, (IMG_ST)
                rla                         ; Cy = bit 7: dirty (D-COPYSLOW step 3 S3)
                jr      c, il_kept          ; M2: a dirty image is KEPT -- no read over it
                ld      de, (FAT_FATSTART)  ; from copy 0's first
                ld      hl, FAT_IMG
                xor     a                   ; drive 0, Cy = 0: read
                ld      c, a                ; not a media ID: the mounted disk's seating (D-SIDES)
                call    dskio_calslt        ; Cy, A = 0 / the DISKOP_ERR mapping (dc_result)
                jr      c, fat_mount_bad
il_kept:
                or      a                   ; Cy = 0 (the dirty path arrives with Cy = 1)
                ld      hl, IMG_ST
                set     0, (hl)             ; D-COPYSLOW step 3 S2: the image loaded and valid -- D-DRVBIMAGE step 1
                                            ; (2026-12-02): drive B's too; the span is the current drive's
                ret
fat_mount_bad:
                push    af
                xor     a
                ld      (FAT_SECPERCLUS), a ; D-COPYSLOW step 3 S1: "not mounted" (above)
                pop     af
                scf
                ret

; fat_find — search the root directory for an 8.3 file name.
;   in:  HL = pointer to an 11-byte name field (8 name + 3 ext, space-padded)
;   out: Cy = 0 found  -> FAT_FIRSTCLUS, FAT_FILESIZE set; Cy = 1 not found / error
; Compare is case-insensitive; FAT directories store upper-case 8.3 names.
ff_name:                                    ; D-DISKROMHOST step 2b: the 5 sites' `ld      hl, DISK_FCB_NAME`, in front
                ld      hl, DISK_FCB_NAME
fat_find:
                ld      (FAT_NAMEPTR), hl
                call    fat_dir_start       ; DIRSEC / DIRREM: the whole root
ff_secloop:
                call    dir_ldm             ; the next root sector in FAT_MBUF (D-WPFILE (a) S1: $EB95, as the CF-3300),
                ret     c                   ; HL / B for its 16 entries; Cy: every sector scanned (A 0) or an FDC error
ff_entloop:
                push    bc
                push    hl
                ld      a, (hl)
                or      a
                jr      z, ff_endmark       ; $00 = end of directory
                cp      $E5
                jr      z, ff_skip          ; deleted entry
                call    nc_ptr              ; the name first (D-DISKCARVE 2026-12-02): a match leaves HL = the
                jr      nz, ff_skip         ; entry + 11, its attribute -- no push / add / pop
                ld      a, (hl)
                and     $18                 ; volume-label | directory -> skip
                jr      z, ff_found
ff_skip:
                pop     hl
                ld      de, 32
                add     hl, de              ; next 32-byte directory entry
                pop     bc
                djnz    ff_entloop
                call    dir_nextsec         ; 💰 D-DISKCARVE6: FAT_DIRSEC += 1, FAT_DIRREM -= 1
                jr      ff_secloop
ff_endmark:
                pop     hl
                pop     bc
ff_notfound:
                scf
                ret
; dir_ldm -- D-DISKCARVE (2026-12-02): fat_find's and fat_dir_create's root-sector step, which stood twice. Cy = 1
; when every root sector is scanned (dirrem_z: A 0, HL 0, Z -- what ff_notfound / fdcr_full returned) or the read
; failed; else Cy 0, the sector FAT_DIRSEC in FAT_MBUF, HL = FAT_MBUF, B = 16 entries.
dir_ldm:
                call    dirrem_z
                scf
                ret     z
                ld      de, (FAT_DIRSEC)
                call    rs_mbuf
                ret     c
                ld      hl, FAT_MBUF
                ld      b, 16
                ret
ff_found:
                pop     hl                  ; HL = directory entry
                pop     bc
                ; record the entry's location (sector + byte offset) for fat_delete.
                ; FWR_DIRSEC/FWR_DIROFF are write-side scratch the read path ignores
                ; and the write path re-sets, so reusing them here is safe.
                call    slot_rec            ; D-DISKREREAD (2026-11-26): shared with fdcr_useslot, 9 B net
                push    hl
                ld      de, 26
                add     hl, de
                ld      a, (hl)             ; first cluster low (+26) -- kept in A: the `or a`
                ld      e, a                ; below sets fat_find's exit Z from it, as before
                inc     hl
                ld      d, (hl)             ; first cluster high (+27)
                inc     hl                  ; D-DISKREREAD (2026-11-26): walk on to +28, not a
                ld      (FAT_FIRSTCLUS), de ; second pop / push / `add` from the entry, 4 B
                ld      de, FAT_FILESIZE
                call    copy4               ; file size (+28..31, LE) -- D-DISKREREAD: copy4, 2 B
                pop     hl
                or      a                   ; Cy = 0 found
                ret
; slot_rec -- D-DISKREREAD (2026-11-26): record a directory slot's place for fat_delete /
; fat_dir_update: FWR_DIRSEC := FAT_DIRSEC, FWR_DIROFF := HL - DE (the slot's offset in the
; sector buffer DE). The two writers (ff_found, fdcr_useslot) each carried it inline.
;   in HL = the slot, DE = its sector buffer; out HL kept, DE = FAT_DIRSEC, A kept
slot_rec:
                push    hl
                ld      de, -FAT_MBUF       ; D-DISKCARVE (2026-12-02): both callers' buffer is FAT_MBUF,
                add     hl, de              ; so it lives here; HL = the offset within the sector
                ld      (FWR_DIROFF), hl
                ld      de, (FAT_DIRSEC)
                ld      (FWR_DIRSEC), de
                pop     hl
                ret

; name_cmp — compare two 11-byte 8.3 name fields, case-insensitive.
;   in:  HL = directory entry name, DE = search name
;   out: Z set if equal; trashes A, BC, DE, HL
nc_ptr:                                    ; D-DISKROMHOST step 2b: the 2 sites' `ld      de, (FAT_NAMEPTR)`, in front
                ld      de, (FAT_NAMEPTR)
name_cmp:
                ld      b, 11
nc_loop:
                ld      a, (de)
                cp      '?'                 ; '?' in the pattern (DE) matches ANY entry
                jr      z, nc_wild          ; char (FILES/KILL wildcard; MSX FCB '?')
                call    toupper_cmp
                ret     nz
nc_wild:
                inc     hl                  ; 16-bit inc: leaves flags intact
                inc     de
                djnz    nc_loop             ; djnz leaves flags intact
                ret                         ; Z set (final cp c on a match, or the
                                            ; cp '?' when the last char is a wildcard)

; toupper — fold a..z to A..Z; all other bytes unchanged.
;   in: A, out: A
toupper:
                cp      $61                 ; 'a'
                ret     c
                cp      $7B                 ; 'z' + 1
                ret     nc
                sub     $20
                ret

; cpy_up11 -- copy the 11-byte 8.3 name (HL) to DE, upper-cased: what reaches the
; DISK is upper case on the CF-3300 (OPEN twice, 2026-10-28). Leaves HL / DE past
; the 11 bytes, as the `ld bc,11 / ldir` it replaces did. Clobbers A, B.
cpy_up11:
                ld      b, 11
cu11_lp:
                ld      a, (hl)
                call    toupper
                ld      (de), a
                inc     hl
                inc     de
                djnz    cu11_lp
                ret

; hoc_cmp -- the open check's compare (OPEN, KILL, NAME, COPY): HL = an open row's
; name, DE = DISK_FCB_NAME. Z = equal, byte for byte, with `?` in DE matching any
; character as name_cmp does -- but CASE-SENSITIVE: on the CF-3300 a second OPEN of
; `ts.dat`, and KILL / NAME / COPY of it, all go through while `TS.DAT` is open; only
; the same spelling is refused (scratchpad/fcbcase2_run.out, dupopen s.case). The
; names keep the typed case since 2026-10-28. Clobbers A, B, DE, HL.
hoc_cmp:
                ld      b, 11
hcm_lp:
                ld      a, (de)
                cp      '?'
                jr      z, hcm_next
                cp      (hl)
                ret     nz
hcm_next:
                inc     hl
                inc     de
                djnz    hcm_lp
                ret                         ; Z: the last test was equal (or '?')

; fat_open — start sequential reading of the file found by fat_find.
fat_open:
                ld      hl, (FAT_FIRSTCLUS)
fat_open_at:                                ; (fat_advance's tail too: carve step 4)
                ld      (FAT_CURCLUS), hl
                xor     a
                ld      (FAT_CLUSSEC), a
                ret

; fat_advance — step the iterator to the next cluster in the chain.
fat_advance:
                ld      hl, (FAT_CURCLUS)
                call    fat_next_cluster
                jr      fat_open_at         ; FAT_CURCLUS := HL, the sector index 0

; fat_next_cluster — follow the FAT12 chain one link.
;   in:  HL = current cluster
;   out: HL = next cluster (12-bit; >= $0FF8 means end-of-chain), Cy = 0. Clobbers A, DE; BC kept.
; (Microsoft FAT spec §3.2: 1.5 bytes per entry, the low 12 bits of the word at cluster * 3/2 for an even
; cluster, the high 12 for an odd one.)
; 🔨 D-COPYSLOW step 3 S1 (2026-12-01): FROM THE IMAGE (FAT_IMG, loaded by every fat_mount): no sector read,
; so no FAT_FATSEC tag, no straddle (the image is contiguous: an entry at a sector's last byte simply reads
; the next byte), no FAT_B0 / B1 pair and no read error. It read the entry's FAT sector into FAT_DBUF on every
; call -- a seek to track 0 per cluster the source of a COPY crossed -- and D-LOADFAT's FAT_DEFER bit 7 /
; FAT_FCACHE cache (LOAD's: the sector into FAT_MBUF, read only when its number changed) is gone with it.
fat_next_cluster:
                call    fat_entaddr         ; HL = the entry's low byte in the image, Cy = odd cluster
                ld      a, (hl)
                inc     hl
                ld      h, (hl)
                ld      l, a                ; HL = the entry's two bytes (`ld` / 16-bit `inc` keep Cy)
                jr      nc, fnc_even
                ld      a, 4
fnc_odd:
                srl     h
                rr      l
                dec     a
                jr      nz, fnc_odd         ; odd: the high 12 bits
fnc_even:
                ld      a, h
                and     $0F                 ; even: the low 12 bits (a no-op on the odd ones); Cy = 0
                ld      h, a
                ret
; fat_entaddr -- D-COPYSLOW step 3 S1: HL = a cluster -> HL = its entry's low byte in the image
; (FAT_IMG + cluster * 3/2), Cy = cluster & 1. Clobbers A, DE. What fat_locate (disk/kernel.asm) did for
; a sector + byte index, which is gone with it.
fat_entaddr:
                ld      a, l
                ld      d, h
                ld      e, l
                srl     d
                rr      e                   ; DE = cluster >> 1
                add     hl, de              ; HL = cluster * 3/2
                ld      de, FAT_IMG
                add     hl, de
                rra                         ; Cy = bit 0 of the cluster
                ret

; fat_read_file_sector — read the open file's next data sector into FAT_DBUF.
;   out: Cy = 0 ok (FAT_DBUF holds 512 bytes), Cy = 1 end-of-file / error
; The caller bounds the true end of file with FAT_FILESIZE; this returns Cy = 1
; once the cluster chain reaches an end-of-chain marker.
; frs_to -- the same, into the 512 bytes at HL (D-LOADDIRECT: LOAD reads its full
; sectors straight into the program area, as the CF-3300 does,
; scratchpad/fdccmd_cf1107.out).
fat_read_file_sector:
                ld      hl, FAT_DBUF
frs_to:
                push    hl                  ; [destination]
                call    frs_head
                pop     hl                  ; the destination (flags kept)
                ret     c                   ; no data cluster: end of file
                ; 🐌 D-LOADHOLD (2026-11-11): a file's data sector is read PAST rh_check.
                ; The check's fast path (~85 T a sector, D-PUTCACHE) was enough to lose
                ; disk revolutions in LOAD's per-sector loop: 7 KB 1.65 -> 2.65 s, 14 KB
                ; 3.07 -> 3.47 s (scratchpad/loadhold_bisect.out, loadhold_after.out; bisected to 3c2709ad and
                ; a6c09b83, which only moved where the misses fell). Safe here: the
                ; held sector lives in FAT_MBUF, and this reads into FAT_DBUF or LOAD's
                ; program area; FAT_MBUF readers (GET, the directory -- the FAT walk
                ; reads the RAM image since D-COPYSLOW step 3 S1) still pass the
                ; check, so the hold is flushed before FAT_MBUF is reused. The one
                ; read it skips -- the HELD sector itself into another buffer --
                ; needs one file open twice, which BASIC refuses ("File already open").
                call    read_sector_nh
                ret     c
                ld      hl, FAT_CLUSSEC
                inc     (hl)
                or      a                   ; Cy = 0 success
                ret
; frs_head -- the next sector's number, WITHOUT reading it. Moves to the next cluster
; when this one is used up; out DE = the absolute sector, Cy = 1 when FAT_CURCLUS is
; no data cluster (free, end of chain). Split out for D-LOADRUNS's multi-sector runs
; (measured slower and removed, disk/runtime.asm hd_full); kept, as it is 6 B
; shorter than the inline form (one unsigned compare for both cluster bounds).
frs_head:
                ld      a, (FAT_CLUSSEC)
                ld      hl, FAT_SECPERCLUS
                cp      (hl)
                call    nc, fat_advance     ; current cluster exhausted -> next
                ; data clusters are 2..$0FF7: cluster - 2 < $0FF6, unsigned
                ld      hl, (FAT_CURCLUS)
                dec     hl
                dec     hl
                ld      de, -$0FF6          ; Cy iff cluster - 2 >= $0FF6 (D-DISKCARVE 2026-12-02: was or / sbc / ccf)
                add     hl, de
                ret     c                   ; free (< 2) or end of chain (>= $0FF8)
                ; sector = firstData + (cluster-2)*secPerClus + clussec: clus_sec's
                ; arithmetic (disk/kernel.asm), which stood here a second time (D-DSKFMT
                ; defrag, 2026-11-09). The caller pops HL and reads DE / Cy only.
                ld      hl, (FAT_CURCLUS)
                ld      a, (FAT_CLUSSEC)
                jp      clus_sec            ; DE = the absolute sector (Cy = 0)

; (D-FATENG Option 2 assembled the next routine in the sub-ROM only -- `IF
; DISK_BUILD / ELSE` -- because it touched basic-core's FCH_ACTIVE / FCH_MODES.)
; 🗑️ fat_restage_channel IS GONE (S10.C, 2026-10-15). It re-read into FAT_DBUF
; whatever the LIVE channel had staged there before a switch (D-FCH S-FCH-1,
; docs/spec-basic-filechan-alloc.md §3.1: the shared buffer as a CACHE, as the
; reference treats it), and only an INPUT channel ever staged a sector (mode 2,
; the other, left with D-MODE2DEAD). An INPUT channel is disk.rom's FCB now and
; its read-ahead is the block's own record, so there is nothing to re-stage.

; ===========================================================================
; FAT12 WRITE-BACK substrate (ported verbatim from disk.asm §FAT12 write-back).
; All structures (free-cluster scan, 12-bit entry pack, multi-FAT sync, directory
; create/update) realise the Microsoft FAT specification; the physical sector
; write goes through write_sector (cross-slot DSKIO with CY=1). Buffer discipline
; unchanged: the file DATA being accumulated lives in FAT_DBUF
; (fat_flush_data_sector writes it out); the dir METADATA helpers use the
; independent FAT_MBUF, so a dir stamp never disturbs the in-flight data sector,
; and the FAT is the RAM image (FAT_IMG, D-COPYSLOW step 3 S1), so a cluster scan
; touches no buffer at all.
; ===========================================================================

; 🗑️ 2026-10-19 (D-ROMSIZE step 1): THIS WRITE HALF WAS `IF DISK_BUILD` FOR A FEW
; HOURS, and is plain again because disk.rom is the file's only home. The sub-ROM's
; only writer through it was BSAVE's disk engine (sub/save.asm), which left for
; disk.rom that day, and its only DSKF / KILL users went earlier (D-DSKFLOCAL,
; D-KILLLOCAL): `make basic-reloc`'s dead-code gate found 888 B of it unreachable
; in the sub build. The READ half followed with BLOAD's disk load (disk.rom
; hk_dpbload), and sub/fatprim.asm's include went. The `IF SUB_BUILD` arms this
; half carried (the sub's own fat_write_fat_entry_hot and fat_write_buf_allfats --
; disk.rom's were in disk/fat.asm's $47C1 fill until D-COPYSLOW step 3 S1 -- ffds_full's D-ASAVEFULLSTAMP
; stamp, the fixed 0821h date) went with the write half; so did the sub's own
; fat_dir_start / fat_rootsecs (below) with the read half.
; (fat_read_fat_sector -- FAT copy 0's sector of cluster N into FAT_MBUF, tagged by FAT_FATSEC -- is GONE,
; D-COPYSLOW step 3 S1 (2026-12-01): an entry is read and patched in the image, FAT_IMG.)

; fat_alloc_cluster — find a free ($000) cluster, mark it EOC, sync all FATs.
;   out: Cy = 0 ok, HL = the allocated cluster number; Cy = 1 = disk full / error
; (Microsoft FAT spec §3.2: $000 = free, $FF8-$FFF = end-of-chain.)
; 🏗️ D-FATENG: M30's per-operation allocation hint -- the scan starts at FAT_ALLOCHINT,
; reset to 2 by fat_mount (and wrblk_fcbstate) at the start of each BDOS operation and
; advanced past each claimed cluster below, so it returns the SAME cluster sequence as a
; from-2 scan, faster (tier2-m30-alloc-hint-spec.md §4). (Joost's Q4 ruling -- from the
; caller's last cluster, no hint -- is step 3 S5's.)
; 🔨 D-COPYSLOW step 3 S1 (2026-12-01): the scan reads the image (fat_free_from, below):
; no FAT sector read, no FAT_WRTMP / WRTMP2 sector cache, no fac_cacheinit / fac_flushdirty
; (S1's img_touch wrote a dirty sector when another one was patched; since S3 the claim
; only dirties the image, img_flush writes it at the operation's end). The claim is
; fat_write_fat_entry's; the _hot entry (D-WCACHE W2: "FAT_MBUF already holds the sector")
; has nothing left to skip.
; 🔨 D-COPYSLOW step 3 S5 / Q4 (2026-12-01; Joost "From the caller's last cluster"): in HL = the file's LAST
; cluster (0 = a new file). The scan starts at HL + 1 (2 for a new file) and wraps to 2 -- MEASURED: the CF-3300
; extends C past its own last cluster and leaves B's freed one behind (scratchpad/m5alloc_probe.py,
; AE_m5_alloc.out: C 11 -> 12, 13; zerobas's first-free-from-2 gave 11 -> 10, 12). M30's FAT_ALLOCHINT (a
; per-operation hint = first free from 2) is gone with it.
fat_alloc_cluster:
                ld      a, h                ; D-DISKCARVE 2026-12-02: 0 -> 1, 1 stays: fac_next's `inc` makes both 2
                or      l
                jr      nz, fac_next        ; HL >= 1
                inc     hl                  ; a new file (0): from 2
fac_next:
                inc     hl                  ; the cluster after the file's last
                call    fat_free_from       ; HL = the first free one at or past it, Cy = none
                jr      nc, fac_claim
                call    fat_have_free_cluster ; wrap: the first free one from 2
                jr      c, fac_full
fac_claim:
                ; claim it: EOC in the image (drive A dirty; B written through), return the cluster.
                push    hl
                ld      de, EOC
                call    fat_write_fat_entry ; HL = cluster, DE = value
                pop     hl                  ; Cy as fat_write_fat_entry's (its exits end `or a`: A / F the same as
                ret                         ; the `or a` here gave -- D-DISKCARVE 2026-12-02); HL = cluster
fac_full:
                ; D-DISKFULL (2026-10-02): leave ERR 66 `Disk full` PENDING, the
                ; way dc_fail leaves a DSKIO code, so `disk_error` raises it.
                ; Nothing wrote one before: a full disk was not a DSKIO failure,
                ; so SAVE said `load error` and CLOSE/PRINT# said nothing.
                ld      a,66
                ld      (DISKOP_ERR),a
                scf                         ; disk full
                ret

; fat_have_free_cluster -- M34: is there ANY free ($000) cluster? Cy = 0 yes, Cy = 1 none (disk
; full), nothing claimed; always from cluster 2, NOT the hint, so "none free" is right even when the
; hint has passed a since-deleted cluster. FAT_CURCLUS / CLUSSEC untouched (bdos_seqwrite_body calls it
; mid-write). 🔨 D-COPYSLOW step 3 S1 (2026-12-01): HERE, falling into fat_free_from -- it was
; disk/kernel.asm's own copy of the allocator's sector-cached scan (fac_cached_entry, FAT_WRTMP / WRTMP2).
; fat_free_from -- D-COPYSLOW step 3 S1: HL = the first free ($000) cluster at or after HL and below
; the total, Cy = 0; Cy = 1 none. Reads the image only. Clobbers A, DE; BC kept.
fat_have_free_cluster:
                ld      hl, 2
fat_free_from:
                call    fat_total_clusters  ; DE = total clusters (fat_mount's), Cy = 0
                sbc     hl, de
                add     hl, de              ; Cy = HL < total
                ccf
                ret     c                   ; past the last cluster: none free
                push    hl
                call    fat_next_cluster    ; HL = the entry
                ld      a, h
                or      l
                pop     hl
                ret     z                   ; $000: free (Cy = 0 from `or`)
                inc     hl
                jr      fat_free_from

; fat_write_fat_entry — set a cluster's 12-bit value in the FAT (drive A: the image, written
; back later; drive B: every FAT copy on disk at once).
;   in:  HL = cluster, DE = 12-bit value to store
;   out: Cy = 0 ok, Cy = 1 error (drive B's write only)
; (Microsoft FAT spec §3.2 packing; multi-FAT sync per BPB_NUMFATS.)
; 🔨 D-COPYSLOW step 3 S3 (2026-12-01): THE CF-3300'S WRITE-BACK. The entry is patched in the
; image (FAT_IMG) and, for drive A, the image is marked DIRTY (IMG_ST bit 7) -- NOTHING is
; written here: img_flush writes the whole FAT, every copy, at the operation's end (M1: once per
; WRBLK call; M2: PRINT# writes data only, CLOSE the directory then both copies). Drive B, which
; has no image of its own until S4 (Joost: after D-DOSDRVBX), keeps the write-through: the image
; sector(s) the entry touches -- two when its low byte is a sector's last (D-FATSTRAD) -- go to
; every FAT copy at once, no read-back (fwe_b). What went: img_touch (S1's "a dirty OTHER sector
; goes out first"), fat_write_buf_allfats, FAT_WSEC, and FAT_DEFER's deferral request / SAVE hold
; (D-WCACHE W3a, D-RECSLOW, D-SAVEFAT, D-ASAVEFAT) -- write once at the end is the rule now, not
; a hold a caller asks for. Callers: fac's claim, the links (ffds_alloc, frl_ext, wroe_ext),
; fwfe_zero's frees (fdel, KILL, wrblk_shrink, fat_free_chain).
fwfe_zero:                                    ; D-DISKROMHOST step 2b: the 3 sites' `ld      de, 0`, in front
                ld      de, 0
fat_write_fat_entry:
                push    de
                call    fat_entaddr         ; HL = the entry's low byte in the image, Cy = odd
                pop     de
                sbc     a, a                ; A = $FF odd / 0 even (Z = even)
                push    af                  ; D-DISKCARVE (2026-12-02): the parity on the stack, not
                jr      nz, fwe_odd0        ; FAT_PARITY -- `pop af` below brings A and Z back, 5 B
                ; even: buf[byteidx] = value & $FF
                ld      (hl), e             ; D-DISKREREAD (2026-11-26): not via A, 1 B
                jr      fwe_byte1
fwe_odd0:
                ; odd: buf[byteidx] = (buf[byteidx] & $0F) | ((value & $0F) << 4)
                ; D-DISKREREAD (2026-11-26): a masked merge (x ^ ((x ^ y) & m)), no B, 3 B
                ld      a, e
                rlca
                rlca
                rlca
                rlca                        ; high nibble = value & $0F
                xor     (hl)
                and     $F0
                xor     (hl)                ; low nibble from buf[byteidx]
                ld      (hl), a
fwe_byte1:
                inc     hl                  ; the entry's second byte -- contiguous in the image
                pop     af                  ; A / Z = the parity (pushed above; nothing between touches SP)
                jr      nz, fwe_same_odd
                ; even: buf[byteidx+1] = (buf[byteidx+1] & $F0) | ((value>>8)&$0F)
                ; D-DISKREREAD (2026-11-26): the masked merge, no B, 3 B
                ld      a, (hl)
                xor     d
                and     $F0
                xor     d
                ld      (hl), a
                jr      fwe_finish
fwe_same_odd:
                ; odd: buf[byteidx+1] = (value >> 4) & $FF
                ; D-DISKREREAD (2026-11-26): merge d.lo / e.hi, then swap nibbles, 7 B
                ld      a, d
                xor     e
                and     $0F
                xor     e                   ; A = e.hi : d.lo
                rrca
                rrca
                rrca
                rrca                        ; A = d.lo : e.hi
                ld      (hl), a
fwe_finish:
                ; D-COPYSLOW step 3 S3: drive A -- dirty, written back by img_flush; HL = the entry's
                ; second byte in the image
                ld      a, (DSK_CURDRV)
                or      a                   ; Cy = 0
                jr      nz, fwe_b
                ld      hl, IMG_ST
                set     7, (hl)             ; dirty: the image holds what the disk does not
                ret
fwe_b:
                ; drive B (no image of its own: S4) -- write through, the sector(s) of the entry's two
                ; bytes, s0 .. s1, to every FAT copy, as the one-sector engine wrote them
                ld      de, -FAT_IMG
                add     hl, de              ; HL = the second byte's offset in the image
                ld      a, h
                srl     a                   ; A = s1
                dec     hl
                ld      e, h
                srl     e                   ; E = s0, the low byte's sector
                sub     e
                inc     a
                ld      b, a                ; B = 1, or 2 on a straddle
                ld      a, e
                add     a, a
                add     a, high FAT_IMG
                ld      h, a
                ld      l, low FAT_IMG      ; HL = image sector s0
                ld      d, 0                ; DE = s0 -- Cy = 0, no read-back: `add a, high FAT_IMG` cannot carry (A <= 4
                jp      img_wr              ; there; the loads keep the flags) -- D-DISKCARVE 2026-12-02, its `or a` gone

; fat_total_clusters — total cluster count of the volume (2 + data clusters).
;   out: DE = total clusters; preserves HL (Microsoft FAT spec §3.3).
; (the body -- MOVED by D-DISKCARVE6 step 4 to the pad in front of $544E, disk/kernel.asm.)

; (fat_dir_start / fat_rootsecs: disk.rom's are in disk/fat.asm's $47C1 fill. The
; sub build's own copies stood here under `IF SUB_BUILD` and went on 2026-10-19
; with the sub-ROM's last reader, BLOAD's disk load.)

; fat_count_free — count free clusters (FAT entries == 0) over the data range
; [2, total). Mounts first. Used by DSKF.
;   out: DE = free cluster count (0 on mount error).
; Sources: Microsoft FAT spec (a 0 entry is free; the 12-bit even/odd nibble packing).
; 🔨 D-COPYSLOW step 3 S1 (2026-12-01): the count walks the IMAGE the mount just loaded
; (fat_free_from), registers only. It read each FAT sector once into FAT_DBUF (keyed by
; FWR_FIRST, the straddle's next sector into FAT_MBUF) with its loop state in FAT_WRTMP /
; WRTMP2 / FWR_CLUS / FAT_B0 -- all gone with the sector reads; the limit rode in
; FAT_BYTEIDX and is in BC now.
; 🏗️ D-FATENG Option 2 / ✅ D-DSKFLOCAL (2026-09-29): the body is disk.rom's, and
; hk_dskf counts without leaving the slot (main's stub onto the sub-ROM tenant is gone).
fat_count_free:
                ld      de, $FFFF           ; no limit: DSKF counts them all
; fat_count_upto -- the same count, STOPPING once DE free clusters are found
; (D-SAVEFULLSTAMP: fat_fits only asks "at least N?", and a full count before
; every SAVE/BSAVE made both slower -- 0.42x -> 0.70x the reference's time, and
; namspc's SAVE + FILES rows overran their capture window).
fat_count_upto:
                push    de
                call    fat_mount
                pop     bc                  ; BC = the limit
                jp      c, fcf_zero
; fcf_count -- D-COPYSLOW step 3 S1: BC = a limit -> DE = the free clusters in [2, total), counted
; up to that limit, from the image (getalloc_body's count too). Clobbers A, HL; BC kept.
fcf_count:
                ld      de, 0
                ld      hl, 2
fcf_loop:
                push    de
                call    fat_free_from       ; HL = the next free cluster; Cy = none left
                pop     de
                ret     c                   ; (no caller reads the flag)
                inc     de                  ; free++
                inc     hl
                ld      a, e
                cp      c
                jr      nz, fcf_loop
                ld      a, d
                cp      b
                jr      nz, fcf_loop
                ret                         ; the caller's limit is reached
; (fcf_zero -- MOVED by D-DISKCARVE6 step 4 to the pad in front of $43A4, disk/driver.asm.)

; fat_flush_data_sector — write FAT_DBUF (the current 512-byte data buffer) to
; the file's current data sector, allocating/extending the cluster chain first.
;   out: Cy = 0 ok, Cy = 1 = disk full / write error
; (Microsoft FAT spec §3.3 data-sector math.)

fat_flush_data_sector:
                ; zero-pad the unused tail of the buffer (bytes WRBUFLEN..511) so a
                ; partial final sector writes 512 well-defined bytes.
                ld      hl, (FWR_BUFLEN)
                ld      de, FAT_DBUF
                add     hl, de              ; HL = FAT_DBUF + WRBUFLEN = the first pad byte
ffds_padloop:                               ; D-DISKCARVE (2026-12-02): counts UP to the buffer's end, a
                push    hl                  ; carry test -- none when WRBUFLEN >= 512 (as the old `z` / `c`
                ld      de, -(FAT_DBUF + 512)   ; exits), all 512 when it is 0 -- 8 B
                add     hl, de
                pop     hl
                jr      c, ffds_nopad
                ld      (hl), 0
                inc     hl
                jr      ffds_padloop
ffds_nopad:
                ; ensure we have a data cluster to write into.
                ld      hl, (FWR_CLUS)
                ld      a, h
                or      l
                jr      z, ffds_alloc       ; no cluster yet -> allocate the first
                ld      a, (FWR_SECIDX)
                ld      hl, FAT_SECPERCLUS
                cp      (hl)
                jr      c, ffds_haveclus    ; room in the current cluster
ffds_alloc:
                ; allocate a new cluster (first one, or chain extension). 🔨 D-COPYSLOW step 3 S3
                ; (2026-12-01): the mark and the link only dirty the image (fat_write_fat_entry) --
                ; FAT_DEFER's request (frl_defer, D-WCACHE W3a) and a SAVE's hold (fdh_rehold,
                ; D-SAVEFAT) are gone, and a failure has nothing deferred to send out (ffds_undefer).
                ld      hl, (FWR_CLUS)      ; Q4: from the file's last cluster (0: a new file)
                push    hl                  ; (fat_alloc_cluster does not write FWR_CLUS: D-DISKCARVE 2026-12-02)
                call    fat_alloc_cluster
                pop     de                  ; DE = the previous cluster (it was re-read below)
                ret     c                   ; disk full / I/O
                ; HL = new cluster. Link it: if a previous cluster exists, point it
                ; at HL; else record HL as the file's first cluster.
                ld      a, d
                or      e
                jr      z, ffds_first       ; no previous cluster -> this is first
                ex      de, hl              ; HL = previous cluster, DE = new cluster (value to
                push    de                  ; link) -- D-DISKREREAD (2026-11-26): one `ex`, 2 B
                call    fat_write_fat_entry ; previous -> new (12-bit link; in the image)
                pop     hl                  ; HL = new cluster
                ret     c
                jr      ffds_setclus
ffds_first:
                ld      (FWR_FIRST), hl     ; remember the file's first cluster
ffds_setclus:
                ld      (FWR_CLUS), hl
                xor     a
                ld      (FWR_SECIDX), a     ; start at sector 0 of the new cluster
ffds_haveclus:
                ; absolute sector = firstData + (cluster-2)*secPerClus + WRSECIDX: clus_sec
                ; (disk/kernel.asm) -- the same arithmetic stood here (D-DSKFMT defrag)
                ld      hl, (FWR_CLUS)
                ld      a, (FWR_SECIDX)
                call    clus_sec            ; DE = sector
                ; D-WPFILE (a) S4: WRSEQ (wrseq_flush) marks DBUF_DIRTY $FFFF -- HOLD the sector instead of
                ; writing it (the CF-3300's), and the buffer's tag names it (srd_load serves it from there)
                ld      hl, (DBUF_DIRTY)
                inc     hl
                ld      a, h
                or      l
                jr      nz, ffds_wr
                ld      (DBUF_DIRTY), de
                ld      (DBUF_TAG), de
                jr      ffds_inc            ; (Cy = 0: the `or`)
ffds_wr:
                ld      hl, FAT_DBUF
                call    fatprim_write_sector
                ret     c
ffds_inc:
                ld      hl, FWR_SECIDX      ; D-DISKREREAD (2026-11-26): `inc (hl)`, 4 B -- Cy = 0
                inc     (hl)                ; still (the `ret c` above; `inc` keeps it); A / HL
                ret                         ; differ, and all 6 callers test Cy only
; (ffds_undefer -- "a HELD FAT sector reaches the disk first" through frl_xfail -- is gone, D-COPYSLOW step 3
; S3: nothing is held; a failure leaves the image dirty and the operation's end, or the next, writes it.)

; fat_dir_create — find/make a root-directory slot for an 8.3 name and write a
; fresh entry; record the slot's sector + offset in FWR_DIRSEC/FWR_DIROFF.
;   in:  HL = 11-byte 8.3 name field
;   out: Cy = 0 ok, Cy = 1 = directory full / I/O error
; (Microsoft FAT spec §3.4. Date 0821h, time 0: as the CF-3300, Joost 2026-10-01.)
fat_dir_create:
                ld      (FAT_NAMEPTR), hl
                call    fat_dir_start       ; DIRSEC / DIRREM: the whole root
fdcr_secloop:
                call    dir_ldm             ; Cy: no slot in any root sector, or an FDC error
                ret     c
fdcr_entloop:
                push    bc
                push    hl
                ld      a, (hl)
                or      a
                jr      z, fdcr_useslot     ; $00 end-marker -> free slot here
                cp      $E5
                jr      z, fdcr_useslot     ; $E5 deleted -> reusable slot
                ; same-name existing entry? (truncate-in-place)
                call    nc_ptr
                jr      z, fdcr_useslot
                pop     hl
                ld      de, 32
                add     hl, de
                pop     bc
                djnz    fdcr_entloop
                call    dir_nextsec         ; 💰 D-DISKCARVE6: FAT_DIRSEC += 1, FAT_DIRREM -= 1
                jr      fdcr_secloop
fdcr_useslot:
                pop     hl                  ; HL = dir entry slot in FAT_MBUF
                pop     bc
                ; record the slot's sector + byte offset for fat_dir_update.
                call    slot_rec            ; D-DISKREREAD (2026-11-26): ff_found's too (above), 9 B net
                ; write the 11-byte name, UPPER-CASED here: the caller's name keeps
                ; the typed case since 2026-10-28 (OPEN twice), and the CF-3300
                ; writes an upper-case entry from any of them -- SAVE"ts.dat", an
                ; OPEN, BDOS _FMAKE (scratchpad/fcbcase_run.out, fcbcase2_bdos.out).
                push    hl
                ex      de, hl              ; DE = dest slot
                ld      hl, (FAT_NAMEPTR)
                call    cpy_up11            ; name -> entry +0..10, upper-cased
                ; +11 = attribute $00 (normal file; ORACLE: matches MSX-DOS Create).
                ; zero +11 too, then +12..+31 (S1/S2, rec-count, alloc-map, date/time,
                ; first cluster, size), then stamp the date. D-DISKREREAD (2026-11-26):
                ; one loop of 21 with A = 0 outside it, 3 B
                xor     a
                ld      b, 21               ; +11..+31 is 21 bytes
fdcr_zero:
                ld      (de), a
                inc     de
                djnz    fdcr_zero
                pop     hl                  ; HL = the slot
                call    dir_stamp_date      ; +22..25 := time 0, date 0821h (as the CF-3300)
                ; write the dir sector back.
fdir_wrback:                                ; (fat_dir_update's tail too: carve step 4)
                ld      de, (FWR_DIRSEC)
                jp      fws_mbuf            ; D-DISKREREAD (2026-11-26): a tail jump, 3 B -- dc_result's
                                            ; success exit is `xor a` (A = 0, Z, Cy = 0), exactly what
                                            ; the `or a` made; its error exit is the same Cy = 1

; dir_stamp_date — a directory entry's +22..25 := time 0, date 0821h. 🔴 Joost
; 2026-10-01, "Stamp as 3300": 0821h is 1984-01-01, MSX-DOS's default date -- the
; CF-3300 has no clock either. It stamps a file when it is CREATED (SAVE, SAVE ,A,
; OPEN FOR OUTPUT, DOS FMAKE: probes/disk/disk_probe_savedate.py, --wseek's FCB
; dump) and when it is WRITTEN (BDOSX/BDOSX3/BDOSX6 read 0821h after WRBLK/WRRND
; on a file dated 0). It was $0000, "no fabricated clock" -- that premise fell.
; D-DOSDATE: in disk.rom the date is the DOS date SDATE keeps (DATE_DAYS);
; sub.rom (disk BASIC's copy) keeps 0821h until it is measured whether a date
; set in DOS reaches BASIC's SAVE on the CF-3300.
;   in: HL = the entry; out: HL kept; trashes A, BC, DE
dir_stamp_date:
                push    hl
                call    date_fat_word       ; DE = the DOS date (trashes AF, BC, HL)
                pop     hl
                ld      bc, 22
                add     hl, bc
                xor     a
                ld      (hl), a
                inc     hl
                ld      (hl), a             ; +22..23 time = 0
                inc     hl
                ld      (hl), e
                inc     hl
                ld      (hl), d             ; +24..25 date
                inc     hl                  ; D-DISKCARVE (2026-12-02): out HL = the entry + 26 (both callers:
                ret                         ; fat_dir_patch goes on there, fdcr's fws_mbuf loads HL), 5 B

; fat_dir_update — rewrite the open-for-write file's directory entry at Close with
; its true byte count (DIRENT_FILESIZE) and first cluster (DIRENT_FIRSTCLUS), and
; date it as the CF-3300 dates a written file (dir_stamp_date).
;   out: Cy = 0 ok, Cy = 1 = I/O error
; 🔨 D-COPYSLOW step 3 S3 (2026-12-01): THEN THE FAT -- img_flush writes a dirty image back
; (every copy, each read back) right after the entry, the CF-3300's order at a CLOSE and a SAVE
; (M1 / M2: the directory sector, then FAT copy 1, then copy 2). Every caller is an operation's
; end: CLOSE (hcc_entry), SAVE / BSAVE / SAVE ,A (fat_io_close; sav_full; dwr_fail's disk-full
; stamp), COPY (hkc_fin), FCLOSE (cr_dir). img_flush reads back into SECTOR_BUF only, so the
; directory sector stays in FAT_MBUF for the callers that patch it again (close_read, hkc_fin).
; A failed entry write skips the FAT (the image stays dirty: the next flush writes it).
; (Microsoft FAT spec §3.4.)
fat_dir_update:
                ; 🔨 D-WPFILE (b) (2026-12-02): split into the PATCH (fat_dir_patch, no write) and the WRITE
                ; (fdu_write: the sector, then the FAT). BDOS FCLOSE (close_read, via cr_copy2) patches, adds the
                ; FCB's own time / date, and writes ONCE -- it wrote the entry twice, the CF-3300 once
                ; (scratchpad/AE_wpfile_steps.out, AE_wpfile_fdc_rw.out). Room: D-DISKCARVE moved dskio_ext out.
                call    fat_dir_patch
                ret     c
fdu_write:
                call    fdir_wrback         ; write the dir sector back (carve step 4)
                ret     c
                jp      img_flush           ; D-COPYSLOW step 3 S3: then the FAT (disk/kernel.asm)
fat_dir_patch:
                ld      de, (FWR_DIRSEC)
                call    rs_mbuf
                ret     c
                ; HL = &entry = FAT_MBUF + DIROFF
                ld      hl, (FWR_DIROFF)
                ld      de, FAT_MBUF
                add     hl, de
                call    dir_stamp_date      ; a written file is dated as the CF-3300's; HL = +26 (D-DISKCARVE)
                ; +26 first cluster (LE) = FWR_FIRST
                ld      de, (FWR_FIRST)
                ld      (hl), e
                inc     hl
                ld      (hl), d
                ; +28 file size (4-byte LE) = FWR_BYTES -- D-DISKREREAD (2026-11-26): HL is at
                ; +27, so one `inc hl` instead of push / pop and `add 28`, 5 B
                inc     hl
                ex      de, hl              ; DE = &entry+28
                ld      hl, FWR_BYTES
                jp      copy4               ; D-DISKREREAD (2026-11-26): copy4, 2 B (Cy = 0: LDIR keeps it)
