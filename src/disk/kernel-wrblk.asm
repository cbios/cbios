; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
; Part of zerobas-disk, included by disk.asm in layout order (build with `pasmo -I disk`).
; BDOS FSIZE ($23) and random block write WRBLK ($26).
; CLEAN-ROOM: every constant, address and algorithm here traces to a public source
; or a black-box oracle probe; nothing is derived from disassembly. See zerobas's disk/PROVENANCE.md.

; ===== $23 FSIZE + $26 WRBLK (disk/docs/bdos/FSIZE.md, WRBLK.md) =====
; A real GET FILE SIZE and a real RANDOM BLOCK WRITE.

; fsize_body: BDOS FSIZE ($23). Contract: disk/docs/bdos/FSIZE.md. Entry DE = $DA40, the kernel's FCB
; copy; the file is found with fat_mount + fat_find.
; CLEAN-ROOM: uses our own fat_mount/fat_find and the published GET FILE SIZE contract; no stock routine
; internals decoded.
fsize_body:
                call    fcb_find            ; IX = the kernel's FCB copy, FAT_FILESIZE set; a miss is answered there
                ; r0..r2 := ceil(FAT_FILESIZE / 128) = (size + 127) >> 7, 24-bit.
                ld      hl, (FAT_FILESIZE)
                ld      de, (FAT_FILESIZE + 2)
                ld      bc, 127
                add     hl, bc
                jr      nc, fsize_noc
                inc     de
fsize_noc:
                ; DE:HL >>= 7, as (DE:HL << 1) >> 8; B = 0 from `ld bc, 127`.
                call    dhl_2
                ld      l, h
                ld      h, e
                ld      e, d
                ld      d, b
                rl      d                   ; D = bit 31
                ; r0..r2 = low 24 bits of DE:HL = L, H, E (LE)
                call      set_rr
                ld      (ix+35), e
                xor     a
                ld      (ix+14), a          ; +14 := 0, +15 kept, as both references (BLOCKS.md: $0180 -> $0100)
                jp      fw_hl0              ; found: A = HL = 0, `xor a`'s flags, $F306 := 0
; ===========================================================================
; $26 WRBLK: RANDOM BLOCK WRITE (tier2-m28-blockrandom-spec.md §3.3)
; ===========================================================================
; wrblk_body: BDOS WRBLK ($26), entered at the kernel's canonical $47BE. Contract and the divergence on a
; shrink: disk/docs/bdos/WRBLK.md. Entry DE = $DA40, the kernel's FCB
; copy. The byte budget is (HL * RS) & $FFFF; RR advances by HL requested, not by the count written (unlike
; RDBLK). A write past the end grows a contiguous FAT chain through the gap; HL = 0 grows it with wzp_grow,
; or frees the tail chain and marks its end so FCLOSE keeps succeeding.
; CLEAN-ROOM: uses our own fat_* routines and write_sector, the published RANDOM BLOCK WRITE contract
; (map.grauw.nl) and the oracle contract; no stock routine internals decoded.
wrblk_body:
                ld      (WRBLK_REQ), hl     ; the requested count first: everything below clobbers HL
                call    dev_wr              ; IX = the kernel's FCB copy ($DA40), its drive selected (a device: answered there)
                ; No mount and no find per call: FOPEN / FMAKE fill the FCB and wrblk_fcb_keep keeps it, so
                ; wrblk_fcbstate takes everything from there (a mount and a root-directory walk per call made
                ; a 32 KB write in 256 B blocks take 8.8x the CF-3300's time, measured).
                call    wrblk_fcbstate
                jp      c, wrblk_ioerr
                ; the kernel's SETDTA touches only DOS_DTAPTR, never BDOS_DTA: reseed ours
                call    dta_from_dos
                ; resolve RS := copy+14..15, 0 -> 128 (RECSIZE)
                call    fcb_rs              ; DE = RS
                call    wrblk_huge          ; WRBLK_RS := DE; 1 MB on -> full
                ; clear the cursor before the zero-count branch: the zero path must not inherit the previous
                ; WRBLK's cursor, which wrblk_fcb_keep would stamp into this FCB's +28..+31
                xor     a
                ld      (WRBLK_CURVALID), a
                ; HL_requested == 0 ? -> size-only / shrink path (no per-record loop)
                ld      hl, (WRBLK_REQ)
                ld      a, h
                or      l
                jp      z, wrblk_zero_path
                ; Byte transfer: start = RR * RS, budget = (HL * RS) & $FFFF, one sector a step. WRBLK_REC holds the
                ; 24-bit byte offset, WRBLK_CNT the bytes still to write. RS = 1 (MSX-DOS1's ordinary block-I/O idiom) takes
                ; one cluster for 256 bytes, as the CF-3300. Nothing here touches WBUF before the loop.
                ; Evidence: probes/disk/disk_probe_wrblk_alt.py. DE = RS still (wrblk_huge keeps it).
; HL := (HL * DE) & $FFFF, MSB-first shift-and-add: the byte budget. Trashes A, BC, DE.
                ld      b, h
                ld      c, l                ; BC = the multiplicand
                ld      hl, 0
                ld      a, 16
wm16_lp:
                add     hl, hl
                ex      de, hl
                add     hl, hl              ; DE <<= 1, CY = its old MSB
                ex      de, hl
                jr      nc, wm16_no
                add     hl, bc
wm16_no:
                dec     a
                jr      nz, wm16_lp
                ld      (WRBLK_CNT), hl
                call    wrblk_off24         ; WRBLK_REC := (RR * RS) & $FFFFFF
                call    wrblk_fits          ; the whole request is checked before a byte is written
                jp      c, wrblk_full       ; A 1, HL 0, nothing written, as the CF-3300
wrblk_loop:
                ld      hl, (WRBLK_CNT)
                ld      a, h
                or      l
                jr      z, wrblk_loop_done
                ld      hl, (WRBLK_REC + 1) ; HL = offset >> 8
                call    hl_shr1
                ld      b, h
                ld      c, l                ; BC = offset >> 9 = sector-in-file
                call    wrblk_position_sec  ; Cy = 0: SECTOR_BUF holds the target sector, unless this pass writes the whole sector
                jp      c, wrblk_ioerr      ; a failed read: wrblk_fits has already found room for every cluster the loop adds
                ld      de, (WRBLK_REC)
                ld      a, d                ; `and 1` leaves CF = 0 for the sbc
                and     1
                ld      d, a                ; DE = offset & 511 = within
                ld      hl, 512
                sbc     hl, de              ; HL = room left in this sector
                push    de                  ; [within]
                ld      de, (WRBLK_CNT)
                push    hl                  ; CF = 0: 512 - within never borrows
                sbc     hl, de
                pop     hl
                jr      c, wrblk_room       ; room < remaining -> chunk = room
                ex      de, hl              ; else chunk = remaining
wrblk_room:
                ld      b, h
                ld      c, l                ; BC = chunk
                pop     hl                  ; HL = within
                bit     1, b                ; B = 2: whole sectors, straight from the DTA
                jr      z, wl_part
                call    wr_run              ; BC = the bytes it wrote
                jp      c, wrblk_ioerr
                jr      wl_adv
wl_part:
                push    bc                  ; [chunk]
                call    dta_chunk           ; SECTOR_BUF + within := the caller's bytes
                ld      (BDOS_DTA), hl
                call    rrnd_sector         ; DE = absolute logical sector to persist (Cy = 0: clus_sec's add)
                call    dbuf_hold           ; held: a partly written sector waits (dbuf_chk writes it when another is read, FCLOSE's img_flush at the latest)
                pop     bc
wl_adv:
                ld      hl, (WRBLK_REC)
                add     hl, bc
                ld      (WRBLK_REC), hl     ; offset += chunk (24-bit)
                jr      nc, wrblk_off_nc
                ld      hl, WRBLK_REC + 2
                inc     (hl)
wrblk_off_nc:
                ld      hl, (WRBLK_CNT)
                or      a
                sbc     hl, bc
                ld      (WRBLK_CNT), hl     ; remaining -= chunk
                jr      wrblk_loop
wrblk_loop_done:
                ; new_RR := RR_start + HL_requested (24-bit + 16-bit)
                ld      bc, (WRBLK_REQ)
                call    rr_add_bc
                ; size := max(old size, new_RR * RS)
                call    wrblk_mul_rr_rs     ; WRBLK_MULACC := (ix+33..35, = new_RR) * RS
                call    wrblk_size_max
                call    wrblk_set_wrfirst
                ; wzp_dirupdate (wrblk_fcb_keep) sets FCB +16/+26/+28/+30, as stock. No directory update per call: the
                ; CF-3300 touches the entry only at FCLOSE (72 writes for 64 data sectors). The close writes
                ; it from the FCB (bdos_close), which wrblk_fcb_keep keeps current.
                jr      wzp_dirupdate
wrblk_zero_path:
                ; HL_requested == 0: target := RR (unchanged) * RS, then hold (target == old size), grow
                ; (target > old size) or shrink (target < old size). RR itself is not advanced.
                ; The grow allocates: a size with no chain behind it would read back nothing. Measured on the VG-8020 + NMS 1200
                ; and the CF-3300: both allocate the chain the new size needs (empty -> 100 B: one cluster; 100 -> 3000: 3; a
                ; 4-cluster file -> 6000: 6), and both leave +28/+29 = +26, +30/+31 = 0 after every HL-0 call, grow, hold or
                ; shrink (wzp_seed).
                call    wrblk_mul_rr_rs     ; WRBLK_MULACC := (ix+33..35, = RR unchanged) * RS
                call    mulacc_cmp          ; WRBLK_MULACC vs FAT_FILESIZE (Cy = below)
wzp_decided:
                jr      c, wzp_shrink       ; MULACC < FAT_FILESIZE -> shrink path
                call    wrblk_size_max      ; MULACC >= old size: BDOS_WRBYTES := it; Z = equal (its ldir keeps Z and Cy = 0)
                call    nz, wzp_grow        ; grown: the chain to ceil(size / cluster) clusters
                jp      c, wrblk_full       ; disk full mid-grow: A = 1, as the record path
                jr      wzp_keep
wzp_shrink:
                call    wrblk_shrink        ; frees the tail chain + EOF-marks; sets BDOS_WRBYTES itself (not via wrblk_size_max)
                jp      c, wrblk_ioerr2
wzp_keep:
                call    wzp_seed            ; BDOS_WRFIRST, +28..+31 := first cluster / 0
wzp_dirupdate:
                ; Update the FCB, not the directory entry: FCLOSE writes the entry from the FCB (cr_dir). The CF-3300 sets
                ; the FCB's size here and leaves the entry to FCLOSE, as the record path does.
                ; Evidence: evidence/dosl_d7_trunc_ours.out, evidence/dosl_d7_trunc_stock.out.
                call    wrblk_fcb_keep
                xor     a
                jp      wrblk_fin_req       ; A = 0; HL reloaded at wrblk_fin_req
; wrblk_fits: does the whole request fit, before a byte is written? The CF-3300 checks first: a WRBLK / WRRND that cannot
; fit writes nothing, claims nothing, answers A 1, HL 0 and leaves the file's own clusters as they were; writing sector
; by sector would leave claimed clusters in the FAT with no entry pointing at them.
; in: WRBLK_REC (the 24-bit offset), WRBLK_CNT (bytes, > 0), FAT_FIRSTCLUS, the image mounted (wrblk_fcbstate).
; out: CF = it does not fit. Clobbers AF, BC, DE, HL.
; Evidence: evidence/AE_g8_twice.out, evidence/AE_g8_wrblk_img.out.
wrblk_fits:
                ld      hl, (WRBLK_REC)
                ld      de, (WRBLK_CNT)
                dec     de
                add     hl, de
                ld      a, (WRBLK_REC + 2)
                call    off_sec             ; HL = the last byte's sector in the file
wf_sec:                                     ; in: HL = the last sector in the file -- wzp_grow's entry
                call    spc_div             ; HL = the last sector's cluster in the chain
                ld      b, h
                ld      c, l
                inc     bc                  ; BC = the clusters the request reaches
                ld      hl, (FAT_FIRSTCLUS)
wf_walk:                                    ; less the ones the chain has
                call    hl_isdata           ; CF iff HL is not a data cluster (0 / the end)
                jp      c, wf_count
                dec     bc
                ld      a, b
                or      c
                ret     z                   ; all of them there: it fits
                call    fat_next_cluster    ; (BC kept)
                jr      wf_walk
; wrblk_position_sec: position (or extend) the file's iterator at sector-in-file BC, which the caller computes from the
; byte offset WRBLK_REC. The cursor (WRBLK_CURVALID / WRBLK_CURSEC) persists across the sectors of one wrblk_body call;
; WRBLK_REC never decreases, so the target is at or past the cursor and only new sectors are walked
; (tier2-m29-wrblk-position-cursor-spec.md). Unlike rrnd_position, extends the chain contiguously through any gap
; instead of returning EOF.
;   in:  BC = the target sector-in-file
;   out: Cy = 0 ok: SECTOR_BUF holds the target sector's on-disk bytes (a freshly allocated sector reads back whatever
;        is on the disk, no zero-fill), except when the target is the cursor's own sector (SECTOR_BUF already holds it,
;        no I/O) or this pass writes the whole sector (WRBLK_REC on a sector boundary, WRBLK_CNT >= 512): no read,
;        SECTOR_BUF unchanged.
;        Cy = 1 disk full / I/O error
wrblk_position_sec:
                ld      a, (WRBLK_CURVALID)
                or      a
                jr      z, wpe_fresh
                ; --- cursor valid: incremental path, no fat_open ---------------
                ld      hl, (WRBLK_CURSEC)
                ld      (WRBLK_CURSEC), bc  ; the target becomes the cursor
                ld      a, c
                sub     l
                ld      c, a
                ld      a, b
                sbc     a, h
                ld      b, a                ; BC = target - cursor (>= 0: WRBLK_REC never decreases)
                or      c
                ret     z                   ; already there: no I/O, Cy = 0 from `or c`
                jr      wpe_walk            ; walk BC sectors on
wpe_fresh:
                call    fat_open            ; iterator -> FAT_FIRSTCLUS, clussec 0
                ld      (WRBLK_CURSEC), bc
                ld      a, 1
                ld      (WRBLK_CURVALID), a
                ; A file that already has a cluster seeks by clusters from the FCB's running cluster (wrblk_seek, no data reads),
                ; as the CF-3300; an empty one keeps the head walk, which allocates its first cluster.
                ld      a, l                ; (HL = FAT_FIRSTCLUS still: fat_open)
                and     $FE
                or      h
                jr      z, wpe_head         ; cluster 0 / 1: empty
wpe_seek:
                call    wrblk_seek          ; BC = the wrblk_read_or_extend_sector steps left
                jr      wpe_walk
wpe_head:
                inc     bc                  ; BC = walk-loop count (>=1; sector 0 needs 1 step)
wpe_walk:
                push    bc                  ; wrblk_read_or_extend_sector clobbers BC (wroe_mul's djnz counter)
                call    wrblk_read_or_extend_sector
                pop     bc
                ret     c
                dec     bc
                ld      a, b
                or      c
                jr      nz, wpe_walk
                ret

; wr_run -- wrblk_loop's whole sectors (the offset on a sector boundary, 512 or more bytes to write, the first one
; positioned): as many as are owed and lie one after another on the disk go out from the DTA with ONE DSKIO, so
; the driver takes each next sector as it passes (a DSKIO per sector loses a revolution per sector). The chain is
; extended a sector at a time as the loop does (wrblk_position_sec, no read: each is written whole); a sector that
; is not the next on the disk ends the run and is the cursor the loop finds next. A held sector that is the first
; is dropped, any other written first (wh_pre). DSKIO routes each sector by its page.
;   out: Cy = 0, BC = the bytes written (512 n), BDOS_DTA past them; Cy = 1 the write failed
; Evidence: evidence/copyruns/AE_copy_runwrites.out.
wr_run:
; wh_pre: WRBLK's whole-sector chunk, before its copy: a held sector that is the target is dropped
; (the write covers it -- WRSEQ's record 0 held in sector 0, then a WRBLK of sector 0 whole; the
; CF-3300 writes it once), any other held sector is written first (nothing read the buffer in, so it
; would be overwritten). Keeps HL, BC. Cy = 0 for the sbc: rrnd_sector's clus_sec ends in an `add`
; that does not carry for a data sector, and `ld` keeps it. A failed flush is dropped, as dbuf_chk's.
                push    hl
                push    bc
                call    rrnd_sector         ; DE = the target
                ld      a, (DBUF_HELD)
                dec     a                   ; (Cy kept)
                ld      hl, (DBUF_TAG)
                jr      nz, whp_fl
                sbc     hl, de
                call    z, dbuf_drop        ; the target itself: dropped (then dbuf_flush finds nothing)
whp_fl:
                call    dbuf_flush          ; another one: written (keeps BC, DE, HL)
                pop     bc
                pop     hl
                ld      a, (WRBLK_CNT + 1)
                srl     a
                ld      c, a                ; C = the whole sectors owed (1..127)
                call    rrnd_sector         ; DE = the first sector
                ld      b, 1
wr_ext:
                ld      a, b
                cp      c
                jr      nc, wr_go           ; n reached
                push    de
                push    bc
                ld      hl, (WRBLK_CURSEC)
                inc     hl
                ld      b, h
                ld      c, l
                call    wrblk_position_sec  ; the next sector, extended if need be
                call    nc, rrnd_sector     ; DE = it
                pop     bc
                pop     hl                  ; HL = the first
                jp      c, wr_full
                push    hl
                ld      a, l
                add     a, b
                ld      l, a
                jr      nc, wr_nc
                inc     h                   ; HL = the first + B
wr_nc:
                or      a
                sbc     hl, de              ; Z: next on the disk
                pop     de                  ; DE = the first
                jr      nz, wr_go
                inc     b
                jr      wr_ext
wr_go:
                push    bc
                ld      hl, (BDOS_DTA)
                ld      c, 0                ; media 0: the mounted disk's
                xor     a                   ; drive 0
                scf                         ; write
                call    dskio_calslt        ; B sectors from the DTA
                pop     bc
                ret     c
                ld      a, b
                add     a, a
                ld      b, a
                ld      c, 0                ; BC = 512 n
                ld      hl, (BDOS_DTA)
                add     hl, bc
                ld      (BDOS_DTA), hl      ; Cy = 0: the DTA does not wrap
                ret
; wrblk_read_or_extend_sector: like fat.asm's fat_read_file_sector, but when the chain runs out (cluster < 2: empty
; file; cluster >= $0FF8: end of chain) it allocates a new cluster and links it contiguously instead of returning EOF.
; The current cluster is saved in WRBLK_PREVCLUS first, so a new cluster links onto the true last cluster, not a stale
; EOC / free value fat_advance may have produced; the file's very first cluster also seeds FAT_FIRSTCLUS.
;   out: Cy = 0 ok (SECTOR_BUF holds the sector's on-disk bytes, not read when the pass writes the whole sector:
;        wroe_read); Cy = 1 disk full / I/O error
wrblk_read_or_extend_sector:
                ld      hl, (FAT_CURCLUS)
                ld      (WRBLK_PREVCLUS), hl
                call    frs_head            ; NC: a data cluster (the next one when this is used up)
                jr      nc, wroe_have_valid ; else free / empty (< 2) or the end: falls into wroe_need_extend
wroe_need_extend:
                call    wroe_ext            ; HL = new cluster, claimed + linked in the image
                ret     c                   ; Cy = 1 full / I/O (the FAT image is written back in rrnd_finish)
                ld      de, (WRBLK_PREVCLUS)
                ld      a, d
                or      e
                jr      nz, wroe_have_new
                ld      (FAT_FIRSTCLUS), hl ; the file's first cluster (it was empty)
wroe_have_new:
                call    fat_open_at         ; FAT_CURCLUS := HL, FAT_CLUSSEC := 0
wroe_have_valid:
                ; The sector is computed and read by the shared body (basic/fat-prim-body.inc frs_sector: firstData + (cluster-2) *
                ; secPerClus + clussec; SECTOR_BUF and FAT_DBUF are one address in the disk build,
                ; evidence/diskcarve_dupspan.out), entered at its top: the cluster is
                ; valid and FAT_CLUSSEC < sectors per cluster here. wroe_read reads only when the pass leaves some of the
                ; sector's bytes unwritten.
; wroe_read: the last step of wrblk_read_or_extend_sector. A whole-sector write skips its pre-read: when the pass
; starts on a sector boundary (WRBLK_REC AND 511 = 0) with at least 512 bytes still to write (WRBLK_CNT >= 512), every
; byte of the sector is the caller's, so only the iterator moves on (FAT_CLUSSEC + 1, what fat_read_file_sector does
; after its read). A pass that starts mid-sector or ends before the sector's end still reads it, a freshly allocated
; sector included (its bytes outside the record stay whatever the disk held). The test is the TARGET's, so a walk of
; several steps (an empty file's head walk, an extension's gap) skips the reads of the sectors it passes too. SECTOR_BUF
; and DBUF_TAG are left as they are; wrblk_body fills SECTOR_BUF from the DTA (dta_chunk) and writes it (a whole sector
; in the call, a part-written one held, dbuf_hold); the write's DSKIO clears the tag (dbt_clr) before any transfer,
; so no stale tag outlives the copy.
; Out: Cy = 0 positioned (skip), or fat_read_file_sector's.
wroe_read:
                ld      hl, (WRBLK_REC)
                ld      a, h
                and     1
                or      l
                jr      nz, wroe_part       ; starts mid-sector: read it unless past the end
                ld      a, (WRBLK_CNT + 1)
                cp      2
                jr      nc, frs_inc         ; a whole sector: nothing to read
wroe_part:
                ld      a, (WRBLK_REC + 1)
                and     $FE
                ld      b, a                ; the sector's start, bits 8..15
                ld      hl, (FAT_FILESIZE)
                xor     a
                sub     l                   ; (its bits 0..7 are 0)
                ld      a, b
                sbc     a, h
                ld      a, (WRBLK_REC + 2)
                ld      hl, FAT_FILESIZE + 2
                sbc     a, (hl)             ; Cy: the sector starts below the size
                jp      c, fat_read_file_sector ; it holds the file's bytes: read it
                call    dbuf_flush          ; past the end: not read, as both references (evidence/AE_verifydefault.out);
                call    dbt_clr             ; the held sector goes out as the read would send it, and SECTOR_BUF names none
; frs_inc: FAT_CLUSSEC += 1, Cy kept. Also the tail of fat_read_file_sector in disk.rom (basic/fat-prim-body.inc):
; every disk.rom caller of it tests Cy alone.
frs_inc:
                ld      hl, FAT_CLUSSEC
                inc     (hl)                ; Cy = 0 from the cp
                ret

; wrblk_mul_rr_rs: its contract is at wmr_core.
; Evidence: evidence/seqmix_run3.out.
wrblk_mul_rr_rs:
                call    wmr_core
                call    dtag_clr            ; the product goes over FAT_MBUF's tail
                ld      (WRBLK_MULACC), hl
                ld      (WRBLK_MULACC + 2), de
                ret
; wmr_core: DE:HL := RR (ix+33..35) x RS (WRBLK_RS), mod 2^32, in registers (DE:HL the accumulator, BC = RS):
; shift-and-add over RR's 24 bits, most significant first. Trashes A, BC.
; Evidence: tests/test_wrblk_fsize.py.
wmr_core:
                ld      bc, (WRBLK_RS)
                ld      hl, 0
                ld      d, h
                ld      e, l
                ld      a, (ix+35)
                call    wmr_byte
                ld      a, (ix+34)
                call    wmr_byte
                ld      a, (ix+33)          ; (falls into wmr_byte: its ret is ours)
; wmr_byte: DE:HL := DE:HL x 256 + A x BC, A's bits most significant first. A
; sentinel 1 (rla after scf) counts the eight: A turns 0 when it has gone out.
wmr_byte:
                scf
                rla                         ; CF = bit 7; the sentinel into bit 0
wmr_bit:
                push    af
                add     hl, hl
                ex      de, hl
                adc     hl, hl
                ex      de, hl              ; DE:HL x 2
                pop     af
                jr      nc, wmr_next
                add     hl, bc
                jr      nc, wmr_next
                inc     de                  ; + BC
wmr_next:
                add     a, a                ; the next bit
                jr      nz, wmr_bit
                ret
; wrzer_body: BDOS $28 WRZER = WRRND, and the records an extension adds read zero. WRZER at RR past the end zero-fills
; every record from the old end of file (ceil(size / 128)) to RR - 1; WRRND leaves the disk's bytes there (as the CF-3300).
; So: the caller's record goes through wrrnd_body (it extends the file, by WRBLK); then the caller's DTA, its record being
; on the disk now, is zeroed and written to each gap record by WRBLK, which positions from the FCB's own state
; (rrnd_position re-finds the file through the directory, which WRBLK updates only at close); then RDBLK reads
; record RR back into the DTA, RR is put back and WRRND's success tail runs. R0 >= RR: plain wrrnd_body.
; A failure keeps WRBLK's A (1 full, 2 I/O); the DTA is restored either way.
;   in  DE = the kernel's FCB copy
; Evidence: probes/disk/wrzer.asm, evidence/wrzer_stock3.out.
wrzer_body:
                call    fcb_ix              ; IX = the FCB, its drive selected
                ld      l, (ix+16)
                ld      h, (ix+17)
                ld      a, (ix+18)
                ld      bc, 127
                add     hl, bc
                adc     a, b                ; B = 0
                add     hl, hl
                rla
                ld      l, h
                ld      h, a                ; HL = R0 = ceil(size / 128)
                ld      c, (ix+33)
                ld      b, (ix+34)          ; BC = RR (records < 65536)
                or      a
                sbc     hl, bc
                jp      nc, wrrnd_body      ; R0 >= RR: no gap (DE = the FCB copy still)
                add     hl, bc
                push    bc                  ; [RR]
                push    hl                  ; [RR][R0]
                call    wrrnd_body          ; the caller's record: extends the file
                pop     bc                  ; BC = R0
                or      a
                jp      nz, wz_out          ; its own error, A kept
                ld      hl, (DOS_DTAPTR)
                ld      e, RECSIZE
wz_z:
                ld      (hl), a             ; A = 0
                inc     hl
                dec     e
                jr      nz, wz_z            ; the caller's DTA: 128 zeros
wz_lp:
                ld      (ix+33), c
                ld      (ix+34), b
                push    bc                  ; [RR][R]
                ld      hl, 1
                push    ix
                pop     de
                call    wrblk_body          ; record R := the zeroed DTA
                pop     bc                  ; [RR]
                or      a
                jr      nz, wz_done
                inc     bc
                pop     hl
                push    hl
                sbc     hl, bc              ; (Cy = 0 from the `or a`)
                jr      nz, wz_lp
wz_done:                                    ; A = 0, or WRBLK's failure
                pop     hl                  ; RR
                push    af
                push    hl                  ; [AF][RR]
                call      set_rr
                push    ix
                pop     de
                push    de                  ; the FCB copy (k47b2_body takes IX over)
                ld      hl, 1
                call    k47b2_body          ; the DTA <- record RR again (the caller's)
                pop     ix
                pop     hl
                call      set_rr          ; RR as the caller gave it
                pop     af                  ; (its flags: Z = success)
                jp      z, wrrnd_ok         ; CR := r0, A = 0, HL = 0
rrnd_finish:                                ; shared tail: dispatcher-flag rule, preserve A and HL
                ; No FAT write-back here: the CF-3300 writes no FAT sector during WRBLK / WRRND / WRZER calls,
                ; only at FCLOSE. zerobas's FAT is a whole RAM image, so its write-back is FCLOSE's
                ; (bdos_close -> img_flush). clr_f306 touches A / F only.
                ; Evidence: evidence/AE_fdcseq_calls.out.
                push    af
                call     clr_f306
                pop     af
                ret
; wz_out (`pop hl / ret`) is the tail of iw_fail.

; fren_wild: BDOS $17 FREN. Contract: disk/docs/bdos/FREN.md (oracle). Entries match through name_cmp, volume
; labels and directories skipped; an I/O error answers 2. One pass by entry index (fr_entry), so a renamed entry that still matches is not
; visited again. The built name lives in a 12-byte stack frame (fat_find overwrites FAT_DBUF; FAT_MBUF holds the FAT
; cache): at SP+4 inside the loop. Neither the DTA nor SFIRST / SNEXT's BDOS_SRCHIDX is touched.
; Evidence: probes/disk/dosl/d5rendel.asm, evidence/dosl_d5_1.out.
fren_wild:
                call    fcb_mount             ; IX = the FCB, its drive selected
                jp      c, fren_miss
                ld      hl, 0
                ld      b, 8                ; the frame (12 B, SP+4 = the built name), [cnt], [idx][cnt]: 8 x 0
fw_z:                                       ; B is fr_entry's `ld b,4` before any use
                push    hl
                djnz    fw_z
                ; HL = the idx on top on both entries (0 here, fw_next's `pop / inc / push`)
fw_lp:
                call    fr_entry            ; HL = entry idx
                jp      c, fw_end
                ld      a, (hl)
                or      a
                jp      z, fw_end           ; the end mark
                cp      $E5
                jr      z, fw_next          ; deleted
                push    ix
                pop     de
                inc     de                  ; DE = the old pattern
                push    hl
                call    name_cmp            ; the name, then the attribute (attr_hl)
                pop     de                  ; DE = the entry
                jr      nz, fw_next
                ld      hl, 4
                add     hl, sp
                ex      de, hl              ; DE = the frame, HL = the entry
                push    ix
                ld      b, 11
fw_q:
                ld      a, (ix+17)          ; the new pattern's byte ...
                cp      '?'
                jr      nz, fw_q1
                ld      a, (hl)             ; ... or, for `?`, the entry's own
fw_q1:
                ld      (de), a
                inc     hl
                inc     de
                inc     ix
                djnz    fw_q
                pop     ix
                ld      hl, 4
                add     hl, sp
                call    fat_find            ; Cy = 0: the built name exists
                jp      nc, fw_refuse
                pop     hl
                push    hl
                call    fr_entry            ; the entry again (fat_find read others)
                jp      c, fw_io
                ex      de, hl
                ld      hl, 4
                add     hl, sp
                call    ldir_11
                ld      de, (FAT_DIRSEC)
                call    fws_mbuf            ; (a failed write leaves FAT_MBUF untagged)
                jp      c, fw_io
                pop     hl
                pop     de
                inc     de                  ; one more renamed
                push    de
                push    hl
fw_next:
                pop     hl
                inc     hl
                push    hl
                jr      fw_lp

; wrblk_shrink: HL requested = 0 and the target size (WRBLK_MULACC, already RR*RS) is before the file's current end:
; frees the tail chain and EOF-marks the new last cluster so FCLOSE keeps succeeding (stock corrupts the FAT here; a
; deliberate divergence, disk/docs/bdos/WRBLK.md, Differences). Sets BDOS_WRBYTES itself (the target size), not via
; wrblk_size_max, which would keep the larger old size.
;   out: Cy = 0 ok, Cy = 1 I/O error
wrblk_shrink:
                ld      hl, WRBLK_MULACC
                call    to_wrbytes          ; BDOS_WRBYTES := target size; HL = WRBLK_MULACC + 4
                dec     hl                  ; walks down from where to_wrbytes left HL
                ld      a, (hl)
                dec     hl
                or      (hl)
                dec     hl
                or      (hl)
                dec     hl
                or      (hl)                ; Z iff target size == 0 (all 4 bytes)
                jr      z, wshrink_empty
                ; keep_sectors = ceil(target_size / 512) = (target_size + 511) >> 9
                ld      hl, (WRBLK_MULACC)
                ld      de, 511
                add     hl, de
                ld      a, (WRBLK_MULACC + 2)
                call    off_sec             ; HL = (target_size+511) >> 9 = keep_sectors
                ; keep_clusters = ceil(keep_sectors / SECPERCLUS), repeated subtraction
                call    spc_a
                ld      c, a
                ld      b, 0                ; BC = SECPERCLUS
                add     hl, bc
                dec     hl                  ; HL = keep_sectors + SECPERCLUS - 1
                call    spc_div             ; HL = that / SECPERCLUS (a power of two)
                ld      (WRBLK_KEEPCNT), hl ; keep_clusters (>= 1, since target size > 0)
                ld      hl, (FAT_FIRSTCLUS)
wshrink_walk:
                ld      de, (WRBLK_KEEPCNT)
                dec     de
                ld      a, d
                or      e
                jr      z, wshrink_atlast   ; consumed keep_clusters-1 steps -> HL = last-to-keep
                ld      (WRBLK_KEEPCNT), de
                call    fnc_eoc             ; Cy: the end of the chain
                jr      nc, wshrink_walk    ; at EOC the chain is shorter than expected: stop defensively
wshrink_atlast:
                ; HL = the cluster to keep as the file's new (and only surviving) tail.
                push    hl
                call    fat_next_cluster    ; HL := its current link (the old tail start)
                ex      (sp), hl            ; [the old tail]; HL = the keep-cluster
                ld      de, EOC
                call    fat_write_fat_entry ; keep-cluster := EOC in every FAT copy
                pop     hl                  ; the old tail (flags kept)
                ret     c                   ; I/O error, CF = 1
free_chain_x:
                jp      fat_free_chain      ; free it; CF = 1 on an I/O error
wshrink_empty:
                ld      hl, (FAT_FIRSTCLUS) ; HL = old first cluster (the whole chain to free)
                ld      de, 0               ; the file becomes clusterless
                ld      (FAT_FIRSTCLUS), de
                jr      free_chain_x      ; (0: nothing to free, CF = 0)

