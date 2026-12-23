; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; fat-prim-body.inc — the FAT12 primitive/sector layer, included by disk.rom
; (disk/kernel.asm) only.
;
; docs/spec-evict-diskfile-cluster.md §11. The coarse (per-sector / cluster /
; directory) FAT12 engine below the byte-stream cursor: physical sector I/O
; (dskio_calslt, read_sector, write_sector), mount, directory search (fat_find,
; name_cmp), cluster-chain walk (fat_open, fat_advance, fat_next_cluster,
; fat_read_file_sector), free-cluster allocation and FAT12 write-back
; (fat_alloc_cluster, fat_write_fat_entry, fat_total_clusters, fcf_count,
; fat_flush_data_sector), and directory create/update (fat_dir_create,
; fat_dir_patch). The FAT image itself is written back by img_flush in
; disk/kernel-dskfmt.asm.
;
; The byte-granular fat_io_* cursor is not part of this file: it stays
; main-ROM-resident, because the ARL_GETBYTE RAM vector points at it and is
; only valid while the owning code is mapped in. The chain freer is in
; basic/fat-delete-body.inc; a delete is the kernel's FDEL.
;
; Clean-room: our own code, extracted verbatim from basic/fat.asm (see that
; file's header for the full FAT12/DSKIO provenance and citations).

; ===========================================================================
; Physical-sector primitives. They call the disk ROM's standard DSKIO entry
; ($4010) with the MSX2 Technical Handbook register convention (A=drive,
; B=#sectors, C=media, DE=first logical sector, HL=buffer, CY=direction).
; ===========================================================================

; The buffers' entries come first so that the read path falls into dskio_calslt.
; fws_mbuf / rs_mbuf: the metadata buffer (FAT_MBUF); rs_dbuf: the data buffer
; (FAT_DBUF). fatprim_write_sector: write HL's sector to DE (named so, because
; disk/kernel.asm has a write_sector of its own).
; Evidence: evidence/verbclock_run.out.
    IF DISK_BUILD
; In disk.rom FAT_MBUF is tagged (DIR_TAG, disk/equates.inc): rs_mbuf (disk/kernel-errtext.asm) skips
; the read of the sector it already holds, and a failed write through it leaves no tag (it may follow
; a patch, so the buffer is no longer the disk's sector).
fws_mbuf:
                ld      hl, FAT_MBUF
                call    fatprim_write_sector
                ret     nc
                jp      dtag_clr
fatprim_write_sector:
                xor     a               ; drive 0 (ignored)
                scf                     ; Cy = 1 = WRITE direction (MSX2 TH DSKIO)
                jr      rw_go           ; (ld bc leaves Cy alone)
    ELSE
fws_mbuf:
                ld      hl, FAT_MBUF
fatprim_write_sector:
                xor     a               ; drive 0 (ignored)
                scf                     ; Cy = 1 = WRITE direction (MSX2 TH DSKIO)
                jr      rw_go           ; (ld bc leaves Cy alone)
rs_mbuf:
                ld      hl, FAT_MBUF    ; the metadata buffer
                jr      read_sector
    ENDIF
rs_dbuf:
                ld      hl, FAT_DBUF    ; the data buffer; falls into read_sector
; read_sector — read one logical sector into a buffer.
;   in:  DE = logical sector number, HL = buffer
;   out: Cy = 0 ok, Cy = 1 error (A = DSKIO error code)
read_sector:
read_sector_nh:                         ; (fat_read_file_sector's name for the same entry)
                call    dbuf_chk        ; WRSEQ's held sector: served, or written first
                xor     a               ; drive 0 (ignored); also Cy = 0 = read
rw_go:
                ld      bc, $0100       ; B = one sector; C = 0: not a media ID, so DSKIO keeps the
                                        ; mounted disk's (fat_geom_read records it). A write must
                                        ; not pass a media ID: DSKIO seats by it, and a write to a
                                        ; single-sided disk would land on another sector.
                                        ; Falls into dskio_calslt.
; dskio_calslt — one DSKIO call.
;   in:  A=drive, B=#sectors, C=media descriptor, DE=first logical sector,
;        HL=transfer buffer, CY=direction (clear=read / set=write).
;   out: CY=0 ok; CY=1 error (A=DSKIO error code, B=sectors not transferred).
dskio_calslt:
                call    bdos_dskio          ; local call, through DISKVE's handler
dc_result:
                ; DSKIO's error byte (0 write protected, 2 not ready, 4 CRC, 6 seek,
                ; 8 record not found, 10 write fault, 12 other) becomes the MSX ERR
                ; code the verb raises: 70 `Disk offline`, 68 `Disk write protected`,
                ; else 69 `Disk I/O error` (docs/spec-basic-diskerr.md). A successful
                ; transfer clears it, so a later non-DSKIO failure in the same verb
                ; keeps its own error.
                jr      c,dc_fail
    IF DISK_BUILD
; dc_ok -- A := 0, DISKOP_ERR := 0, Z, Cy = 0 (also called from other disk.rom sites).
dc_ok:
    ENDIF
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

; write_sector — write one logical sector from a buffer: fatprim_write_sector above.
;   in:  DE = logical sector number, HL = buffer (512 bytes)
;   out: Cy = 0 ok, Cy = 1 error (A = DSKIO error code)

; ===========================================================================
; FAT12 READ layer.
; Sources: Microsoft FAT filesystem specification (BPB, FAT, directory) +
; ECMA-107 (geometry).
; ===========================================================================

; fat_mount — derive FAT12 geometry into scratch from the media ID in the FAT's
; first byte (disk/kernel.asm fat_geom_read / fat_media).
;   out: Cy = 0 ok (geometry valid, the DPB filled, the FAT image loaded by img_load),
;        Cy = 1 error (FDC error / no media ID / a FAT of 0 or over 3 sectors)
; mnt_keep (disk/kernel.asm) selects the drive (dsel_bdos: the swap prompt, which
; invalidates the image). When IMG_ST says A's image is loaded and the last sector
; command is under 2 s old (DSKCHG's own rule) it refills the geometry cells from drive
; A's DPB and returns Cy = 0: no read at all, and the skip joins at fm_keep. Otherwise
; it clears IMG_ST bit 0, so any failure below leaves the image invalid, and the full
; mount runs. A dirty image (IMG_ST bit 7) survives the full mount: img_load then
; skips the image read, leaving the media sector and the geometry only.
    IF DISK_BUILD
; fcb_mount -- IX := the FCB at DE, its drive selected (DE kept), then fat_mount.
fcb_mount:
                call    fcb_ix
    ENDIF
fat_mount:
                call    mnt_keep        ; drive select; Cy = 0: kept, the cells refilled
                jr      nc, fm_keep
                call    fat_geom_read   ; FAT_MBUF = BPB fields (disk/fat.asm)
    IF DISK_BUILD
                jp      c, fat_mount_bad    ; no media / unreadable: DIR_LAST := $FF too (evidence/MSTATE_cf.out)
    ELSE
                ret     c
    ENDIF
                ; require 512 bytes per sector ($0200 LE) — matches FAT_MBUF
                ld      hl, (FAT_MBUF + BPB_BYTSPERSEC)
                ld      a, h
                xor     2
                or      l
                jr      nz, il_bad          ; must be $0200 = 512
                ld      a, (FAT_MBUF + BPB_SECPERCLUS)
    IF DISK_BUILD
                                            ; (disk.rom: no copy; the DPB's mask holds it, spc_a)
    ELSE
                ld      (FAT_SECPERCLUS), a
    ENDIF
                ld      c, a                ; C = SPC for fm_div (nothing below touches C, hl_x32 included)
                ld      hl, (FAT_MBUF + BPB_RSVDSECCNT)
                ld      (FAT_FATSTART), hl  ; first FAT sector = reserved sectors
                ; first root sector = reserved + numFATs * secPerFAT
                ld      a, (FAT_MBUF + BPB_NUMFATS)
                ld      (FAT_NUMFATS), a    ; cache for the write path's FAT sync
                ld      b, a
                ld      de, (FAT_MBUF + BPB_FATSZ16)
                ld      (FAT_SECPERFAT), de ; cache for per-copy sector stride
                ; HL still holds RSVDSECCNT (= FAT_FATSTART): accumulate onto it
fm_fatacc:
                add     hl, de
                djnz    fm_fatacc           ; HL = reserved + numFATs * secPerFAT
                ld      (FAT_FIRSTROOT), hl
                push    hl                  ; kept for FIRSTDATA below
                ; root sectors = (rootEnts*32 + 511) / 512  (512 B per sector)
                ld      hl, (FAT_MBUF + BPB_ROOTENTCNT)
                call    hl_x32              ; HL = rootEnts * 32 (disk/driver.asm: HL and flags only)
                ld      de, 511
                add     hl, de
                ld      e, h
                srl     e                   ; DE = HL >> 9 (== H >> 1, < 256) = root sectors
                ld      d, 0
                ; first data sector = firstRoot + rootSecs
                pop     hl                  ; FIRSTROOT
                add     hl, de
                ld      (FAT_FIRSTDATA), hl
                ; The cluster count is computed here, once (docs/spec-diskwcache.md): the boot sector is in
                ; FAT_MBUF now, and only this routine writes the geometry, so the
                ; count is as trustworthy across calls as FAT_FIRSTDATA (a fat_total_clusters
                ; that re-read the boot sector cost one read per allocated cluster).
                ; Evidence: evidence/fdcseq_run.out.
                ex      de, hl              ; DE = first data sector
                ld      hl, (FAT_MBUF + 19) ; total sectors 16-bit (BPB +19)
                or      a
                sbc     hl, de              ; HL = data sectors
                ld      de, 2               ; DE accumulates 2 + dataSectors / secPerClus
                ; FLOOR(data sectors / SPC), as the FAT spec counts clusters: a count that
                ; is not a multiple of SPC must not wrap (it would never reach exactly 0).
                ; B = 0 on exit from the djnz above, so BC = SPC.
                or      a                   ; Cy = 0; it stays 0 on every pass that loops
fm_div:
                sbc     hl, bc
                jr      c, fm_divdone       ; fewer than SPC left: a partial cluster is no cluster
                inc     de
                jr      fm_div
fm_divdone:                                 ; DE = + 2 (first data cluster is 2) already
                ld      (FAT_TOTCLUS), de
                call    dpb_mnt             ; the mounted drive's DPB (disk/kernel.asm)
                call    img_load            ; before the resets, which the skip shares from fm_keep
                ret     c                   ; failure: Cy = 1
fm_keep:
                ; The allocation scan starts from the caller's last cluster, so no
                ; per-operation hint reset is needed here.
                ; The resets follow the DPB and the image load: a refused or failed
                ; load leaves them as they were until the next successful mount. The
                ; failing operation ends there, and FAT_SECPERCLUS = 0 sends the
                ; mount-skipping paths back through a mount.
                xor     a
                ret                         ; A = 0, Cy = 0 (the `xor a`)
; img_load -- the disk's whole FAT, copy 0, into FAT_IMG at every mount, after the geometry
; and the DPB. One DSKIO call of SECPERFAT sectors through dskio_calslt (so DISKVE's
; Retry / Ignore / Abort under MSX-DOS and dc_result's DISKOP_ERR mapping apply); not
; through read_sector, since no PUT-held sector can be one of these. A FAT of 0 or over 3
; sectors is refused as a bad geometry. Any failure zeroes FAT_SECPERCLUS, so the paths
; that skip the mount when the geometry is there (wrblk_fcbstate, k47b2_seek) mount
; again rather than use an image that does not hold this disk's FAT (a write-back would
; put it on the disk).
; Out: A = 0 / Cy = 0 as fat_mount always returned; Cy = 1 refused / the read failed.
; On success IMG_ST bit 0 := 1 (drive A or B), so mnt_keep may skip the next mount within
; dsk_aged's window (60 interrupts). Bit 0 is already 0 on entry (mnt_keep cleared it), so
; a failure needs no clear of its own.
; A dirty image (bit 7) is not read over: the geometry is checked, then the read is
; skipped and the image kept. Only drive A's image is ever dirty (drive B writes
; through, and a swap flushes and drops it first: img_inval), so the kept image is this
; drive's. Bit 0 is SET, not stored, so bit 7 survives.
img_load:
                ld      hl, (FAT_SECPERFAT)
                dec     hl                  ; 1..3 -> 0..2
                ld      a, h
                or      a
il_bad:
                jr      nz, fat_mount_bad
                ld      a, l
                cp      3
                jr      nc, fat_mount_bad   ; 0, or more than 3 sectors
                inc     a
                ld      b, a                ; B = SECPERFAT sectors
                ld      a, (IMG_ST)
                rla                         ; Cy = bit 7: dirty
                jr      c, il_kept          ; a dirty image is kept: no read over it
                call    img_base            ; DE = the current drive's image
                ld      hl, (FAT_FATSTART)  ; from copy 0's first
                ex      de, hl              ; HL = the image, DE = the sector
                xor     a                   ; drive 0, Cy = 0: read
                ld      c, a                ; not a media ID: the mounted disk's seating
                call    dskio_calslt        ; Cy, A = 0 / the DISKOP_ERR mapping (dc_result)
                jr      c, fat_mount_bad
il_kept:
                or      a                   ; Cy = 0 (the dirty path arrives with Cy = 1)
                ld      hl, IMG_ST
                set     0, (hl)             ; the image is loaded and valid, for the current drive
                ret
fat_mount_bad:
                push    af
    IF DISK_BUILD
                ld      a, $FF              ; the carried directory index: $FF after a failed mount, as the CF-3300
                ld      (DIR_LAST), a       ; (evidence/MSTATE_cf.out); drive B's mount test reads it (mnt_if)
    ELSE
                xor     a
                ld      (FAT_SECPERCLUS), a ; "not mounted"
    ENDIF
                pop     af
                scf
                ret

; fat_find — search the root directory for an 8.3 file name.
;   in:  HL = pointer to an 11-byte name field (8 name + 3 ext, space-padded)
;   out: Cy = 0 found  -> FAT_FIRSTCLUS, FAT_FILESIZE set; Cy = 1 not found / error
; Compare is case-insensitive; FAT directories store upper-case 8.3 names.
; ff_name: entry that searches for DISK_FCB_NAME.
ff_name:
                ld      hl, DISK_FCB_NAME
fat_find:
                ld      (FAT_NAMEPTR), hl
                call    fat_dir_start       ; DIRSEC / DIRREM: the whole root
    IF DISK_BUILD
                ld      hl, 0               ; no free slot seen yet (sector 0 is never a root sector): ff_slot
                ld      (FWR_DIRSEC), hl    ; keeps the first one the walk passes, for FMAKE (fmk_dir)
    ENDIF
ff_secloop:
                call    dir_ldm             ; the next root sector in FAT_MBUF,
                ret     c                   ; HL / B for its 16 entries; Cy: every sector scanned (A 0) or an FDC error
ff_entloop:
                push    bc
                push    hl
                ld      a, (hl)
                or      a
    IF DISK_BUILD
                jp      z, ff_endslot       ; $00 = end of directory (a free slot too: disk/kernel.asm)
    ELSE
                jp      z, ff_endmark       ; $00 = end of directory
    ENDIF
                cp      $E5
    IF DISK_BUILD
                call    z, ff_slot          ; a deleted entry: a free slot (BC, HL kept)
    ENDIF
                jr      z, ff_skip          ; deleted entry
                call    nc_ptr              ; the name, then the attribute (attr_hl: the label, and a hidden,
                jr      z, ff_found         ; system or directory entry unasked for, are skipped)
ff_skip:
                pop     hl
                ld      de, 32
                add     hl, de              ; next 32-byte directory entry
                pop     bc
                djnz    ff_entloop
                call    dir_nextsec         ; FAT_DIRSEC += 1, FAT_DIRREM -= 1
                jr      ff_secloop
; dir_ldm -- the root-sector step shared by fat_find and fat_dir_create. Cy = 1
; when every root sector is scanned (dirrem_z: A 0, HL 0, Z) or the read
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
    IF DISK_BUILD
                call    dl_here             ; the search stopped here (disk/kernel-errtext.asm)
    ENDIF
                ; record the entry's location (sector + byte offset) for fat_delete.
                ; FWR_DIRSEC/FWR_DIROFF are write-side scratch the read path ignores
                ; and the write path re-sets, so reusing them here is safe.
                call    slot_rec
                push    hl
                ld      de, 26
                add     hl, de
                ld      a, (hl)             ; first cluster low (+26) -- kept in A: the `or a`
                ld      e, a                ; below sets fat_find's exit Z from it
                inc     hl
                ld      d, (hl)             ; first cluster high (+27)
                inc     hl                  ; walk on to +28
                ld      (FAT_FIRSTCLUS), de
                ld      de, FAT_FILESIZE
                call    copy4               ; file size (+28..31, LE)
                pop     hl
                or      a                   ; Cy = 0 found
                ret
; slot_rec -- record a directory slot's place for fat_delete / fat_dir_patch:
; FWR_DIRSEC := FAT_DIRSEC, FWR_DIROFF := HL - FAT_MBUF (the slot's offset in the
; sector buffer).
;   in HL = the slot; out HL kept, DE = FAT_DIRSEC, A kept
slot_rec:
                push    hl
                ld      de, -FAT_MBUF
                add     hl, de              ; HL = the offset within the sector
                ld      (FWR_DIROFF), hl
                ld      de, (FAT_DIRSEC)
                ld      (FWR_DIRSEC), de
                pop     hl
                ret

; name_cmp — compare a directory entry's 8.3 name with a search name, case-insensitive, and on a match
; ask attr_hl whether the entry is one the operation sees.
;   in:  HL = directory entry name, DE = search name
;   out: Z set if equal and seen (then HL = the entry + 11, its attribute); trashes A, BC, DE, HL
; nc_ptr: entry that takes the search name from FAT_NAMEPTR.
nc_ptr:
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
                djnz    nc_loop             ; a match: falls into attr_hl with HL = the attribute
; attr_hl -- whether a directory entry's attribute (at HL) is a file the operation sees: Z yes,
; NZ skip. A volume label (08h) never; a hidden (02h), system (04h) or directory (10h) entry only when the FCB's
; drive byte had bit 7 (DK_FCB_DRV bit 7, kept by fcb_drv under MSX-DOS). Disk BASIC's names never set it. Read-only
; (01h) is no barrier. As the CF-3300: FOPEN, FDEL, FREN and SFIRST pass such entries by with the drive byte
; 00h-02h and find them with 80h (FOPEN opens a directory entry then); FMAKE then makes a second entry of the name;
; Disk BASIC's FILES, OPEN, KILL and NAME (all through those calls) do not see them. COMMAND.COM's DIR searches with 80h and leaves hidden /
; system entries out itself. Trashes A.
; Evidence: evidence/AE_fcbhid.out, evidence/AE_basfcbhid.out.
attr_hl:
                ld      a, (hl)
                and     $1E
                ret     z                   ; a plain file (read-only and archive bits ignored)
                and     $08
                ret     nz                  ; the volume label
                ld      a, (DK_FCB_DRV)
                or      $7F
                inc     a                   ; Z iff bit 7: hidden / system asked for
                ret

; toupper — fold a..z to A..Z; all other bytes unchanged.   in: A, out: A
; An alias of disk/pageenv.asm's hkn_up (the same body).
; Evidence: evidence/diskngram.py.
toupper         equ     hkn_up

; cpy_up11 -- copy the 11-byte 8.3 name (HL) to DE, upper-cased: what reaches the
; disk is upper case on the CF-3300 (measured as a black box). Leaves HL / DE past
; the 11 bytes, as `ld bc,11 / ldir` would. Clobbers A, B.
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
; the same spelling is refused (measured as a black box). Names keep the typed case.
; Clobbers A, B, DE, HL.
; Evidence: evidence/fcbcase2_run.out.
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
fat_open_at:                                ; (fat_advance's tail too)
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
; Reads from the image (FAT_IMG, loaded by every fat_mount): no sector read, and no
; straddle, since the image is contiguous and an entry at a sector's last byte simply
; reads the next byte.
fat_next_cluster:
                call    fat_entaddr         ; HL = the entry's low byte in the image, Cy = odd cluster
                ld      a, (hl)
                inc     hl
                ld      h, (hl)
                ld      l, a                ; HL = the entry's two bytes (`ld` / 16-bit `inc` keep Cy)
                jr      nc, fnc_even
                ld      a, 4
fnc_odd:
    IF DISK_BUILD
                call    hl_shr1             ; (disk/kernel.asm)
    ELSE
                srl     h
                rr      l
    ENDIF
                dec     a
                jr      nz, fnc_odd         ; odd: the high 12 bits
fnc_even:
                ld      a, h
                and     $0F                 ; even: the low 12 bits (a no-op on the odd ones); Cy = 0
                ld      h, a
                ret
; fat_entaddr -- HL = a cluster -> HL = its entry's low byte in the image
; (the current drive's image, img_base, + cluster * 3/2), Cy = cluster & 1. Clobbers A, DE.
fat_entaddr:
                call    img_base            ; DE = the image
                push    de
                ld      a, l
                ld      d, h
                ld      e, l
                srl     d
                rr      e                   ; DE = cluster >> 1
                add     hl, de              ; HL = cluster * 3/2
                pop     de
                add     hl, de
                rra                         ; Cy = bit 0 of the cluster
                ret

; fat_read_file_sector — read the open file's next data sector into FAT_DBUF (in the disk build not
; again when the buffer's tag names it).
;   out: Cy = 0 ok (FAT_DBUF holds 512 bytes), Cy = 1 end-of-file / error
; The caller bounds the true end of file with FAT_FILESIZE; this returns Cy = 1
; once the cluster chain reaches an end-of-chain marker.
; Evidence: evidence/fdccmd_cf1107.out.
fat_read_file_sector:
    IF DISK_BUILD
                call    srd_load            ; read unless DBUF_TAG names the sector (disk/kernel-errtext.asm), as the
                ret     c                   ; CF-3300 reads a sector once for the records in it
                jp      frs_inc             ; (evidence/AE_blkseccache_fdc.out; Cy = 0, Z / S / P inc's)
    ELSE
                call    frs_head
                ret     c                   ; no data cluster: end of file
                ; Evidence: evidence/loadhold_bisect.out.
                ld      hl, FAT_DBUF
                call    read_sector_nh
                ret     c
                ld      hl, FAT_CLUSSEC
                inc     (hl)
                or      a                   ; Cy = 0 success
                ret
    ENDIF
; frs_head -- the next sector's number, WITHOUT reading it. Moves to the next cluster
; when this one is used up; out DE = the absolute sector, Cy = 1 when FAT_CURCLUS is
; no data cluster (free, end of chain). One unsigned compare covers both cluster bounds.
frs_head:
    IF DISK_BUILD
                call    spc_a
                dec     a
                ld      hl, FAT_CLUSSEC
                cp      (hl)                ; Cy iff the sector index >= sectors per cluster
                call    c, fat_advance      ; current cluster exhausted -> next
    ELSE
                ld      a, (FAT_CLUSSEC)
                ld      hl, FAT_SECPERCLUS
                cp      (hl)
                call    nc, fat_advance     ; current cluster exhausted -> next
    ENDIF
                ; data clusters are 2..$0FF7: cluster - 2 < $0FF6, unsigned
    IF DISK_BUILD
                call    hl_cur_isdata       ; (disk/kernel.asm)
    ELSE
                ld      hl, (FAT_CURCLUS)
                dec     hl
                dec     hl
                ld      de, -$0FF6          ; Cy iff cluster - 2 >= $0FF6
                add     hl, de
    ENDIF
                ret     c                   ; free (< 2) or end of chain (>= $0FF8)
                ; sector = firstData + (cluster-2)*secPerClus + clussec: clus_sec's
                ; arithmetic (disk/kernel.asm). The caller pops HL and reads DE / Cy only.
                ld      hl, (FAT_CURCLUS)
                ld      a, (FAT_CLUSSEC)
                jp      clus_sec            ; DE = the absolute sector (Cy = 0)

; ===========================================================================
; FAT12 WRITE-BACK substrate.
; The free-cluster scan, 12-bit entry pack, multi-FAT sync and directory
; create/update realise the Microsoft FAT specification; the physical sector
; write goes through fatprim_write_sector. Buffer discipline: the file DATA being
; accumulated lives in FAT_DBUF (fat_flush_data_sector writes it out); the dir
; METADATA helpers use the independent FAT_MBUF, so a dir stamp never disturbs
; the in-flight data sector; the FAT is the RAM image (FAT_IMG), so a cluster
; scan touches no buffer at all.
; ===========================================================================

; fat_alloc_cluster — find a free ($000) cluster, mark it EOC, sync all FATs.
;   in:  HL = the file's LAST cluster (0 = a new file)
;   out: Cy = 0 ok, HL = the allocated cluster number; Cy = 1 = disk full / error
; (Microsoft FAT spec §3.2: $000 = free, $FF8-$FFF = end-of-chain.)
; The scan starts at HL + 1 (2 for a new file) and wraps to 2: measured on the CF-3300 as
; a black box, it extends C past its own last cluster and leaves B's freed one behind.
; The scan reads the image (fat_free_from); the claim is fat_write_fat_entry's, which only
; dirties the image (img_flush writes it at the operation's end).
; Evidence: evidence/m5alloc_probe.py.
fat_alloc_cluster:
                ld      a, h                ; 0 -> 1, 1 stays: fac_next's `inc` makes both 2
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
                jp      wroe_link           ; call fat_write_fat_entry / pop hl / ret (disk/driver.asm wroe_ext's
                                            ; tail): Cy as fat_write_fat_entry's; HL = cluster
fac_full:
                ; Leave ERR 66 `Disk full` pending, the way dc_fail leaves a DSKIO
                ; code, so `disk_error` raises it.
                ld      a,66
                ld      (DISKOP_ERR),a
                scf                         ; disk full
                ret

; fat_have_free_cluster -- is there ANY free ($000) cluster? Cy = 0 yes, Cy = 1 none (disk
; full), nothing claimed; always from cluster 2. FAT_CURCLUS / CLUSSEC untouched (bdos_seqwrite_body
; calls it mid-write). Falls into fat_free_from.
; fat_free_from -- HL = the first free ($000) cluster at or after HL and below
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
; The entry is patched in the image (FAT_IMG) and, for drive A, the image is marked
; DIRTY (IMG_ST bit 7); nothing is written here: img_flush writes the whole FAT, every
; copy, at the operation's end, as the CF-3300 does (measured as a black box).
; Drive B has no image of its own, so it writes through: the image sector(s) the entry
; touches -- two when its low byte is a sector's last -- go to every FAT copy at once, with
; no read-back (fwe_b).
; Callers: fac's claim, the links (ffds_alloc, frl_ext, wroe_ext), fwfe_zero's frees (fdel,
; KILL, wrblk_shrink, fat_free_chain).
; fwfe_zero: entry that frees the cluster (DE = 0).
fwfe_zero:
                ld      de, 0
fat_write_fat_entry:
                push    de
                call    fat_entaddr         ; HL = the entry's low byte in the image, Cy = odd
                pop     de
                sbc     a, a                ; A = $FF odd / 0 even (Z = even)
                push    af                  ; the parity on the stack: `pop af` below brings A and Z back
                jr      nz, fwe_odd0
                ; even: buf[byteidx] = value & $FF
                ld      (hl), e
                jr      fwe_byte1
fwe_odd0:
                ; odd: buf[byteidx] = (buf[byteidx] & $0F) | ((value & $0F) << 4),
                ; as a masked merge (x ^ ((x ^ y) & m))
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
                ; even: buf[byteidx+1] = (buf[byteidx+1] & $F0) | ((value>>8)&$0F), masked merge
                ld      a, (hl)
                xor     d
                and     $F0
                xor     d
                ld      (hl), a
                jr      fwe_finish
fwe_same_odd:
                ; odd: buf[byteidx+1] = (value >> 4) & $FF: merge d.lo / e.hi, then swap nibbles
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
                ; drive A: dirty, written back by img_flush; HL = the entry's second byte in the image
                ld      a, (DSK_CURDRV)
                or      a                   ; Cy = 0
                jr      nz, fwe_b
                ld      hl, IMG_ST
                set     7, (hl)             ; dirty: the image holds what the disk does not
                ret
fwe_b:
                ; drive B: write through the sector(s) of the entry's two bytes, s0 .. s1,
                ; to every FAT copy
                ld      de, -FAT_IMG_B
                add     hl, de              ; HL = the second byte's offset in B's image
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
                add     a, high FAT_IMG_B
                ld      h, a
                ld      l, low FAT_IMG_B    ; HL = image sector s0
                ld      d, 0                ; DE = s0 -- Cy = 0, no read-back: `add a, high FAT_IMG_B` cannot carry (A <= 4
                jp      img_wr              ; there; the loads keep the flags)

; fat_total_clusters — total cluster count of the volume (2 + data clusters).
;   out: DE = total clusters; preserves HL (Microsoft FAT spec §3.3).
; (the body is in disk/kernel.asm.)

; (fat_dir_start / fat_rootsecs are in disk/fat.asm.)

; Sources: Microsoft FAT spec (a 0 entry is free; the 12-bit even/odd nibble packing).
; The count walks the image the mount just loaded (fat_free_from), registers only.
; fcf_count -- BC = a limit -> DE = the free clusters in [2, total), counted
; up to that limit, from the image (GETALLOC's, so DSKF's, and WRBLK's count). Clobbers A, HL; BC kept.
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

; fat_flush_data_sector — write FAT_DBUF (the current 512-byte data buffer) to
; the file's current data sector, allocating/extending the cluster chain first.
;   out: Cy = 0 ok, Cy = 1 = disk full / write error
; (Microsoft FAT spec §3.3 data-sector math.)

fat_flush_data_sector:
                ; zero-pad the unused tail of the buffer (bytes WRBUFLEN..511) so a
                ; partial final sector writes 512 well-defined bytes.
                ld      hl, (FWR_BUFLEN)
    IF DISK_BUILD
                call    hl_plus_dbuf        ; (disk/pageenv.asm)
    ELSE
                ld      de, FAT_DBUF
                add     hl, de              ; HL = FAT_DBUF + WRBUFLEN = the first pad byte
    ENDIF
ffds_padloop:                               ; counts UP to the buffer's end, a
                push    hl                  ; carry test: no pad when WRBUFLEN >= 512,
                ld      de, -(FAT_DBUF + 512)   ; all 512 when it is 0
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
    IF DISK_BUILD
                call    spc_a
    ELSE
                ld      a, (FAT_SECPERCLUS)
    ENDIF
                ld      d, a
                ld      a, (FWR_SECIDX)
                cp      d
                jr      c, ffds_haveclus    ; room in the current cluster
ffds_alloc:
                ; allocate a new cluster (first one, or chain extension). The mark and
                ; the link only dirty the image (fat_write_fat_entry). HL = FWR_CLUS, the file's
                ; last cluster (0: a new file), on both ways here.
                call    alloc_link          ; HL = the new cluster, linked from FWR_CLUS's
                ret     c                   ; disk full / I/O
                ld      de, (FWR_CLUS)      ; (fat_alloc_cluster does not write FWR_CLUS)
                ld      a, d
                or      e
                jr      nz, ffds_setclus
                ld      (FWR_FIRST), hl     ; remember the file's first cluster
ffds_setclus:
                ld      (FWR_CLUS), hl
                xor     a
                ld      (FWR_SECIDX), a     ; start at sector 0 of the new cluster
ffds_haveclus:
                ; absolute sector = firstData + (cluster-2)*secPerClus + WRSECIDX: clus_sec
                ; (disk/kernel.asm)
    IF DISK_BUILD
                call    fwr_sec             ; DE = sector (disk/kernel.asm)
    ELSE
                ld      hl, (FWR_CLUS)
                ld      a, (FWR_SECIDX)
                call    clus_sec            ; DE = sector
    ENDIF
                ; WRSEQ (wrseq_flush) sets DBUF_HELD $FF: HOLD the sector instead of writing it
                ; (as the CF-3300 does); the buffer's header names it (srd_load serves it from there)
                ld      a, (DBUF_HELD)
                inc     a
                jr      nz, ffds_wr
                call    dbuf_hold           ; (disk/driver.asm; Cy = 0)
                jr      ffds_inc
ffds_wr:
                ld      hl, FAT_DBUF
                call    fatprim_write_sector
                ret     c
ffds_inc:
                ld      hl, FWR_SECIDX      ; `inc (hl)`: Cy = 0
                inc     (hl)                ; still (the `ret c` above; `inc` keeps it); A / HL
                ret                         ; differ, and all 6 callers test Cy only
; (A failure leaves the image dirty; the operation's end, or the next, writes it.)

; fat_dir_create — find/make a root-directory slot for an 8.3 name and write a
; fresh entry; record the slot's sector + offset in FWR_DIRSEC/FWR_DIROFF.
;   in:  HL = 11-byte 8.3 name field
;   out: Cy = 0 ok, Cy = 1 = directory full / I/O error
; (Microsoft FAT spec §3.4. Date 0821h, time 0: as the CF-3300.)
; fmk_dir -- FMAKE's fat_dir_create (disk/driver.asm): a file of the name is made again in its own slot, its old
; chain freed first (ff_free; none, or an I/O error there: made as a new file), as the CF-3300: the free space is
; the same after FMAKE over a file. The freed chain is written at once, before the directory, as the CF-3300's
; first write there is the FAT (a refused one asks once: evidence/AE_wpover.out).
; Evidence: evidence/AE_rowrite.out.
fmk_dir:
                push    hl
                call    ff_free
                call    nc, img_flush       ; something freed: the FAT out first
                pop     hl
    IF DISK_BUILD
                ld      (FAT_NAMEPTR), hl
                ld      de, (FWR_DIRSEC)    ; the slot ff_free's walk found (the file's own, or the first free
                ld      a, d                ; one, ff_slot): no second walk, as both references
                or      e
                jr      z, fdcr_walk        ; none noted (the root full, or a read error): the walk decides
                call    rs_mbuf             ; its sector (held when it was the walk's last)
                ret     c
                ld      hl, (FWR_DIROFF)
                ld      de, FAT_MBUF
                add     hl, de              ; HL = the slot
                jr      fdcr_fill
    ENDIF
fat_dir_create:                             ; (the unit tests' entry; FMAKE falls in from fmk_dir)
                ld      (FAT_NAMEPTR), hl
fdcr_walk:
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
                ; same-name existing entry? (truncate-in-place) One fat_find would not see (attr_hl) is
                ; left alone and the new entry goes beside it, as the CF-3300's FMAKE over a hidden name.
                call    nc_ptr
                jr      z, fdcr_useslot
                pop     hl
                ld      de, 32
                add     hl, de
                pop     bc
                djnz    fdcr_entloop
                call    dir_nextsec         ; FAT_DIRSEC += 1, FAT_DIRREM -= 1
                jr      fdcr_secloop
fdcr_useslot:
                pop     hl                  ; HL = dir entry slot in FAT_MBUF
                pop     bc
                ; record the slot's sector + byte offset for fat_dir_patch.
                call    slot_rec
fdcr_fill:
                ; write the 11-byte name, UPPER-CASED here: the caller's name keeps
                ; the typed case, and the CF-3300 writes an upper-case entry from
                ; any of them (measured as a black box: SAVE, OPEN, BDOS _FMAKE).
                ; Evidence: evidence/fcbcase_run.out.
                push    hl
                ex      de, hl              ; DE = dest slot
                ld      hl, (FAT_NAMEPTR)
                call    cpy_up11            ; name -> entry +0..10, upper-cased
                ; +11 = attribute $00 (normal file; matches MSX-DOS Create).
                ; zero +11 too, then +12..+31 (S1/S2, rec-count, alloc-map, date/time,
                ; first cluster, size), then stamp the date: one loop of 21 with A = 0
                xor     a
                ld      b, 21               ; +11..+31 is 21 bytes
fdcr_zero:
                ld      (de), a
                inc     de
                djnz    fdcr_zero
                pop     hl                  ; HL = the slot
                call    dir_stamp_date      ; +22..25 := the time and date
                ; write the dir sector back.
fdir_wrback:                                ; (fdu_write's first half too)
                ld      de, (FWR_DIRSEC)
                jp      fws_mbuf            ; a tail jump: dc_result's success exit is `xor a`
                                            ; (A = 0, Z, Cy = 0); its error exit is the same Cy = 1

; dir_stamp_date — a directory entry's +22..25 := the time (0 without a clock), the date. 0821h is 1984-01-01,
; MSX-DOS's default date; the CF-3300 has no clock either. It stamps a file when it is
; CREATED (SAVE, SAVE ,A, OPEN FOR OUTPUT, DOS FMAKE) and when it is WRITTEN (measured
; as a black box: BDOSX/BDOSX3/BDOSX6 read 0821h after WRBLK/WRRND on a file dated 0).
; The date is the DOS date SDATE keeps (DATE_DAYS), or the clock chip's.
;   in: HL = the entry; out: HL kept; trashes A, BC, DE
; Evidence: probes/disk/disk_probe_savedate.py.
dir_stamp_date:
                push    hl
                call    stamp_now           ; DE = the date, HL = the time (trashes AF, BC)
                ex      (sp), hl
                ld      bc, 22
                add     hl, bc
                pop     bc
                ld      (hl), c
                inc     hl
                ld      (hl), b             ; +22..23 the time
                inc     hl
    IF DISK_BUILD
; st_de_inc -- (HL) := DE, HL += 2 (also called from 6 other disk.rom sites)
st_de_inc:
    ENDIF
                ld      (hl), e
                inc     hl
                ld      (hl), d             ; +24..25 date
                inc     hl                  ; out HL = the entry + 26 (fat_dir_patch goes on
                ret                         ; there, fdcr's fws_mbuf loads HL)

; fdu_write — the write half of a close: the directory sector in FAT_MBUF (patched by fat_dir_patch and
; the FCB's time and date, close_read) back to FWR_DIRSEC, then the FAT: img_flush writes a dirty image back
; (every copy) right after the entry, in the CF-3300's order at a CLOSE (directory sector, then FAT copy 1,
; then copy 2). A failed entry write skips the FAT (the image stays dirty: the next flush writes it).
;   out: Cy = 0 ok, Cy = 1 = I/O error
; Evidence: evidence/AE_wpfile_steps.out.
fdu_write:
                call    fdir_wrback         ; write the dir sector back
                ret     c
                jp      img_flush           ; then the FAT (disk/kernel.asm)
fat_dir_patch:
                ld      de, (FWR_DIRSEC)
                call    rs_mbuf
                ret     c
                ; HL = &entry = FAT_MBUF + DIROFF
                ld      hl, (FWR_DIROFF)
    IF DISK_BUILD
                call    fre_mbuf            ; HL += FAT_MBUF (disk/fat.asm)
    ELSE
                ld      de, FAT_MBUF
                add     hl, de
    ENDIF
                call    dir_stamp_date      ; a written file is dated as the CF-3300's; HL = +26
                ; +26 first cluster (LE) = FWR_FIRST
                ld      de, (FWR_FIRST)
    IF DISK_BUILD
                call    st_de_inc           ; +28: HL
    ELSE
                ld      (hl), e
                inc     hl
                ld      (hl), d
                ; +28 file size (4-byte LE) = FWR_BYTES: HL is at +27, so one `inc hl`
                inc     hl
    ENDIF
                ex      de, hl              ; DE = &entry+28
                ld      hl, FWR_BYTES
                jp      copy4               ; Cy = 0: LDIR keeps it
