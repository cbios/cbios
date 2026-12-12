; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
; Part of zerobas-disk, included by disk.asm (build with `pasmo -I disk`).
; The FAT12 and BDOS/FCB file layer: the entry points that wrap the shared FAT
; engine. Contents: directory-geometry helpers (fat_dir_start, fat_rootsecs),
; BDOS sequential write (wrseq_body), the random-record reader (rnd_parse,
; fat_rand_get), FOPEN (fopen_fill_body), rename (fr_entry, fren_*), absolute
; sector read/write (rdabs_body, wrabs_body), getdpb, the FDC command's
; data phase (fdc_xfer), the INPUT-channel record reader (din_open, din_fill
; and friends), the boot-time date prompt (boot_date), the 8.3 file-name
; parser for BASIC statements (fb_fname, fb_fstr, fb_83), the canonical-address
; jump veneers for several BDOS entries (k_4775, k_4788, k_4793 ...), and the
; page-3 slot-bridge templates (br2_tmpl).
; The FAT chain, directory and allocation primitives themselves are shared with
; the main ROM and come in as basic/*.inc bodies included from kernel.asm.
; CLEAN-ROOM: every constant, address and algorithm here traces to a public source
; or a black-box oracle probe; nothing is derived from disassembly. See zerobas's disk/PROVENANCE.md.

; --- BDOS WRITE calls (disk/PROVENANCE.md §BDOS interface, §FAT12 write-back) -

; dsl_bcheck -- drv_select's B: arm (disk/kernel.asm): A := 1 when there are two logical
; drives, else `Bad drive name`; one drive after a CTRL boot, as on the CF-3300.
; Evidence: scratchpad/bootctrl_run.out.
dsl_bcheck:
                ld      a, (DRVCNT)
                cp      2
                ld      a, 1
                ret     nc
                ld      a, 62               ; Bad drive name
                jp      hdg_raise           ; raises; never returns
wrseq_body:                                 ; $477D: BDOS $15 SEQWRITE
                ; IX = this FCB: the body positions itself from it on every call.
                call    dta_from_dos
                call    fcb_ix              ; IX = the FCB, its drive
                ; Advance the caller-visible FCB position (as the read branch does; see
                ; docs/archive/disk/spec-diskbasic-option-closure.md item 5) only on a
                ; written record (A = $00); on $01 (disk full) or $FF (not open) nothing was
                ; stored. wrseq_wr_writeback preserves AF/BC/DE/HL, so bdos_seqwrite_body's
                ; registers come back unchanged.
                push    de
                call    bdos_seqwrite_body
                pop     ix
                or      a
                call    z, wrseq_wr_writeback   ; advance FCB position on a written record
                ret
; bb_dskrst -- $F37D's DSKRST ($0D): drive A, nothing else. Writes a dirty FAT image back
; first (a failure is not answered: the image stays dirty). Clean: A / F only.
; Evidence: scratchpad/AE_dc_padwatch.out.
bb_dskrst:
                call    img_flush
                call    dta_80              ; the DTA cells := $0080, as the CF-3300's DSKRST
                xor     a
                ld      (CURDRV_CELL), a    ; drive A
                ret
; dout_row -- dout_row_b's body (disk/kernel.asm): A = channel 1..6 -> HL = its FCB slot.
; Clobbers A, DE. With CTRL held at boot (one drive, DRVCNT 1) slot 6 lives at SLOT6_CTRL
; (docs/ram-atlas.md) instead of the CF-3300's slot, which would overlap the FAT image;
; slots 1-5 stay the CF's.
; Evidence: disk/docs/overview/work-area.md.
dout_row:
                cp      6
                jr      nz, drb_n
                ld      e, a
                ld      a, (DRVCNT)
                dec     a                   ; Z: one drive -- CTRL held at power-on
                ld      a, e
                jr      nz, drb_n
                ld      hl, SLOT6_CTRL
                ret
drb_n:
                push    af
                call    dout_slot0          ; HL = slot 0 (37 below slot 1)
                pop     af
                ld      de, 37
drb_lp:
                add     hl, de
                dec     a
                jr      nz, drb_lp
                ret
; dc_unk -- dskchg_body's reading answer (disk/docs/bios/DSKCHG.md): the DPB at HL
; brought up to date (getdpb reads the boot sector; DE = the entry HL + 19, dpb_copy's ldir),
; then A = the disk's media byte, C as entered, and B $FF -- CHANGED -- when that media byte
; differs from C, else B 0 (both references, the VG-8020 + NMS 1200 and the CF-3300, answer
; B $FF for C $F8 on the $F9 disk). An unreadable disk: getdpb's Cy / A, B 0. (HL: the DPB's
; media cell; the references' HL is a working value of their own.)
; Evidence: disk/docs/bios/DSKCHG.md.
dc_unk:
                push    bc
                call    getdpb
                pop     bc                  ; C = the entry's
                ld      b, 0
                ret     c
                ld      hl, -18
                add     hl, de              ; HL = the entry HL + 1: the DPB's media byte
                ld      a, (hl)
                cp      c
                ret     z                   ; the same: B 0, unknown (Z: Cy = 0)
                dec     b                   ; B $FF, changed
                or      a                   ; Cy = 0 (a media byte is never 0)
                ret
                ds      $46BA - $, $00      ; pad up to the $46BA RDABS entry
k_46BA:                                     ; $46BA: BDOS $2F RDABS canonical entry
; rdabs_body -- BDOS RDABS ($2F), the canonical entry's body (clean-room, from the published
; BDOS function contract: disk/docs/bdos/RDABS.md).
;   in:  DE = start logical sector, H = sector count, L = drive (ignored: single drive)
;   out: A = $00, C = the original sector count, B = D = E = H = L = $00 on success;
;        DE comes back unchanged and F = $42 (Z, N), as on the CF-3300
; The buffer is the runtime DTA (DOS_DTAPTR, $F23D). Calls dskio directly, since RDABS must
; honour an arbitrary sector count; dskio clobbers B/C, so the count is saved on the stack.
rdabs_body:
                ; RDABS and WRABS share abs_go, which goes through bdos_dskio (DISKVE's
                ; handler on an error).
                ; Evidence: scratchpad/bdosregs_probe.py.
                xor     a                   ; drive ignored (single-drive); Cy=0 = read
                jp      abs_go
; dsm_bump -- BDOS_SRCHIDX += 1 (advance the persistent scan cursor). Preserves all
; registers (HL is the live entry pointer at both call sites).
dsm_bump:
                push    hl
                ld      hl, (BDOS_SRCHIDX)
                inc     hl
                ld      (BDOS_SRCHIDX), hl
                pop     hl
                ret
                ds      $46C8 - $, $00      ; pad up to the $46C8 entry
                ret                         ; $46C8: a COMMAND.COM-load kernel entry, no body: returns at once
; frl_alloc -- GET (GP_FLAGS 0): CF = 1, past the end. PUT: a new cluster in HL
; (marked end-of-chain), CF = 1 disk full (66 pending) / I/O.
frl_alloc:
                ld      a, (GP_FLAGS)
                or      a
                scf
                ret     z
                call    frl_fits            ; an empty file: GP_CLIDX + 1 = every cluster the
                ret     c                   ; record needs; none claimed unless all fit
                ld      hl, (GP_CLUS)       ; from the chain's last cluster
                jp      fat_alloc_cluster
; hl_shr1 -- HL >>= 1 (Cy = the bit shifted out; A and the rest kept).
hl_shr1:
                srl     h
                rr      l
                ret
mpd_ret:
                push    af
                call    mpd_scan
                pop     af
                ret

; bdos_seqwrite ($15) -- write the next 128-byte record from the DTA into the file.
;   out: A = $00 ok / $01 disk full / $FF error
; Records are buffered into SECTOR_BUF at offset BDOS_WRBUFLEN from BDOS_DTA; each full
; 512-byte buffer is flushed to the file's current data sector (allocating or extending the
; cluster chain as needed) and the buffer resets. BDOS_WRBYTES accumulates the true byte
; count for Close to stamp into the dir entry. The body is bdos_seqwrite_body (disk/kernel.asm).

; rnd_parse -- the record number's domain, as the CF-3300 for PUT and GET alike: the value is
; TRUNCATED toward zero (1.99 -> 1, 65536.5 -> 65536); 1 .. 2^32-1 is that record (4294967296
; is Overflow; 1E9 is a record, and Disk full); -32767..-1 WRAP to n + 65536 (-1 -> 65535);
; -32768 and below are Overflow; 0 is ms_dget's 5.
;   in   FRMEVL's result: DAC / VALTYP
;   out  GP_RECNO (4 B) = the record 0 .. 2^32-1
;   raises 13 (a string), 6 out of the domain. Clobbers A, BC, DE, HL, IX and the alternate set.
rnd_parse:
                ld      a, (FACTYP)
                cp      3
                ld      a, 13               ; a string: Type mismatch
                jp      z, hdg_raise
                ld      de, (FAC+2)         ; an int's value
                ld      a, (FACTYP)
                cp      2
                jr      nz, rnp_flt
                ld      a, d                ; an int: -32767..-1 IS n + 65536
                xor     $80
                or      e
                jr      z, rnp_ovf          ; -32768 falls into Overflow
                sbc     hl, hl              ; HL = 0 (Cy = 0: the `or e`)
                ex      de, hl              ; HL = the value, DE = 0
rnp_store:
                ld      (GP_RECNO), hl
                ld      (GP_RECNO+2), de
                ret
rnp_ovf:
                ld      a, 6
                jp      hdg_raise
; dskrst_fl -- BDOS DSKRST ($0D, $509F): writes a dirty FAT image back (img_flush; a failure
; is DISKVE's under MSX-DOS) before w50a9_stub's answer. BC kept; clean, only A / F move, and
; w50a9_stub sets both.
dskrst_fl:
                push    bc
                call    img_flush
                pop     bc
                push    hl
                call    dta_80              ; the DTA cells := $0080 (HL kept: DSKRST's answer)
                pop     hl
                jp      w50a9_stub
                ds      $4720 - $, $00      ; pad up to the canonical entry
k_4720:         jp      wrabs_body          ; $4720: BDOS $30 WRABS canonical entry
; rnd_parse's float half.
rnp_flt:
                call    fac_mag32           ; DE:HL = |x| truncated, CF = past 2^32-1
                jr      c, rnp_ovf
                ld      a, (FAC)
                rla
                jr      nc, rnp_store       ; positive: as is
                ld      a, d
                or      e
                jr      nz, rnp_ovf
                bit     7, h
                jr      nz, rnp_ovf         ; -32768 and below
                xor     a
                sub     l
                ld      l, a
                sbc     a, a
                sub     h
                ld      h, a                ; HL = 65536 - |x| (DE = 0)
                jr      rnp_store

; --- FAT12 layer (disk/PROVENANCE.md §FAT12 layer) -------------------------
; FAT12 on top of the DSKIO sector reader (Microsoft FAT specification, BPB/FAT/directory;
; ECMA-107 geometry). Assumes 512-byte sectors (validated at mount); the BPB supplies every
; other geometry value, so the same code serves any FAT12 image it describes.

; dsm_rc -- the found entry's +15 = its record count, ceil(size / 128) (the CF-3300: 512 bytes
; -> 4, 300 -> 3), capped at 128, one extent's worth (own reading of the CP/M field, unmeasured).
;   in: HL = the 33-byte FCB form (size at +29..+32)   keeps HL, DE
; Evidence: scratchpad/srchfcb_ref.out.
dsm_rc:
                push    de
                push    hl
                ld      bc, 29
                add     hl, bc
                ld      e, (hl)
                inc     hl
                ld      d, (hl)             ; DE = size, low word
                inc     hl
                ld      a, (hl)
                inc     hl
                or      (hl)                ; size >= 64K?
                jr      nz, drc_max
                ld      hl, 127
                add     hl, de              ; HL = size + 127
                jr      c, drc_max
                ld      a, h
                cp      $40
                jr      nc, drc_max         ; 16K or more: one extent's 128
                ld      a, l
                rla                         ; CF = bit 7 of L
                ld      a, h
                rla                         ; A = (size + 127) >> 7
                jr      drc_set
drc_max:
                ld      a, 128
drc_set:
                pop     hl
                push    hl
                ld      bc, 15
                add     hl, bc
                ld      (hl), a
                pop     hl
                pop     de
                ret
; pg0_mainrom_out - restore page 0 from PG_SV_A8 (the RAM slot's own secondary is never
; touched, so its page-0 subslot is intact). Clobbers A.
; Evidence: scratchpad/hole477_probe.py.
pg0_mainrom_out:
                ld      a, (PG_SV_A8)
                out     ($A8), a
                ret
; ff_endmark -- fat_find's end-of-directory exit (basic/fat-prim-body.inc): the entry's
; frame dropped, Cy = 1 not found.
ff_endmark:
                pop     hl
                pop     bc
ff_notfound:
                scf
                ret
                ds      $4775 - $, $00
k_4775:         jp      wrseq_rd            ; $4775: BDOS $14 SEQREAD (measured)
; $4775 is an entry MSX-DOS calls; the pad before it runs as NOPs into k_477D, so it stays empty.
; bb_conout -- $F37D's CONOUT ($02; bb_dirio's output half): E = the character; it is left in A.
bb_conout:
                call    conout_body         ; E = the character (AF kept)
                ld      a, e                ; the references leave it in A
                ret
                ds      $477D - $, $00      ; pad up to the $477D entry
k_477D:
                jp      wrseq_body          ; $477D: BDOS $15 WRSEQ canonical entry
; wrblk_set_wrfirst — BDOS_WRFIRST := FAT_FIRSTCLUS (updated by
; wrblk_read_or_extend_sector's first-cluster case, or zeroed by wrblk_shrink's empty-file
; case): the field fat_dir_update stamps into the dirent's first-cluster word.
wrblk_set_wrfirst:
                ld      hl, (FAT_FIRSTCLUS)
                ld      (BDOS_WRFIRST), hl
                ret
                ds      $4788 - $, $00      ; pad up to the $4788 entry
k_4788:         jp      rdrnd_body          ; $4788: BDOS $21 RDRND canonical entry
; rnd_rec -- HL = the channel's RECORD, its block's +9 (FCH_HDRSZ): where the CF-3300
; keeps it and where FIELD points a variable's descriptor. IX = the row (its cached
; DOUT_BLK). Clobbers nothing else.
rnd_rec:
                call    dout_pos            ; HL = block+6
                inc     hl
                inc     hl
                inc     hl                  ; HL = block+9
                ret
                ds      $4793 - $, $00      ; pad up to the $4793 entry
k_4793:         jp      wrrnd_body          ; $4793: BDOS $22 WRRND canonical entry
; skip_sp -- HL past the blanks at it; A = the first other character (NAME's `AS`, COPY's
; `TO`, FILES).
skip_sp:
                ld      a,(hl)
                cp      ' '
                ret     nz
                inc     hl
                jr      skip_sp
; kr_avail -- k47b2_run's (disk/kernel.asm) first two limits:
; B := min(B, BDOS_BYTESLEFT, 512 - RDBLK_BUFPOS).
kr_avail:
                ld      hl, (BDOS_BYTESLEFT + 2)
                ld      a, h
                or      l
                ld      hl, (BDOS_BYTESLEFT)
                call    z, kr_clip          ; under 64 KB left: n <= it
                ld      hl, 512
                ld      de, (RDBLK_BUFPOS)
                jp      kr_clip_sub
                ds      $47B2 - $, $00      ; pad up to the $47B2 entry
k_47B2:         jp      k47b2_body          ; $47B2: COMMAND.COM-load kernel veneer
; bb_dirio -- $F37D's DIRIO ($06): E = $FF reads a key (or 0), else it writes E as CONOUT
; does.
bb_dirio:
                ld      a, e
                inc     a
                jp      z, dirio_in_body    ; E = $FF: a key, or 0
                jr      bb_conout
; --- $26 WRBLK canonical entry $47BE (disk/docs/bdos/WRBLK.md, Kernel entry) ---
; $47BE is the kernel's fixed WRBLK dispatch address (its RAM table is not ours to change),
; so only this veneer may sit there.
                ds      $47BE - $, $00      ; pad up to the $47BE entry
k_47BE:         jp      wrblk_body          ; $47BE: BDOS $26 WRBLK canonical entry

; bb_term -- BDOS $00 TERMINATE through $F37D. From a BASIC program the CF-3300 ends the
; program silently (no further statement, no message, no `Ok`, CLEAR kept). Here: what END
; does to the run -- ONEFLG 0, ENDFLAG 1 -- and back with A = 0. Under MSX-DOS (DISKVE's
; high byte set) nothing: A = 0.
; CLEAN-ROOM: the published BDOS function list and black-box readings of the screen.
; Evidence: scratchpad/wrzer_callwatch.out.
bb_term:
                ld      a, (DISKVE + 1)
                or      a
                ld      a, 0
                ret     nz                  ; MSX-DOS: nothing
                ld      (ONEFLG), a
                inc     a
                ld      (ENDFLAG), a
                dec     a
                ret
                ds      $47D1 - $, $00      ; pad up to the $47D1 entry
k_47D1:                                      ; $47D1: BDOS $28 WRZER canonical entry (a veneer: MSX-DOS calls it)
; wrz_ent: WRZER writes 128-byte records whatever the FCB's record size, and keeps +15
; (+14 ends 0), as the CF-3300 (disk/docs/bdos/WRZER.md, Evidence). wrzer_body's zero fill writes through
; wrblk_body, whose record size is +14 / +15, so +15 := 0 for the call (wrrnd_body clears
; +14; size 0 is 128), restored after; A, F, HL kept.
; Evidence: scratchpad/AE_wzhl_v1.out.
wrz_ent:
                call    fcb_ix
                ld      a, (ix+15)
                push    af
                ld      (ix+15), 0
                call    wrzer_body
                pop     bc
                ld      (ix+15), b
                ret

; fat_dir_start -- FAT_DIRSEC := the first root sector, FAT_DIRREM := how many
; there are: the start of every root-directory scan. Clobbers DE, F.
fat_dir_start:
                ld      hl, (FAT_FIRSTROOT)
                ld      (FAT_DIRSEC), hl
                call    fat_rootsecs
                ld      (FAT_DIRREM), hl
                ret

; fat_rootsecs -- HL := root-directory sectors = FAT_FIRSTDATA - FAT_FIRSTROOT.
; Clobbers DE, F.
fat_rootsecs:
                ld      hl, (FAT_FIRSTDATA)
                ld      de, (FAT_FIRSTROOT)
                or      a
                sbc     hl, de
                ret

; --- FDC: Type II transfers wait for their first DRQ with interrupt windows ---
; (WD2793 DS: DRQ per byte, a Lost Data status bit when a byte is not taken in time;
; disk/PROVENANCE.md §FDC.) The rotational wait before a sector's first byte is most of a
; disk command's time. When the caller had interrupts on (FDC_IFF != 0) and windowed tries
; remain, the wait opens a one-instruction interrupt window per poll. An interrupt landing
; as the first DRQ arrives can cost a byte (Lost Data); that attempt is re-issued
; (fdc_lostwin), still windowed, up to FDC_WINMAX times; the attempt after them waits masked.
; A masked caller (the MSX-DOS boot) never opens a window, and neither does MSX-DOS itself
; (page 0 is RAM there, not the BIOS).

; fdc_xfer -- issue Type II command A (CMD_READ / CMD_WRITE) and move its 512 bytes at HL, through the transfer
; block: run here (IY = FDC_STATUS, the registers in page 1) or as its copy at XFER (IY = FDC_STATUS + $4000;
; dskio_route chose). Then the command's end and its status: a write-protected disk answers A = 0 first; Lost Data
; under a window re-issues (fdc_lostwin); else fwd_nowin's code. Out Cy = 0, A = 0 clean; Cy = 1, A = the DSKIO
; code. Keeps BC, DE (the sector and track a retry needs). Windows only from this ROM: with the slots switched an
; interrupt's slot restore would undo them.
fdc_xfer:
                push    bc
                push    de
fx_issue:
                ld      (FDC_STATUS), a     ; the command
                push    af
                ld      b, a                ; xb_go's direction
                ld      c, 0                ; C <> 0: windows
                ld      a, (FDC_IFF)
                or      a
                jr      z, fx_go            ; a masked caller
                cp      1 + 2 * FDC_WINMAX
                jr      nc, fx_go           ; windows spent: the last try is masked
                in      a, ($A8)            ; primary slot register: page 0 in bits 1-0
                and     3
                jr      nz, fx_go           ; page 0 not the BIOS -- MSX-DOS: masked
                inc     c
fx_go:
                push    iy
                pop     de
                bit     7, d
                jr      nz, fx_ram
                call    xb_go               ; from this ROM
                jr      fx_end
fx_ram:
                call    XFER                ; through the page-2 window
fx_end:
                call    fdc_wr_loop         ; the command's end
                pop     af
                ld      c, a                ; C = the command
                ld      a, (FDC_STATUS)
                bit     5, c                ; a write: write protect / write fault first
                jr      z, fx_errs
                bit     6, a                ; ST_WP
                jr      z, fx_errs
                xor     a                   ; A = 0: write protected
                scf
                jr      fx_out
fx_errs:
                and     ST_NOTRDY + ST_RNF + ST_CRC + ST_LOST
                jr      z, fx_out           ; A = 0, Cy = 0
                ld      b, a                ; the error bits
                call    fdc_lostwin         ; Z: lost under a window, HL the buffer again
                ld      a, c
                jr      z, fx_issue
                call    fwd_nowin
fx_out:
                pop     de
                pop     bc
                ret

; fdc_lostwin -- B = a failed transfer's error bits. Z (and one windowed try
; spent, HL = the buffer again) iff it was LOST DATA under a window; NZ otherwise.
fdc_lostwin:
                ld      a, b
                and     ST_LOST
                jr      z, flw_no
                ld      a, (FDC_IFF)
                dec     a                   ; FDC_IFF 1 .. 2 * FDC_WINMAX -> 0 .. (0 wraps high)
                cp      2 * FDC_WINMAX
                jr      nc, flw_no
                add     a, 3                ; FDC_IFF += 2 net
                ld      (FDC_IFF), a
                ld      hl, (FDC_DEST)
                xor     a               ; Z: re-issue
                ret
flw_no:
                or      1               ; NZ: decode the error as before
                ret

; fwd_nowin -- B = the FDC error bits: A = the DSKIO code (not ready 2, record not found 8,
; CRC 4, else lost data / other 12), Cy = 1; B kept.
fwd_nowin:
                ld      a, 2            ; not ready
                bit     7, b            ; ST_NOTRDY
                jr      nz, fwn_e
                ld      a, 8            ; record not found
                bit     4, b            ; ST_RNF
                jr      nz, fwn_e
                ld      a, 4            ; CRC / data error
                bit     3, b            ; ST_CRC
                jr      nz, fwn_e
                ld      a, 12           ; lost data / other
fwn_e:
                scf
                ret
; fx_chk -- FOPEN refuses an extent the file lacks. Extent EX (+12) opens when the record count
; ceil(size / 128) >= EX * 128, i.e. (size + 127) >> 14 >= EX, as the CF-3300 (16256 bytes refused,
; 16257 opened at EX 1). A refusal drops the return and answers as a miss (ds_none: A $FF, HL
; $00FF, Cy). EX 0: nothing. Keeps HL (the entry); clobbers A, F.
fx_chk:
                ld      a, (ix+12)
                or      a
                ret     z
                push    hl
                ld      hl, (FAT_FILESIZE + 1)  ; HL = size >> 8
                ld      a, (FAT_FILESIZE)
                add     a, 127
                jr      nc, fxc_n
                inc     hl                  ; HL = (size + 127) >> 8
fxc_n:
                add     hl, hl
                add     hl, hl              ; H = (size + 127) >> 14
                ld      a, h
                pop     hl
                cp      (ix+12)
                ret     nc                  ; records >= EX * 128: it opens
                pop     af                  ; fopen_fill_body's return: dropped
                jp      ds_none
; the RANDOM record reader (disk/kernel-chanrand.asm ms_dget)
; IX = the channel's FCB row.

; fat_rand_get -- read record GP_RECNO into the record (block+9 [0..reclen)).
; A record that starts at or past EOF is `Input past end` (55); one that starts
; inside and ends past is accepted. The bound compares the whole 24-bit offset
; with the 32-bit size. Two passes, as fat_rand_put.
;   in:  GP_RECNO, GP_FLAGS = 0 (ms_dget), IX = the row
;   out: CF = 0 read (a second sector past the chain: the record is spaces);
;        CF = 1 a read failed (the code is pending, ms_dget raises it)
fat_rand_get:
                call    frnd_calc           ; A:HL = the offset; the pass cursor
                jr      c, frg_past         ; past any disk
                call    rnd_cmp
                jr      c, frg_pass         ; starts before EOF
frg_past:
                ld      a, 55
                jp      hdg_raise           ; starts at or past EOF
frg_pass:
                call    frnd_locate
                jp      c, frg_eofchk       ; past the chain -- or a FAILED READ
                call    rnd_rd
                ret     c
                call    frnd_pass_len       ; BC = this sector's share
                ld      de, (GP_SRC)        ; the record, advanced per pass
                ldir
                ld      (GP_SRC), de
                call    rnd_step
                jr      nz, frg_pass
                ret                         ; CF = 0

; INPUT channels: the same FCB row as OUTPUT / RANDOM, read here
; (disk/docs/overview/file-channels.md; the cell use is the CF-3300's)
; An INPUT channel's state lives in its FCB row, so the reader needs no main-ROM
; engine globals (cf. scratchpad/s10c_hook_run.out for the reference's cell use).
;   row: +1..11 the name (hkk_open_check), +14 RS = 1, +16..19 the size (LOF,
;        the end), +26 the first cluster, +28..31 RDBLK's running cluster and its
;        index, +33..35 the random record = the file offset just past the bytes
;        loaded into the record.
;   block+3 = the read-ahead byte ($00 none), block+6 = the index of the last byte
;        fetched from the record, +9.. the record.
; A refill uses RDBLK's own positioning and byte source (k47b2_seek /
; k47b2_nextbyte): no re-mount, no re-find, the chain walked from the FCB's
; running cluster, 256 B a refill.

; din_open -- the found file's INPUT state into the FCB at IX (OPEN FOR INPUT, and
; ASCII LOAD / MERGE on FCB #0): +26 the first cluster, +16..19 the size, the block's
; read-ahead cleared and +6 at the last index, then one byte read ahead. Clobbers A, BC, DE, HL.
din_open:
                call    set_first           ; +26 := the first cluster
                call    hfr_copy            ; the size into +16..19 (kernel.asm)
                call    din_take            ; nothing held (HL = its cell)
                inc     hl
                inc     hl
                inc     hl
                ld      (hl), 255           ; +6 at the last index: the first fetch fills
                                            ; (a failed read stays pending; a fetch at
                                            ; 255 retries the fill)
; din_peek -- A = the row's next byte, NOT consumed, CF clear; CF set when there
; is none (the end, a failed read) or it is a Ctrl-Z (which stays held, so a second
; read still meets it). IX = the row (kept). Clobbers BC, DE, HL.
din_peek:
                call    din_held            ; HL = &block+3
                ld      a, (hl)
                or      a
                jr      nz, dpk_have        ; a byte is held
                push    hl
                call    din_fetch           ; A = the next byte, CF = none
                pop     hl
                ret     c
                ld      (hl), a             ; held ($00 stays "none": a NUL read ahead is lost, as the CF-3300)
dpk_have:
                cp      $1A
                scf
                ret     z                   ; Ctrl-Z: the soft end
                or      a
                ret




; The CF-3300's one-byte read-ahead lives in the channel block's header: +3 = a
; byte fetched and not yet consumed ($00 = none, so a NUL read ahead is lost, as
; on the CF: "A" 00 "B" read with INPUT$(1) / EOF() / INPUT$(1) gives 65 0 66),
; +6 = the index of the last byte fetched from the record. OPEN fills and reads
; one ahead; a fetch at the record's last index loads the next one
; (scratchpad/AE_bfiles_in2.out, AE_bfiles_in7.out).

                ; (falls into din_take)
; din_take -- consume the byte din_peek saw: +3 := 0. A and the flags are kept;
; HL clobbered. IX = the row.
din_take:
                push    af
                call    din_held
                ld      (hl), 0
                pop     af
                ret

; din_held -- HL = &block+3, the read-ahead byte. Clobbers A.
din_held:
                call    dout_pos
                dec     hl
                dec     hl
                dec     hl
                ret

; (din_fetch: disk/pageenv.asm; rr_at_size: kernel-errtext.asm)

; din_fill -- the record := the file's next (up to) 256 bytes, read at the FCB's
; random record (RS = 1, so it is the byte offset) through k47b2_seek, which
; bounds it by the size and walks the chain from the FCB's running cluster
; (+28/+30), and k47b2_nextbyte. The random record moves past them, the position
; (+6) goes to 0. out: CF = nothing read -- the end, or a failed read with its code
; pending (DISKOP_ERR). IX = the row (kept: the FAT walk and the driver do not touch
; it, which k47b2_seek itself relies on).
din_fill:
                ; The end is answered without a seek: the random record never
                ; passes the size, so "equal" is the end, and k47b2_seek at an
                ; offset inside a sector reads that sector even when nothing is
                ; left to deliver (wrong error 70 in an ejected drive, a wasted
                ; sector read per EOF()). 24 bits: a floppy file's size never reaches +19.
                call    rr_at_size          ; (kernel-errtext.asm)
                scf
                ret     z                   ; RR = the size: the end
                ld      hl, 1
                ld      (RDBLK_RECSIZE), hl ; RS = 1
                call    k47b2_seek          ; Cy: unreadable, or past the size
                ld      hl, 0
                jr      c, dfl_set
                call    dout_pos
                ld      (hl), 0             ; the position
                inc     hl
                inc     hl
                inc     hl                  ; HL = the record
                ld      de, 0               ; DE = the count
dfl_lp:
                push    hl
                push    de
                call    k47b2_nextbyte      ; A = the byte; Cy = no more (or a fault)
                pop     de
                pop     hl
                jr      c, dfl_done
                ld      (hl), a
                inc     hl
                inc     de
                bit     0, d                ; 256 read: the record is full
                jr      z, dfl_lp
dfl_done:
                call    get_rr
                add     hl, de              ; the random record += the count (DE)
                call    set_rr              ; (keeps F)
                ex      de, hl              ; HL = the count
                jr      nc, dfl_set
                inc     (ix+35)             ; the random record (24 bits)
dfl_set:
                ld      a, h
                or      l
                ret     nz                  ; CF clear: bytes to read
                scf
                ret

; --- the boot-time date question ---
; Measured black box on both disk references (scratchpad/bootdate_probe.py,
; bootdate_run.out): booting a disk whose boot code cannot open MSXDOS.SYS (it
; then jumps to $4022) asks the date before BASIC starts; MSX-DOS's own `BASIC`
; (also $4022) does not. The VG-8020 + NMS 1200's form is followed: a cleared
; SCREEN 0, `Enter date (M-D-Y):`, the typed text right after the colon; RETURN
; alone keeps the date; a date is set and BASIC starts; anything else prints
; `Invalid date` on its own line and asks again. MONTH-DAY[-YEAR], separated by
; `-`, `/` or `.`; a two-digit year is 1980..2099 (80-99 = 19xx, 00-79 = 20xx); no
; year is this year; validity (month lengths, leap years) is sdate_body's.
; Rejected as measured: a field 0 or past its range, an empty field (`1--90`),
; junk (`XYZ`), a leading blank. Trailing junk after the year is rejected (own choice).
; Own code over the published BIOS calls (MSX2 TH: CHGET, CHPUT, INITXT): it runs
; in disk INIT, inside main's slot scan, before the sub ROM is found, so the
; zerobas line editor is not available.
BIOS_INITXT     equ     $006C   ; MSX2 TH BIOS: SCREEN 0 (TEXT1), cleared, cursor home
BD_LINL40       equ     $F3AE   ; MSX2 TH work area: LINL40, SCREEN 0's width (1 B)
BD_SCNCNT       equ     $F3F6   ; MSX work area: SCNCNT, the key-scan countdown (1 B)
BD_INLIN        equ     $00B1   ; MSX2 TH BIOS: INLIN, a line from the screen editor into BUF
BD_LINE         equ     $F55E   ; MSX2 TH work area: BUF, INLIN's line, 0-terminated
BD_DAY          equ     SECTOR_BUF          ; the day, while the rest is parsed (1 B; own choice: scratch --
                                            ; the BASENT path skips the boot read)
BD_MON          equ     BD_DAY + 1          ; the month (1 B) -- MUST follow BD_DAY:
                                            ; bp_set loads both as one word (E, D)

; basent_resume -- init's BASENT branch (init.asm, just before boot_disk). In: HL = the mark (basent_pending).
; 'B','A' (from MSX-DOS): the mark becomes DOS_SIG.
; 'B','D' (a boot loader's fallback): MSX-DOS never ran, so the mark is cleared --
; first, so a reset during the question boots normally -- and the date is asked,
; unless the disk has an AUTOEXEC.BAS.
; 'B','B' (a running program): no date; the mark stays until hk_auto
; skips AUTOEXEC.BAS and clears it.
basent_resume:
                ld      a, h
                ld      hl, DOS_SIG
                cp      'A'
                jr      z, brs_mark
                cp      'B'                 ; from a running program --
                ret     z                   ; the mark stays for hk_auto; no date
                ld      hl, 0
brs_mark:
                ld      (BASENT_REQ), hl
                ret     z                   ; from MSX-DOS: on to BASIC
                ; --- intentional fall-through to boot_date ---
boot_date:
                ; Not when the disk has an AUTOEXEC.BAS, of any size (a 0-byte one too):
                ; both references then start BASIC without asking (and run it).
                ; Evidence: scratchpad/disklook.py.
                call    auto_find           ; CF = 0: found
                ret     nc
bd_ask_date:                                ; an empty drive enters here (no AUTOEXEC.BAS to look for)
                ; Asked in the host's start-up screen (the one main ROM $7D2F's routine
                ; left, cleared), with no mode or width of our own. The VG-8020 + NMS 1200
                ; asks at WIDTH 37; the National CF-2000 + NMS 1200 asks in SCREEN 1 and never
                ; writes SCRMOD, so switching to SCREEN 0 here would change what Disk BASIC
                ; comes up in (scratchpad/AE_1b_cf2000_cellw_*.out).
                ; The keyboard must answer the prompt at once: C-BIOS leaves the key-scan
                ; countdown SCNCNT at its power-on $FF, so the interrupt would take no key for
                ; ~5 s after power-on; main INIT's store of it comes after this
                ; question. The VG-8020's start-up clears the cell within 1 s
                ; (scratchpad/keycells_vg.out, step7b_scncnt.out).
                ld      a, 1                ; 1 = scan at the next interrupt
                ld      (BD_SCNCNT), a
                ld      a, 12
                call    CHPUT               ; CHR$(12): cleared, the cursor home, the mode kept
                ld      hl, bd_prompt
bd_ask:
                call    hke_pr
                ei                          ; the keyboard interrupt feeds INLIN
                ; The line is read with the BIOS's screen editor, from the cursor on: on the VG-8020 cursor-left
                ; then a key overwrites, CTRL-U erases the line and CTRL-E its end, as INLIN does.
                ; Evidence: scratchpad/AE_bootdate_edit.out.
                call    BD_INLIN            ; CTRL-STOP: an empty line
                ld      a, (BD_LINE)
                or      a
                jr      z, bd_done          ; RETURN alone: the date stays
                call    bd_parse
                or      a
                jr      z, bd_done          ; a date: stored
                ld      hl, bd_invalid      ; runs on into the prompt
                jr      bd_ask
bd_done:
                di                          ; INIT runs masked (the slot scan's DI)
                ret

; bd_parse -- BD_LINE (0-terminated) as MONTH-DAY[-YEAR]; a date is stored by
; sdate_body. Out: A = 0 stored, else not a date (DATE_DAYS untouched).
bd_parse:
                ld      de, BD_LINE
                call    bd_small            ; the month
                jr      c, bp_bad
                ld      (BD_MON), a
                call    bd_sep
                jr      c, bp_bad
                call    bd_small            ; the day
                jr      c, bp_bad
                ld      (BD_DAY), a
                ld      a, (de)
                or      a
                jr      z, bp_noyear        ; M-D: this year
                call    bd_sep
                jr      c, bp_bad
                call    bd_field            ; the year
                jr      c, bp_bad
                ld      a, (de)
                or      a
                jr      nz, bp_bad          ; anything after the year
                ld      a, h
                or      a
                jr      nz, bp_set          ; 256 and up: as typed (sdate_body judges)
                ld      a, l
                cp      100
                jr      nc, bp_set          ; 100..255: as typed (refused)
                ld      bc, 1900
                cp      80
                jr      nc, bp_add          ; 80..99: 19xx
                ld      c, low 2000         ; 00..79: 20xx (B = 7 for 1900 and 2000 both)
bp_add:
                add     hl, bc
                jr      bp_set
bp_noyear:
                call    gdate_core          ; HL = the year of the date kept so far
bp_set:
                ld      de, (BD_DAY)        ; E = day, D = month: one word load,
                                            ; hence the cell order
                jp      sdate_body          ; A = 0 stored / $FF not a date
bp_bad:
                ld      a, $FF
                ret

; bd_sep -- step past a `-`, `/` or `.` at DE (CF clear); anything else: CF.
bd_sep:
                ld      a, (de)
                inc     de
                cp      '-'
                ret     z
                cp      '/'
                ret     z
                cp      '.'
                ret     z
                scf
                ret

; bd_small -- bd_field, and the value must fit a byte. Out: CF = no; else A = it.
bd_small:
                call    bd_field
                ret     c
                ld      a, h
                or      a                   ; CF clear
                ld      a, l
                ret     z
                scf
                ret

; bd_field -- a decimal field at DE. Out: CF = no digit there; else HL = its value
; (held once it reaches 2560 -- past every range), DE past the digits. Trashes A, BC.
bd_field:
                ld      hl, 0
                ld      b, h                ; B = digits seen
bf_lp:
                ld      a, (de)
                sub     '0'
                cp      10
                jr      nc, bf_end          ; not a digit
                inc     de
                inc     b
                ld      c, a
                ld      a, h
                cp      10
                jr      nc, bf_lp           ; 2560 or more: held
                push    de
                ld      d, h
                ld      e, l
                add     hl, hl
                add     hl, hl
                add     hl, de
                add     hl, hl              ; x 10
                ld      e, c
                ld      d, 0
                add     hl, de              ; + the digit
                pop     de
                jr      bf_lp
bf_end:
                ld      a, b
                cp      1                   ; CF: no digit
                ret

; INLIN leaves the cursor on the row after the line, so "Invalid date" stands right under it; the prompt opens
; with CR LF, below the cleared screen's top row as below "Invalid date" (the VG-8020's rows).
; Evidence: scratchpad/AE_bootdate_edit.out.
bd_invalid:     db      "Invalid date"          ; runs on into bd_prompt
bd_prompt:      db      13, 10, "Enter date (M-D-Y):", 0

; page-3 slot bridge: br_callf
; Third piece of the page-3 slot bridges (see br1_tmpl, pageenv.asm). br_callf: RST 30h's
; inline operand is copied to BR_CFOP and the BIOS's own CALLF reads it there; it
; returns to BR_CFOP + 3, a `jp BR_BACK`, with the caller's return (past the operand)
; underneath. br_go / br_frame: br5 (kernel.asm).
br2_tmpl:
br_callf_tmpl:
                ex      (sp), hl            ; HL -> slot, lo, hi
                push    af
                ld      a, (hl)
                ld      (BR_CFOP), a
                inc     hl
                ld      a, (hl)
                ld      (BR_CFOP + 1), a
                inc     hl
                ld      a, (hl)
                ld      (BR_CFOP + 2), a
                inc     hl                  ; the caller's return: past the operand
                ; An "expanded" slot id whose primary is NOT expanded ($80 for slot 0
                ; here) is called where it is, no slot switch, as the CF-3300 does
                ; before MSXDOS.SYS (scratchpad/bootcallf_run.out); a boot code
                ; may ask for $80:$0141 and expect its own program's RAM there.
                push    hl
                ld      hl, (BR_CFOP)       ; L = the slot id
                bit     7, l
                jr      z, br_cf_bios_tmpl
                ld      a, l
                and     $03
                ld      hl, EXPTBL
                add     a, l                ; EXPTBL aligned: no page crossing
                ld      l, a
                bit     7, (hl)
                jr      nz, br_cf_bios_tmpl ; really expanded: the BIOS's CALLF
                pop     hl                  ; HL = past the operand
                pop     af
                ex      (sp), hl            ; [past the operand], HL = the caller's
                push    hl
                ld      hl, (BR_CFOP + 1)
                ex      (sp), hl            ; [target][past the operand]
                ret                         ; called where it is
br_cf_bios_tmpl:
                ; An expanded slot goes to BR_CALS, the page-0-RAM CALSLT, not the
                ; BIOS's CALLF: that one maps the BIOS into page 0 for the call, and a
                ; boot code reading MSXDOS.SYS into its DTA at $0100 through the $F37D
                ; door (RST 30h, the CF-3300's) would then write it into the BIOS.
                ; A page-0 / page-3 target still takes the BIOS's CALSLT (BR_CALS's bcs_old).
                pop     hl
                pop     af
                ex      (sp), hl            ; [past the operand], HL = the caller's
                ld      ix, (BR_CFOP + 1)   ; IX = the address
                ld      iy, (BR_CFOP - 1)   ; IYH = the slot id (IYL: don't care)
                jp      BR_CALS
                ds      2, 0                ; (the template keeps its length: WA_SEG.. stay put)
br2_end:

                ; Evidence: tools/check_disk_walls.py.
dir_nextsec:
                ld      hl, (FAT_DIRSEC)
                inc     hl
                ld      (FAT_DIRSEC), hl
                ld      hl, (FAT_DIRREM)
                dec     hl
                ld      (FAT_DIRREM), hl
                ret
; wzp_grow -- WRBLK with HL = 0 to a size past the old one (wrblk_zero_path,
; disk/kernel.asm) grows the chain to ceil(size / cluster bytes) clusters, as
; the VG-8020 + NMS 1200 and the CF-3300 do: BC := (size - 1) >> 9, the sector holding the last
; byte, and wzg_pos (disk/pageenv.asm) walks there, extending. Size > the old one >= 0, so
; size - 1 does not wrap. A size of 16 MB or more is disk full (wh_full drops this call's return
; and answers A = 1, wrblk_huge's exit) -- no floppy holds it, and the sector would not fit in BC.
;   in: WRBLK_MULACC = the new size; IX = the FCB; the file's state from wrblk_fcbstate
;   out: Cy = 1 disk full / I/O (the caller's `jp c, wrblk_full`)
wzp_grow:
                ld      a, (WRBLK_MULACC + 3)
                or      a
                jp      nz, wh_full         ; >= 16 MB
                ld      hl, (WRBLK_MULACC + 1)
                ld      a, (WRBLK_MULACC)
                or      a                   ; the low byte 0: size - 1 borrows
                jr      nz, wzg_nb
                dec     hl                  ; HL = (size - 1) >> 8
wzg_nb:
                call    hl_shr1             ; HL = (size - 1) >> 9
                push    hl                  ; every cluster the new size needs is
                call    wf_sec              ; checked BEFORE the walk extends -- the CF-3300 claims none when they
                pop     bc                  ; do not all fit (scratchpad/AE_fw_grow_img.out); Cy -> wrblk_full
                ret     c
; wzg_pos -- wzp_grow's tail. In BC = the sector-in-file of the new
; size's last byte. The walk to it is the record path's own (wrblk_position_sec -> wrblk_seek /
; the empty file's head walk -> wrblk_read_or_extend_sector -> wroe_ext): it allocates the
; clusters the chain lacks, the first one into FAT_FIRSTCLUS, in the FAT image (img_flush writes
; it at the call's end, rrnd_finish). WRBLK_REC := 0 and WRBLK_CNT := $FFFF are wroe_read's
; "this pass writes whole sectors" -- so no data sector is READ on the way, and none is written
; (the new clusters keep whatever the disk held, as the references' do). Out Cy = 1 disk full / I/O.
wzg_pos:
                ld      hl, 0
                ld      (WRBLK_REC), hl     ; on a sector boundary
                dec     hl
                ld      (WRBLK_CNT), hl     ; >= 512 bytes "to write"
                jp      wrblk_position_sec
; --- fb_fname: a statement's file-name argument, MS-BASIC style ---------------------------------------------------
; in   HL = the text at the expression (a statement hook's entry). FRMEVL ($4C64) evaluates it, FRESTR ($67D0)
;      frees the temporary and gives its descriptor [len][addr] (MSX2 TH); FRESTR raises 13 for a number.
; out  DISK_FCB_DRV / DISK_FCB_NAME as parse_disk_fcb leaves them; HL = the text past the expression.
;      56 / 62 raised. The string is copied to SECTOR_BUF and closed with a `"`, so the parser below follows
;      basic/pdfcb-body.inc + fcbname-body.inc (a `"` inside the string ends the name there).
; Evidence: disk/docs/overview/basic-hooks.md.
fb_fname:
                call    fb_fstr             ; HL = the name, DE = the text past the expression
                push    de
                call    fb_parse
                pop     hl
                ret     nc
fbf_bad:
                ld      a, 56               ; Bad file name
                jp      hk_err_exit
; fb_fstr -- fb_fname's first half (FILES parses the name its own way): FRMEVL / FRESTR at HL, the string
; copied to SECTOR_BUF and closed with a `"`. out HL = SECTOR_BUF, DE = the text past the expression.
fb_fstr:
                call    hkd_frm             ; FRMEVL (disk/kernel.asm)
                push    hl
                call    hkd_frestr          ; HL = the descriptor; the clock runs during KILL / NAME / COPY /
                                            ; FILES, as on the CF-3300
                ld      c, (hl)
                ld      b, 0
                inc     hl
                ld      a, (hl)
                inc     hl
                ld      h, (hl)
                ld      l, a                ; HL = the bytes, BC = the length
                ld      de, SECTOR_BUF
                push    de
                ld      a, c
                or      a
                jr      z, fbf_empty        ; (ldir with BC = 0 would copy 64 KB)
                ldir
fbf_empty:
                ld      a, '"'
                ld      (de), a
                pop     hl                  ; HL = the name, `"`-closed
                pop     de                  ; DE = the text past the expression
                ret
fbp_baddrv:
                ld      a, 62               ; Bad drive name
                jp      hk_err_exit
; fb_parse -- parse_disk_fcb: an optional "X:" (A / B, case-insensitive; else 62), then fb_83 (falls into it).
; out CF = a malformed name (fb_fname raises 56).
fb_parse:
                xor     a
                ld      (DISK_FCB_NAME - 1), a   ; 0 = no drive typed
                ld      a, (hl)
                cp      '"'
                jr      z, fb_83            ; an empty name: fb_83's CF (Bad file name); the byte past it is stale
                inc     hl
                ld      a, (hl)
                dec     hl
                cp      ':'
                jr      nz, fb_83           ; not "X:": a bare name
                ld      a, (hl)
                call    hkn_up
                sub     'A'
                cp      2
                jr      nc, fbp_baddrv      ; not A / B (a '@' wraps to $FF)
                inc     a                   ; A: 1, B: 2
                ld      (DISK_FCB_NAME - 1), a
                inc     hl
                inc     hl                  ; past "X:" -- into fb_83
; fb_83 -- build_83_name (basic/fcbname-body.inc): HL = the name, `"`- or NUL-ended -> DISK_FCB_NAME,
; 11 bytes, blank-padded, the typed case kept; `*` fills its field with `?`; an illegal character (bn_badchars in
; fcbname-body.inc) or a second `.` is CF; a name full at 8 goes on into the extension; an extension full at 3
; swallows the rest; an empty name is CF.
fb_83:
                ld      de, DISK_FCB_NAME
                push    de                  ; (saves reloading DE after the fill)
                ld      b, 11
                ld      a, ' '
f83_fill:
                ld      (de), a
                inc     de
                djnz    f83_fill
                pop     de
                ld      b, 8
f83_name:
                call    f83_end
                jr      z, f83_done
                cp      '.'
                jr      z, f83_ext
                cp      '*'
                jr      z, f83_nstar
                call    f83_chk
                ret     c
                inc     b
                dec     b
                jr      z, f83_extpos       ; the name is full: the extension, positionally
                ld      (de), a
                inc     de
                inc     hl
                dec     b
                jr      f83_name
f83_nstar:
                call    f83_star
f83_nskip:
                inc     hl
                call    f83_end
                jr      z, f83_done
                cp      '.'
                jr      nz, f83_nskip
f83_ext:
                inc     hl
f83_extpos:
                ld      de, DISK_FCB_NAME + 8
                ld      b, 3
f83_eloop:
                inc     b
                dec     b
                jr      z, f83_skip         ; full: swallow the rest
                call    f83_end
                jr      z, f83_done
                cp      '.'
                scf
                ret     z                   ; a second `.` while filling
                cp      '*'
                jr      z, f83_estar
                call    f83_chk
                ret     c
                ld      (de), a
                inc     de
                inc     hl
                dec     b
                jr      f83_eloop
f83_estar:
                call    f83_star
f83_skip:
                call    f83_end
                jr      z, f83_done
                inc     hl
                jr      f83_skip
f83_done:
                ld      a, (DISK_FCB_NAME)
                cp      ' '
                ret     nz                  ; a name: CF clear
                scf                         ; empty
                ret
; f83_star -- DE[0..B) := '?'.
f83_star:
                inc     b
                dec     b
                ret     z
                ld      a, '?'
f83_sfill:
                ld      (de), a
                inc     de
                djnz    f83_sfill
                ret
; ms_dget -- H.DGET, GET / PUT. Contract: disk/docs/hooks/H.DGET.md. The verb in C is kept in GP_FLAGS until
; the transfer. `,n` is read with FRMEVL, then rnd_parse's domain; none is the next record, LOC + 1; record 0
; is Illegal function call. DE = slot 4 on the way out.
ms_dget:
                ei
                ld      a,c
                ld      (GP_FLAGS),a        ; the verb, for mdg_xfer
                ld      iy,6
                call    chd_top             ; IX = past slot 2
                ld      e,(ix+2)
                ld      d,(ix+3)
                push    de                  ; [slot 4]
                push    hl                  ; [the block]
                ld      l,(ix-4)
                ld      h,(ix-3)            ; slot 1: the text
                call    skip_sp
                cp      ','
                ld      a,0
                jr      nz,mdg_nonum        ; A = 0: no record number
                inc     hl
                call    hkd_frm             ; FRMEVL
                push    hl
                call    rnd_parse           ; GP_RECNO
                pop     hl
                ld      a,1
mdg_nonum:
                ex      (sp),hl             ; [the text]; HL = the block
                push    af                  ; [A = a record number given]
                call    ms_rlen             ; GP_RECLEN := the file's LEN
                call    ms_row              ; IX = the row
                pop     af
                or      a
                jr      nz,mdg_have
                push    ix                  ; the next record: LOC + 1, the row's +33..36
                pop     hl
                ld      de,33
                add     hl,de
                ld      de,GP_RECNO
                call    copy4
                ld      hl,GP_RECNO
                ld      b,4
mdg_inc:
                inc     (hl)
                jr      nz,mdg_have
                inc     hl
                djnz    mdg_inc
mdg_have:
                ld      hl,GP_RECNO
                ld      a,(hl)
                inc     hl
                or      (hl)
                inc     hl
                or      (hl)
                inc     hl
                or      (hl)
                ld      a,5
                jp      z,hdg_raise         ; record 0: Illegal function call
                call    rnd_loc             ; LOC := n - 1 now: a GET / PUT that fails leaves it there
                scf
                ld      b,4
mdg_dec:
                ld      a,(de)
                sbc     a,0
                ld      (de),a
                inc     de
                djnz    mdg_dec
                jp      mdg_xfer            ; (disk/kernel-chanrand.asm)
; dta_from_dos -- BDOS_DTA := DOS_DTAPTR.
dta_from_dos:
                ld      hl, (DOS_DTAPTR)
                ld      (BDOS_DTA), hl
                ret
; filo_mode -- ms_filo's refusal (disk/kernel-chanout.asm): PRINT # to a file that is not open for output.
filo_mode:
                ld      a,61                ; Bad file mode
                jp      hk_err_exit
; --- fdc_di_save / fdc_io_done: bracket a sector op with a DI..(EI) guard ---
; The WD2793 data transfer is a tight DRQ poll: a foreign interrupt (the 50 Hz
; VDP IRQ, live once MSX-DOS / COMMAND.COM run with EI) preempting the loop drops
; an FDC byte -> LOST DATA, an endless restore-retry livelock. fdc_di_save
; records the caller's IFF2 then masks; fdc_io_done restores it on every exit,
; leaving the result (A = error code, Cy, HL) untouched. (`ld a,i` puts IFF2 in
; P/V; the entry clobbers A, but fdc_read_phys/fdc_write_phys take no A input.)
; On an NMOS Z80 (and openMSX) an interrupt accepted during `ld a,i` makes P/V
; read 0 although interrupts were on; recording that would leave the CPU masked
; for every later sector. A wrong read is only ever a false 0, and by the second
; read the handler has returned with EI, so a 1 from either is the truth. The
; last read's flags survive the `di` and the `ld a,0`.
; Evidence: disk/docs/overview/hardware-and-driver.md.
fdc_di_save:
                ld      a, i            ; P/V = IFF2 (interrupts enabled?)
                jp      pe, fdc_dis_x   ; PE -> IFF2 was set
                ld      a, i            ; a false 0 is possible: ask again
fdc_dis_x:
                di
                ld      a, 0            ; (no flags touched)
                jp      po, fdc_dis_st  ; PO -> masked: remember 0
                inc     a               ; enabled: remember 1
fdc_dis_st:
                ld      (FDC_IFF), a
                ret


; lsec_chs: logical sector HL -> CHS
;   in:  HL = logical sector
;   out: C = sector (1..), D = track, E = side
lsec_chs:
                ; Geometry from DSK_MEDIA: bit 1 set = 8 sectors a track (else 9), bit 0 set =
                ; two sides (track = q / 2, side = q & 1), clear = one side (track = q, side 0).
                ; A 16-bit `sbc hl,de` loop with the divisor in DE (free on entry: the tail
                ; below rewrites D and E). `inc b` keeps the carry, and after a looping `sbc`
                ; it is 0, so the one `or a` serves every pass; the overshoot is added back.
                ld      a, (DSK_MEDIA)
                ld      de, 9
                bit     1, a
                jr      z, lc_div
                dec     e                   ; 8 sectors a track
lc_div:
                ld      b, $FF
                or      a
fdc_div_loop:
                inc     b
                sbc     hl, de
                jr      nc, fdc_div_loop
                add     hl, de              ; L = remainder, H = 0
fdc_div_done:                               ; B = q, L = sector - 1
                inc     l
                ld      c, l                ; C = sector
                ld      e, 0
                rra                         ; bit 0: two sides? (A = DSK_MEDIA still: nothing above writes A)
                jr      nc, lc_one
                srl     b                   ; track = q / 2 ...
                rl      e                   ; ... side = q & 1
lc_one:
                ld      d, b                ; D = track
                ret

; dskchg: disk-change status inquiry ($4013)
; dskchg_body (disk/kernel.asm) answers it: on the CF-3300, B = 1 "unchanged" right after an
; access, B = 0 "unknown" after a few seconds with the DPB at HL refreshed; Cy = 0.
; (dskchg itself was a `jp dskchg_body` veneer; its callers jump there.)

; --- getdpb: build the Drive Parameter Block from the BPB ($4016 disk-ROM entry) ---
;
; This is the provider-direction surface (docs/archive/disk/expansion-protocol.md §4a): a real
; MSX-BASIC / MSX-DOS host calls $4016 to obtain the mounted volume's geometry as a DPB
; (a black-box trace of BLOAD/SAVE on the CF-3300 showed Disk BASIC does call GETDPB).
; zerobas's own loader path never calls
; $4016 -- it derives geometry straight from the BPB (fat_mount) -- but a foreign host does.
;
; Contract: disk/docs/bios/GETDPB.md (the MSX disk-ROM interface; Nextor 2.1 Driver Development
; Guide §4.5.3). Where ours differs (it reads the disk): that page's Differences.
;
; DPB field layout and encodings: MSX2 Technical Handbook §3, Figure 3.11 (DPB
; structure), and the Nextor 2.1 Driver Development Guide §4.5.3 field formulas.
; The layout was checked field for field against a black-box GETDPB trace of the
; National CF-3300 on a 720 KB image (carry=0, DPB bytes read out of RAM; the
; reference ROM's code was never read). See disk/PROVENANCE.md §DPB.
;
; fat_mount already parses the BPB into scratch (FAT_FATSTART / FAT_FIRSTROOT /
; FAT_FIRSTDATA / FAT_SECPERCLUS / FAT_NUMFATS / FAT_SECPERFAT) and leaves the
; boot sector in FAT_MBUF, so dpb_fill reuses those and reads the remaining raw BPB
; fields (media, sector size, root-entry count) from FAT_MBUF.
; GETDPB is the disk driver's $4016 entry (disk/init.asm), reached by MSX-DOS and by
; our own init, never by BASIC (whose loader drives DSKIO $4010).
; Evidence: probes/disk/dskchg.asm, scratchpad/dskchg_stock.out.
getdpb:
                ; HL = DPB base - 1 (Nextor §4.5.3). GETDPB fills from base+1 (media)
                ; onward; base+0 (drive number) is the caller's, not ours. So the
                ; first byte we write (media) lands at HL+1 (the CF-3300 trace: with
                ; HL = $C0FF the reference wrote the media byte at $C100).
                inc     hl                  ; HL -> DPB +1 (media ID), = caller HL + 1
                push    hl                  ; keep DPB+1 pointer across fat_mount
                call    fat_mount           ; parse BPB; fills the mounted drive's DPB (dpb_mnt)
                pop     de                  ; DE = the caller's DPB +1
                ret     c                   ; boot-sector read failed -> Cy = 1
                ; The drive's own DPB ($F195 A / $F1AA B, the CF-3300's places) is the one
                ; the encoder below filled; the caller gets a copy.
; dpb_copy -- getdpb's tail: the mounted drive's DPB +1 .. +18 into the caller's DE = its DPB +1;
; Cy = 0.
dpb_copy:
                push    de                  ; dpb_ptr trashes DE on drive B
                call    dpb_ptr             ; HL = the mounted drive's DPB
                pop     de
                inc     hl                  ; +1 .. +18: media through the first root sector
                ld      bc, 18
                ldir
                or      a                   ; Cy = 0 success
                ret
; dpb_fill -- the CF-3300's DPB encoding from fat_mount's cells and the boot sector in FAT_MBUF,
; into HL = DPB +1 .. +18. Out: Cy = 0. Trashes AF, BC, DE, HL.
dpb_fill:
                ; +1 media ID = BPB media descriptor (boot sector +21). TH Fig 3.11
                ; "media ID"; ECMA-107 / MS FAT spec media byte. (= $F9 on 720 KB.)
                ld      a, (FAT_MBUF + 21)
                ld      (hl), a
                inc     hl                  ; HL -> DPB +2

                ; +2..3 sector size (LE) = BPB bytes-per-sector. TH Fig 3.11; $0200 (512) was
                ; validated at mount, so copy the BPB word verbatim.
                ld      de, (FAT_MBUF + BPB_BYTSPERSEC)
                call    st_de_inc           ; HL -> DPB +4 (st_de_inc: basic/fat-prim-body.inc)

                ; +4 directory mask = (sector size / 32) - 1  (Nextor §4.5.3).
                ; +5 directory shift = number of one-bits in the directory mask
                ;    (Nextor §4.5.3) = log2(entries per sector). The sector size is
                ;    512, so these are the fixed values $0F / $04 (CF-3300: 0f 04).
                ld      (hl), $0F           ; +4 directory mask
                inc     hl
                ld      (hl), 4             ; +5 directory shift
                inc     hl                  ; HL -> DPB +6

                ; +6 cluster mask = (sectors per cluster) - 1   (Nextor §4.5.3).
                ; +7 cluster shift = (one-bits in cluster mask) + 1 (Nextor §4.5.3);
                ;    for a power-of-two secPerClus this equals log2(secPerClus)+1.
                ;    720 KB: secPerClus = 2 -> mask = 1, shift = 2 (CF-3300: 01 02).
                ld      a, (FAT_SECPERCLUS) ; our own BPB-derived value (fat_mount)
                dec     a
                ld      (hl), a             ; +6 cluster mask = secPerClus - 1
                ld      c, a                ; C = cluster mask (count its one-bits)
                inc     hl                  ; HL -> DPB +7
                ld      b, 1                ; shift starts at 1 (Nextor: +1)
gdpb_pc_loop:                               ; the mask is spc - 1 = 2^k - 1 (spc a power of two), so its
                srl     c                   ; one-bits are the low ones: count them until the first 0.
                jr      nc, gdpb_popdone    ; (A is reloaded before its next use.)
                inc     b
                jr      gdpb_pc_loop
gdpb_popdone:
                ld      (hl), b             ; +7 cluster shift
                inc     hl                  ; HL -> DPB +8

                ; +8..9 top sector of FAT (LE) = first FAT sector = reserved sectors.
                ; TH Fig 3.11 "top sector of FAT"; our FAT_FATSTART (fat_mount).
                ld      de, (FAT_FATSTART)
                call    st_de_inc           ; HL -> DPB +10

                ; +10 number of FATs. TH Fig 3.11; our FAT_NUMFATS (BPB +16).
                ld      a, (FAT_NUMFATS)
                ld      (hl), a
                inc     hl                  ; HL -> DPB +11

                ; +11 number of directory entries (max 254). TH Fig 3.11; BPB +17
                ; root-entry count low byte (112 on 720 KB -> $70; high byte is 0).
                ld      a, (FAT_MBUF + BPB_ROOTENTCNT)
                ld      (hl), a
                inc     hl                  ; HL -> DPB +12

                ; +12..13 top sector of data area (LE) = first data sector.
                ; TH Fig 3.11 "top sector of data area"; our FAT_FIRSTDATA.
                ld      de, (FAT_FIRSTDATA)
                call    st_de_inc           ; HL -> DPB +14

                ; +14..15 amount of cluster + 1 (LE). TH Fig 3.11 "amount of cluster
                ; + 1" = data-cluster count + 1. fat_total_clusters returns
                ; dataClusters + 2 (its highest-cluster-plus-one chain bound), so
                ; the DPB field is that value - 1. (CF-3300: $02CA = 714 =
                ; dataClusters(713) + 1 on a 720 KB image; fat_total_clusters
                ; returns 715, minus 1 = 714.) Microsoft FAT spec §3.3 cluster count.
                push    hl
                call    fat_total_clusters  ; DE = dataClusters + 2
                dec     de                  ; DE = dataClusters + 1 (the DPB encoding)
                pop     hl
                call    st_de_inc           ; HL -> DPB +16

                ; +16 number of sectors per FAT. TH Fig 3.11; our FAT_SECPERFAT
                ; (BPB +22). 720 KB = 3. Single byte (FAT fits < 256 sectors).
                ld      a, (FAT_SECPERFAT)
                ld      (hl), a
                inc     hl                  ; HL -> DPB +17

                ; +17..18 top sector of directory area (LE) = first root-dir sector.
                ; TH Fig 3.11 "top sector of directory area"; our FAT_FIRSTROOT.
                ld      de, (FAT_FIRSTROOT)
                call    st_de               ; (disk/kernel.asm)
                ; +19..20 (FAT address in memory) is filled by the OS, not GETDPB
                ; (TH Fig 3.11) -- left untouched, as the CF-3300 leaves them.
                or      a                   ; Cy = 0 success
                ret

; --- fopen_fill_body: the page-1 FOPEN directory fill (disk/docs/bdos/FOPEN.md, Kernel entry) ---
; Reached as a page-1 tail-call from the kernel's FOPEN handler via the $4462 veneer
; (disk/driver.asm): the return address already on the stack is the kernel's own
; BDOS-exit trampoline (§0.1 Fact 4), so this body's exit A/F are the BDOS FOPEN
; result. The kernel has already filled FCB +0..+13 (search name/ext/extent/S1)
; before calling here; this body owns only +14(high)..+31.
;   in:  DE = FCB pointer (kernel work buffer, e.g. $DA40 runtime / $DC5B boot)
;   out: found:     A = $00, HL = $0000 (§6/§0.1 pinned contract at $C4A1)
;        not found: A = $FF                (§0.1 Fact 5)
;        $F306 cleared either way (Tier-2 dispatcher-flag rule)
bdos_open:                                  ; BDOS $0F, bdos_tab's row (disk/driver.asm)
fopen_fill_body:
                call    fcb_ix              ; IX = FCB pointer throughout; its drive
                                            ; (disk/kernel-chanrand.asm fcb_drv)
                xor     a
                ld      (ix+14), a          ; +14 unconditional pre-search clear (§0.1 facts 2/3)
                call    mnt_find            ; HL = &matched dirent (a miss -> fren_miss)
                call    fx_chk              ; an extent the file lacks -> ds_none (HL kept)
                call    fcb_dirloc          ; +25 := the entry's index
                ; date/time (§0.1 addendum, FAT12 dir-entry layout):
                ; FCB+20/21 := dirent+24/25 (date), FCB+22/23 := dirent+22/23 (time)
                ; -- a word swap vs. the dirent's time-then-date order, not a 4-byte copy.
                ld      de, 22
                add     hl, de              ; HL -> dirent+22 (time word)
                ld      a, (hl)
                ld      (ix+22), a
                inc     hl
                ld      a, (hl)
                ld      (ix+23), a
                inc     hl                  ; HL -> dirent+24 (date word)
                ld      a, (hl)
                ld      (ix+20), a
                inc     hl
                ld      a, (hl)
                ld      (ix+21), a
                ; +15 record count = ceil(size/128), capped at 128 ($80). Computed as
                ; (size + 127) >> 7 with every carry (any high bit) capping: 0 -> 0, $4000 -> $80,
                ; $4001 / $7F81 / $FF81 / >= 64 KB -> $80, as the CF-3300 does. B / DE are
                ; reloaded below (`ld bc,16`, `ex de,hl`).
                ld      hl, (FAT_FILESIZE + 2)
                ld      a, h
                or      l
                jr      nz, ffb_cap         ; >= 64 KB
                ld      hl, (FAT_FILESIZE)
                ld      de, 127
                add     hl, de
                jr      c, ffb_cap          ; size >= $FF81
                add     hl, hl              ; H = (size + 127) >> 7
                jr      c, ffb_cap          ; size + 127 >= $8000
                ld      a, h
                cp      $81
                jr      c, ffb_rcok
ffb_cap:
                ld      a, $80
ffb_rcok:
                ld      (ix+15), a
                ; +16..19 size mirror (4-byte LE)
                call    hfr_copy
                ; +24 devid: constant observed on the CF-3300 (§3 RC-1); +25 dirloc was
                ; filled by fcb_dirloc above, as the CF-3300 does.
                ld      (ix+24), $40
                ; +26/27 top cluster, +28/29 last cluster (fresh open: both = first)
                call    set_first           ; +26 / +27, HL = it
                call    wzp_c28             ; +28/29 := it, +30/31 := 0, A = 0 (disk/pageenv.asm;
                                            ; WRBLK_CURVALID := 0 too, read only inside WRBLK, which clears it)
                ; No read-iterator state is seeded here: SEQREAD positions itself from the FCB
                ; on every call (srd_pos, kernel.asm), so an OPEN has no global state to prime.
                ; SEQWRITE's count is seeded by FMAKE (bdos_create_body).
                ld      h, a
                ld      l, a                ; HL = 0 (A = 0 from the +30 / +31 stores)
                                            ; the dispatcher-flag rule; HL = 0 out (clr_f306 keeps it)
; clr_f306: A := 0 (Z, CF = 0) and the dispatcher's HL-passthrough flag $F306 := 0.
clr_f306:
                xor     a
                ld      ($F306), a
                ret

; --- fren_body: MSX-DOS-1 kernel FREN ($17), canonical entry $4392 (disk/docs/bdos/FREN.md) ---
; Clean-room: reuses fat_mount/fat_find as fopen_fill_body does above -- searches the root
; directory for the FCB's old 8.3 name (+1..11, CP/M rename convention), then overwrites the
; matched entry's name field in place with the new 8.3 name (+17..27) and persists it via
; write_sector. fat_find leaves the matched entry inside SECTOR_BUF with FAT_DIRSEC holding
; that entry's sector number, which is exactly the state needed to write it back.
;
; Collision pre-check: before the old-name find + rename, a pure existence test on the new
; name (FCB+17..27); if it is already present the rename is refused (A=$FF, as fren_miss
; exits) rather than producing a duplicate entry. fat_find takes no IX input and uses only
; AF/BC/DE/HL, so IX (the FCB pointer, loaded once at entry) survives this extra call and
; is re-derived into DE for the real old-name find.
; fr_entry -- HL = a root-directory entry index -> HL = that entry in FAT_DBUF (its sector
; read, FAT_DIRSEC = it; the read is skipped when FAT_DIRSEC already names it -- fat_find
; and this keep the two together); Cy = past the root, or the read failed. Clobbers A, BC, DE.
fr_entry:
                push    hl
                ld      b, 4
fre_shr:
                call    hl_shr1
                djnz    fre_shr             ; HL = the sector within the root
                ex      de, hl              ; DE = the sector within the root (the bound
                ld      hl, (FAT_FIRSTROOT) ; is FAT_FIRSTDATA: fat_rootsecs' own difference undone)
                add     hl, de
                ex      de, hl              ; DE = the sector
                ld      hl, (FAT_FIRSTDATA)
                scf
                sbc     hl, de              ; Cy: past the root (sector >= FAT_FIRSTDATA)
                jp      c, sh_no            ; pop hl / scf / ret (disk/kernel-sysstmt.asm; out of jr reach)
                ld      hl, (FAT_DIRSEC)
                sbc     hl, de              ; (Cy = 0: the `jr c` above)
                jr      z, fre_have         ; already in FAT_MBUF
                ld      (FAT_DIRSEC), de
                call    rs_mbuf
                jp      c, sh_no            ; pop hl / scf / ret (disk/kernel-sysstmt.asm; out of jr reach)
fre_have:
                pop     hl
                ld      a, l
                and     15
                ld      l, a
                ld      h, 0
                call    hl_x32            ; (index AND 15) * 32
fre_mbuf:                                   ; (frnd_pass_len's tail too)
                ld      de, FAT_MBUF
                add     hl, de              ; Cy = 0
                ret
; (The error exit `pop hl / scf / ret` is sh_no, disk/kernel-sysstmt.asm, named directly rather than
; through an equ: an equ used above its own line assembles as 0 on pasmo 0.5.3.)
; fw_refuse -- fren_wild's refusal (disk/kernel.asm): a built name already exists.
; [idx][cnt] and the 12-byte frame dropped, A = $FF.
fw_refuse:
                ld      hl, 16
                add     hl, sp
                ld      sp, hl              ; (falls into fren_refuse: A $FF, carry CLEAR)

; fren_refuse -- FREN refusing a name that exists answers A $FF with the carry CLEAR (F $44,
; clr_f306's flags) on both references (disk/docs/bdos/FREN.md, Errors); a not-found
; answer sets it (fren_miss).
fren_refuse:
                call     clr_f306
                jp      frm_ff

; --- wrabs_body: MSX-DOS-1 WRABS ($30), canonical entry $4720 (disk/docs/bdos/WRABS.md) ---
; RDABS's mirror, the DTA as the source; pinned by BDOSX3 record 23 (H=1): on success
; A=$00 B=$00 C=$01 D=$00 E=$00 H=$00 L=$00.
; img_inval's A = 0 is the drive: a WRABS may write the FAT behind the engine's back, so
; any WRABS invalidates the image.
wrabs_body:
                call    img_inval           ; A = 0: drive 0 (ignored, single-drive)
                scf                         ; Cy=1 = write direction (MSX2 TH DSKIO)
abs_go:
                push    de                  ; the sector, handed back as on the CF-3300
                ld      b, h                ; B := sector count (dskio's own count param)
                push    bc                  ; preserve original count across the dskio call
                ld      hl, (DOS_DTAPTR)    ; the runtime DTA
                call    bdos_dskio
                jr      c, abs_err
                inc     a                   ; A = $FF: DISKVE's handler answered Ignore
                jr      z, abs_ign
                pop     bc                  ; B := original count again (dskio clobbers B/C)
                pop     de
                ld      c, b                ; C := count (pinned exit value; not through A:
                                            ; `sub a` needs no input)
                sub     a                   ; A = 0, F = $42 as on the CF-3300 (not xor's $44)
                ld      b, a                ; B := $00 (pinned exit value)
                ld      ($F306), a          ; dispatcher-flag rule
                ld      h, a
                ld      l, a                ; H=L=$00 (pinned exit value)
                ret
abs_ign:
                ; After Ignore the CF-3300 returns A = $FF, B = 1, C = the code the handler
                ; was given (bdos_dskio's B / C), DE = the sector, H = 1, L = $FF.
                ; Evidence: scratchpad/XE2_ign_stock.out.
                pop     hl                  ; (the count)
                pop     de                  ; the sector
                ld      hl, $01FF
                ld      ($F306), a          ; dispatcher-flag rule (A = 0 here: the `inc a`
                                            ; above gave Z); clr_f306 inlined
                dec     a                   ; A = $FF
                ret
abs_err:
                pop     bc
                pop     de                  ; the sector, handed back
rdabs_ioerr:
                ld      b, a                ; preserve dskio's error code
                call     clr_f306   ; dispatcher-flag rule
                ld      a, b                ; restore error code
                scf
                ret
