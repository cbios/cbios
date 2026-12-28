; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
; Part of zerobas-disk, included by disk.asm (build with `pasmo -I disk`).
; The FAT12 and BDOS/FCB file layer: the entry points that wrap the shared FAT
; engine. Contents: the root-directory sector read (dir_rd),
; BDOS sequential write (wrseq_body), the random-record reader (rnd_parse,
; fat_rand_get), FOPEN (fopen_fill_body), rename (fr_entry, fren_*), absolute
; sector read/write (rdabs_body, wrabs_body), getdpb, the FDC command's
; data phase (fdc_xfer), the INPUT-channel record reader (din_open_fcb, din_fill
; and friends), the boot-time date prompt (boot_date), the 8.3 file-name
; parser for BASIC statements (fb_fname, fb_fstr, fb_83), the canonical-address
; jump veneers for several BDOS entries (k_4775, k_4788, k_4793 ...), and the
; page-3 slot-bridge templates (br2_tmpl).
; The FAT chain, directory and allocation primitives themselves are shared with
; the main ROM and come in as basic/*.inc bodies included from kernel.asm.
; CLEAN-ROOM: every constant, address and algorithm here traces to a public source
; or a black-box oracle probe; nothing is derived from disassembly. See zerobas's disk/PROVENANCE.md.

; --- BDOS WRITE calls (disk/PROVENANCE.md §BDOS interface, §FAT12 write-back) -

; dsl_bcheck -- E = the drive about to be selected, 0 / 1: `Bad drive name` when there are not that many logical
; drives; one drive after a CTRL boot, as on the CF-3300. Clobbers A.
; Evidence: evidence/bootctrl_run.out.
dsl_bcheck:
                ld      a, (DRVCNT)
                dec     a
                cp      e
                ret     nc
                ld      a, 62               ; Bad drive name
                jp      hdg_raise           ; raises; never returns
wrseq_body:                                 ; $477D: BDOS $15 SEQWRITE
                ; IX = this FCB: the body positions itself from it on every call.
                call    dta_from_dos
                call    dev_wrseq           ; IX = the FCB, its drive (a device: answered there)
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
; dout_row -- A = file number -> HL = its FCB slot. There are six, as on the CF-3300: a disk file above #6 is
; Bad file number, and a seventh slot would lie in drive B's FAT image. OPEN is the only caller that can come
; with a higher number; its block (PTRFIL) is closed again before the error.
; Clobbers A, B, DE. With CTRL held at boot (one drive, DRVCNT 1) slot 6 lives at SLOT6_CTRL
; (docs/ram-atlas.md) instead of the CF-3300's slot, which would overlap the FAT image;
; slots 1-5 stay the CF's.
; Evidence: disk/docs/overview/work-area.md.
dout_row:
                ld      b, a
                cp      7
                ld      a, 52               ; Bad file number
                jp      nc, msn_fail
                call    dout_slot0          ; HL = slot 0 (37 below slot 1); Z: one drive -- CTRL held at power-on
                jr      nz, drb_n
                ld      a, b
                cp      6
                jr      nz, drb_n
                ld      hl, SLOT6_CTRL
                ret
drb_n:
                ld      de, 37
drb_lp:
                add     hl, de
                djnz    drb_lp
                ret
; dc_unk -- dskchg_body's reading answer (disk/docs/bios/DSKCHG.md): the DPB at HL
; brought up to date (getdpb reads the boot sector; DE = the entry HL + 19, getdpb's ldir),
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
; off_sec -- HL := (A with the carry added : HL) >> 9, a byte offset's sector.
off_sec:
                adc     a, 0
                ld      l, h
                ld      h, a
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
; rr_add_bc -- the FCB's random record (IX +33..35, 24 bits) += BC. Out HL = its low word, A = +35. BC, DE kept.
rr_add_bc:
                call    get_rr
                add     hl, bc
                call    set_rr
                ld      a, (ix+35)
                adc     a, 0
                ld      (ix+35), a
                ret
; k47b2_init -- the transfer loop's cells: HL = the records asked for, DE = the record size, the DTA from DOS_DTAPTR,
; none delivered yet.
k47b2_init:
                ld      (RDBLK_REQ), hl
                ld      (RDBLK_RECSIZE), de
                ld      hl, (DOS_DTAPTR)
                ld      (RDBLK_DST), hl
                ld      hl, 0
                ld      (RDBLK_DONE), hl
                ret
; op_lfiles -- A := FILES_OP; Z when it is DISKOP_SEL_LFILES.
op_lfiles:
                ld      a,(FILES_OP)
                or      a
                ret
                ds      $46BA - $, $00      ; pad up to the $46BA RDABS entry
k_46BA:                                     ; $46BA: BDOS $2F RDABS canonical entry
; rdabs_body -- BDOS RDABS ($2F), the canonical entry's body (clean-room, from the published
; BDOS function contract: disk/docs/bdos/RDABS.md).
;   in:  DE = start logical sector, H = sector count, L = the drive, 0 = A: (abs_drv)
;   out: A = $00, C = the original sector count, B = D = E = H = L = $00 on success;
;        DE comes back unchanged and F = $42 (Z, N), as on the CF-3300
; The buffer is the runtime DTA (DOS_DTAPTR, $F23D). Calls dskio directly, since RDABS must
; honour an arbitrary sector count; dskio clobbers B/C, so the count is saved on the stack.
rdabs_body:
                ; RDABS and WRABS share abs_go, which goes through bdos_dskio (DISKVE's
                ; handler on an error).
                ; Evidence: evidence/bdosregs_probe.py.
                or      a                   ; Cy=0 = read
                jp      abs_go
; name_set -- SRCH_NAME := the 11 bytes at HL. Clobbers BC, DE, HL.
name_set:
                ld      de, SRCH_NAME
                jp      ldir_11
; choice — CHOICE, the format menu. Contract: disk/docs/bios/CHOICE.md. The text is choice_txt
; (kernel-date.asm), the CF-3300's as a program is handed it (oracle): 82 bytes, CR LF first,
; ",double track" with no space, CR LF CR LF last.
choice:
                ld      hl, choice_txt
                ret
                ds      $46C8 - $, $00      ; pad up to the $46C8 entry
                ret                         ; $46C8: a COMMAND.COM-load kernel entry, no body: returns at once
; rnd_parse -- the record number's domain, as the CF-3300 for PUT and GET alike: the value is
; TRUNCATED toward zero (1.99 -> 1, 65536.5 -> 65536); 1 .. 2^32-1 is that record (4294967296
; is Overflow; 1E9 is a record, and Disk full); -32767..-1 WRAP to n + 65536 (-1 -> 65535);
; -32768 and below are Overflow; 0 is ms_dget's 5.
;   in   FRMEVL's result: DAC / VALTYP
;   out  GP_RECNO (4 B) = the record 0 .. 2^32-1
;   raises 13 (a string), 6 out of the domain. Clobbers A, BC, DE, HL, IX and the alternate set.
rnd_parse:
                ld      de, (FAC+2)         ; an int's value
                ld      a, (FACTYP)
                sub     3
                jr      z, rnp_tm           ; 3: a string
                inc     a
                jr      nz, rnp_flt         ; 4 / 8: a float (2: an int)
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
rnp_tm:
                ld      a, 13               ; Type mismatch
                jr      rnp_raise
rnp_ovf:
                ld      a, 6
rnp_raise:
                jp      hdg_raise
; bb_dskrst -- $F37D's DSKRST ($0D): imf_clean's write-back, drive A, the DTA cells := $0080, as the CF-3300's
; DSKRST; A = 0.
; Evidence: evidence/AE_dc_padwatch.out.
bb_dskrst:
                call    imf_clean
                xor     a
                ld      (CURDRV_CELL), a    ; drive A
                ld      hl, DTA_DEFAULT
                jp      dta_set             ; keeps A = 0 and the `xor a`'s flags
; imf_clean -- the disk system's reset write-back, for DSKRST ($509F into $50A9), the warm start's $50A9 and
; bb_dskrst: img_flush (the held WRSEQ sector, then a dirty FAT image, marked clean before its write). A failed
; write is DISKVE's under MSX-DOS; an Abort there comes back through $50A9 at the warm start with nothing left to
; write, so it is asked once, as on the CF-3300 (evidence/AE_wpabort.out). Out: A = $FF (w50a9_stub's $F346
; value). BC kept; trashes F, DE, HL.
imf_clean:
                push    bc
                call    img_flush
                pop     bc
                ld      a, $FF
                ret

; ff_endslot -- fat_find's end mark: a free slot too (ff_slot), then the not-found exit (disk/fat.asm ff_endmark).
ff_endslot:
                call    ff_slot
                call    dl_here             ; the search stopped at the end mark
                jp      sh_no
; db_more -- dxe_go's second run of 128 (DE + 128, the entry C and direction), or the first run's failure (db_fail).
db_more:
                jp      c, db_fail
                ld      a, 128
                add     a, e
                ld      e, a
                adc     a, d
                sub     e
                ld      d, a                ; DE + 128
                pop     bc
                ld      b, 128
                pop     af
                jp      dskio               ; its B left is the whole count's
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
                jr      nz, rnp_ovf         ; -32768 and below (A = 0: DE is)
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

; rec_cnt -- A := the records of the first extent of a file whose 4-byte size is at HL: ceil(size / 128), at most 128
; (FCB +15; SFIRST's: evidence/srchfcb_ref.out: 512 bytes -> 4, 300 -> 3). Clobbers DE, HL.
rec_cnt:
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
                add     hl, hl
                ld      a, h                ; A = (size + 127) >> 7
                ret
drc_max:
                ld      a, 128
                ret
; dskio_next_hl -- HL := P1_DEST + 512, the next sector's buffer; on to dskio_bump.
dskio_next_hl:
                ld      hl, (P1_DEST)     ; + 512
                inc     h
                inc     h
                jp      dskio_bump
FAR_PART        defl    4
                include "far.asm"
; set_first -- the row's DOUT_FIRST := FAT_FIRSTCLUS (HL = it on return). Shared by hk_frnd and hk_fapp.
set_first:
                ld      hl, (FAT_FIRSTCLUS)
set_hl_first:                               ; (dk_clus: HL = FWR_FIRST)
                ld      (ix+DOUT_FIRST), l
                ld      (ix+DOUT_FIRST+1), h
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
; case): the first-cluster word FCLOSE writes to the entry.
wrblk_set_wrfirst:
                ld      hl, (FAT_FIRSTCLUS)
                ld      (BDOS_WRFIRST), hl
                ret
                ds      $4788 - $, $00      ; pad up to the $4788 entry
k_4788:         jp      rdrnd_body          ; $4788: BDOS $21 RDRND canonical entry
; rnd_rec -- HL = the channel's RECORD, its block's +9 (FCH_HDRSZ): where the CF-3300
; keeps it and where FIELD points a variable's descriptor. IX = the row (dout_blk
; finds the block through FILTAB). Clobbers nothing else.
rnd_rec:
                call    dout_pos            ; HL = block+6
                jp      hl_3                ; block+9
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
                jp      bb_echo             ; raw output: no console checks (disk/kernel.asm)
; --- $26 WRBLK canonical entry $47BE (disk/docs/bdos/WRBLK.md, Kernel entry) ---
; $47BE is the kernel's fixed WRBLK dispatch address (its RAM table is not ours to change),
; so only this veneer may sit there.
                ds      $47BE - $, $00      ; pad up to the $47BE entry
k_47BE:         jp      wrblk_body          ; $47BE: BDOS $26 WRBLK canonical entry

; bb_term -- TERM, function 0, through $F37D. A BASIC program ends silently, the rest of the calling line
; included, and its CLEAR is kept (measured on the CF-3300): BASIC's own READYR does that, on any BASIC. Under
; MSX-DOS (DISKVE's high byte set) nothing: A = 0.
; CLEAN-ROOM: the published BDOS function list and black-box readings of the screen.
; Evidence: evidence/AE_f37dterm1.out.
bb_term:
                ld      a, (DISKVE + 1)
                or      a
                jp      z, cc_basic
                xor     a
                ret                         ; MSX-DOS: nothing
; hkd_chr -- CHRGTR ($4666, through CALBAS): HL past blanks to the next byte, A = it.
hkd_chr:
                ld      ix, $4666
                jp      hkd_calbas
                ds      $47D1 - $, $00      ; pad up to the $47D1 entry
k_47D1:                                      ; $47D1: BDOS $28 WRZER canonical entry (a veneer: MSX-DOS calls it)
; wrz_ent: WRZER writes 128-byte records whatever the FCB's record size, and keeps +15
; (+14 ends 0), as the CF-3300 (disk/docs/bdos/WRZER.md, Evidence). wrzer_body's zero fill writes through
; wrblk_body, whose record size is +14 / +15, so +15 := 0 for the call (wrrnd_body clears
; +14; size 0 is 128), restored after; A, F, HL kept.
; Evidence: evidence/AE_wzhl_v1.out.
wrz_ent:
                call    dev_wr128           ; (a device FCB: answered there)
                ld      a, (ix+15)
                push    af
                ld      (ix+15), 0
                call    wrzer_body
                pop     bc
                ld      (ix+15), b
                ret

; --- FDC: Type II transfers wait for their first DRQ with interrupt windows ---
; (WD2793 DS: DRQ per byte, a Lost Data status bit when a byte is not taken in time;
; disk/PROVENANCE.md §FDC.) The rotational wait before a sector's first byte is most of a
; disk command's time. When the caller had interrupts on (FDC_IFF != 0) and windowed tries
; remain, the wait lets a pending interrupt in, first after 4.4 ms (xb_go): the next sector of a run has come by then.
; An interrupt landing as the first DRQ arrives can cost a byte (Lost Data); that attempt is re-issued
; (fdc_xfer), still windowed, up to FDC_WINMAX times; the attempt after them waits masked.
; Between the sectors of one transfer the interrupts stay off (fdc_io_done).
; A masked caller (the MSX-DOS boot) never opens a window, and neither does MSX-DOS itself
; (page 0 is RAM there, not the BIOS).

; fdc_xfer -- issue Type II command A (CMD_READ / CMD_WRITE) and move its 512 bytes at HL, through the transfer
; block: run here (IY = FDC_STATUS, the registers in page 1) or as its copy at XFER (IY = FDC_STATUS + $4000;
; dskio_route chose). Then the command's end and its status: a write-protected disk answers A = 0 first; Lost Data
; under a window re-issues; else fwd_nowin's code. Out Cy = 0, A = 0 clean; Cy = 1, A = the DSKIO
; code. Keeps BC, DE (the sector and track a retry needs). Windows only from this ROM: with the slots switched an
; interrupt's slot restore would undo them.
fdc_xfer:
                push    bc
                push    de
                ld      b, a
                ld      a, c
                ld      (FDC_SECTOR), a     ; C = the sector
                ld      a, b
                ld      hl, (FDC_DEST)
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
                dec     c                   ; 255 looks before the first window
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
                jr      fwn_e               ; Cy = 1
fx_errs:
                and     ST_NOTRDY + ST_RNF + ST_CRC + ST_LOST
                jr      z, fx_out           ; A = 0, Cy = 0
                ld      b, a                ; the error bits
                ; LOST DATA under a window: spend one windowed try and re-issue the command (C) with HL
                ; the buffer again; anything else decodes below.
                and     ST_LOST
                jr      z, fwd_nowin
                ld      a, (FDC_IFF)
                dec     a                   ; FDC_IFF 1 .. 2 * FDC_WINMAX -> 0 .. (0 wraps high)
                cp      2 * FDC_WINMAX
                jr      nc, fwd_nowin
                add     a, 3                ; FDC_IFF += 2 net
                ld      (FDC_IFF), a
                ld      hl, (FDC_DEST)
                ld      a, c
                jr      fx_issue

; fwd_nowin -- B = the FDC error bits: A = the DSKIO code (not ready 2, record not found 8,
; CRC 4, else lost data / other 12), Cy = 1; B kept. Falls into fx_out.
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
fx_out:
                pop     de
                pop     bc
                ret
; the RANDOM record reader (disk/kernel-chanrand.asm ms_dget)
; IX = the channel's FCB row.

; INPUT channels: the same FCB row as OUTPUT / RANDOM, read here
; (disk/docs/overview/file-channels.md; the cell use is the CF-3300's)
; An INPUT channel's state lives in its FCB row, so the reader needs no main-ROM
; engine globals (cf. evidence/s10c_hook_run.out for the reference's cell use).
;   row: +1..11 the name (hkk_open_check), +14 RS = 1, +16..19 the size (LOF,
;        the end), +26 the first cluster, +28..31 RDBLK's running cluster and its
;        index, +33..35 the random record = the file offset just past the bytes
;        loaded into the record.
;   block+3 = the read-ahead byte ($00 none), block+6 = the index of the last byte
;        fetched from the record, +9.. the record.
; A refill uses RDBLK's own positioning and byte source (k47b2_seek /
; dnb): no re-mount, no re-find, the chain walked from the FCB's
; running cluster, 256 B a refill.

; din_open_fcb -- an INPUT open after FOPEN filled the FCB at IX (OPEN FOR INPUT, and ASCII LOAD / MERGE on
; FCB #0): the block's read-ahead cleared and +6 at the last index, then one byte read ahead. Clobbers A, BC,
; DE, HL.
din_open_fcb:
                ; nothing held (HL = its cell)




; The CF-3300's one-byte read-ahead lives in the channel block's header: +3 = a
; byte fetched and not yet consumed ($00 = none, so a NUL read ahead is lost, as
; on the CF: "A" 00 "B" read with INPUT$(1) / EOF() / INPUT$(1) gives 65 0 66),
; +6 = the index of the last byte fetched from the record. OPEN fills and reads
; one ahead; a fetch at the record's last index loads the next one
; (evidence/AE_bfiles_in2.out, AE_bfiles_in7.out).

                ; (falls into din_take)
; din_take -- consume the byte din_peek saw: +3 := 0. A and the flags are kept;
; HL clobbered. IX = the row.
                push    af
                call    din_held
                ld      (hl), 0
                pop     af
                inc     hl
                inc     hl
                inc     hl
                ld      (hl), 255           ; +6 at the last index: the first fetch fills
                                            ; (a failed read stays pending; a fetch at
                                            ; 255 retries the fill)
; din_peek -- A = the row's next byte, NOT consumed, CF clear; CF set when there
; is none (the end, a failed read) or it is a Ctrl-Z (which stays held, so a second
; read still meets it). IX = the row (kept). Out HL = the held byte's cell (block+3), so a caller consumes
; it with ld (hl),0 and no second lookup of the block. Clobbers BC, DE.
din_peek:
                call    din_held            ; HL = &block+3
                ld      a, (hl)
                or      a
                jr      nz, dpk_have        ; a byte is held
                push    hl
                call    din_fetch           ; A = the next byte, CF = none (from the block at HL)
                pop     hl
                ret     c
                ld      (hl), a             ; held ($00 stays "none": a NUL read ahead is lost, as the CF-3300)
dpk_have:
                cp      $1A
                scf
                ret     z                   ; Ctrl-Z: the soft end
                or      a
                ret

; din_held -- HL = &block+3, the read-ahead byte. Clobbers A.
din_held:
                call    dout_blk
hl_3:                                       ; HL += 3
                inc     hl
                inc     hl
                inc     hl
                ret

; (din_fetch: disk/pageenv.asm; rr_at_size: kernel-errtext.asm)

; din_fill -- the record := the file's next (up to) 256 bytes, read by the kernel's RDBLK as the CF-3300's Disk
; BASIC reads its buffer: the DTA := the record (block+9), DE := the channel's FCB (record size 1, so the random
; record is the byte offset), HL = 256. RDBLK delivers what the size leaves, moves the random record past it
; and walks the chain from the FCB's running cluster (+28 / +30). The position (+6) is the caller's. out: CF =
; nothing read -- the end, or a failed read with its code pending (DISKOP_ERR; err_pend raises it). IX = the row (kept here: RDBLK
; leaves IX on the drive's DPB and IY on the FCB, as both references).
; Evidence: evidence/AE_basbdos_regs.out (RDBLK HL = 256, DTA = the buffer).
din_fill:
                ; The end is answered without a read: the random record never passes the size, so "equal" is the
                ; end, and a read there would still seek its sector (a wasted sector read per EOF(), a wrong
                ; error 70 in an ejected drive). 24 bits: a floppy file's size never reaches +19.
                call    rr_at_size          ; (kernel-errtext.asm)
                scf
                ret     z                   ; RR = the size: the end
                call    rnd_rec             ; HL = the record
                ld      (DOS_DTAPTR), hl
                push    ix
                pop     de
                push    ix
                ld      hl, 256
                call    k47b2_body          ; HL = the bytes delivered
                pop     ix
                ld      a, h
                or      l
                ret     nz                  ; CF clear: bytes to read
                scf
                ret

; --- the boot-time date question ---
; Measured black box on both disk references (evidence/bootdate_probe.py,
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
; It runs in disk INIT, inside main's slot scan, before BASIC has started. The line comes from the disk ROM's own
; editor, MSX-DOS's function $0A (dnb_line).
BIOS_INITXT     equ     $006C   ; MSX2 TH BIOS: SCREEN 0 (TEXT1), cleared, cursor home
BD_LINL40       equ     $F3AE   ; MSX2 TH work area: LINL40, SCREEN 0's width (1 B)
BD_SCNCNT       equ     $F3F6   ; MSX work area: SCNCNT, the key-scan countdown (1 B)
BD_LINE         equ     FAT_MBUF + 2        ; dnb_line's line, CR LF after it (127 bytes)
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
                ; Evidence: evidence/disklook.py.
                call    auto_find           ; CF = 0: found
                ret     nc
bd_ask_date:                                ; an empty drive enters here (no AUTOEXEC.BAS to look for)
                ld      a, (CLK_FOUND)
                or      a
                ret     nz                  ; the clock has the date
                call    cart_basic
                ret     nz                  ; a cartridge's BASIC program starts without the question
                ; Asked in the host's start-up screen (the one main ROM $7D2F's routine
                ; left, cleared), with no mode or width of our own. The VG-8020 + NMS 1200
                ; asks at WIDTH 37; the National CF-2000 + NMS 1200 asks in SCREEN 1 and never
                ; writes SCRMOD, so switching to SCREEN 0 here would change what Disk BASIC
                ; comes up in (evidence/AE_1b_cf2000_cellw_*.out).
                ; The keyboard must answer the prompt at once: C-BIOS leaves the key-scan
                ; countdown SCNCNT at its power-on $FF, so the interrupt would take no key for
                ; ~5 s after power-on; main INIT's store of it comes after this
                ; question. The VG-8020's start-up clears the cell within 1 s
                ; (evidence/keycells_vg.out, step7b_scncnt.out).
                ld      a, 1                ; 1 = scan at the next interrupt
                ld      (BD_SCNCNT), a
                ld      a, 12
                call    CHPUT               ; CHR$(12): cleared, the cursor home, the mode kept
                ld      hl, bd_prompt
bd_ask:
                call    hke_pr
                ei                          ; the keyboard interrupt feeds the line
                ; The line is read with MSX-DOS's line editor, as on the references: cursor left erases, ESC starts
                ; afresh. Evidence: evidence/datedit_probe.out.
                call    dnb_line
                call    bd_parse
                or      a
                ld      hl, bd_invalid      ; runs on into the prompt
                jr      nz, bd_ask
; stored, or RETURN alone: the date stays
                di                          ; INIT runs masked (the slot scan's DI)
                ret

; bd_parse -- BD_LINE (CR-terminated) as MONTH-DAY[-YEAR]; a date is stored by
; sdate_body. Out: A = 0 stored or an empty line, else not a date (DATE_DAYS untouched).
; In: E = 0 (dnb_line).
bd_parse:
                ld      hl, BD_LINE - 1     ; the count: dnb_line's is 2 more (CR, LF), and the next question recalls this line
                ld      a, e                ; 0
                dec     (hl)
                dec     (hl)
                ret     z                   ; an empty line
                inc     hl
                ex      de, hl
                call    bd_small            ; the month
                jr      c, bp_bad
                ld      (BD_MON), a
                call    bd_sep              ; the day
                call    bd_byte
                jr      c, bp_bad
                ld      (BD_DAY), a
                ld      a, (de)
                cp      13
                jr      z, bp_noyear        ; M-D: this year
                call    bd_sep              ; the year
                jr      c, bp_bad
                ld      a, (de)
                cp      13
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

; bd_small -- bd_field, and the value must fit a byte. Out: CF = no; else A = it.
bd_small:
                call    bd_field
bd_byte:
                ret     c
                ld      a, h
                add     a, $FF              ; CF: H is not 0
                ld      a, l
                ret

; bd_sep -- step past a `-`, `/` or `.` at DE, then bd_field; anything else: CF.
bd_sep:
                ld      a, (de)
                inc     de
                sub     '-'                 ; the three are consecutive codes
                cp      3
                ccf
                ret     c
                ; --- intentional fall-through to bd_field ---
; bd_field -- a decimal field at DE. Out: CF = no digit there; else HL = its value
; (from 2560 on, past every range, only `2560 or more`), DE past the digits. Trashes A, BC.
bd_field:
                ld      hl, 0
                ld      a, (de)
                sub     '0'
                cp      10
                ccf
                ret     c                   ; no digit
bf_lp:
                ld      a, (de)
                sub     '0'
                cp      10
                ret     nc                  ; the end: CF = 0
                inc     de
                ld      b, h
                ld      c, l
                add     hl, hl
                add     hl, hl
                add     hl, bc
                add     hl, hl              ; x 10
                ld      c, a
                ld      b, 0
                add     hl, bc              ; + the digit
                ld      a, h
                cp      10
                jr      c, bf_lp
                ld      h, 10               ; 2560 or more: held there
                jr      bf_lp
; The line ends with its CR, so "Invalid date" opens with the LF and stands right under it; the prompt opens
; with CR LF, below the cleared screen's top row as below "Invalid date" (the VG-8020's rows).
; Evidence: evidence/AE_bootdate_edit.out.
bd_invalid:     db      10, "Invalid date"      ; runs on into bd_prompt
bd_prompt:      db      13, 10, "Enter date (M-D-Y):", 0

; gate -- NZ: another disk ROM came first, or took over (guest.asm): $F348, the first one's slot, is not ours. Every
; register and Cy kept.
gate:
                push    hl
                push    bc
                push    af
                call    k402d_body          ; A = our slot
                ld      hl, HOOK_SLOT
                sub     (hl)
                ld      c, a
                pop     hl
                ld      a, h
                rr      l                   ; Cy as it was
                inc     c
                dec     c
                pop     bc
                pop     hl
                ret

; ms_blk -- HL = the block of file A (FILTAB's list): past MAXFIL is Bad file number (52), a closed one File
; not open (59). Clobbers DE.
ms_blk:
                ld      d,a
                ld      a,(MAXFIL)
                cp      d
                ld      a,52
                jr      c,msb_err
                ld      a,d
                call    ft_blk              ; HL = the block (disk/kernel-chanout.asm)
                ld      a,(hl)
                or      a
                ret     nz
                ld      a,59                ; File not open
msb_err:
                jr      err_exit_x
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
                pop     bc                  ; do not all fit (evidence/AE_fw_grow_img.out); Cy -> wrblk_full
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
; out  DISK_FCB_DRV / DISK_FCB_NAME; HL = the text past the expression.
;      56 / 62 raised. The string is copied to SECTOR_BUF and closed with a `"`: one
;      inside the string ends the name.
; Evidence: disk/docs/overview/basic-hooks.md.
fb_fname:
                call    fb_fstr             ; HL = the name, DE = the text past the expression
                push    de
                call    fb_parse
                pop     hl
                ret     nc
; fbf_dev -- the name fb_fstr left in SECTOR_BUF is none: Bad drive name when it is on another device (`CAS:`, `LPT:`, a cartridge's),
; which BASIC's own name routine tells, else 56. Evidence: evidence/diskdevname_probe.out.
fbf_dev:
                ld      hl, SECTOR_BUF
                ld      ix, $6A0E           ; (raises 56 itself for a device it does not know)
                call    hkd_calbas          ; A = the device, a drive up to 8
                cp      9
                jr      nc, fbp_baddrv
fbf_bad:
                ld      a, 56               ; Bad file name
fbf_raise:
err_exit_x:
                jp      hk_err_exit
; msn_nowild -- 56, Bad file name, when the name in DISK_FCB_NAME has a `?` or `*`, a character that is not allowed,
; a blank before another character of its field, or a blank as its first character, as the VG-8020 + NMS 1200 answers OPEN
; (every mode), SAVE, LOAD, BSAVE and BLOAD of such a name. MS-BASIC's own parse leaves all of them in FILNAM.
; Evidence: evidence/AE_fix3_before.out; probes/disk/foreignbasic_acceptance.py (names).
msn_nowild:
                ld      hl, DISK_FCB_NAME
                ld      a, (hl)
                cp      ' '
                jr      z, fbf_bad
                ld      b, 8
                call    mnw_field
                ld      b, 3
mnw_field:
                ld      c, b                ; no blank before the first one
mnw_lp:
                ld      a, (hl)
                call    f83_char
                jr      c, fbf_bad
                cp      '?'
                jr      z, fbf_bad
                cp      '*'
                jr      z, fbf_bad
                ld      c, a
                inc     hl
                djnz    mnw_lp
                ret
; fb_fstr -- fb_fname's first half (FILES parses the name its own way): FRMEVL / FRESTR at HL, the string
; copied to SECTOR_BUF between two `"`. out HL = the copy, DE = the text past the expression.
fb_fstr:
                call    hkd_frm             ; FRMEVL (disk/kernel.asm)
                push    hl
                call    hkd_frestr          ; HL = the descriptor; the clock runs during KILL / NAME / COPY /
                                            ; FILES, as on the CF-3300
                ld      c, (hl)
                ld      b, 0
                call    str_at                ; HL = the bytes, BC = the length
                ld      de, SECTOR_BUF
                ld      a, '"'
                ld      (de), a
                inc     de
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
                jr      fbf_raise
; drv_pfx -- HL at "X:": Z, A = the drive (1 on), HL past it; one past the last drive raises 62. Else NZ, A = (HL+1), cp ':'.
drv_pfx:
                inc     hl
                ld      a,(hl)
                dec     hl
                cp      ':'
                ret     nz
                ld      a,(hl)
                and     $DF
                sub     'A'
                push    hl
                ld      hl,DRVCNT
                cp      (hl)
                pop     hl
                jr      nc,fbp_baddrv
                inc     a
                inc     hl
                inc     hl
                cp      a
                ret
; fb_parse -- an optional "X:" (A / B, case-insensitive; else 62), then fb_83 (falls into it).
; out CF = a malformed name (fb_fname raises 56).
fb_parse:
                ld      a, (hl)
                cp      '"'
                jr      z, fb_83            ; an empty name: fb_83's CF (Bad file name); the byte past it is stale
                call    drv_pfx
                jr      z, fbp_drv
                xor     a                   ; no drive typed
fbp_drv:
                ld      (DISK_FCB_NAME - 1), a
; fb_83 -- an 8.3 name: HL = the name, `"`- or NUL-ended -> DISK_FCB_NAME,
; 11 bytes, blank-padded, the typed case kept; `*` fills its field with `?`; an illegal character (bn_badchars),
; a blank before another character of its field, or a second `.` is CF; a name full at 8 goes on into the extension; an extension full at 3
; swallows the rest; an empty name is CF.
fb_83:
                ld      a, ' '
                call    fcb_fill
                ld      de, DISK_FCB_NAME
                ld      bc, $0800           ; 8 places; C = 0, no character before
                call    f83_fld
f83_dots:
                cp      '.'                 ; `A..B` is A.B
                jr      nz, f83_ext
                inc     hl
                ld      a, (hl)
                jr      f83_dots
f83_ext:
                ld      de, DISK_FCB_NAME + 8
                ld      bc, $0300
                call    f83_fld
                inc     b
                dec     b
                jr      z, f83_skip         ; full: swallow the rest
                cp      '.'
                scf
                ret     z                   ; a second `.` while filling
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
; f83_fld -- one field of the name: HL -> DE, at most B characters, C = the character before. Ends at the closing
; mark, at a `.` or when the field is full, HL and A on the character it ends at. A blank stands only at a field's
; end. A `*` fills the field with `?` and skips up to a `.`; B = 1 when that `.` follows at once, which the
; extension refuses like a second one (`A.*.C`). An illegal character leaves fb_83 with CF.
f83_fld:
                call    f83_end
                ret     z
                cp      '.'
                ret     z
                inc     b
                dec     b
                ret     z
                call    f83_char
                jr      c, f83_rej
                cp      '*'
                jr      z, f83_star
                ld      (de), a
                ld      c, a
                inc     de
                inc     hl
                dec     b
                jr      f83_fld
f83_star:
                ld      a, '?'
f83_sfill:
                ld      (de), a
                inc     de
                djnz    f83_sfill
                inc     b
f83_sskip:
                inc     hl
                call    f83_end
                ret     z
                cp      '.'
                ret     z
                ld      b, 0
                jr      f83_sskip
f83_rej:
                pop     de                  ; CF is f83_char's
                ret
; ms_dget -- H.DGET, GET / PUT. Contract: disk/docs/hooks/H.DGET.md. The verb, bit 7 of slot 2 (set for PUT), is
; kept in GP_FLAGS until the transfer. `,n` is read with FRMEVL, then rnd_parse's domain; none is the next record, LOC + 1; record 0
; is Illegal function call. DE = slot 4 on the way out.
ms_dget:
                ei
                ld      iy,6
                call    chd_top             ; IX = past slot 2
                ld      a,(ix-1)
                ld      (GP_FLAGS),a        ; the verb, for mdg_xfer
                ld      e,(ix+2)
                ld      d,(ix+3)
                push    de                  ; [slot 4]
                push    hl                  ; [the block]
                ld      l,(ix-4)
                ld      h,(ix-3)            ; slot 1: the text
                call    skip_sp
                cp      ','
                jr      z,mdg_num
                call    hkd_end             ; anything more: nothing is read or written; Z
                jr      mdg_nonum
mdg_num:
                inc     hl
                call    hkd_frm             ; FRMEVL
                push    hl
                call    rnd_parse           ; GP_RECNO
                pop     hl
                or      h                   ; NZ: the text is not in page 0
mdg_nonum:
                ex      (sp),hl             ; [the text]; HL = the block
                push    af                  ; [NZ = a record number given]
                call    ms_rlen             ; GP_RECLEN := the file's LEN
                call    ms_row              ; IX = the row
                pop     af
                jr      nz,mdg_have
                push    ix                  ; the next record: LOC + 1, the row's +33..36
                pop     hl
                ld      de,33
                add     hl,de
                ld      de,GP_RECNO
                call    copy4
                ld      hl,GP_RECNO         ; at most $FFFFFFFE, for a failed transfer leaves n - 1: no carry past the 4th byte
mdg_inc:
                inc     (hl)
                jr      nz,mdg_have
                inc     hl
                jr      mdg_inc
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

; --- getdpb: the Drive Parameter Block of the disk in the drive ---
; For this ROM itself: INIT, and DSKCHG's reading answer. The mount (fat_mount) reads the FAT's media byte and fills the
; mounted drive's DPB for it (dpb_mnt); the caller gets a copy. The published entry is gdp_ext, below.
; Fields: MSX2 Technical Handbook, 3, figure 3.11, checked against a black-box GETDPB of the CF-3300 for a 720 KB disk
; (disk/PROVENANCE.md, DPB).
;   in:  HL = the DPB (its drive byte stays)
;   out: Cy = 0, DE = HL + 19; Cy = 1: the FAT could not be read, or holds no media byte
getdpb:
                inc     hl                  ; HL -> DPB +1 (media ID), = caller HL + 1
                push    hl                  ; keep DPB+1 pointer across fat_mount
                call    fat_mount           ; fills the mounted drive's DPB (dpb_mnt)
                call    nc, dpb_ptr         ; HL = the mounted drive's DPB, Cy = 0
                pop     de                  ; DE = the caller's DPB +1
                ret     c                   ; the FAT could not be read
                inc     hl                  ; +1 .. +18: media through the first root sector
                ld      bc, 18
                ldir
                ret                         ; Cy = 0
; gdp_ext -- the $4016 GETDPB entry: the DPB of the standard format of media byte B, as the references. The disk is not
; read. Nothing is this ROM's own memory, so it serves the second disk ROM (guest.asm) as well.
;   in:  B = the media byte, HL = the DPB (its drive byte stays)
;   out: Cy = 0, DE = HL + 19; Cy = 1, A = 12 and nothing written when B is no media byte
; Contract: disk/docs/bios/GETDPB.md.
gdp_ext:
                inc     hl
; dpb_fill -- the same at HL = the DPB + 1. IX and IY kept.
dpb_fill:
                ld      a, b
                sub     $F8
                jp      c, dxe_12
                call    fmd_ent             ; DE = the format's entry
                ld      (hl), b             ; +1 the media byte
                inc     hl
                ld      (hl), 0
                inc     hl
                ld      (hl), 2             ; +2 512 bytes per sector
                inc     hl
                ld      (hl), $0F           ; +4 the directory mask: entries per sector - 1
                inc     hl
                ld      (hl), 4             ; +5 and its bits
                inc     hl
                ld      a, (de)
                ld      b, a                ; B = sectors per cluster, 1 or 2
                dec     a
                ld      (hl), a             ; +6 the cluster mask
                inc     hl
                call    fmd_copy            ; +7 the mask's bits + 1: for 1 and 2 the sectors per cluster
                ld      (hl), 1             ; +8 the first FAT sector
                inc     hl
                call    fmd_02c             ; +10 the FATs, 2; +11 the root's entries
                rrca
                rrca
                rrca
                rrca
                ld      c, a                ; C = the root's sectors
                push    hl
                ex      de, hl
                ld      e, (hl)
                inc     hl
                ld      d, (hl)             ; DE = the disk's sectors
                inc     hl
                ld      a, (hl)             ; A = the sectors per FAT
                pop     hl
                push    af
                add     a, a
                inc     a
                add     a, c
                ld      (hl), a             ; +12 the first data sector
                inc     hl
                ld      (hl), 0
                inc     hl
                ex      de, hl
                ld      c, a
                ld      a, b
                ld      b, 0
                sbc     hl, bc              ; the sectors of the data (Cy = 0: the add)
                dec     a
                call    nz, hl_shr1         ; the clusters
                inc     hl
                ex      de, hl
                call    st_de_inc           ; +14 the clusters + 1
                pop     af
                ld      (hl), a             ; +16 the sectors per FAT
                inc     hl
                add     a, a
                inc     a
                ld      (hl), a             ; +17 the root's first sector
                inc     hl
                ld      (hl), 0
                inc     hl
                ex      de, hl              ; DE = the end; the FAT's address there is the kernel's
                ret                         ; Cy = 0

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
                call    dev_open            ; IX = FCB pointer throughout; its drive (a device: answered there)
                                            ; (disk/kernel-chanrand.asm fcb_drv)
                xor     a
                ld      (ix+14), a          ; +14 unconditional pre-search clear (§0.1 facts 2/3)
                call    mnt_find            ; HL = &matched dirent (a miss -> fren_miss)
                ; FOPEN refuses an extent the file lacks. Extent EX (+12) opens when the record count
                ; ceil(size / 128) >= EX * 128, i.e. (size + 127) >> 14 >= EX, as the CF-3300 (16256 bytes
                ; refused, 16257 opened at EX 1); a refusal answers as a miss (ds_none: A $FF, HL $00FF, Cy).
                ld      a, (ix+12)
                or      a
                jr      z, ffb_ex0          ; EX 0: nothing to check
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
                jp      c, ds_none          ; records < EX * 128: refused
ffb_ex0:
                call    fcb_dirloc          ; +25 := the entry's index
                ; date/time (§0.1 addendum, FAT12 dir-entry layout):
                ; FCB+20/21 := dirent+24/25 (date), FCB+22/23 := dirent+22/23 (time)
                ; -- a word swap vs. the dirent's time-then-date order, not a 4-byte copy.
                ld      de, 22
                add     hl, de              ; HL -> dirent+22 (time word)
                push    hl
                push    ix
                pop     hl
                add     hl, de
                ex      de, hl              ; DE -> FCB+22
                pop     hl
                call    ldi2                ; +22/23 := the time; HL -> dirent+24 (date word)
                dec     de
                dec     de
                dec     de
                dec     de                  ; DE -> FCB+20
                call    ldi2                ; +20/21 := the date (BC is free: hfr_copy reloads it)
                ; +15 record count = ceil(size/128), capped at 128 ($80). Computed as
                ; (size + 127) >> 7 with every carry (any high bit) capping: 0 -> 0, $4000 -> $80,
                ; $4001 / $7F81 / $FF81 / >= 64 KB -> $80, as the CF-3300 does. B / DE are
                ; reloaded below (`ld bc,16`, `ex de,hl`).
                ld      hl, FAT_FILESIZE
                call    rec_cnt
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
; read, FAT_DIRSEC = it; rs_mbuf skips the read when FAT_MBUF holds it, DIR_TAG); Cy = past the
; root, or the read failed. Clobbers A, BC, DE.
fr_entry:
                push    hl
                ld      b, 4
fre_shr:
                call    hl_shr1
                djnz    fre_shr             ; HL = the sector within the root
                ex      de, hl              ; DE = the sector within the root (the bound
                ld      hl, (FAT_FIRSTROOT) ; is FAT_FIRSTDATA)
                add     hl, de
                ex      de, hl              ; DE = the sector
                call    dir_rd
                jp      c, sh_no            ; pop hl / scf / ret (disk/kernel-sysstmt.asm; out of jr reach)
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
; dir_rd -- root-directory sector DE into FAT_MBUF (skipped when it holds it: DIR_TAG), FAT_DIRSEC := it.
; Cy = past the root (sector >= FAT_FIRSTDATA; FAT_DIRSEC kept), or the read failed. fat_find's and fr_entry's.
dir_rd:
                ld      hl, (FAT_FIRSTDATA)
                scf
                sbc     hl, de
                ret     c
                ld      (FAT_DIRSEC), de
                jp      rs_mbuf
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
wrabs_body:
                scf                         ; Cy=1 = write direction (MSX2 TH DSKIO)
abs_go:
                push    de                  ; the sector, handed back as on the CF-3300
                ld      b, h                ; B := sector count (dskio's own count param)
                push    bc                  ; preserve original count across the dskio call
                call    abs_drv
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
                ; Evidence: evidence/XE2_ign_stock.out.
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
