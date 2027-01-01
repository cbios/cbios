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
; names of BASIC statements (fb_fname, nm_take), the canonical-address
; jump veneers for several BDOS entries (k_4775, k_4788, k_4793 ...), and the
; page-3 slot-bridge templates (br2_tmpl).
; The FAT chain, directory and allocation primitives themselves are shared with
; the main ROM and come in as basic/*.inc bodies included from kernel.asm.
; CLEAN-ROOM: every constant, address and algorithm here traces to a public source
; or a black-box oracle probe; nothing is derived from disassembly. See zerobas's disk/PROVENANCE.md.

; --- BDOS WRITE calls (disk/PROVENANCE.md §BDOS interface, §FAT12 write-back) -

bsw_err:                                    ; BDOS SEQWRITE's failure (kernel-dirsearch.asm): A = $FF
                ld      a, $FF
                ret
; dsk_phyd -- DSKI$'s (Cy = 0) or DSKO$'s (Cy = 1) sector DE of drive C, through H.PHYD as on the references, so an
; extension that takes the hook has these two as well. HL, BC and A as they pass them.
dsk_phyd:
                push    af
                push    de
                ; dsk_phyd's drive C: Bad drive name when there is none such, else selected (B: asks for its disk).
                ld      e, c
                call    hkd_drvb
                call    dsel_bdos           ; DSKIO moves the sector, past fat_mount
                call    img_st              ; a FAT waits to be written: no look, the buffer holds DSKO$'s sector
                ccf
                call    c, drv_aged         ; another disk by now? Then its layout first: no disk and one without a format end here
                call    c, fat_mount
                jr      c, hkd_chk
                pop     de
                ld      bc, $0100
                call    med_c
                pop     af
                ld      a, (DSK_CURDRV)
                ld      hl, (DSKBUF_PTR)
                call    HPHYD
; hkd_xfr -- after DSKI$'s or DSKO$'s transfer, CF = failed: no error by itself, whatever went wrong (no such
; sector, a wrong checksum, a protected disk), as on the original machines. Only a disk that cannot be read at
; all is one: the FAT's first sector is tried, into the data buffer, as the program's own is not to change.
hkd_xfr:
                ret     nc
                ld      de, 1
                call    rs_dbuf
hkd_chk:                                    ; after the sector I/O: CF = failed
                ld      a, (DISKOP_ERR)     ; the mapped code (70 offline, 69 I/O, ...)
                ret     nc
hkd_raise:
                jp      hk_err_exit
; --- MSX-DOS-1 kernel LOGIN entry: $504E (disk/docs/bdos/LOGIN.md, Kernel entry) ---
; The relocated kernel CALLs this page-1 entry while processing BDOS LOGIN ($18), for the
; online-drive bitmap. Body = login_body.
; CLEAN-ROOM: published LOGIN online-drive-bitmap contract (map.grauw.nl) +
; our own DRVCNT cell; no stock routine internals decoded.
hdl_oom:                                    ; the file does not fit
                ld      a,7                 ; Out of memory
                jp      hk_err_exit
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
                ; Evidence: evidence/bdosregs_probe.py@75c35e018.
                or      a                   ; Cy=0 = read
                jr      abs_go
; dta_put_cnt -- dta_put, then RDBLK_CNT := RDBLK_CNT - 1.
; Evidence: evidence/AE_dc_padwatch.out.
dta_put_cnt:
                call    dta_put             ; a page-1 DTA under MSX-DOS too
                ld      hl, (RDBLK_CNT)
                dec     hl
                ld      (RDBLK_CNT), hl
                ret
                ds      $46C8 - $, $00      ; pad up to the $46C8 entry
                ret                         ; $46C8: a COMMAND.COM-load kernel entry, no body: returns at once
; k47b2_init -- the transfer loop's cells: HL = the records asked for, the DTA from DOS_DTAPTR, none delivered yet.
; Clobbers HL.
k47b2_init:
                ld      (RDBLK_REQ), hl
                call    dta_from_dos        ; RDBLK_DST is BDOS_DTA
                ld      hl, 0
                ld      (RDBLK_DONE), hl
                ret
k_65536:        db      $45,$65,$53,$60,0,0,0,0     ; 65536 as a double
; bb_dskrst -- $F37D's DSKRST ($0D): imf_clean's write-back, drive A, the DTA cells := $0080, as the CF-3300's
; DSKRST; A = 0.
; Evidence: evidence/AE_dc_padwatch.out.
bb_dskrst:
                call    imf_clean
                xor     a
                ld      (CURDRV_CELL), a    ; drive A
                ld      hl, DTA_DEFAULT
                jp      dta_set             ; keeps A = 0 and the `xor a`'s flags
; k56_sp -- k5604_body's answer for a name that starts with a space: B = C = 0, Cy, Z.
k56_sp:
                ld      bc, 0
                scf                         ; Z from the compare, Cy
                ret
; fcb_next -- the FCB's record + 1: CR counts modulo 128, its carry goes into EX, +12 and +14 (a device's counts on past any
; disk's size: evidence/seqpos_probe.out, NUL). IX = the FCB. Clobbers A.
fcb_next:
                ld      a, (ix+32)
                inc     a
                and     $7F
                ld      (ix+32), a
                ret     nz
                inc     (ix+12)
                ret     nz
                inc     (ix+14)
                ret
rnp_ovf:
                ld      a, 6
                jp      hdg_raise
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
; fmt_buf: HL := IX + FMT_BUF.
fmt_buf:
                push    ix
                pop     hl
                ld      bc, FMT_BUF
                add     hl, bc
                ret

                ds      $4720 - $, $00      ; pad up to the canonical entry
k_4720:                                     ; $4720: BDOS $30 WRABS canonical entry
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
                jp      c, abs_err
                inc     a                   ; A = $FF: DISKVE's handler answered Ignore
                jp      z, abs_ign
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
; hkd_byt -- BASIC's GETBYT: A = E = the number at HL.
hkd_byt:
                ld      ix,$521C
                jp      hkd_calbas
; yr_len -- DE := the days in year 1980 + C (365, 366 when C mod 4 = 0); CF = 0, A = C and 3.
yr_len:
                ld      de, 365
                ld      a, c
                and     3
                ret     nz
                inc     de
                ret
; ms_node -- H.NODE: the default drive, 0. Contract: disk/docs/hooks/H.NODE.md.
ms_node:
                call    ram_ours
                xor     a
                ret
; rec_cnt -- A := the records of the first extent of a file whose 4-byte size is at HL: ceil(size / 128), at most 128
; (SFIRST's +15: evidence/srchfcb_ref.out: 512 bytes -> 4, 300 -> 3). Clobbers DE, HL.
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
; a0_ix -- IX = FCB #0 (dout_slot0), channel #0's FCB (ASCII LOAD / MERGE / SAVE ,A).
; Clobbers A, DE, HL.
a0_ix:
                call    dout_slot0
hl_ix:                                      ; IX := HL
                push    hl
                pop     ix
                ret

; --- FAT12 layer (disk/PROVENANCE.md §FAT12 layer) -------------------------
; FAT12 on top of the DSKIO sector reader (Microsoft FAT specification, BPB/FAT/directory;
; ECMA-107 geometry). Assumes 512-byte sectors (validated at mount); the BPB supplies every
; other geometry value, so the same code serves any FAT12 image it describes.

FAR_PART        defl    4
                include "far.asm"
                ds      $4775 - $, $00
k_4775:         jp      wrseq_rd            ; $4775: BDOS $14 SEQREAD (measured)
; fdc_read_phys -- one physical sector to the buffer HL; fdc_phys the same, or from it, with the
; WD2793 command in B (CMD_READ / CMD_WRITE, single record), whose bit 0 is the mark of the second attempt.
;   in:  D = track, E = side (0/1), C = sector (1..9), IY = the register base (dskio_route), IX = the frame
;   out: Cy = 0 ok; Cy = 1 error, A = DSKIO error code. HL kept
; Selects drive A + side + motor, seeks and moves the sector, retrying once via a restore if the first attempt fails
; (a stale Track register). A drive that is not ready ends a write at once; a read finds out from its own command.
; $4775 is an entry MSX-DOS calls; the pad before it runs as NOPs into k_477D, so it stays empty.
; choice — CHOICE, the format menu. Contract: disk/docs/bios/CHOICE.md. The text is choice_txt
; (kernel-date.asm), the CF-3300's as a program is handed it (oracle): 82 bytes, CR LF first,
; ",double track" with no space, CR LF CR LF last.
choice:
                ld      hl, choice_txt
                ret
                ds      $477D - $, $00      ; pad up to the $477D entry
k_477D:
                jr      wrseq_body          ; $477D: BDOS $15 WRSEQ canonical entry
; fmt_ask -- the text at HL, then a key; fmt_key the key alone: A = it, Z for Ctrl-C.
fmt_ask:
                call    fmt_pr
fmt_key:
                call    key_fresh
                cp      3
                ret
                ds      $4788 - $, $00      ; pad up to the $4788 entry
k_4788:         jp      rdrnd_body          ; $4788: BDOS $21 RDRND canonical entry
; imf_clean -- the disk system's reset write-back, for DSKRST ($509F into $50A9), the warm start's $50A9 and
; bb_dskrst: img_both (the held WRSEQ sector, then the dirty FAT image of each drive, marked clean before its write). A failed
; write is DISKVE's under MSX-DOS; an Abort there comes back through $50A9 at the warm start with nothing left to
; write, so it is asked once, as on the CF-3300 (evidence/AE_wpabort.out). Out: A = $FF (w50a9_stub's $F346
; value). BC kept; trashes F, DE, HL.
imf_clean:
                push    bc
                call    img_both
                pop     bc
                ld      a, $FF
                ret
                ds      $4793 - $, $00      ; pad up to the $4793 entry
k_4793:         jp      wrrnd_body          ; $4793: BDOS $22 WRRND canonical entry
; key_fresh -- the key of FORMAT's questions -> A, no echo (the swap prompt's is key_new): a key the console already holds
; (MSX-DOS: any output takes a waiting key into the hold), else the keyboard buffer is emptied (KILBUF) and the next
; key typed is it, as on both references: an earlier key does not say "the diskette is in".
; Keeps BC, DE, HL. Evidence: evidence/phydrv.out, evidence/AE_fmtkeys.out.
key_fresh:
                call    hold_get
                ret     z
                call    bios_in
                call    $0156               ; KILBUF
; innoe_hold (below) jumps in here.
dirio_chget:
                call    $009F               ; CHGET: A := char (no echo, DIRIO contract)
; the shared exit of the console bodies: page the BIOS back out, keep A.
dirioin_done:
; page 0 back from bios_in's frame, the caller's HL under it. AF, BC, DE kept.
; Evidence: evidence/hole477_probe.py.
                pop     hl                  ; H = the caller's $A8
                push    af
                push    bc
                push    de
                ld      a, h
                call    br_p0out_tmpl
                pop     de
                pop     bc
                pop     af
                ei
                pop     hl
                ret
                ds      $47B2 - $, $00      ; pad up to the $47B2 entry
k_47B2:         jp      k47b2_body          ; $47B2: COMMAND.COM-load kernel veneer
; hkn_up: upcase A. Six bytes of our own rather than a call-back for one
; character -- own-design.
hkn_up:
                cp      'a'
                ret     c
                cp      'z' + 1
                ret     nc
                sub     32
                ret
; --- $26 WRBLK canonical entry $47BE (disk/docs/bdos/WRBLK.md, Kernel entry) ---
; $47BE is the kernel's fixed WRBLK dispatch address (its RAM table is not ours to change),
; so only this veneer may sit there.
                ds      $47BE - $, $00      ; pad up to the $47BE entry
k_47BE:         jp      wrblk_body          ; $47BE: BDOS $26 WRBLK canonical entry
; drv_1 -- drv_ff's twin (disk/kernel-console.asm) for the calls that read or write a record (fcb_ix): A = 1.
drv_1:
                call    drv_chk
                ret     nc
                pop     hl
drv_one:
                pop     hl
                ld      a, 1
                ret
set_c28:
                ld      (ix+28), l
                ld      (ix+29), h
                ret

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
; fdc_xfer -- issue Type II command A (CMD_READ / CMD_WRITE) and move its 512 bytes at HL, through the transfer
; block: run here (IY = FDC_STATUS, the registers in page 1) or as its copy at XFER (IY = FDC_STATUS + $4000;
; dskio_route chose). Then the command's end and its status: a write-protected disk answers A = 0 first; Lost Data
; under a window re-issues; else fwd_nowin's code. Out Cy = 0, A = 0 clean; Cy = 1, A = the DSKIO
; code. Keeps BC, DE and HL (the sector, the track and the buffer a retry needs). Windows only from this ROM: with the slots switched an
; interrupt's slot restore would undo them.
fdc_xfer:
                push    bc
                push    de
                ld      b, a
                ld      a, c
                ld      (FDC_SECTOR), a     ; C = the sector
                res     1, (ix+DF_IFF)      ; no re-issue yet
                ld      a, b
fx_issue:
                ld      (FDC_STATUS), a     ; the command
                push    hl
                push    af
                ld      b, a                ; xb_go's direction
                ld      c, 0                ; C <> 0: windows
                ld      a, (ix+DF_IFF)
                or      a
                jr      z, fx_go            ; a masked caller
                in      a, ($A8)            ; primary slot register: page 0 in bits 1-0
                and     3
                jr      nz, fx_go           ; page 0 not the BIOS -- MSX-DOS: masked
                dec     c                   ; 255 looks before the first window
fx_go:
                push    iy
                pop     de
                bit     7, d
                jr      nz, fx_ram
                ld      d, 1                ; D = the windows: one
                ld      a, ($002D)          ; the generation: with C not 0 page 0 is the BIOS
                or      a
                jr      nz, fx_rom
                dec     d                   ; an MSX1: 256
                bit     1, (ix+DF_IFF)
                jr      z, fx_rom
                ld      d, FDC_REWIN        ; the second time
fx_rom:
                call    xb_go               ; from this ROM
                jr      fx_end

; --- FDC: Type II transfers wait for their first DRQ with interrupt windows ---
; (WD2793 DS: DRQ per byte, a Lost Data status bit when a byte is not taken in time;
; disk/PROVENANCE.md §FDC.) The rotational wait before a sector's first byte is most of a
; disk command's time. When the caller had interrupts on (DF_IFF not 0) and windowed tries
; remain, the wait lets a pending interrupt in, first after 4.4 ms (xb_go): the next sector of a run has come by then.
; An interrupt landing as the first DRQ arrives can cost a byte (Lost Data); that attempt is re-issued once
; (fdc_xfer). The sector comes a turn of the disk later, 200 ms: the windows end well before that, after FDC_REWIN.
; Between the sectors of one transfer the interrupts stay off (fdc_io_done).
; A masked caller (the MSX-DOS boot) never opens a window, and neither does MSX-DOS itself
; (page 0 is RAM there, not the BIOS).

fx_ram:
                call    XFER                ; through the page-2 window
fx_end:
                call    fdc_wr_loop         ; the command's end
                pop     af
                pop     hl                  ; the buffer again
                ld      c, a                ; C = the command
                ld      a, (FDC_STATUS)
                bit     5, c                ; a write: write protect / write fault first
                jr      z, fx_errs
                bit     6, a                ; ST_WP
                jr      z, fx_errs
                xor     a                   ; A = 0: write protected
                jr      fwn_e               ; Cy = 1
; ed_msg -- prints the string after the call, up to its '$' (as STROUT, the printer echo too), and returns past it. Keeps BC, DE, HL; Cy = 0.
ed_msg:
                ex      (sp), hl
                push    de
                ex      de, hl
                call    rp_rom              ; (disk/driver.asm)
                ex      de, hl              ; past the '$'
                pop     de
                ex      (sp), hl
                ret
; g_x -- the driver's cells and our RAM's copy of them change places. Clobbers AF, BC, DE, HL.
g_x:
                call    g_adr
                ld      de, MOTOR_CNT
                ld      b, G_CELLS
gx_lp:
                ld      a, (de)
                ld      c, (hl)
                ld      (hl), a
                ld      a, c
                ld      (de), a
                inc     hl
                inc     de
                djnz    gx_lp
                ret
fx_errs:
                and     ST_NOTRDY + ST_RNF + ST_CRC + ST_LOST
                jr      z, fx_out           ; A = 0, Cy = 0
                ld      b, a                ; the error bits
                ; LOST DATA under a window: re-issue the command (C), once, with HL
                ; the buffer again; anything else decodes below.
                and     ST_LOST
                jr      z, fwd_nowin
                ld      a, (ix+DF_IFF)
                dec     a
                jr      nz, fwd_nowin       ; a masked caller, or re-issued before
                ld      (ix+DF_IFF), 3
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
                rrca                    ; 4: CRC / data error
                bit     3, b            ; ST_CRC
                jr      nz, fwn_e
                ld      a, 12           ; lost data / other
fwn_e:
                scf
fx_out:
                pop     de
                pop     bc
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

                call    din_held
                ld      (hl), 0
                call    hl_3
                ld      (hl), 255           ; +6 at the last index: the first fetch fills
                                            ; (a failed read stays pending; a fetch at
                                            ; 255 retries the fill)
; din_peek -- A = the row's next byte, NOT consumed, CF clear; CF set when there
; is none (Z = the end, NZ = a failed read, A = its code) or it is a Ctrl-Z (Z; it stays
; held, so a second read still meets it). IX = the row (kept). Out HL = the held byte's cell (block+3), so a caller consumes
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
; basent_resume -- init's BASENT branch (init.asm, just before boot_disk). In: HL = the mark (basent_pending).
; 'B','S' (from MSX-DOS): the mark becomes DOS_SIG again.
; 'B','T' (a boot loader's fallback): MSX-DOS never ran, so the mark is cleared --
; first, so a reset during the question boots normally -- and the date is asked,
; unless the disk has an AUTOEXEC.BAS.
; 'B','B' (a running program): no date; the mark stays until hrunc_tail
; skips AUTOEXEC.BAS and clears it.
basent_resume:
                ld      a, h
                cp      'B'                 ; from a running program --
                ret     z                   ; the mark stays for hrunc_tail; no date
                ld      hl, BASENT_REQ
                ld      (hl), low DOS_SIG
                cp      high DOS_SIG
                ret     z                   ; from MSX-DOS: on to BASIC
                ld      (hl), 0
                ; --- intentional fall-through to boot_date ---
boot_date:
                ; Not when the disk has an AUTOEXEC.BAS, of any size (a 0-byte one too):
                ; both references then start BASIC without asking (and run it).
                ; Evidence: evidence/disklook.py@75c35e018.
                call    auto_find           ; CF = 0: found
                ret     nc
bd_ask_date:                                ; an empty drive enters here (no AUTOEXEC.BAS to look for)
                ld      a, (CLK_FOUND)
                or      a
                ret     nz                  ; the clock has the date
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
                inc     a                   ; 1 = scan at the next interrupt
                ld      (BD_SCNCNT), a
                ld      a, 12
                call    CHPUT               ; CHR$(12): cleared, the cursor home, the mode kept
                ld      hl, bd_prompt
bd_ask:
                call    hke_pr
                call    bd_ord              ; A = 0, 16 or 32; HL is behind the question, at the first of the three orders,
                add     a, l                ; which stand 16 bytes apart in one 256-byte page
                ld      l, a
                call    hke_pr
                ei                          ; the keyboard interrupt feeds the line
                ; The line is read with MSX-DOS's line editor, as on the references: cursor left erases, ESC starts
                ; afresh. Evidence: evidence/datedit_probe.out.
                call    dnb_line
                call    bd_parse
                ld      hl, bd_invalid      ; runs on into the question
                jr      c, bd_ask
; stored, or RETURN alone: the date stays
                di                          ; INIT runs masked (the slot scan's DI)
                ret


; (din_fetch: disk/pageenv.asm; rr_at_size: kernel-errtext.asm)


; The date question at start-up. Booting a disk whose boot code cannot open MSXDOS.SYS (it then jumps to $4022) asks the date before BASIC starts;
; MSX-DOS's own `BASIC` (also $4022) does not. The question stands on a cleared screen, the typed text right after the
; colon; RETURN alone keeps the date; a date is set and BASIC starts; anything else prints `Invalid date` on its own
; line and asks again.
; The order of the three numbers is the machine's, not the disk ROM's: the BIOS's $002B names it. The day and the month
; have one or two digits, the year one, two (80-99 = 19xx, 00-79 = 20xx) or four. `-`, `/` or `.` stands between them,
; both times the same one. With the year last it may be left out: any other character ends the date, and it is this
; year's. What stands behind the third number does not count. The month lengths and leap years are sdate_body's.
; Evidence: evidence/dateorder_probe.out.
; It runs in disk INIT, inside main's slot scan, before BASIC has started. The line comes from the disk ROM's own
; editor, MSX-DOS's function $0A (dnb_line).
IDBYT1          equ     $002B   ; MSX BIOS ROM: bits 6-4 = the date's order: 0 year first, 1 month first, 2 day first
BIOS_INITXT     equ     $006C   ; MSX2 TH BIOS: SCREEN 0 (TEXT1), cleared, cursor home
BD_LINL40       equ     $F3AE   ; MSX2 TH work area: LINL40, SCREEN 0's width (1 B)
BD_SCNCNT       equ     $F3F6   ; MSX work area: SCNCNT, the key-scan countdown (1 B)
BD_LINE         equ     FAT_MBUF + 2        ; dnb_line's line, CR LF after it (127 bytes)


; bd_parse -- BD_LINE (CR-terminated) as a date in the machine's order; it is stored by sdate_body.
; In: CF = 0 (dnb_line). Out: CF = 0 stored or an empty line, 1 not a date (DATE_DAYS untouched).
bd_parse:
                ld      hl, BD_LINE - 1     ; the count: dnb_line's is 2 more (CR, LF), and the next question recalls this line
                dec     (hl)
                dec     (hl)
                ret     z                   ; an empty line
                inc     hl
                ex      de, hl
                call    bd_ord
                call    bd_num              ; the first: the year when that is first
                ret     c
                push    hl                  ; [the first]
                call    bd_sep
                jr      c, bp_first
                ld      iyl, a              ; IYL = the separator
                call    bd_two              ; a month or a day
                jr      c, bp_first
                push    hl                  ; [the second]
                call    bd_sep
                cp      iyl
                jr      nz, bp_short
                call    bd_ord
                ccf
                call    bd_num              ; the third: the year when that is last
                jr      bp_order
bp_short:
                call    bd_ord              ; the date ends here: right with the year last
                call    nc, gdate_core      ; CF = 0, HL = the year of the date kept so far
bp_order:
                pop     bc                  ; C = the second
bp_first:
                pop     de                  ; E = the first
                ret     c
                call    bd_ord
                jr      nc, bp_day
                ex      de, hl              ; the year was first, the day third
bp_day:
                ld      d, c                ; the month second, E = the day
                jr      nz, bp_set
                ld      d, e                ; the month first
                ld      e, c
bp_set:
                call    sdate_body          ; A = 0 stored / $FF not a date
                rlca
                ret
dke_file:       db      "File ", 0          ; hk_errp's prefix for 64..65
; bd_ord -- the order of a date on this machine: A = 0, CF = 1 the year first; 16, Z the month; 32 the day. The rest is kept.
bd_ord:
                ld      a, (IDBYT1)
                and     $30
                cp      $10
                ret
; bd_num -- a number at DE: with CF = 1 a year of one, two or four digits, else a day or a month (bd_two).
; Out: CF = 1 it is not there; else HL = it, DE past it. Trashes A, BC.
bd_num:
                jr      nc, bd_two
                call    bd_two
                ret     c
                call    bd_dig
                jp      nc, bd_dig          ; after a third digit there has to be a fourth
                ld      a, l
                ld      bc, 1900
                cp      80
                jr      nc, bn_add          ; 80..99: 19xx
                ld      c, low 2000         ; 00..79: 20xx (B = 7 for 1900 and 2000 both)
bn_add:
                add     hl, bc
                ret
; init_dev -- INIT: our drives counted (drv_find), DRVTBL and DRVINT emptied behind our entry, and DEVICE = 1, as the
; references: a later disk ROM adds its drives, puts the H.TIMI it finds at DRVINT + 3 * DEVICE and counts DEVICE up.
; Each one takes bytes below HIMEM, 50 on the references (8 of its own and a DPB per drive) and 62 for this ROM as the
; later one (guest.asm): $F119-$F194 has room for two.
; Evidence: evidence/fardrive_calls.out. Out: HL = 0.
init_dev:
                call    drv_find
                ld      hl, DRVTBL_S + 2
                xor     a
                ld      bc, 17
                call    fill
                inc     a
                ld      (DEVICE), a
hl_zero:
                ld      hl, 0
                ret
; dsel_img -- the drive this operation named, selected (the swap prompt when it is the other one, MSX-DOS too);
; Cy = the FAT image is loaded and valid (IMG_ST bit 0).
dsel_img:
                ld      a, (DK_FCB_DRV)
                call    dsel_bdos
                call    img_st
                rra
                rra
                ret
; bd_two -- the same for one or two digits
bd_two:
                ld      hl, 0
                call    bd_dig
                ret     c                   ; no digit
                call    bd_dig
                or      a
                ret
; ms_blk -- HL = the block of file A, by BASIC's own lookup ($6A6D: H.GETP). Past MAXFILES is Bad file number (52), a closed one
; File not open (59).
ms_blk:
                ld      hl,MAXFIL
                cp      (hl)
                jr      z,msb_ok
                ld      e,52                ; Bad file number
                jr      nc,msb_err
msb_ok:
                ld      ix,$6A6D
                call    hkd_calbas
                ld      a,(hl)
                or      a
                ret     nz
                ld      e,59                ; File not open
msb_err:
                ld      a,e
                jr      err_exit_x

; wzp_grow -- WRBLK with HL = 0 to a size past the old one (wrblk_zero_path,
; disk/kernel.asm) grows the chain to ceil(size / cluster bytes) clusters, as
; the VG-8020 + NMS 1200 and the CF-3300 do: BC := (size - 1) >> 9, the sector holding the last
; byte, and wzg_pos (disk/pageenv.asm) walks there, extending. Size > the old one >= 0, so
; size - 1 does not wrap. (wrblk_body has refused a size of 16 MB or more.)
;   in: WRBLK_MULACC = the new size; IX = the FCB, the disk mounted (mnt_if)
;   out: Cy = 1 disk full / I/O (the caller's `jp c, wrblk_full`)
wzp_grow:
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
                push    bc
                call    wrblk_size_set      ; they fit: the FCB's size
                pop     bc
; wzg_pos -- wzp_grow's tail. In BC = the sector-in-file of the new
; size's last byte. The walk to it is the record path's own (wrblk_position_sec -> wrblk_seek /
; the empty file's head walk -> wrblk_read_or_extend_sector -> wroe_ext): it allocates the
; clusters the chain lacks, the first one into the FCB's +26, in the FAT image (img_flush writes
; it at the call's end, rrnd_finish). WRBLK_REC := 0 and WRBLK_CNT := $FFFF are wroe_read's
; "this pass writes whole sectors" -- so no data sector is READ on the way, and none is written
; (the new clusters keep whatever the disk held, as the references' do). Out Cy = 1 disk full / I/O.
wzg_pos:
                ld      hl, 0
                ld      (WRBLK_REC), hl     ; on a sector boundary
                dec     hl
                ld      (WRBLK_CNT), hl     ; >= 512 bytes "to write"
; wrblk_position_sec: position (or extend) the file's iterator at sector-in-file BC, which the caller computes from the
; byte offset WRBLK_REC. The cursor (WRBLK_CURSEC, $FFFF = none yet) persists across the sectors of one wrblk_body call;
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
                ld      hl, (WRBLK_CURSEC)
                ld      (WRBLK_CURSEC), bc  ; the target becomes the cursor
                inc     hl
                ld      a, h
                or      l
                jp      z, wpe_fresh        ; none yet
                dec     hl
                ; --- cursor valid: incremental path, no walk from the head -----
                ld      a, c
                sub     l
                ld      c, a
                ld      a, b
                sbc     a, h
                ld      b, a                ; BC = target - cursor (>= 0: WRBLK_REC never decreases)
                or      c
                ret     z                   ; already there: no I/O, Cy = 0 from `or c`
                jp      wpe_walk            ; walk BC sectors on
; --- fb_fname: a statement's file-name argument ---------------------------------------------------------------------
; in   HL = the text at the expression (a statement hook's entry). BASIC's own name routine ($6A0E) evaluates it, finds the device
;      (H.PARD and H.NODE, H.POSD for a `*`) and leaves the eleven characters in FILNAM; it raises 13 and 56 itself.
; out  DISK_FCB_DRV / DISK_FCB_NAME, FILNAM = the name, a `*` as `?`s; HL = the text past the expression. 56 / 62 raised.
; Evidence: disk/docs/overview/basic-hooks.md.
fb_fname:
                call    fb_name
                jp      nc, fb_keep         ; FILNAM too
fbf_bad:
                ld      a, 56               ; Bad file name
fbf_raise:
err_exit_x:
                jp      hk_err_exit
; fb_name -- the name at HL into DISK_FCB_NAME. Out: CF = it begins with a blank.
fb_name:
                ld      ix, $6A0E
                call    hkd_calbas          ; D = the device, a drive up to 8
                ld      a, d
                cp      9
                jp      nc, fbp_baddrv      ; BASIC's own (`CAS:`, `LPT:`), a cartridge's
                push    hl
                call    nm_take
                pop     hl
f83_done:                                   ; CF = the name in DISK_FCB_NAME begins with a blank
                ld      a, (DISK_FCB_NAME)
is_blank:
                sub     ' '
                sub     1
                ret
; cpy_up11 -- copy the 11-byte 8.3 name (HL) to DE, upper-cased: what reaches the
; disk is upper case on the CF-3300 (measured as a black box). The second half of a kanji stays as it is: a byte in one of
; KANJ_TAB's two ranges is a first half. Leaves HL / DE past the 11 bytes, as `ld bc,11 / ldir` would.
; Cy: a field ends in a first half; no file has such a name. Clobbers A, BC.
; Evidence: probes/basic/answers/kanjinames.msx2p.out.
cpy_up11:
                ld      bc, 11 * 256 + 255
cu11_lp:
                ld      a, (hl)
                call    k56_chk             ; a control character or a separator
                ret     c
                call    toupper
                ld      (de), a
                inc     hl
                inc     de
                ; Cy: A is the first half of a kanji. Clobbers F.
                push    hl
                ld      hl, KANJ_TAB
                call    k1_range
                call    nc, k1_range
                pop     hl
                jr      nc, cu11_n
                dec     b
                ret     z                   ; no place for the second half: no name (Cy is still set)
                ld      a, b
                cp      3
                scf
                ret     z                   ; the same before the extension
                ldi                         ; (C stays above 0, so B is kept)
cu11_n:
                djnz    cu11_lp
                or      a
                ret
; rh_init: INIT (disk/init.asm's init_p2), A = 0: no WRSEQ sector held, no MSX-DOS 2 kernel, no kanji. Keeps A (the 0 is still
; needed after the call); clobbers BC, DE, HL.
rh_init:
                ld      (DBUF_HELD), a
                ld      hl, KANJ_TAB
                ld      bc, 4               ; KANJ_TAB and DOSVER
                jp      fill
; get_rr: HL := the FCB copy's random record r0 / r1 (+33 / +34). Flags kept.
get_rr:
                ld      l, (ix+33)
                ld      h, (ix+34)
                ret
; nm_take -- the drive A and FILNAM's name into DISK_FCB_NAME. In each field a `*` becomes `?`s up to the field's end; a character that
; is not allowed, or one behind a blank, is Bad file name.
nm_take:
                ld      hl, FILNAM
                ld      de, DISK_FCB_NAME - 1
                ld      (de), a
                ld      (DK_FCB_DRV), a     ; the mount's
                inc     de
                call    ldir_11
                ld      hl, DISK_FCB_NAME
                ld      b, 8
                call    nm_field
                ld      b, 3
nm_field:
                ld      c, b                ; no blank before the first one
nmf_lp:
                ld      a, (hl)
                ; may the character A = (HL) follow C in a field of a name? Cy = no: f83_chk refuses it, or C is a
                ; blank and A is not. A, BC, DE, HL kept.
                call    f83_chk
                jr      c, f83_char_x
                cp      ' '
                jr      z, f83_char_x                   ; NC
                ld      a, c
                call    is_blank            ; Cy = C is a blank
                ld      a, (hl)
f83_char_x:
                jp      c, fbf_bad
                cp      '*'
                jr      z, nmf_star
                ld      c, a
                inc     hl
                djnz    nmf_lp
                ret
nmf_star:
                ld      (hl), '?'
                inc     hl
                djnz    nmf_star
                ret
; hkd_dse -- hkd_ds, and the statement has to end behind it: DSKO$ writes nothing otherwise.
hkd_dse:
                call    hkd_ds              ; (falls through)
; hkd_end -- the statement has to end at HL (blanks skipped), else Syntax error: GET, PUT and DSKO$ look before
; they do anything, as on the CF-3300 (evidence/before_error_disk.out). out A = 0 or `:`, Z. Keeps BC and DE.
hkd_end:
                call    at_end
                ret     z
                jp      hsy_syn
boot_back:
                ld      hl, 0
                ld      (BASENT_REQ), hl
; page0_ram_out -- the BIOS back in page 0. Where the RAM has a primary slot of its own, page 0's subslot there stays the RAM's, as on
; the references after a disk's boot code: a program that puts that slot in page 0 by itself finds the RAM. Clobbers A..L.
; Evidence: evidence/subslot_ref.out.
page0_ram_out:
                jp      br_mainin_tmpl
; drv_pfx -- HL at "X:": Z, A = the drive (1 on, or 0 for `@:`, the default drive), HL past it; "::" raises 56, one past the last
; drive 62. Else NZ, A = (HL+1), cp ':'.
drv_pfx:
                inc     hl
                ld      a,(hl)
                dec     hl
                cp      ':'
                ret     nz
                cp      (hl)
                jp      z,fbf_bad
                call    ram_chr
                and     $DF
                sub     '@'
                push    hl
                ld      hl,DRVCNT
                scf
                sbc     a,(hl)              ; Cy: not past the last drive
                jp      nc,fbp_baddrv
                adc     a,(hl)              ; the drive again
                pop     hl
                inc     hl
                inc     hl
                cp      a
                ret
; has_q -- Z: there is a `?` in the eleven characters behind HL. Clobbers AF, BC, HL.
has_q:
                inc     hl
                ld      bc, 11
                ld      a, '?'
                cpir
                ret
; ms_dget -- H.DGET, GET / PUT. Contract: disk/docs/hooks/H.DGET.md. The verb, bit 7 of slot 2 (set for PUT), is
; kept on the stack until the transfer. `,n` is read with FRMEVL, then rnd_parse's domain; none is the next record, LOC + 1; record 0
; is Illegal function call. DE = slot 4 on the way out.
ms_dget:
                ei
                ld      a,(hl)
                cp      4
                jp      nz,filo_mode        ; not a random file: Bad file mode (our BASIC has checked it, an original's has not)
                ld      iy,6
                call    chd_top             ; IX = past slot 2
                ld      a,(ix-1)
                push    af                  ; [the verb], for mdg_xfer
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
                or      h                   ; NZ: the text is not in page 0
mdg_nonum:
                ex      (sp),hl             ; [the text]; HL = the block
                push    af                  ; [NZ = a record number given]
                call    ms_row              ; IX = the row
                pop     af
                jr      z,mdg_go            ; none: the next record, LOC + 1, is where the row stands
                call    rnd_parse           ; DE:HL = the record number, 1 on
                ld      a,h
                or      l
                jr      nz,mdg_dec
                or      d
                or      e
                ld      a,5
                jp      z,hdg_raise         ; record 0: Illegal function call
                dec     de
mdg_dec:
                dec     hl
                call    set_rr              ; LOC := n - 1 now: a GET / PUT that fails leaves it there
                ld      (ix+35),e
                ld      (ix+36),d
mdg_go:
                                            ; (disk/kernel-chanrand.asm)
; mdg_xfer -- ms_dget's transfer (disk/fat.asm), through the kernel's block I/O as the CF-3300's Disk BASIC
; does it: the FCB's record size is the file's LEN since OPEN, its random record already n - 1 (ms_dget), the DTA :=
; the record (block+9), then one record by WRBLK (PUT, bit 7 of the verb set) or RDBLK (GET), which
; moves the random record to n: LOC. A refusal raises the pending disk error, else Disk full (PUT) or Input past end (GET: nothing
; at the record; a record that runs past the end comes back padded, as RDBLK pads it).
; Evidence: evidence/AE_basbdos_regs.out (record size 32, RR = n - 1, HL = 1).
mdg_xfer:
                call    dc_ok               ; nothing pending
                call    rnd_rec             ; HL = the record
                ld      (DOS_DTAPTR),hl
                push    ix
                pop     de
                ld      hl,5
                add     hl,sp
                ld      a,(hl)              ; the verb: [the text][slot 4][AF]
                ld      hl,1
                push    ix
                rla                         ; CF = PUT
                jp      nc,mdg_get
                call    wrblk_body          ; A = 0 written, 1 full, 2 I/O
                ld      c,66                ; Disk full
                jp      mdg_fin
; dio_own -- the file system is in this ROM too: any transfer invalidates the sequential-read data buffer's tag, and the
; transfer block goes to XFER for a buffer HL that starts below $8000 (the page-2 window opens).
dio_own:
                call    dbt_clr
                ld      a, h
                add     a, a
                jp      nc, xb_inst
                ret
wrrnd_body:
                call    dev_wr128           ; IX = kernel FCB-copy pointer, its drive (a device: answered there)
                call    rrnd_position       ; CR / EX: when the disk is full too
                jp      c, wrrnd_ext        ; past EOF: wrrnd_ext grows the file (WRBLK's machinery)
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
                ; wrrnd_extend: WRRND ($22) past-EOF file-size extension. Called by wrrnd_body right after the record's write_sector
                ; succeeds, before the CR side effect: grows the file's recorded size when a random-record write lands past the previous
                ; end of file.
                ;
                ; in:  IX = kernel FCB-copy pointer ($DA40); ix+16..19 = current size (LE), ix+33..34 = the record just written.
                ; out: ix+16..19 updated in place if the write extended the file; Cy = 0 (the directory entry is written at FCLOSE).
                ; Trashes AF/BC/DE/HL; IX preserved.
                ;
                ; newsize = max(oldsize, (record + 1) * 128), in 24 bits. Evidence: probes/basic/answers/fcbrandom.out.
                call    get_rr
                inc     hl                  ; the record behind the written one ...
                ld      c, h
                ld      h, l
                ld      l, 0
                srl     c
                rr      h
                rr      l                   ; ... x 128: C:HL = the size it asks for
                                            ; dout_write's own size := max(size, HL), then `xor a / ret`: A = 0, Cy = 0 on both exits
                ; The directory entry is not written here: the CF-3300 leaves it alone until FCLOSE (measured: FSIZE of an open file it
                ; grew by random writes answers the entry's old size), and FCLOSE writes the size from the FCB.
                call    msn_txt             ; DE = the old size
                ex      de, hl
                or      a
                sbc     hl, de
                ld      a, (ix+18)
                sbc     a, c                ; size - random record, 24 bits
                jr      nc, dwr_lof         ; the size already reaches it
                ld      (ix+16), e
                ld      (ix+17), d
                ld      (ix+18), c          ; size := the random record
dwr_lof:
                xor     a                   ; A = 0, CF = 0
                                            ; that is not a whole number of records)
wrrnd_ok:                                   ; (RDRND's and WRZER's success too)
                call    rr_rec
                ; +28..31 = the record's cluster and its index in the chain (record 199 of a
                ; 200-record file -> $198 / $18 on the CF-3300): rrnd_position left FAT_CURCLUS on the
                ; record's cluster; the index comes from the record's sector in the file (RR >> 2: four
                ; 128-byte records a sector), through wrblk_fcb_keep's cluster-cache tail.
                call    hl_shr1
                call    hl_shr1
                ld      (WRBLK_CURSEC), hl
                call    wfk_cache
wrrnd_zero:                                 ; (RDRND's success exit too)
                jp      fw_hl0              ; A = HL = 0, $F306 := 0, an `xor a`'s flags: rrnd_finish's own result for these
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
                call    df_word             ; +12 the first data sector; HL and DE exchanged behind it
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
df_word:
                ld      (hl), a             ; +17 the root's first sector
                inc     hl
                ld      (hl), 0
                inc     hl
                ex      de, hl              ; DE = the end; the FAT's address there is the kernel's
                ret                         ; Cy = 0

; dskchg: disk-change status inquiry ($4013)
; dskchg_body (disk/kernel-errtext.asm) answers it: on the CF-3300, B = 1 "unchanged" right after an
; access, B = 0 "unknown" after a few seconds with the DPB at HL refreshed; Cy = 0.
; (dskchg itself was a `jp dskchg_body` veneer; its callers jump there.)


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
                ; FOPEN refuses an extent the file lacks. With N = ceil(size / 128) records, extent EX (+12) opens when
                ; N >= EX * 128, as the CF-3300 (16256 bytes refused, 16257 opened at EX 1); a refusal answers as a miss
                ; (ds_none: A $FF, HL $00FF, Cy). +15 := the records in the extent, at most 128: evidence/seqpos_probe.out.
                push    hl
                ld      de, 28
                add     hl, de
                ld      a, (hl)             ; the size's low byte
                inc     hl
                call    hl_word             ; HL = size >> 8
                add     a, 127
                jr      nc, fxc_n
                inc     hl                  ; HL:A = size + 127
fxc_n:
                add     a, a
                adc     hl, hl              ; HL = N
                ld      a, l
                and     $7F
                ld      e, a
                add     hl, hl
                ld      a, h                ; A = N >> 7, E = N AND 127
                pop     hl
                cp      (ix+12)
                jp      c, ds_none          ; N < EX * 128: refused
                jr      z, fxc_rc           ; the file's last extent
                ld      e, 128
fxc_rc:
                ld      (ix+15), e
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
                call    ldi2                ; +20/21 := the date (BC is free: fcb16_de reloads it)
                ld      e, (hl)
                inc     hl
                ld      d, (hl)             ; DE = the first cluster
                inc     hl                  ; HL -> dirent+28, the size
                push    de
                ; +16..19 size mirror (4-byte LE)
                ex      de, hl              ; DE -> the size
                call    fcb16_de
                ; +24 devid: constant observed on the CF-3300 (§3 RC-1); +25 dirloc was
                ; filled by fcb_dirloc above, as the CF-3300 does.
                ld      (ix+24), $40
                ; +26/27 top cluster, +28/29 last cluster (fresh open: both = first)
                pop     hl
                call    set_hl_first        ; +26 / +27
                call    wzp_c28             ; +28/29 := it, +30/31 := 0, A = 0 (disk/pageenv.asm)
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
; --- conin_body - the $5445 CONIN canonical entry --------------------------
; Contract: disk/docs/bdos/CONIN.md. innoe_body's CHGET, then the echo via conout_body (E = the char, its
; ABI); the caller's E is popped back. BC / DE / HL kept.
; CLEAN-ROOM: published CONIN contract (map.grauw.nl) + our own CHGET/conout_body
; primitives; no oracle bytes.
; The read is innoe_body's: the same CHGET with the same paging.
conin_body:
                push    de                  ; DE alone: innoe_body keeps BC/DE/HL, conout_body BC/HL
                call    innoe_body          ; A := char, BIOS paged back out
                ld      e, a                ; echo: E = char (conout_body's ABI)
                ; CONIN's echo of E. A = the character, also for a TAB, after which CONOUT itself answers 0.
                call    conout_body
                ld      a, e
                pop     de
                ret
; own_ent -- our entry in DRVTBL: HL = it, DE = DRVINT's, C = the drives before ours. ent_of: the entry of slot A, 0 the
; first free one. Not there: DE = zeroes. Clobbers AF, B.
own_ent:
                call    k402d_body
ent_of:
                ld      b, a
                ld      c, 0
                ld      hl, DRVTBL_S
                ld      de, DRVINT
eof_lp:
                ld      a, b
                inc     l
                cp      (hl)
                dec     hl                  ; (no flags)
                ret     z
                ld      a, c
                add     a, (hl)
                ld      c, a
                inc     l
                inc     l
                inc     e
                inc     e
                inc     e
                ld      a, l
                cp      low DRVINT
                jr      nz, eof_lp
                ld      de, $400A           ; the ROM header's zeroes
                ret
; bde_ret -- the end of a call through $F37D, its answer kept. A disk error: bde_err.
bde_ret:
                push    af
                call    derr
                jp      nz, bde_err
                pop     af
                ret

; --- fren_body: MSX-DOS-1 kernel FREN ($17), canonical entry $4392 (disk/docs/bdos/FREN.md) ---
; Clean-room: reuses fat_mount/fat_find as fopen_fill_body does above -- searches the root
; directory for the FCB's old 8.3 name (+1..11, CP/M rename convention), then overwrites the
; matched entry's name field in place with the new 8.3 name (+17..27) and persists it via
; write_sector.
;
; Collision pre-check: before the old-name find + rename, a pure existence test on the new
; name (FCB+17..27); if it is already present the rename is refused (A=$FF, as fren_miss
; exits) rather than producing a duplicate entry. fat_find takes no IX input and uses only
; AF/BC/DE/HL, so IX (the FCB pointer, loaded once at entry) survives this extra call and
; is re-derived into DE for the real old-name find.
; (The error exit `pop hl / scf / ret` is sh_no, disk/driver.asm, named directly rather than
; through an equ: an equ used above its own line assembles as 0 on pasmo 0.5.3.)

