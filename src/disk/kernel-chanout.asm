; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
; Part of zerobas-disk, included by disk.asm in layout order (build with `pasmo -I disk`).
; OUTPUT and INPUT file channels.
; CLEAN-ROOM: every constant, address and algorithm here traces to a public source
; or a black-box oracle probe; nothing is derived from disassembly. See zerobas's disk/PROVENANCE.md.

; ===== an OUTPUT channel is an MSX-DOS FCB, in this ROM ==
; disk/docs/overview/file-channels.md. The CF-3300's channel is a record-size-1 MSX-DOS FCB moved by
; 256 B block I/O: the FCB changes only at record boundaries, block+6 is the byte position and the
; record is at block+9. Ours has the same shape:
;   row  = the channel's 37-byte FCB slot, at the CF-3300's place (dout_row). +0..36 the FCB (RS = 1, so
;          the random record +33..35 is the committed byte count).
;   block+6 = the position in the record; block+9.. = the record.
; A full record is written at once, so the FCB's size (LOF) moves at byte 256, 512, ... and a full
; disk fails PRINT# at the record that does not fit. The writer is the kernel's WRBLK (dout_write), as
; the CF-3300's Disk BASIC writes its buffer; the directory and the FAT are written at CLOSE.
; Reached from MS-BASIC's H.NULO (OPEN, SAVE ,A), H.FILO (a byte) and H.NTFL (CLOSE), the block's FCB row
; found by ms_row.
; The clusters live in the FCB, as the CF-3300 keeps them while writing (measured): +26 the first
; cluster, +28 the last (the one being filled), +30 its index in the chain; the sector in it is
; derived from the random record (dwr_secidx).
; Evidence: evidence/AE_bfiles_fcb.out, evidence/s10b_wip_measure.out.
DOUT_FIRST      equ     26              ; the file's first cluster (0 = none yet)
; Interrupts are on at entry (`ei`). The driver restores the caller's state around each sector op,
; so the keyboard is scanned between sector ops. Safe: the interrupt's work is the BIOS's own, in page 0.



; dout_pos -- HL = &block+6, the record position. IX = the row. Clobbers A.
dout_pos:
                call    din_held
                jp      hl_3
; dout_blk -- HL = &block+0, the channel block's MODE byte (2 OUTPUT, 4 RANDOM). IX = the row.
; The block is the word at FILTAB + 2*n, n the row's own channel (not PTRFIL's: FIELD / GET / PUT
; / the open check address other channels' rows). Clobbers A only: DE is saved because callers
; (din_fetch) keep DE across dout_pos / rnd_rec.
dout_blk:
                push    de
                push    ix
                pop     hl
                ld      de, SLOT6_CTRL      ; CTRL's slot 6 (dout_row_b) is channel 6
                or      a
                sbc     hl, de
                ld      a, 6
                jr      z, dbk_have
                call    dout_slot0
                ex      de, hl              ; DE = slot 0
                push    ix
                pop     hl
                or      a
                sbc     hl, de              ; HL = the slot's offset from slot 0: channel x 37
                ld      de, 37
                xor     a                   ; (CF = 0 here and at every loop-back)
dbk_ch:
                sbc     hl, de
                inc     a
                jr      nc, dbk_ch          ; A = its channel + 1
                dec     a
dbk_have:
                call    ft_blk
                pop     de
                ret
; ft_blk -- HL = file A's block, from BASIC's FILTAB list (dbk_have, ms_blk, hkk_open_check). Clobbers A, DE.
ft_blk:
                add     a, a
                ld      e, a
                ld      d, 0
                ld      hl, (FILTAB)
                add     hl, de
                jp      hl_at



; hk_patarg -- the file name of FILES and COPY, an expression at HL (may raise 13 / 24): a name with nothing but
; blanks behind an optional `A:` / `B:` means every file, as on the CF-3300 and the NMS 1200 (`COPY "A.TXT" TO "B:"`,
; `FILES " "`). `""`, `"."` and a drive behind a blank stay Bad file name, `"Q:"` Bad drive name; KILL, NAME, LOAD and
; SAVE take fb_fname, which refuses the empty name.
; out: DK_FCB_DRV, DISK_FCB_NAME; HL = the text past the expression.
; Evidence: evidence/copydrive_probe.py, probes/disk/disk_probe_filesbare.py.
hk_patarg:
                call    fb_fstr             ; HL = the name in SECTOR_BUF, `"`-closed; DE = the text past it
                push    de
                call    hkp_name
                pop     hl
                ret
hkp_name:
                push    hl
                call    fb_parse
                pop     hl
                ret     nc
                ld      a,(hl)
                cp      '"'
                jp      z,fbf_dev           ; "": 56
                call    drv_pfx
                call    skip_sp             ; A = (HL), the first non-blank
                cp      '"'
                jp      nz,fbf_dev
; fcb_all -- DISK_FCB_NAME := every file, eleven `?`; fcb_fill: eleven times A. Clobbers A, B, DE; HL kept.
fcb_all:
                ld      a,'?'
fcb_fill:
                ld      de,DISK_FCB_NAME
                ld      b,11
fca_lp:
                ld      (de),a
                inc     de
                djnz    fca_lp
                ret

; df_first -- FILES's screen listing starts on a fresh row: after `PRINT "AB";` the CF-3300 puts the
; first name under AB, not beside it. Only before the first entry (FILES_HIT still 0); after
; each later one df_emit's end-of-row test has left the cursor at column 0 or with room. Sets
; FILES_HIT = 1 (at least one entry matched). HL (the entry) survives: df_out preserves it.
; Evidence: probes/disk/disk_probe_filesnl.py.
df_first:
                ld      a,(FILES_HIT)
                or      a
                ret     nz                  ; not the first entry
                inc     a
                ld      (FILES_HIT),a       ; at least one entry matched
                call    op_lfiles
                ret     z                   ; the printer keeps its own head rule
                ld      a,(CSRX)
                dec     a                   ; 0-based column
                ret     z                   ; already at the start of a row
                jp      df_crlf             ; mid-row -> a new line first

; --- hkk_open_check: does an open disk file match DISK_FCB_NAME? (oracle: evidence/killopen_probe.py) ---
; Walks BASIC's file blocks 1..MAXFIL (FILTAB); for each open one on a disk device (+0 the mode, +4 the
; device, a negative one being BASIC's own CAS / CRT / GRP / LPT) it matches the FCB's name against the
; pattern with fat_find's name_cmp, so `KILL "K*.TXT"` sees an open K1.TXT as the reference does. The byte before the
; pattern is its drive.
;   out: CF=1 a match is open; CF=0 none. Clobbers everything.
hkk_open_check:
                ld      de,DISK_FCB_NAME
; hoc_name -- the same for the pattern at DE (COPY's source).
hoc_name:
                ld      a,(MAXFIL)
                or      a
                ret     z                   ; no file numbers (CF=0)
                ld      b,a
hoc_lp:
                push    bc
                push    de                  ; [the pattern] (ft_blk and dout_row clobber DE)
                ld      a,b
                call    ft_blk              ; (disk/kernel-chanout.asm; B kept)
                ex      de,hl               ; DE = file B's block
                ld      a,(de)
                or      a
                jr      z,hoc_nx            ; closed
                ld      hl,4
                add     hl,de
                bit     7,(hl)
                jr      nz,hoc_nx           ; not a disk file
                ld      a,b
                call    dout_row            ; HL = its FCB row
                pop     de
                push    de
                dec     de
                ld      a,(de)
                xor     (hl)                ; the drives, a code's bit 1: 2 = B:, 0 / 1 = A:
                and     2
                jr      nz,hoc_nx           ; the same name on the other drive is another file
                inc     de
                inc     hl                  ; the FCB's name
                call    hoc_cmp             ; Z = it matches the pattern
                jr      z,hoc_hit
hoc_nx:
                pop     de
                pop     bc
                djnz    hoc_lp
                and     a                   ; none open (CF=0)
                ret
hoc_hit:
                pop     de
                pop     bc
                scf
                ret


; dout_put -- store A in the record at the position; write the record when it is full. The position has
; already wrapped to 0 when that write runs, so a full record whose write fails is dropped and the next
; PRINT# starts a fresh one, as the CF-3300. IX = the row. Raises on a failed write (never returns then).
dout_put:
                push    af
                call    dout_pos
                ld      e,(hl)              ; E = the position
                inc     (hl)                ; Z iff the record is now full
                pop     bc                  ; B = the byte
                push    af                  ; [the full flag]
                ld      d,0
                inc     hl
                inc     hl
                inc     hl                  ; HL = the record
                add     hl,de
                ld      (hl),b
                pop     af
                ret     nz
                ld      hl,256              ; falls into dout_write

; dout_write -- the record out through the kernel's WRBLK, as the CF-3300's Disk BASIC writes its buffer: the
; DTA := the record (block+9), DE := the channel's FCB (record size 1), HL (1..256) its fill. WRBLK writes the
; bytes at the random record, advances it by HL and raises the size to it (the CF-3300's LOF), allocating
; and linking clusters as it goes; the directory and the FAT are written at CLOSE. Out: A = 0, CF = 0. On
; failure raise what is pending (66 on a full disk, or a DSKIO code). IX = the row (kept).
; Evidence: evidence/AE_basbdos_regs.out (WRBLK HL = 256 per buffer, the rest at CLOSE; DTA = the buffer).
dout_write:
                push    hl                  ; [the count]
                call    rnd_rec             ; HL = the record (dout_pos +3)
                ex      de, hl
                pop     hl
; wr_blk -- the same write from DE instead of the record: SAVE's text and BSAVE's RAM go out in one WRBLK each,
; as the CF-3300's (evidence/AE_basdup.out: SAVE 2 WRBLKs, the marker then the text).
wr_blk:
                call    wr_blk0
                ret     z
; dwr_fail -- a record write failed. A file of FCB #0 (SAVE, BSAVE) on a full disk keeps what is already on
; it, and what its record still holds is written first: the CF-3300 stamps SAVE ,A's file with the records that
; fit, SAVE's with its marker alone, BSAVE's with its header and a Ctrl-Z. Any other failure raises with the
; chain kept: the file is still open.
; Evidence: evidence/savefull_run.out, evidence/AE_diskfullstamp.out.
dwr_fail:
                ld      a,(DISKOP_ERR)
                cp      66
                scf                         ; (hkd_chk raises when CF = 1)
                jp      nz,hkd_chk
                call    dout_slot0
                push    ix
                pop     de
                or      a
                sbc     hl,de
                jr      nz,dwf_66           ; FCB #0 only, not a numbered file
                call    dout_pos
                ld      a,(hl)
                ld      (hl),0              ; emptied first: a write that fails again lands here with nothing
                or      a
                ld      l,a
                ld      h,0
                call    nz,dout_write       ; what the record holds: BSAVE's Ctrl-Z (wr_head)
                push    ix
                pop     de
                call    bdos_close          ; (its DSKIO clears the code)
dwf_66:
                ld      a,66
                jp      hk_err_exit
; wr_blk0 -- one WRBLK of HL records at DE, to the FCB at IX (COPY's too). Out: Z written; NZ failed, its code in
; DISKOP_ERR: the driver's, or 66 (Disk full: nothing written).
wr_blk0:
                ld      (DOS_DTAPTR), de
                push    ix
                pop     de
                call    wrblk_body          ; A = 0 written, 1 full (nothing written), 2 I/O; IX = the FCB
                or      a
                ret     z
                dec     a
                ret     nz                  ; I/O: the driver's code is pending
                ld      a, 66               ; Disk full
                ld      (DISKOP_ERR), a
                or      a
                ret


; wrblk_fcbstate -- WRBLK's per-call state from the FCB instead of a mount and a find. The geometry
; is mounted only when mnt_if says so (never read, or drive A's image invalidated since: img_inval);
; FAT_FIRSTCLUS from +26,
; FAT_FILESIZE from +16..19 (wrblk_fcb_keep writes both after every call); and the directory entry
; for bdos_close from +25, the root index -- sector FIRSTROOT + index / 16, offset (index mod
; 16) x 32.
;   in: IX = the FCB copy; out: CF = the mount failed
wrblk_fcbstate:
                call    mnt_if
                ret     c
                ; the chain and the size, from the FCB
; fcb_fatst: FAT_FIRSTCLUS := FCB +26..27, FAT_FILESIZE := FCB +16..19 (IX = the FCB).
; Out: HL = the size's high word; A, BC, DE untouched.
                ld      l, (ix+26)
                ld      h, (ix+27)
                ld      (FAT_FIRSTCLUS), hl
                push    ix
                pop     hl
                ld      bc, 16
                add     hl, bc
                ld      de, FAT_FILESIZE
                call    copy4
                call    root_pos_ix         ; the entry's root index (ix+25)
                ld      (BDOS_DIRSEC), de
                ld      (BDOS_DIROFF), hl
                ret                         ; CF = 0: hl_x32 of an index below 16 does not carry

root_pos_ix:
                ld      a, (ix+25)
                push    af
                rrca
                rrca
                rrca
                rrca
                and     $0F                 ; A = index / 16
                ld      e, a
                ld      d, 0
                ld      hl, (FAT_FIRSTROOT)
                add     hl, de
                ex      de, hl              ; DE = the entry's sector
                pop     af
                and     $0F
                ld      l, a                ; (H = 0 from D)
                jp      hl_x32            ; HL = (index mod 16) x 32 (tail call)
; dta_rec / dta_chunk -- SECTOR_BUF + HL := RECSIZE (dta_rec) or BC (dta_chunk) bytes from the DTA
; (BDOS_DTA). Out: HL / DE past the source / the destination, BC = 0.
; The copy goes through P1_BLIT (page 1 = RAM): a plain LDIR would read a DTA in $4000-$7FFF from
; this ROM in page 1, not the caller's bytes.
; CLEAN-ROOM: our own code and the typed COPY's disk image against the CF-3300's.
; Evidence: evidence/AE_bigcopy32_new.out.
dta_rec:
                ld      bc, RECSIZE
dta_chunk:
                call    hl_plus_dbuf        ; HL += SECTOR_BUF
                ex      de, hl              ; DE = SECTOR_BUF + HL
                ld      hl, (BDOS_DTA)      ; HL = the caller's bytes
                jp      P1_BLIT             ; LDIR with page 1 = RAM; HL / DE past, BC = 0

; ms_nulo -- H.NULO, an open. Contract: disk/docs/hooks/H.NULO.md. Mode 4 keeps the file, or makes it when
; missing, with H.NOFO's LEN= as its record length; the record (+9) is not touched, as the CF-3300 leaves it.
; A device that is no drive (the tape, the printer, a screen, a cartridge's), and a mode other than 1, 2, 4, 8 and $80,
; is a plain return: BASIC's own code takes it.
ms_nulo:
                cp      9
                ret     nc
                ld      b,a
                ld      a,e
                dec     a
                and     e
                ret     nz                  ; more than one bit set
                ld      a,e
                and     $8F                 ; 1 input, 2 output, 4 random, 8 append, $80 SAVE (ms_bins)
                ret     z                   ; 0, $10, $20, $40
                cp      8
                jr      nz,msn_go
                ld      a,2                 ; APPEND opens as an output file
msn_go:
                call    msn_open
                ld      iy,6
                jp      ch_drophl
; msn_open -- ms_nulo's open, callable: HL = the block, B = the device, A = the mode it gets (1, 2, $80, 4),
; E = the mode asked (8 for APPEND). Out: PTRFIL = the block, IX = its FCB row; mode 1: B = the first byte,
; DE = the length. Raises on a failure.
msn_open:
                ei
                push    hl
                push    af
                push    bc
                push    de
                ld      hl,FILNAM
                ld      de,DISK_FCB_NAME - 1
                ld      a,b
                ld      (de),a              ; the drive, for fat_mount
                inc     de
                call    ldir_11
                call    msn_nowild          ; a wildcard or a malformed name is Bad file name, in every mode
                ; A file open under another number is 54 in every mode, two INPUTs too (the VG-8020 + NMS 1200).
                ; Before this block is marked open, so its row's old name is not looked at.
                call    hkk_open_check      ; CF = an open file has the name
                ld      a,54                ; File already open
                jp      c,hk_err_exit
                pop     de
                pop     bc
                pop     af
                pop     hl
                ld      (PTRFIL),hl
                ld      (hl),a              ; +0: the mode
                inc     hl
                inc     hl
                inc     hl
                inc     hl
                ld      (hl),b              ; +4: the device
                push    de                  ; [E = the mode asked]
                call    dc_ok               ; only this open's failure is pending
                call    ms_rowp              ; IX = the block's FCB row
                ; drive, name, +12.. zero, RS = 1
; dop_fill: the FCB at IX as both OPENs build it: +0 the drive as named (0 the default, 1 A:, 2 B:), +1..11 the name
; (DISK_FCB_NAME), +12..+36 zero, RS (+14) = 1 -- a record is a byte, so the random record +33 is a
; byte offset. f0_fill builds FCB #0 the same way. Clobbers A, B, DE, HL.
                push    ix
                pop     de
                ld      hl, DK_FCB_DRV      ; +0: the file's drive from here on (fcb_drv), as both references,
                ld      bc, 12              ; and the name behind it
                ldir
                ex      de, hl
                ld      b, 37-12            ; +12..+36: zero
                xor     a
dop_z:
                ld      (hl), a
                inc     hl
                djnz    dop_z
                inc     a
                ld      (ix+14), a          ; RS = 1
                ; +1/+2 := the FCB, +5..+8 := 0

; dop_link -- link the FCB's block (dout_blk): +1..+2 := the FCB, as the CF-3300 does, and +5..+8 := 0
; (the position is +6). IX = the FCB. Clobbers A, B, DE, HL.
                call    dout_blk            ; HL = the 265 B block
                push    ix
                pop     de
                inc     hl
                call    st_de               ; block +1..+2 := the FCB; HL = block +2
                inc     hl
                inc     hl
                inc     hl                  ; +5 .. +8 := 0, the position (+6) among them: BASIC reads +8 for
                ld      b, 4                ; the file's column (PRINT #'s commas and TAB), and the reference's
dlk_z:                                      ; open clears all four in every mode
                ld      (hl), 0
                inc     hl
                djnz    dlk_z
                call    fat_mount
                pop     de
                jr      c,msn_io
                ld      a,e
                dec     a
                jr      z,msn_in
                cp      8-1
                jr      z,msn_ap
                cp      4-1
                jr      nz,msn_out          ; 2 or $80
                ld      hl,(PTRFIL)         ; random: the file's LEN (NOFO's) kept by file number
                call    ms_chn
                ld      de,FCH_RECLENS
                call    rnd_tab
                ld      de,(GP_RECLEN)
                ld      (hl),e
                inc     hl
                ld      (hl),d
                call    msn_fopen
                ret     z                   ; an old file (or a device) is kept
                ; a new file: made as an output one
msn_out:
                push    ix
                pop     de
                call    bdos_create_body    ; FMAKE: an old file's chain freed, the entry made or truncated
                or      a
                jr      nz,msn_io
                jr      msn_rs
msn_ap:
                call    msn_fopen           ; APPEND: the file must exist
                jr      nz,msn_nf
                bit     7,(ix+24)
                ret     nz                  ; a device: nothing to resume
                jp      msn_app
; msn_fopen -- FOPEN of the row's FCB, as the CF-3300's Disk BASIC opens an existing file (a device name is
; answered without the disk); then the record size 1 (FOPEN clears +14 and puts its record count in +15).
; Out: Z = opened, NZ = no such file. IX = the row.
msn_fopen:
                push    ix
                pop     de
                call    fopen_fill_body
msn_rs:
                ld      (ix+14),1
                ld      (ix+15),0
                or      a
                ret
; msn_nf / msn_io -- a failed open: the block is closed again (+0 := 0, PTRFIL := 0) before the error, so the name is not
; "open" afterwards (KILL, NAME, a second OPEN: File not found on the CF-3300, not 64 / 54). msn_io is a disk
; error in the mount or the create (an unformatted or write-protected disk).
msn_io:
                ld      a,(DISKOP_ERR)
                jr      msn_fail
msn_nf:
                ld      a,53                ; File not found
msn_fail:
                push    af
                call    ms_close            ; mode := 0, PTRFIL := 0
                pop     af
                jp      hk_err_exit
msn_in:
                call    msn_fopen
                jr      nz,msn_nf
                call    din_open_fcb        ; +3 := the first byte (FOPEN filled the size and the chain)
                call    rd_chk              ; a failed read-ahead is the OPEN's error, as the CF-3300's
                call    din_held            ; (an empty file or a Ctrl-Z first is none)
                ld      b,(hl)
                ld      a,b
                inc     hl
                inc     hl
                inc     hl
                inc     hl                  ; +7
                inc     a                   ; a tokenised file's $FF marker:
                jr      nz,msn_txt
                ld      (hl),$80            ; +7 := $80, which sends BASIC's LOAD to H.BINL
msn_txt:
                ld      de,(FAT_FILESIZE)
                ret

; ms_filo -- H.FILO, one byte out. Contract: disk/docs/hooks/H.FILO.md (the byte is in slot 1's high half).
; Raises on a failed record write.
ms_filo:
                ld      a,(hl)
                cp      2                   ; output (APPEND's too); a random file is Bad file mode, as on the
                jp      nz,filo_mode        ; VG-8020 + NMS 1200 (evidence/AE_fix3_close_after.out)
                ei                          ; a full record is sector I/O
                ld      iy,10
                call    chd_top             ; IX = past slot 4
                ld      a,(ix-7)            ; slot 1's high byte: the byte
                push    af
                call    ms_row
                pop     af
                push    af
                call    dout_put
                pop     af
                ld      iy,10
; ch_dropall / ch_drophl -- ch_drop, with BC, DE and HL (ch_dropall) or HL alone (ch_drophl) := the
; words BASIC pushed under the ones IY drops past: the registers its own code for the device would have
; popped. AF goes back as it is.
ch_dropall:
                call    chd_top
                ld      c,(ix-6)
                ld      b,(ix-5)
                ld      e,(ix-4)
                ld      d,(ix-3)
                jr      chd_hl


; ms_inds -- H.INDS, one byte in. Contract: disk/docs/hooks/H.INDS.md. A Ctrl-Z stays in the file: each
; read of it answers $1A with CF set again.
ms_inds:
                ei                          ; a refill is sector I/O
                call    ms_row
                call    din_peek            ; HL = the held byte's cell
                jr      c,msi_z
                ld      (hl),0              ; consumed (din_take's work, without a second lookup)
                jr      msi_out
msi_z:
                call    err_pend            ; no byte because the read failed: its own error, not the end
                ld      a,$1A
                scf
msi_out:
                ld      iy,8
                jr      ch_dropall

; ms_baku -- H.BAKU, a byte given back. Contract: disk/docs/hooks/H.BAKU.md (held at +3; the return to
; $6E41 is written over the hook's return address). BC, DE kept; HL = the held byte's cell.
ms_baku:
                inc     hl
                inc     hl
                inc     hl
                ld      (hl),c
                ld      iy,0
                call    chd_top             ; IX = the hook's return address on the stack
                ld      (ix+0),$41
                ld      (ix+1),$6E          ; $6E41
                ret

; ms_ntfl -- H.NTFL, a close. Contract: disk/docs/hooks/H.NTFL.md.
ms_ntfl:
                ld      a,(hl)
                cp      2
                jr      nz,mnt_rnd
                ld      (hl),4              ; random first: a flush that fails leaves a random file, whose next CLOSE
                call    msc_out             ; writes the entry only (the CF-3300; evidence/AE_fix3_before.out)
                jr      mnt_cls
mnt_rnd:
                cp      4
                call    z,msc_rnd
mnt_cls:
                call    ms_close
                ld      iy,6
ch_drophl:
                call    chd_top
chd_hl:
                ld      l,(ix-2)
                ld      h,(ix-1)
                jp      ch_drop
msc_out:
                ei
                call    ms_row
                ld      a,$1A               ; CP/M text EOF
                call    dout_put
                call    dout_part           ; the partial last record (none: the Ctrl-Z filled it)
                jr      msc_ent
msc_rnd:
                ei
                call    ms_row              ; random: the entry only
msc_ent:
                xor     a
                ld      (DISKOP_ERR),a      ; no disk code yet: only the disk sets one
                ; The sector held in memory goes out first, on its own: the directory read inside FCLOSE would
                ; clear its error. If that fails it stays held, for the next CLOSE, as on the CF-3300.
                ; Evidence: probes/disk/disk_probe_closefail.py (wp).
                call    dbuf_flush
                call    derr
                ld      hl,DBUF_HELD
                jr      nz,msc_held
                push    ix
                pop     de
                call    bdos_close          ; FCLOSE: the directory entry, then the FAT (CF = a failure)
                ret     nc
                ; FCLOSE answers $FF also when the entry no longer carries the file's name (it was killed or
                ; renamed while open): the CF-3300's CLOSE says nothing then. A disk error has left its code.
                ; Evidence: probes/disk/disk_probe_namecase.py (kill_open, name_open).
err_pend:                                   ; raise the disk's pending error, or come back with A = 0
                call    derr
                ret     z
err_pend_x:
                jp      hk_err_exit
msc_held:
                inc     (hl)                ; DBUF_HELD := 1
                jr      err_pend_x

; chd_top -- IX = the address of the first word BASIC keeps: its entry SP + the frame + IY. AF, DE kept.
chd_top:
                push    af
                push    de
                ld      ix,6                ; DE, AF, our return
                add     ix,sp               ; the SP ch_drop is entered with
                push    iy
                pop     de
                add     ix,de
                call    cf_frame
                ld      e,a                 ; the frame (D = 0: IY < 256)
                add     ix,de
                pop     de
                pop     af
                ret

