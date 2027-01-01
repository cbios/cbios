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









; dout_put -- store A in the record at the position; write the record when it is full. The position has
; already wrapped to 0 when that write runs, so a full record whose write fails is dropped and the next
; PRINT# starts a fresh one, as the CF-3300. IX = the row. Raises on a failed write (never returns then).
dout_put:
                push    af
                call    dout_pos
                ld      e,(hl)              ; E = the position
                inc     (hl)                ; Z iff the record is now full
                pop     bc                  ; B = the byte; Z stays until the `ret nz`
                ld      d,0
                inc     hl
                inc     hl
                inc     hl                  ; HL = the record
                add     hl,de
                ld      (hl),b
                ret     nz
                ld      hl,256
                jr      dout_write
; dout_part -- what the record holds out, as dout_write, when it is not empty. Emptied first: a write that fails drops it.
dout_part:
                call    dout_pos
                ld      a,(hl)
                ld      (hl),0
                or      a
                ret     z
                ld      l,a
                ld      h,0                 ; falls into dout_write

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
; dwr_fail -- a record write failed, or a close (msc_ent): the disk is full, or a sector cannot be written. A file of FCB #0
; (SAVE, BSAVE) keeps what is already on the disk. All but a tokenised SAVE, and a text whose own Ctrl-Z was being written (ms_ntfl),
; end in a Ctrl-Z when there is room for it. Then the file is closed, without a sector that cannot be written, so that the next SAVE opens it,
; and the last error is raised: a full disk whose waiting sector cannot be written gives the sector's. A numbered file raises with the
; chain kept: it is still open.
; Evidence: evidence/savefail_probe.out, evidence/savefull_run.out, evidence/AE_diskfullstamp.out, probes/programs/random_baddisk.py.
dwr_fail:
                call    derr
                push    af                  ; [the code]
                call    row_is0
                jr      nz,dwf_err          ; FCB #0 only, not a numbered file
                call    bin_wr              ; Z = no Ctrl-Z
                res     1,(hl)              ; once: a write that fails below lands here again
                ld      a,$1A
                call    nz,dout_put
                call    dout_part
                call    ix_close            ; (its DSKIO clears the code)
                jr      nc,dwf_shut
                pop     af                  ; the sector that waited cannot be written
                call    derr
                push    af
                call    ix_close            ; the sector is given up by now
dwf_shut:
                call    ms_close
dwf_err:
                pop     af
                jp      hk_err_exit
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
                call    msn_open
                ld      iy,6
                jp      ch_drophl
; swr_pos -- SEQWRITE positions itself from ITS FCB on every call, as WRBLK does
; (bdos_seqwrite_body ran mnt_if just before). WRBYTES := the size, WRBLK_CURSEC := n, the sector the
; record goes to (wrseq_wr_writeback's +30 is n's cluster index, through wfk_cache), and
; wrblk_seek walks to n: FAT_CURCLUS / FAT_CLUSSEC = n's cluster and sector in it, or the
; chain's last cluster and SPC ("exhausted": the flush extends) when n starts a cluster the
; chain does not have yet.
; n = R >> 2, R = the FCB's record EX * 128 + CR: the CF-3300 writes AT THE RECORD, not at
; the size (measured: FOPEN on a 4-record A.DAT, two SEQWRITEs, FCLOSE left "abCD", 512 B).
; For a file written only by SEQWRITE from FMAKE the two agree (CR = size / 128). A record past the end does not come
; here (swr_gap).
; Size 0 after FMAKE: n = 0, +28 / +30 = 0 / 0 (fcb_clear_tail), so the walk takes 0 steps
; from +26 = 0, and the body's WRCLUS = 0 test allocates (bsw_first). In: IX = the FCB. Clobbers all but IX.
; Evidence: evidence/AE_s4wrmode.out.
swr_pos:
                call    fcb_rec             ; HL = R
                call    hl_shr1
                call    hl_shr1             ; HL = n = R >> 2
                ld      b, h
                ld      c, l
                ld      (WRBLK_CURSEC), hl  ; for the write-back's +30 (no WRBLK runs between)
                jp      wrblk_seek          ; FAT_CURCLUS / FAT_CLUSSEC := n's place
; msn_open -- ms_nulo's open, callable: HL = the block, B = the device, E = the mode asked (1, 2, 4,
; 8 for APPEND, $80). Out: PTRFIL = the block, IX = its FCB row; mode 1: B = the first byte,
; DE = the length. Raises on a failure.
msn_open:
                ei
                push    hl
                push    bc
                push    de
                ld      a,b                 ; the drive
                call    nm_take
                ; 56, Bad file name, when the name in DISK_FCB_NAME has a `?` or begins with a blank, as the VG-8020 + NMS 1200 answers
                ; OPEN (every mode), SAVE, LOAD, BSAVE and BLOAD of such a name.
                ; Evidence: evidence/AE_fix3_before.out; probes/disk/foreignbasic_acceptance.py (names).
                call    f83_done
                jp      c, fbf_bad
                ld      hl, DISK_FCB_NAME - 1
                call    has_q
                jp      z, fbf_bad
                ; A file open under another number is 54 in every mode, two INPUTs too (the VG-8020 + NMS 1200).
                ; Before this block is marked open, so its row's old name is not looked at.
                call    hkk_open_check      ; CF = an open file has the name
                ld      a,54                ; File already open
                jp      c,hk_err_exit
                pop     de
                pop     bc
                pop     hl
                ld      (PTRFIL),hl
                ld      a,e
                cp      8
                jr      nz,msn_mode
                ld      a,2                 ; APPEND opens as an output file
msn_mode:
                ld      (hl),a              ; +0: the mode
                inc     hl
                inc     hl
                inc     hl
                ld      (hl),0              ; +3: no byte read ahead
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
                ld      hl, DISK_FCB_NAME-1 ; +0: the file's drive from here on (fcb_drv), as both references,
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
                jp      z,msn_in
                cp      8-1
                jr      z,msn_ap
                cp      4-1
                jr      nz,msn_out          ; 2 or $80
                call    msn_fopen           ; random: an old file (or a device) is kept,
                call    nz,msn_out          ; a new one made as an output one
                ld      hl,(REC_NEW)        ; the record size := LEN (NOFO's)
set_ex:
                ld      (ix+14),l
                ld      (ix+15),h
                ret



msn_out:
                call    mk_file
                or      a
                jr      nz,msn_io
                jr      msn_rs
msn_ap:
                call    msn_fopen           ; APPEND: the file must exist
                jr      nz,msn_nf
                bit     7,(ix+24)
                ret     nz                  ; a device: nothing to resume
; msn_app -- where APPEND goes on: at the first Ctrl-Z in the file, which the next byte overwrites, else at its end. The
; file is read from its start, a record (256 bytes) at a time, as the originals do; what stands behind the Ctrl-Z stays on the
; disk, and the size field keeps the file's size (LOF). The random record := the start of the record it is in, whose bytes are in
; the block; the position (+6) := the place in it; the byte read ahead (+3) := the Ctrl-Z, found or not. A file of whole
; records without a Ctrl-Z: position 0 of its LAST record, so the next bytes overwrite that one from its start.
; IX = the row, opened (msn_fopen). Raises on a read failure.
; Evidence: evidence/append_probe.py (six machines).
msn_app:
                call    din_fill            ; the next record: HL = its bytes; the random record moves past them
                ld      b,h
                ld      c,(ix+33)           ; its low byte: the count's, and at the end the end's place in its record
                jp      c,mna_end
                call    rnd_rec
                ld      a,$1A
                cpir
                jr      nz,msn_app
                dec     hl
                ld      c,l
                call    rnd_rec
                ld      a,c
                sub     l
                ld      c,a                 ; C = the Ctrl-Z's place in the record
                jp      mna_back
; ms_chn -- A = the file number of the block at HL, Z for file 0. Clobbers BC, DE, HL.
ms_chn:
                ex      de,hl
                ld      hl,(FILTAB)
                ld      b,$FF
msr_lp:
                inc     b
                ld      a,(hl)
                inc     hl
                cp      e
                ld      a,(hl)
                inc     hl
                jr      nz,msr_lp
                cp      d
                jr      nz,msr_lp
                ld      a,b
                or      a
                ret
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
msn_nf:
                call    derr                ; also of the search that did not find the name: a directory sector that cannot be read
                jr      nz,msn_fail
                ld      a,53                ; File not found
msn_fail:
                push    af
                call    ms_close            ; mode := 0, PTRFIL := 0
                pop     af
mnf_err:
                jp      hk_err_exit
; msn_rdf -- the open went well, but APPEND's reading did not (A = the error): the file stays open for input, so CLOSE
; writes nothing.
msn_rdf:
                ld      hl,(PTRFIL)
                ld      (hl),1
                jr      mnf_err
mdg_get:
                call    k47b2_body          ; A = 0 read, 1 nothing there
                ld      c,55                ; Input past end
mdg_fin:
                pop     ix                  ; (RDBLK leaves IX on the DPB)
                or      a
                jp      z,mdg_ok
                call    derr
                jr      nz,mnf_err          ; a disk error is pending
                ld      a,c
                jr      mnf_err
msn_in:
                call    msn_fopen
                jr      nz,msn_nf
; File 0 (LOAD, MERGE, BLOAD): the first byte alone is read into the block's +3. $FE, a BLOAD's file: that is all, so the block's buffer
; stays as a program has it, as on six reference machines (probes/basic/answers/filebuf.out). Any other file is read ahead from its
; start, as a numbered one: the end is found by records that begin at multiples of 256. A device's byte would be lost, so it goes there
; at once.
                bit     7,(ix+24)
                jr      nz,msn_ahead
                call    row_is0
                jr      nz,msn_ahead
                call    din_held
                ld      (hl),0              ; an empty file has none
                push    hl
                ex      de,hl
                ld      hl,1
                call    rd_blkc
                pop     hl
                ld      a,(hl)
                cp      $FE
                jr      z,msn_mark
                xor     a
                call    rr_set
msn_ahead:
                call    din_open_fcb        ; +3 := the first byte (FOPEN filled the size and the chain)
                call    derr
                jr      nz,mnf_err          ; a failed read-ahead is the OPEN's error, and the file stays open, as on the CF-3300
msn_mark:
                ld      b,(hl)              ; (an empty file or a Ctrl-Z first is none)
                call    hl_3
                inc     hl                  ; +7
                ld      a,b
                inc     a                   ; a tokenised file's $FF marker:
                jr      nz,msn_txt
                ld      (hl),$80            ; +7 := $80, which sends BASIC's LOAD to H.BINL
msn_txt:
                ld      e,(ix+16)
                ld      d,(ix+17)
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
; dpe_8 -- dp_err's B for a write past the disk: the count as entered. Under the kernel, which tells the program the
; sector by it, the sectors not done, as the HB-F700P. Evidence: evidence/dos2k_past_end.out.
dpe_8:
                call    gate
                ret     nz
                ld      b, h
                ret
; ms_inds -- H.INDS, one byte in. Contract: disk/docs/hooks/H.INDS.md. A Ctrl-Z stays in the file: each
; read of it answers $1A with CF set again.
ms_inds:
                call    in_peek             ; HL = the held byte's cell; raises 61
                jr      c,msi_z
                ld      (hl),0              ; consumed (din_take's work, without a second lookup)
                jr      msi_out


msi_z:
                ld      a,$1A
                scf
msi_out:
                ld      iy,8
                jr      ch_dropall
; bsv_num -- `,` and an address: DE. Syntax error without the `,`.
bsv_num:
                call    bsv_arg
                jp      nz,hsy_syn
; hkd_num -- FRMQNT ($542F, through CALBAS) at HL: the value as an integer in DE (-32768..65535, a fraction
; truncated; Overflow past it, Type mismatch for a string), HL past the expression. DSKI$ / DSKO$ convert both
; arguments this way on the CF-3300: 7.9 reads sector 7, 1E4 and 40000 are sectors, 70000 is Overflow.
; Evidence: evidence/dskiarg/ref.out.
hkd_num:
                ld      ix, $542F
                jp      hkd_calbas
ws_at:
                ld      (FAT_CURCLUS), hl
                ld      a, (WRBLK_RECSEC)
                ld      (FAT_CLUSSEC), a
                ld      hl, 1               ; one step: read the target sector
ws_tail:
                pop     de                  ; drop [ci]
                ld      b, h
                ld      c, l
                ret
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
                ei
                call    ms_row
                ld      a,$1A               ; CP/M text EOF
                call    dout_put
                call    dout_part           ; the partial last record; a failure raises
                call    msc_ent
                jr      mnt_cls
mnt_rnd:
                cp      4                   ; a random file, and SAVE's in tokens ($80): the entry
                call    nc,msc_rnd
mnt_cls:
                call    ms_close
                ld      iy,6
ch_drophl:
                call    chd_top
chd_hl:
                ld      l,(ix-2)
                ld      h,(ix-1)
                jp      ch_drop
msc_rnd:
                ei
                call    ms_row              ; random: the entry only
msc_ent:
                call    dc_ok               ; no disk code yet: only the disk sets one
                call    ix_close            ; FCLOSE: the sector held in memory, the directory entry, then the FAT (CF = a failure)
                ret     nc
                ; FCLOSE answers $FF also when the entry no longer carries the file's name (it was killed or
                ; renamed while open): the CF-3300's CLOSE says nothing then. A disk error has left its code.
                ; Evidence: probes/disk/disk_probe_namecase.py (kill_open, name_open).
                call    derr
                ret     z
                jp      dwr_fail
; wrrnd_ext: WRRND / WRZER past the end of the file. rrnd_position refuses there, yet the CF-3300 writes it.
; WRBLK already grows a file from the FCB's own state (mnt_if / wroe_ext) and leaves the sectors an
; extension skips unwritten, which is WRRND's face on the CF-3300 (the disk's bytes kept). So: one record
; of 128 bytes by wrblk_body (wr1_at), then WRRND's own success tail; a failure keeps WRBLK's A (1 full, 2 I/O). A record past
; 16 MB: disk full, A = 1 (wrblk_off24). IX = the FCB copy (wrrnd_body set it).
; Evidence: probes/disk/wrzer.asm, evidence/bdosx9_stock.out, evidence/wrzer_stock3.out, evidence/WRRND_fdc.out.
wrrnd_ext:
                call    get_rr
                call    wr1_at
                jp      z, wrrnd_ok
                                            ; (disk/kernel-errtext.asm)
; A refused WRRND answers as the CF-3300's: HL = A (L 1 on a full disk; an I/O error's L is unmeasured).
                ld      h, 0
                ld      l, a
                jp      rrnd_finish


