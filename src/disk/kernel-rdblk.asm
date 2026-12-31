; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
; Part of zerobas-disk, included by disk.asm in layout order (build with `pasmo -I disk`).
; Random block read, the MKS$ / CVI / FIELD / DSKF hooks and the hook table.
; CLEAN-ROOM: every constant, address and algorithm here traces to a public source
; or a black-box oracle probe; nothing is derived from disassembly. See zerobas's disk/PROVENANCE.md.

; k47b2_xfer_fcb -- the transfer loop with the record size of the FCB at IX (+14..15, 0 -> 128).
; k47b2_xfer -- DE = the record size; for k47b2_init's cells and a position (WRBLK_REC, RDBLK_BUFPOS, FAT_CURCLUS); IX = the FCB, kept.
; WRBLK_REC moves along with the read and is the first record's place again after it, as the references leave it.
; Out: A = 0 every record delivered / 1 the end came first; RDBLK_DONE = the count.
k47b2_xfer_fcb:
                call    fcb_rs              ; (Cy = 0)
k47b2_xfer:
                ld      hl, (WRBLK_REC)
                push    hl
                ld      hl, (WRBLK_REC + 1)
                push    hl
                call    k47b2_loop
                pop     hl
                ld      (WRBLK_REC + 1), hl
                pop     hl
                ld      (WRBLK_REC), hl
                ret
k47b2_loop:
                push    de                  ; [the record size] until the loop ends
                ; A partial record (>= 1 byte already copied) is recovered by comparing RDBLK_CNT (bytes still owed) against
                ; the record size: CNT < RECSIZE iff a byte already landed, so no flag cell is needed.
k47b2_xfer_rec:                             ; no `or a`: CF = 0 on both entries
                ld      hl, (RDBLK_DONE)    ; (fall-through after `jr c, k47b2_eof`; recdone
                ld      de, (RDBLK_REQ)     ; via `jr z` after `or l`)
                sbc     hl, de
                jr      z, k47b2_ok         ; all requested records delivered -> A=0
                pop     hl
                push    hl
                ld      (RDBLK_CNT), hl     ; bytes still to copy for this record
k47b2_xfer_byteloop:
                ld      hl, (RDBLK_CNT)
                ld      a, h
                or      l
                jr      z, k47b2_xfer_recdone       ; whole record copied -> next record
                call    k47b2_run           ; Cy = 0: a run of buffered bytes went in
                jr      nc, k47b2_xfer_byteloop     ; (every counter moved); Cy = 1: none left, or CON's next byte
                ; nothing left for a run: CON's next byte, the end, or a file's next sector
                ld      a, (ix+24)
                inc     a
                jr      nz, k47b2_xfer_file
                call    dnb                 ; A = the byte
                call    dta_put_cnt
                                            ; Evidence: evidence/p1dta_run.out.
                jr      k47b2_xfer_byteloop
k47b2_xfer_file:
                jp      m, k47b2_xfer_eofcheck ; CON after its ^Z ($BF): no file behind it, whatever the FCB's size says
                call    fcb_left
                jr      c, k47b2_xfer_eofcheck
                or      h
                or      l
                jr      z, k47b2_xfer_eofcheck
                call    fat_read_file_sector
                jr      c, k47b2_xfer_eofcheck ; the chain ended
                ld      hl, 0
                ld      (RDBLK_BUFPOS), hl
                jr      k47b2_xfer_byteloop
k47b2_xfer_eofcheck:
                ; EOF or chain end, treated alike. A partial record (CNT < RECSIZE: a byte already copied) is zero-padded and counted
                ; as any record; a clean boundary (CNT == RECSIZE, no bytes copied) is EOF, uncounted.
                ld      hl, (RDBLK_CNT)
                pop     de
                push    de                  ; the record size
                or      a
                sbc     hl, de
                jp      z, k47b2_eof        ; clean boundary -> EOF, uncounted
k47b2_xfer_padloop:
                ld      hl, (RDBLK_CNT)
                ld      a, h
                or      l
                ; The padded record counts as an ordinary one: back to k47b2_xfer_rec, which answers A 0 when it was the last one asked
                ; for and A 1 when the next one meets the clean end. The VG-8020 + NMS 1200 and the CF-3300 answer A 1 only when HL
                ; comes back short (disk/docs/bdos/RDBLK.md, Evidence; e.g. 3 asked over 50 bytes: HL 1, A 1).
                jr      z, k47b2_xfer_recdone
                xor     a
                call    dta_put_cnt
                jr      k47b2_xfer_padloop
k47b2_xfer_recdone:
                ld      hl, (RDBLK_DONE)
                inc     hl
                ld      (RDBLK_DONE), hl
                jr      k47b2_xfer_rec
; dsk_aged -- DSKCHG's rule: Cy = 1 when the last sector command (fdc_prep) is 60 timer interrupts old or more, Cy = 0
; within them: DSKCHG_CNT counted down to 0 (ms_timi). The CF-3300 answers B 1 at 56 and reads at 64 (black-box probes
; on the CF-3300). (The VG-8020's NMS 1200 reads at 56 already: 49 .. 56; one count cannot be both, and the disk ROM
; follows the CF-3300.) Clobbers A.
; Evidence: probes/bios/spec/xdent9.asm, evidence/XDENT9_cf3300.out, evidence/doscells.out.
dsk_aged:
                ld      a, (DSKCHG_CNT)
                sub     1
                ret
k47b2_ok:
                pop     de
                xor     a                   ; A = $00: all requested records delivered
                ret
; mnt_keep -- fat_mount's first act, the CF-3300's "unchanged" mount. The drive select comes
; first (DK_FCB_DRV -> dsel_bdos: the swap prompt, which invalidates the image). Then, when
; IMG_ST bit 0 says the image is loaded and valid (every change of DSK_CURDRV after INIT is a
; swap prompt that flushes and clears it first; drive B's too) and the last sector command is
; under 2 s old (dsk_aged, DSKCHG's own rule), no read: the layout is in the current drive's
; DPB (dpb_w) and Cy = 0. The CF-3300's mount within the window reads
; nothing; past it, the media sector, then the whole image. Otherwise the image is invalidated
; (IMG_ST bit 0 := 0) and Cy = 1: fat_mount's full mount, which sets bit 0 again only when it
; succeeds. A skipped mount issues no sector command, so DSK_STAMP -- and the window -- does
; not move.
; The invalidation clears bit 0 only: a dirty image (bit 7) survives into the full mount, which
; reads the media sector and the geometry and then keeps the image (img_load). The CF-3300's
; DSKF 10 s after PRINT# read the media sector only, and its CLOSE then wrote the image it had
; kept; a reload over the dirty image would lose the allocations.
;   out  Cy = 0 kept (A trashed), Cy = 1 mount in full. Trashes AF, BC, DE, HL.
mnt_keep:
                call    dsel_img
                jr      nc, mk_full
                call    drv_aged
                ret     nc                  ; within the window (dsk_aged: 60 interrupts): kept
mk_full:
                ld      hl, IMG_ST          ; bit 0 only: a dirty image (bit 7) is
                res     0, (hl)             ; kept across the full mount (the CF-3300 reads the media
                scf                         ; sector and keeps it); img_load skips its read then
                ret
dke_disk:       db      "Disk ", 0          ; hk_errp's prefix for 66 / 68..70, and fmt_etxt's
; k47b2_run: the transfer loop's run copy. A byte at a time would cost ~750 T a byte, ~110 ms of CPU a sector, so every next
; sector's slot is missed and waits a revolution; COMMAND.COM loads a .COM with one $27 at RS = 1 (count = the size,
; DTA $0100), so the run path is what matters. It copies n = min(255, what the file has left, the bytes still in SECTOR_BUF,
; the bytes owed) in one LDIR, owed being this record's RDBLK_CNT or, at RS = 1, the records still asked for (REQ -
; DONE), each one byte. It moves every counter the byte path moves: the position (rec_add), CNT and DONE (at RS = 1:
; DONE += n - 1 and CNT := 0, so k47b2_xfer_recdone counts the last), RDBLK_BUFPOS and RDBLK_DST. n = 0 leaves
; it to the loop: the buffer used up (dnb reads the next sector), or nothing left in the file (the EOF and zero-pad tail).
; No run crosses a 16 KB page. A page-1 DTA goes through P1_BLIT
; (dta_put's rule); any other is a plain LDIR.
;   in  (the byte loop, RDBLK_CNT <> 0)   out  Cy = 0 a run went in / Cy = 1 nothing moved
;   Trashes A, BC, DE, HL.
k47b2_run:
                ld      hl, (RDBLK_DST)
                ld      b, $FF              ; B = n, at most 255
                ld      a, h
                or      $C0
                inc     a
                jr      nz, kr_lim
                sub     l                   ; the DTA in a page's last 256 bytes: up to the page's end
                jr      z, kr_lim
                ld      b, a
kr_lim:
                call    kr_avail            ; n <= what is left, n <= 512 - RDBLK_BUFPOS
                pop     de
                pop     hl                  ; the record size, under this routine's return
                push    hl
                push    de
                dec     hl
                ld      a, h
                or      l                   ; Z: RS = 1; Cy = 0
                ld      hl, (RDBLK_CNT)     ; RS > 1: this record's bytes owed
                jr      nz, kr_rec
                ld      hl, (RDBLK_REQ)     ; RS = 1: the records still asked for (CNT is 1)
                ld      de, (RDBLK_DONE)
                sbc     hl, de
                inc     b
                dec     b
                jr      z, kr_whole         ; the buffer used up: a whole sector may go straight in
kr_rec:
                call    kr_clip
                ld      a, b
                cp      1
                ret     c                   ; n = 0
                ld      c, b
                ld      b, 0                ; BC = n
                call    rec_add             ; the position += n
                or      a
                ld      hl, (RDBLK_CNT)
                sbc     hl, bc
                jr      nc, kr_cnt          ; within the record: CNT -= n
                ld      hl, (RDBLK_DONE)    ; RS = 1, n > 1: DONE += n - 1,
                add     hl, bc
                call    kw_done             ; CNT := 0: xfer_recdone counts the n-th
kr_cnt:
                ld      (RDBLK_CNT), hl
                ld      hl, (RDBLK_BUFPOS)
                push    hl
                add     hl, bc
                ld      (RDBLK_BUFPOS), hl
                pop     hl
                call    hl_plus_dbuf        ; HL = the run's first byte; Cy = 0
; kr_copy: k47b2_run's copy: BC bytes HL -> (RDBLK_DST), the pointer moved; out Cy = 0 ("a run went in"). A page-1 DTA
; goes through P1_BLIT, which gives F back as it took it; any other is an LDIR, which leaves Cy alone. The page test is
; an `xor`, not a `cp`: `cp $40` left Cy = 1 for a page-0 DTA and the byte path then took one more byte on top of the run.
kr_copy:
                ld      de, (RDBLK_DST)
                ld      a, d
                and     $C0
                xor     $40                 ; Z: page 1; Cy = 0 either way
                jp      nz, kc_ldir
                call    P1_BLIT
                jp      kc_put


; kr_whole -- k47b2_run at RS = 1 with nothing buffered (HL = the records owed): the file's next whole sectors are
; read straight into the DTA with ONE DSKIO call, as many as are owed, left in the file and lie one after another on
; the disk (the rest of this cluster, and every next cluster in the chain that is the next cluster on the disk). A
; DSKIO per sector loses a revolution per sector to the work between the calls; one call takes each next sector as
; it passes. DSKIO routes each sector by its page. The buffer stays used up. A held WRSEQ sector is written first:
; it may be one of these. Out Cy = 0: n sectors went in (DONE += 512 n - 1 and CNT := 0, so xfer_recdone counts the
; last); Cy = 1: not taken, or the first sector failed -- the refill reads it again and reports, so with Ignore under MSX-DOS
; only the bad sector is lost, not all behind it (evidence/ignore_probe.out).
; Evidence: evidence/AE_copymotor.out.
kr_whole:
                ld      a, h
                cp      2
                ret     c                   ; under 512 owed
                rra                         ; (Cy = 0) A = the whole sectors owed
                ld      c, a
                call    fcb_left
                ret     c                   ; CON
                jr      nz, kw_left         ; 64 KB or more left: more than the 127 sectors owed at most
                ld      a, h
                srl     a                   ; A = the whole sectors left in the file
                cp      c
                jr      nc, kw_left
                ld      c, a                ; C = n, at most
                cp      1
                ret     c                   ; under 512 left
kw_left:
                call    dbuf_flush
                call    frs_head            ; DE = the first sector
                ret     c
                ld      a, (FAT_CLUSSEC)
                ld      b, a
                call    spc_a
                sub     b
                ld      b, a                ; B = the run: the rest of this cluster
                ld      hl, (FAT_CURCLUS)
kw_run:
                ld      a, b
                cp      c
                jr      nc, kw_go           ; the run covers n
                push    de
                push    hl
                call    fat_next_cluster    ; HL = the next cluster (BC kept, Cy = 0)
                pop     de
                inc     de                  ; DE = this cluster + 1
                sbc     hl, de              ; Z: the next cluster follows on the disk
                ex      de, hl              ; HL = it
                pop     de
                jr      nz, kw_go
                call    spc_a
                add     a, b
                ld      b, a
                jr      kw_run
kw_go:
                ld      a, c
                cp      b
                jr      nc, kw_n
                ld      b, c                ; B = min(the run, n)
kw_n:
                push    bc
                ld      hl, (RDBLK_DST)
                xor     a                   ; drive 0, Cy = 0: read
                ld      c, a                ; not a media ID
                call    dskio_any           ; no question from here (DISKVE): the refill reads the failed sector again and asks
                pop     de
                ld      a, d
                sub     b
                ld      b, a                ; B = the sectors that did go in
                scf
                ret     z                   ; none
kw_adv:
                push    bc
                call    frs_head            ; the next cluster when this one is used up
                call    frs_inc
                ld      hl, (WRBLK_REC + 1)
                inc     hl
                inc     hl
                ld      (WRBLK_REC + 1), hl ; the position += 512
                ld      hl, RDBLK_DST + 1
                inc     (hl)
                inc     (hl)                ; DST += 512
                ld      hl, (RDBLK_DONE)
                inc     h
                inc     h
                ld      (RDBLK_DONE), hl    ; DONE += 512
                pop     bc
                djnz    kw_adv
; kw_done: DONE := HL - 1, CNT := HL := 0 (B = 0). Out Cy = 0.
kw_done:
                dec     hl
                ld      (RDBLK_DONE), hl    ; DONE -= 1: xfer_recdone counts the last
                ld      h, b
                ld      l, b                ; (B = 0: the loop ran out)
                ld      (RDBLK_CNT), hl
                or      a                   ; Cy = 0
                ret
; swr_gap -- SEQWRITE at record HL, past the file's end: the file grows up to it, as for WRRND, and the sectors between keep the
; disk's bytes. Five original machines do the same (evidence/seqpos_probe.out). +33..35 are not SEQWRITE's: kept.
swr_gap:
                ld      a, (ix+35)
                push    af
                ld      (ix+35), 0
                call    wr1_at
                pop     de
                ld      (ix+35), d
                ret
; wrrnd_extend: WRRND ($22) past-EOF file-size extension. Called by wrrnd_body right after the record's write_sector
; succeeds, before the CR side effect: grows the file's recorded size when a random-record write lands past the previous
; end of file.
;
; in:  IX = kernel FCB-copy pointer ($DA40); ix+16..19 = current size (LE), ix+33..34 = the record just written.
; out: ix+16..19 updated in place if the write extended the file; Cy = 0 (the directory entry is written at FCLOSE).
; Trashes AF/BC/DE/HL; IX preserved.
;
; newsize = max(oldsize, (record + 1) * 128), in 24 bits. Evidence: probes/basic/answers/fcbrandom.out.
wrrnd_extend:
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
                ret
; bin_end -- the end of BSAVE and BLOAD: the file closed, then back to the statement's caller, machine code or BASIC's loop, the
; stack as it was (evidence/bloadcall_probe.out); the text on the stack. bv_done: ,S's file
; ended before its count, two words above the text.
bv_done:
                pop     hl
                pop     hl
bin_end:
                call    bin_wr
                jp      z,bin_ld
                ld      (hl),4              ; nothing but the entry left to write
                call    bin_cls
                pop     hl
; bin_fin -- BASIC's $4AFF (H.FINP), the end of BSAVE, BLOAD and FILES. HL kept.
bin_fin:
                ld      ix,$4AFF
                jp      hkd_calbas
; --- the disk ROM's banner line (docs/disk-rom-layout.md) -------------------
; Own text, own code: nothing here is derived from any reference ROM. The only external facts are documented
; BIOS/cartridge interface points: CHPUT ($00A2) and the disk-ROM entry table, MSX2 Technical Handbook (see
; disk/PROVENANCE.md). The CF-3300 prints `Disk BASIC version 1.0` from its disk ROM under the main banner; so does ours.
; CHPUT direct: during the boot scan page 0 is still the main ROM, so conout_emit_e's page-0 swap is not needed.
; Evidence: probes/disk/dosl/d6rand.asm, evidence/dosl_d6_3.out.
disk_banner:
                db      13,10,"Disk BASIC version 1.0"  ; as the references; both hosts print it; disk_crlf below ends it
disk_crlf:      db      13,10,0             ; (also the hand-over's CR LF, hrunc_tail): keep it right after the banner
; u32_dbl -- DAC := DE:HL, unsigned, as a double (DE x 65536 + HL), through the NMS 1200's entries: $46FF (an unsigned
; word to a single, through CALBAS), $325C (DAC x the single BC:DE, a double), $3042 (to a double), $269A (DAC += ARG).
; Evidence: evidence/AE_nmscalbas_ref.out (LOF and LOC on the NMS 1200).
u32_dbl:
                push    hl                  ; [the low word]
                ex      de,hl
                call    udb_sng             ; DAC := the high word
                ld      bc,$6545
                ld      de,$6053            ; the single 65536
                call    $325C
                ld      hl,FAC
                ld      de,ARG
                ld      bc,8
                ldir                        ; ARG := the high part
                pop     hl
                call    udb_sng             ; DAC := the low word
                call    $3042
                jp      $269A               ; DAC += ARG


fw_io:
                pop     hl
                pop     hl                  ; [idx][cnt]
fren_ioerr:
                call    fren_miss           ; clr_f306, Cy = 1 (A $FF, overwritten)
                ld      a, 2                ; generic FDC I/O error (fdc_read_data convention)
                ret
; mk_sng -- DAC as a single. For an integer FRCSNG goes on in page 1, where this ROM is, so that one goes there itself.
mk_sng:
                call    num_chk
                jp      nc,$2FB2            ; FRCSNG
                ld      hl,(FAC+2)
                or      h                   ; (A = 2)
                jp      p,udb_sng           ; (an unsigned word)
                ex      de,hl
                ld      hl,0
                sbc     hl,de               ; CF = 0 from the or
                call    udb_sng
                ld      hl,FAC
                set     7,(hl)              ; the sign
                ret

; ms_mks / ms_mkd -- H.MKS / H.MKD: the argument as a single through the Math-Pack's FRCSNG ($2FB2), then the
; string of its packed bytes. A double is the single with four zero mantissa bytes appended, exact in this BCD
; form, so MKD$ widens here instead of calling FRCDBL, whose published address does not hold on every MSX1.
; Evidence: evidence/AE_fbmkd_acc.out (row mks).
ms_mks:
                call    mk_sng
                ld      c,4
                jr      ms_mkstr
ms_mkd:
                ld      a,(FACTYP)
                cp      8
                ld      c,a                 ; 8: already a double
                jr      z,ms_mkstr
                call    mk_sng
                ld      hl,0
                ld      (FAC+4),hl
                ld      (FAC+6),hl
                ld      c,8
; ms_mkstr -- a string function's result from the C bytes at DAC (C = 2, 4 or 8; an integer at DAC+2), as the
; NMS 1200's MKI$ builds it, through MS-BASIC's own entries: STRINI ($6627, through CALBAS) takes C bytes of
; string space (collecting, or Out of string space, as that BASIC does) and leaves DSCTMP = [C, body] with
; DE = the body; $2F10 copies VALTYP bytes of DAC there; $2EF3 copies DSCTMP onto the temporary at TEMPPT.
; Each BASIC places the body by its own FRETOP convention, which a hand-made allocation here could not.
; Evidence: disk/docs/overview/basic-hooks.md, "A string result".
ms_mkstr:
                ld      a,c
                ld      (FACTYP),a          ; VALTYP = C: MKD$ widened a single in place
                ld      ix,$6627            ; STRINI
                call    hkd_calbas          ; DE = the body
                ex      de,hl
                call    $2F10               ; DAC to the body, by VALTYP
                ld      a,3
                ld      (FACTYP),a          ; VALTYP 3: $2EF3 moves a descriptor
                ld      de,DSCTMP
                ld      hl,(TEMPPT)
                ld      (FAC+2),hl          ; DAC+2 := the temporary
                call    $2EF3               ; DSCTMP to it; HL past it
                ld      (TEMPPT),hl
                jp      hk_fn_exit
; ram_room -- the free RAM from the arrays' end (STREND) to the STACK, less 256 B for the caller's own calls: HL = its
; size (0: none), DE = STREND. Not FRETOP: the stack lies between the arrays and the strings, so FRETOP - 64 would
; reach over the live stack on a full machine. FORMAT's work area and BLOAD ,S's buffer.
ram_room:
                ld      hl,-256
                add     hl,sp
                ld      de,(STREND)
                sbc     hl,de               ; the add's CF (always set: SP > 256) takes one byte more -- harmless
                ret     nc
                jp      hl_zero
; mfl_rec -- FIELD (disk/kernel-console.asm): HL = a block -> HL = its record.
mfl_rec:
                ld      de,4
                add     hl,de
                ld      a,(hl)
                cp      9                   ; a drive is 0 to 8
                ccf
                jr      c,fc_if_cy          ; a device's file has no record: Illegal function call
                inc     de                  ; 9 - 4
                add     hl,de
                ret

; --- hk_field: FIELD's body, run in the disk ROM -----------------------------
; disk/docs/hooks/H.DSKF.md for the hook.
;
; The thinnest handler in the ROM: FIELD is a parse, a channel classify and a write into each variable's own descriptor,
; none of it disk work, so what moves here is the decision to run, not a body. It is here because main gating on
; H_FIELD and then doing the job anyway would discard the answer of any ROM that claims the cell.
;
; The loop exists because the item bundle returns a carry: main's field_item parses one `w AS v$`, checks the ERR 50
; bound, stores it and reports whether a comma followed, so the crossings scale with the item count (1 + N), unlike
; LSET/RSET's fixed three.
;
;   in   TEMP2 = the statement cursor, just past the FIELD token
;   out  the statement is done; TEMP2 = the resume cursor
;        CF = 1 (claimed), which is what chan_gate tests
;
; No FIELD layout is known here: the layout is the variable descriptor's, which is main's, so nothing is
; hand-mirrored in this ROM.


; ms_cvi / ms_cvs / ms_cvd -- H.CVI / H.CVS / H.CVD. Contract: disk/docs/hooks/H.CVI.md, H.CVS.md, H.CVD.md.
; As the NMS 1200's, $2F08 moves the bytes into DAC by VALTYP (an integer to DAC+2).
ms_cvd:
                ld      c,8
ms_cv:
                push    bc
                call    hkd_frestr          ; HL = the descriptor
                pop     bc
                ld      a,(hl)              ; the length
                cp      c
fc_if_cy:                                   ; (also bsv_chk's, with CF = 1)
                ld      a,5                 ; Illegal function call
                jp      c,hk_err_exit
                ld      a,c
                ld      (FACTYP),a          ; VALTYP = the width: $2F08 moves that many bytes
                call    str_at                 ; HL = the bytes
                call    $2F08               ; into DAC by VALTYP
                ld      a,c
                jp      dskf_fac

; --- install_basic_hooks: claim every BASIC-extension hook this ROM answers --
; Table-driven (hook_tab below). disk/docs/overview/basic-hooks.md, "Our implementation". Clobbers A, BC, DE, HL.
; --- hk_errp: print the disk error codes this ROM hosts ---------------------
; Layout source: MSX2 Technical Handbook §2 (the hook table: H.ERRP $FEFD is the error-print hook a disk ROM claims; CALLF
; stub layout as install_hook) and the BIOS entry list (CHPUT $00A2). Texts: black-box CF-3300 (`ERROR 66/68/69/70` in a
; program: `Disk full`, `Disk write protected`, `Disk I/O error`, `Disk offline`; `Disk full` read off the CF-3300's screen on
; a disk with no free cluster). "Disk " once, then the code's suffix: the (code - 66)-th 0-terminated string after it; 67
; is not a disk message (an empty one holds its place). No pointer table.
; MS-BASIC's convention on any BASIC: the code in E; after the hook BASIC prints the E-th 0-terminated string from HL
; (measured). A code printed here returns E := 0, HL := $FB23 (the second interface's drive
; count: 0 with one), an empty string; any other code returns with E / HL as they came
; (BASIC prints its own). zerobas (basic/errtext.asm) reads E. It hosts 60..71.

; --- fdc_wp_chkrdy: the write path's NOT READY test ---------------------------
; WD2793 data sheet via MSX2 Technical Handbook (type-I status bit 7 = NOT READY); the read command reports it on its
; own, the write command with no medium is accepted and completes clean on the emulated FDC (measured, 3/3), so the
; write path asks the seek's status first. Out: CY, A = 2 (not ready) / NC.

bdd_hand:
                pop     af
                ld      c, a                ; DSKIO's code
                pop     af                  ; A = the drive, Cy = a write
                push    af
                ld      b, a
                sbc     a, a
                and     1
                or      c
                ld      c, a                ; C = the code | the write bit
                ld      a, b                ; A = the drive
                ld      b, 1
                push    bc
                ld      hl, (DISKVE)
                call    vec_call            ; the handler, page 1 on RAM (disk/pageenv.asm)
                ld      a, c                ; the answer
                pop     bc                  ; B = 1, C = the code | write: what Ignore returns
                dec     a
                jp      z, bdd_retry        ; 1 Retry
                jp      p, $0000            ; 2 Abort: the warm boot
                ; Ignore on a NOT-READY read into the directory buffer is a
; bdd_nr -- Z when an Ignore must go round again -- the code in C is not ready on a READ
; (2: the write bit clear) and the read's destination (bdos_dskio's saved HL, SP + 8 here) is
; FAT_MBUF ($EB95): the directory and mount sectors, the CF-3300's own directory buffer. On an
; emptied drive the CF-3300 re-asks SFIRST / FOPEN for ever, while RDABS (into the DTA; also past
; the last cylinder, code 2 too) and RDSEQ (into $ED95) take the Ignore. A = $FF ("ignored") either way.
; Evidence: evidence/AE_edr_scen2.out.
                ld      a, c
                cp      2
                jr      nz, bnr_out
                ld      hl, 7
                add     hl, sp
                ld      a, (hl)             ; the saved HL's high byte
                cp      high FAT_MBUF
bnr_out:
                ld      a, $FF
                jp      z, bdd_retry        ; Retry, as the CF-3300 (it asks again, for ever); A = $FF either way
                pop     hl                  ; 0 Ignore: A = $FF already
                pop     hl
                pop     de
                pop     hl
                or      a                   ; Cy = 0, A = $FF: "ignored"
                ret
; dsel_bdos -- the single drive's A: / B: swap, the one routine for BASIC, MSX-DOS, FORMAT and the
; DSKIO / DSKCHG entries. One physical drive, two logical ones. Addressing the one the drive does not hold prints,
; after a CR LF even at a line's start, "Insert diskette for drive B:" / "and strike a key when ready", waits for a
; key typed after it (no echo, consumed), prints CR LF and carries on; the same drive again is silent, as the CF-3300. DSK_CURDRV
; is the drive held now. A swap writes the held sector and a dirty FAT image first and drops the image (cur_set).
; Text and key go through the console bodies, which page the BIOS in themselves.
;   in   A = a drive code (0 the default, 1 A:, 2 B:; bit 7 ignored, attr_hl). The default is $F247 + 1:
;        A: under BASIC unless a $F37D SELDSK moved it. Past B: nothing happens.
;   out  Cy = 1 after a swap, 0 when the drive held it. Keeps IX. Under BASIC, B: with one drive (CTRL at power-on)
;        raises Bad drive name.
; Evidence: evidence/dskib_run.out, evidence/XB2_stock.out, evidence/phydrv.out.
dsel_bdos:
                and     $7F
                jr      nz, dsb_named
                ld      a, (CURDRV_CELL)
                inc     a
dsb_named:
                dec     a
                cp      2
                jr      c, dsb_ok
                ld      hl, DRVCNT
                cp      (hl)
                ret     nc
dsb_ok:
                ld      hl, DSK_CURDRV
                cp      (hl)
                ret     z                   ; held already: silent, Cy = 0
                ld      e, a
                in      a, ($A8)
                and     3                   ; page 0's primary slot: 0 = the BIOS (BASIC)
                call    z, dsl_bcheck
                ld      a, e
                ; the old diskette's writes first; keeps A
; cur_set -- a swap's first act: the held sector and a dirty FAT image written while the old diskette is still
; the drive's (img_inval), the image dropped (the other disk's FAT is not the image's), then DSK_CURDRV := A.
; The CF-3300 writes the cell after its writes: a two-disk COPY whose pass ends mid-sector keeps that sector
; on the destination's diskette (evidence/AE_copyab2_twodisks.out). In: HL = DSK_CURDRV. Keeps A, HL.
                push    af
                call    img_inval           ; (A, F only)
                call    dbt_clr             ; the data buffer's sector is the other drive's: the tag names no drive
                pop     af
                ld      e, a
                or      (hl)                ; C: or D: selected, now or before: they and B: share one image
                ld      (hl), e
                and     2
                jr      z, dsb_own
                ld      a, $FF
                ld      (DIR_LAST), a       ; so the next use mounts (mnt_if)
dsb_own:
                ld      a, e
                call    own_drv
                ccf
                ret     c                   ; a later ROM's drive: that one asks for its diskettes itself
                ld      hl, (DRV_NUM)       ; L
                bit     1, l
                ld      hl, DRV_SEL         ; the drive the controller has,
                jr      nz, dsb_was
                ld      l, low G_DRV        ; or the letter whose diskette the one drive holds
dsb_was:
                cp      (hl)
                scf
                ret     z                   ; that one still (C: was between)
                push    hl
                call    drv_sw
                pop     hl
                scf
                ret     nz                  ; two drives: no prompt
                ld      (hl), a
                add     a, 'A'
dsl_ask:
                call    dsl_say
                call    key_fresh
; dsb_nl -- CR LF. Out: Cy = 1.
dsb_nl:
                ld      hl, dsl_text_nl
                call    fmt_pr
                scf
                ret
; $5454 is the canonical BDOS $06 DIRIO entry (BDOS $02 CONOUT comes in at $53A7). Output through it is raw: the
; console column ($F237) is left alone whatever C and $F306 hold, for the DOS's DIRIO calls and for direct callers
; such as the early sign-on alike (evidence/C54_run.out). Output through conout_body gets the console checks, the
; printer echo, TAB expansion and the column count.
; The caller's AF is pushed first, before anything touches flags: callers rely on their entry
; flags surviving the call (the kernel path tests them for line-wrap bookkeeping).
; dirio54 -- the $5454 entry: E = $FF reads a key (or 0) without waiting, echo or a ^C check, for every
; caller and whatever C holds, as on the references; any other E is written raw (conout_dirio_out).
; BDOS $02 at $53A7 still prints $FF.
; Evidence: evidence/DIRIO54_run.out.
c54_in:
                pop     af
; DIRIO's input. Non-blocking read: CHSNS ($009C); if a key is queued, CHGET ($009F) it (no echo, per the
; published DIRIO contract) and return A=char; else A=$00. B/C/D/E survive (§5.3); HL is
; overwritten by the kernel's own exit mirror regardless (§5.2).
; CLEAN-ROOM: published DIRIO contract (map.grauw.nl) + CHSNS ($009C, the same
; documented MSX BIOS class as CHGET/CHPUT already used here); no oracle bytes.
                call    const_body          ; a waiting key into an empty hold; A = 0, Z: none held
                ret     z
                                            ; the held key, the hold emptied
; hold_get -- the console's held key (const_body, disk/runtime.asm): Z: A = the key, the hold emptied; NZ: none
; held (A clobbered). Other registers kept.
hold_get:
                ld      a, (HOLD_F)
                inc     a                   ; $FF -> 0
                ret     nz
                ld      (HOLD_F), a
                ld      a, (HOLD_K)
                ret

; The conversion and verb hooks, those the CF-3300's disk ROM claims (black box),
; each named in the MSX2 TH table. A row is the cell's index in the hook area (one byte; every cell here is an MSX hook,
; 5 B apart, $FDEF..$FFAC) and the handler. tools/check_dead_code.py reads the `hookrow` lines.
; Evidence: disk/docs/overview/basic-hooks.md.
HOOK_LO         equ     H_TIMI              ; the lowest cell in the table
hookrow         MACRO   cell, handler
    IF (cell - HOOK_LO) - ((cell - HOOK_LO) / 5) * 5
                db      HOOKROW_CELL_NOT_ON_A_5_BYTE_STEP
    ENDIF
    IF cell < HOOK_LO || (cell - HOOK_LO) / 5 > 254
                db      HOOKROW_CELL_OUT_OF_RANGE
    ENDIF
                db      (cell - HOOK_LO) / 5
                dw      handler
                ENDM
; posd_bytes -- H.POSD's cell as the NMS 1200 writes it: `inc sp / inc sp / jp $6F1D`, MS-BASIC's name parse
; going on past its own Bad file name for a name that starts with `*`. INIT copies it, and the copy leaves HL at
; hook_tab. Evidence: evidence/AE_posd_cell.out.
posd_bytes:
                db      $33, $33, $C3, $1D, $6F
hook_tab:
                hookrow H_TIMI, ms_timi      ; the motor's switch-off (TIMI_SAVE holds the earlier claim)
                hookrow H_DSKF, hk_dskf
                hookrow H_MKI,  ms_mki
                hookrow H_MKS,  ms_mks
                hookrow H_MKD,  ms_mkd
                hookrow H_CVI,  ms_cvi
                hookrow H_CVS,  ms_cvs
                hookrow H_CVD,  ms_cvd
                hookrow H_NAME, hk_name
                hookrow H_KILL, hk_kill
                hookrow H_FILE, hk_files     ; FILES and LFILES
                hookrow H_LSET, ms_lset
                hookrow H_RSET, ms_rset
                hookrow H_FIELD, ms_fiel
                hookrow H_DSKO, hk_dsko
                hookrow H_DSKI, hk_dski
                hookrow H_COPY, hk_copy
                hookrow H_ERRP, hk_errp      ; the texts of the disk error codes
                hookrow H_FORM, hk_format_gate ; CALL FORMAT's menu and dispatch
                hookrow H_DGET, ms_dget      ; GET / PUT's record I/O
                hookrow H_NOFO, ms_nofo
                hookrow HPHYD, phyd_ent      ; a foreign MSX-BASIC or MSX-DOS host reaches DSKIO here
                hookrow H_RUNC, hrunc_h      ; phase 2 and the DOS boot
                hookrow H_GETP, ms_getp      ; MS-BASIC's channel hooks (disk/docs/overview/file-channels.md)
                hookrow H_PARD, ms_pard
                hookrow H_NODE, ms_node
                hookrow H_NULO, ms_nulo
                hookrow H_INDS, ms_inds
                hookrow H_BAKU, ms_baku
                hookrow H_FILO, ms_filo
                hookrow H_BINS, ms_bins
                hookrow H_EOF,  ms_eof
                hookrow H_LOC,  ms_loc
                hookrow H_LOF,  ms_lof
                hookrow H_NTFL, ms_ntfl
                hookrow H_BINL, ms_binl
                db      $FF                 ; the end

