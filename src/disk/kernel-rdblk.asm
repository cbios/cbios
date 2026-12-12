; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
; Part of zerobas-disk, included by disk.asm in layout order (build with `pasmo -I disk`).
; Random block read, the MKS$ / CVI / FIELD / DSKF hooks and the hook table.
; CLEAN-ROOM: every constant, address and algorithm here traces to a public source
; or a black-box oracle probe; nothing is derived from disassembly. See zerobas's disk/PROVENANCE.md.

; ===== k47b2_body: BDOS RDBLK ($27), disk/docs/bdos/RDBLK.md =====
; Reached only via the k_47B2 veneer's `jp`.
;
; Positions to the FCB's random-record field (FCB+33..35), then transfers up to HL records of the FCB's record
; size (FCB+14..15, 0 -> 128), zero-padding a final partial record, and reports the true delivered count. RR is
; advanced by the delivered count on return (§2/§3.2). Entry DE = FCB ptr, HL = requested count; both registers are
; reused for FCB-field reads, so the count is parked in RDBLK_REQ and the FCB ptr stays on the stack (popped for the
; RR write-back and the IY return).
k47b2_body:
                call    fcb_drv             ; selects the FCB's drive (mnt_if may mount)
                push    de                  ; save the FCB ptr (RR write-back, IY return)
                ; RDBLK_REQ and the record size (FCB+14..15, 0 -> 128)
                call    rdblk_rs            ; shared with bdos_rdblk
                ; RR start <- FCB+33..35 (24-bit) -> RDBLK_RRSTART
                pop     hl                  ; HL = FCB ptr, kept on the stack
                push    hl
                ld      de, 33
                add     hl, de
                ld      de, RDBLK_RRSTART
                call    ldir3               ; RDBLK_RRSTART := FCB+33..35
                ; DTA <- (DOS_DTAPTR) -> RDBLK_DST
                ; the kernel's SETDTA touches only DOS_DTAPTR, never BDOS_DTA
                call    dta_from_dos
                ld      (RDBLK_DST), hl
                ; position from the FCB
                ; No re-mount, re-find or per-byte skip: the CF-3300 keeps a running cluster in the FCB (published layout, read
                ; as data after FOPEN / block 0 / block 5): +26 first cluster, +28 the last cluster accessed, +30 its index in the
                ; chain. Size from +16..19 and first cluster from +26 are both filled by FOPEN, so two FCBs stay two files. Start
                ; offset O = RR x RS, target cluster index ci = O / (512 x spc); walk the chain from +28/+30 when that is at or
                ; before ci (else from +26), write ci's cluster back to +28/+30, prime the iterator at O's sector. Geometry is
                ; mounted only when it has never been read.
                ld      hl, 0
                ld      (RDBLK_DONE), hl    ; no records delivered yet
                                            ; (also the count the EOF exits write back)
                pop     ix
                push    ix                  ; IX = the FCB (k47b2_seek's input)
                call    k47b2_seek          ; Cy = 1 -> nothing to deliver
                jr      c, k47b2_eof
k47b2_pos_done:
                ; transfer loop (zero-pad variant of rdb_recloop_body)
                ; A partial record (>= 1 byte already copied) is recovered by comparing RDBLK_CNT (bytes still owed) against
                ; RDBLK_RECSIZE: CNT < RECSIZE iff a byte already landed, so no flag cell is needed.
k47b2_xfer_rec:                             ; no `or a`: CF = 0 on both entries
                ld      hl, (RDBLK_DONE)    ; (fall-through after `jr c, k47b2_eof`; recdone
                ld      de, (RDBLK_REQ)     ; via `jr z` after `or l`)
                sbc     hl, de
                jr      z, k47b2_ok         ; all requested records delivered -> A=0
                ld      hl, (RDBLK_RECSIZE)
                ld      (RDBLK_CNT), hl     ; bytes still to copy for this record
k47b2_xfer_byteloop:
                ld      hl, (RDBLK_CNT)
                ld      a, h
                or      l
                jr      z, k47b2_xfer_recdone       ; whole record copied -> next record
                call    k47b2_run           ; Cy = 0: a run of buffered bytes went in
                jr      nc, k47b2_xfer_byteloop     ; (every counter moved); Cy = 1: one byte, below
                call    k47b2_nextbyte      ; A = next byte / Cy=1 EOF or chain end
                jr      c, k47b2_xfer_eofcheck
                call    dta_put_cnt
                                            ; Evidence: scratchpad/p1dta_run.out.
                jr      k47b2_xfer_byteloop
k47b2_xfer_eofcheck:
                ; EOF or chain end, treated alike. A partial record (CNT < RECSIZE: a byte already copied) is zero-padded and counted
                ; as any record; a clean boundary (CNT == RECSIZE, no bytes copied) is EOF, uncounted.
                ld      hl, (RDBLK_CNT)
                ld      de, (RDBLK_RECSIZE)
                or      a
                sbc     hl, de
                jr      z, k47b2_eof        ; clean boundary -> EOF, uncounted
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
                ; one exit: both A values meet here
k47b2_ok:
                xor     a                   ; A = $00: all requested records delivered
                jr      k47b2_return
k47b2_eof:
                ld      a, 1                ; A = $01: EOF first
k47b2_return:
                ld      e, a                ; E = the 0/1 result (A is clobbered by the 24-bit add)
                ; RR := entry RR + delivered count (24-bit, carry via ADC) into FCB+33..35; a count of 0 leaves RR unchanged (§3.2
                ; step 9). The entry FCB ptr is popped into IY: the IY-return contract (§5.4/§8.50), and iy+33..35 addressing.
                pop     iy                  ; IY = entry FCB ptr
                ld      hl, (RDBLK_DONE)    ; HL = records delivered
                ld      a, (RDBLK_RRSTART)
                add     a, l
                ld      (iy+33), a
                ld      a, (RDBLK_RRSTART + 1)
                adc     a, h
                ld      (iy+34), a
                ld      a, (RDBLK_RRSTART + 2)
                adc     a, 0
                ld      (iy+35), a
                ; BC = HL = records delivered (the count returned across the $47B2 boundary, §1-Q3)
                ld      b, h
                ld      c, l
                ld      ix, (DPBLIST)       ; IX = the drive-A DPB (§8.50), as published at $F355
                call     clr_f306   ; dispatcher-flag rule
                ld      a, e                ; A = the 0/1 EOF result
                ret

; k47b2_nextbyte: the transfer loop's byte fetch.
;   out: Cy = 0, A = the next file byte (BDOS_BYTESLEFT > 0; rdblk_getbyte advances BDOS_BYTESLEFT and the sector buffer)
;        Cy = 1  BDOS_BYTESLEFT == 0 (clean EOF) or rdblk_getbyte's chain end; the caller treats both alike
;        (§3.2 step 7/8)
k47b2_nextbyte:
                ld      hl, BDOS_BYTESLEFT
                ld      a, (hl)
                inc     hl
                or      (hl)
                inc     hl
                or      (hl)
                inc     hl
                or      (hl)
                jp      nz, rdblk_getbyte      ; BYTESLEFT != 0: fetch
                scf                                 ; BYTESLEFT == 0: Cy = 1, clean EOF
                ret

; k47b2_run: the transfer loop's run copy. The byte path costs ~750 T a byte, ~110 ms of CPU a sector, so every next
; sector's slot is missed and waits a revolution; COMMAND.COM loads a .COM with one $27 at RS = 1 (count = the size,
; DTA $0100), so the run path is what matters. It copies n = min(255, BDOS_BYTESLEFT, the bytes still in SECTOR_BUF,
; the bytes owed) in one LDIR, owed being this record's RDBLK_CNT or, at RS = 1, the records still asked for (REQ -
; DONE), each one byte. It moves every counter the byte path moves: BYTESLEFT (bl_sub_a), CNT and DONE (at RS = 1:
; DONE += n - 1 and CNT := 0, so k47b2_xfer_recdone counts the last), RDBLK_BUFPOS and RDBLK_DST. n = 0 leaves
; everything to the byte path: the buffer used up (the refill is rdblk_getbyte's), BYTESLEFT = 0 (the EOF and zero-pad
; tail), or the DTA in the last 256 bytes of a 16 KB page (no run crosses a page). A page-1 DTA goes through P1_BLIT
; (dta_put's rule); any other is a plain LDIR.
;   in  (the byte loop, RDBLK_CNT <> 0)   out  Cy = 0 a run went in / Cy = 1 nothing moved
;   Trashes A, BC, DE, HL.
k47b2_run:
                ld      a, (RDBLK_DST + 1)
                or      $C0
                add     a, 1
                ret     c                   ; the DTA in a page's last 256 bytes: the byte path
                ld      b, $FF              ; B = n, at most 255
                call    kr_avail            ; n <= BYTESLEFT, n <= 512 - RDBLK_BUFPOS
                ld      hl, (RDBLK_RECSIZE)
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
                ret     c                   ; n = 0: the byte path
                call    bl_sub_a            ; BYTESLEFT -= n; BC = n, Cy = 0
                ld      hl, (RDBLK_CNT)
                sbc     hl, bc
                jr      nc, kr_cnt          ; within the record: CNT -= n
                ld      hl, (RDBLK_DONE)    ; RS = 1, n > 1: DONE += n - 1,
                add     hl, bc
                dec     hl
                ld      (RDBLK_DONE), hl
                ld      h, b                ; CNT := 0 (B = 0): xfer_recdone counts the n-th
                ld      l, b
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
; last); Cy = 1: not taken, or the read failed -- the byte path's refill reads it again and reports.
; Evidence: scratchpad/AE_copymotor.out.
kr_whole:
                ld      a, h
                cp      2
                ret     c                   ; under 512 owed
                rra                         ; (Cy = 0) A = the whole sectors owed
                ld      c, a
                ld      a, (BDOS_BYTESLEFT + 2)
                or      a
                jr      nz, kw_left         ; 64 KB or more left: more than the 127 sectors owed at most
                ld      a, (BDOS_BYTESLEFT + 1)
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
                ld      a, (FAT_SECPERCLUS)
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
                ld      a, (FAT_SECPERCLUS)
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
                call    dskio_calslt
                pop     bc
                ret     c
kw_adv:
                push    bc
                call    frs_head            ; the next cluster when this one is used up
                call    frs_inc
                ld      hl, (BDOS_BYTESLEFT + 1)
                dec     hl
                dec     hl
                ld      (BDOS_BYTESLEFT + 1), hl ; BYTESLEFT -= 512
                ld      hl, RDBLK_DST + 1
                inc     (hl)
                inc     (hl)                ; DST += 512
                ld      hl, (RDBLK_DONE)
                inc     h
                inc     h
                ld      (RDBLK_DONE), hl    ; DONE += 512
                pop     bc
                djnz    kw_adv
                dec     hl
                ld      (RDBLK_DONE), hl    ; DONE -= 1: xfer_recdone counts the last
                ld      h, b
                ld      l, b                ; (B = 0: the loop ran out)
                ld      (RDBLK_CNT), hl
                or      a                   ; Cy = 0
                ret

; wrrnd_extend: WRRND ($22) past-EOF file-size extension. Called by wrrnd_body right after the record's write_sector
; succeeds, before the CR side effect: grows the file's recorded size when a random-record write lands past the previous
; end of file.
;
; in:  IX = kernel FCB-copy pointer ($DA40); ix+16..19 = current size (LE), ix+33 = r0 (the record just written,
;      0..255), ix+1 = the 11-byte 8.3 name.
; out: ix+16..19 updated in place if the write extended the file; Cy = 0 (the directory entry is written at FCLOSE).
; Trashes AF/BC/DE/HL; IX preserved.
;
; newsize = max(oldsize, (r0+1)*RECSIZE), with r0+1 (<= 256) formed as 16 bits before the x128 shift; the product is
; <= 32768, so its high word is 0. If oldsize's high word (ix+18/19) is nonzero, oldsize is >= 65536 > newsize and old
; wins. Otherwise a 16-bit unsigned compare of newsize against oldsize's low word decides: newsize <= oldsize skips
; the extension, so a within-file WRRND leaves the size unchanged.
wrrnd_extend:
                ld      a, (ix+18)
                or      (ix+19)
                ret     nz                  ; oldsize >= 65536: old wins, no extension
                ; A = 0 from here (the `ret nz` proved +18/+19 are zero), so they are not stored. old - new answers both
                ; no-extension cases with one `ret nc`; the new size is stored from DE.
                ld      l, (ix+33)          ; L = r0
                ld      h, a
                inc     hl                  ; HL = r0+1 (<= 256, safe before the x128 shift)
                call    hl_x128            ; HL = (r0+1)*RECSIZE = newsize (<= 32768)
                jp      dwr_szcmp           ; dout_write's own size := max(size, HL), then `xor a / ret`: A = 0, Cy = 0 on both exits
                ; The directory entry is not written here: the CF-3300 leaves it alone until FCLOSE (measured: FSIZE of an open file it
                ; grew by random writes answers the entry's old size), and FCLOSE writes the size from the FCB.

; --- the disk ROM's banner line (docs/disk-rom-layout.md) -------------------
; Own text, own code: nothing here is derived from any reference ROM. The only external facts are documented
; BIOS/cartridge interface points: CHPUT ($00A2) and the disk-ROM entry table, MSX2 Technical Handbook (see
; disk/PROVENANCE.md). The CF-3300 prints `Disk BASIC version 1.0` from its disk ROM under the main banner. No version
; number: the main banner already carries one, and a second would have to be kept in step with it.
; CHPUT direct: during the boot scan page 0 is still the main ROM, so conout_emit_e's page-0 swap is not needed.
; Every register is preserved because `init` falls through into boot_disk.
; Evidence: probes/disk/dosl/d6rand.asm, scratchpad/dosl_d6_3.out.
disk_show_banner:
                push    af
                push    bc
                push    de
                push    hl
                ld      hl, disk_banner
                call    hke_pr              ; CHPUT, 0-terminated
                jp      wfk_pops            ; pop hl / de / bc / af, ret
disk_banner:
                db      "ZB Disk BASIC 1.0"  ; both hosts print it
disk_crlf:      db      13,10,0             ; (also the hand-over's CR LF, hrunc_tail)

; u32_dbl -- DAC := DE:HL, unsigned, as a double (DE x 65536 + HL), through the NMS 1200's entries: $46FF (an unsigned
; word to a single, through CALBAS), $325C (DAC x the single BC:DE, a double), $3042 (to a double), $269A (DAC += ARG).
; Evidence: scratchpad/AE_nmscalbas_ref.out (LOF and LOC on the NMS 1200).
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
udb_sng:
                ld      ix,$46FF
                jp      hkd_calbas

; ms_mks / ms_mkd -- H.MKS / H.MKD: the argument as a single through the Math-Pack's FRCSNG ($2FB2), then the
; string of its packed bytes. A double is the single with four zero mantissa bytes appended, exact in this BCD
; form, so MKD$ widens here instead of calling FRCDBL, whose published address does not hold on every MSX1.
; Evidence: scratchpad/AE_fbmkd_acc.out (row mks).
ms_mks:
                call    $2FB2               ; FRCSNG
                ld      c,4
                jr      ms_mkstr
ms_mkd:
                ld      a,(FACTYP)
                cp      8
                ld      c,a                 ; 8: already a double
                jr      z,ms_mkstr
                call    $2FB2               ; FRCSNG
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
;   in   FN_RESUME = the statement cursor, just past the FIELD token
;   out  the statement is done; FN_RESUME = the resume cursor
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
                inc     hl
                ld      a,(hl)
                inc     hl
                ld      h,(hl)
                ld      l,a                 ; HL = the bytes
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
; (BASIC prints its own). zerobas (sub/errmsg.asm) reads E. It hosts 60..71.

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
                ld      hl, (DISKVE)
                ld      e, (hl)
                inc     hl
                ld      d, (hl)
                ex      de, hl              ; HL = the handler; DE = the cell + 1, as the CF-3300's
                ld      a, b                ; A = the drive
                ld      b, 1
                push    bc
                call    jp_hl
                ld      a, c                ; the answer
                pop     bc                  ; B = 1, C = the code | write: what Ignore returns
                dec     a
                jr      z, bdd_retry        ; 1 Retry
                jp      p, $0000            ; 2 Abort: the warm boot
                call    bdd_nr              ; Ignore on a NOT-READY read into the directory buffer is a
                jr      z, bdd_retry        ; Retry, as the CF-3300 (it asks again, for ever); A = $FF either way
                pop     hl                  ; 0 Ignore: A = $FF already
                pop     hl
                pop     de
                pop     hl
                or      a                   ; Cy = 0, A = $FF: "ignored"
                ret
bdd_retry:
                pop     af
                pop     bc
                pop     de
                pop     hl
; bdos_dskio: dskio for the BDOS's own transfers (write_sector, dskio_calslt -> read_sector, RDABS / WRABS; never the
; published $4010, whose raw codes PHYDIO and Disk BASIC expect). Same interface as dskio. On an error, when a
; disk-error handler is installed (DISKVE ($F323) names a cell holding its address; init zeroes the high byte under
; BASIC (install_basic_hooks), MSX-DOS's own leaves $D609) the handler is entered as on the CF-3300 (black box):
; A = the drive, B = 1, C = DSKIO's code | 1 for a write. Its answer in C: 1 Retry (the same transfer again), 2 Abort (a
; warm boot: the CF-3300 lands at COMMAND.COM's prompt), 0 Ignore: Cy = 0 with A = $FF (dskio's own success leaves
; A = 0), so FMAKE carries on and RDABS / WRABS tell the two apart. With no handler: dskio's result, every register
; as it left it (BASIC's route).
; Evidence: scratchpad/AE_fbdrvtbl.out, scratchpad/AE_fberrp.out, scratchpad/XE2_ign_stock.out,
;   scratchpad/XE3_stock.out, scratchpad/XE4_scr_stock.out.
bdos_dskio:
                push    hl
                push    de
                push    bc
                push    af
                call    dskio
                jr      nc, bdd_drop
                push    af
                ; A failed transfer (a disk taken out, write-protected, unreadable): the next mount loads in full, not the 2-second skip.
                ; IMG_ST only: FAT_SECPERCLUS stays, since an Ignore lets the operation carry on with its geometry. A dirty image (bit 7)
                ; stays dirty, so a failed write-back is written again by the next img_flush, and the full mount keeps it rather than
                ; read the disk's older FAT over it.
                ld      a, (IMG_ST)
                and     $80
                ld      (IMG_ST), a
                ld      a, (DISKVE + 1)     ; the key: a handler cell outside page 0
                or      a
                jr      nz, bdd_hand
                pop     af
bdd_drop:                                   ; drop the saved inputs, nothing else touched
                inc     sp
                inc     sp
                inc     sp
                inc     sp
                inc     sp
                inc     sp
                inc     sp
                inc     sp
                ret

; seldsk_set: BDOS $0E SELDSK: E = the drive (0 A:, 1 B:) -> A = the logical-drive count (DRVCNT, $F347). The drive is stored in
; $F247 (CURDRV_CELL) as on the CF-3300 (measured), so CURDRV answers it. An E past the count leaves $F247
; alone (not measured on the reference). Every register but A / F kept.
; Evidence: scratchpad/XB_stock.out.
seldsk_set:
                ld      a, (DRVCNT)
                cp      e
                ret     c
                ret     z               ; E >= the count: not a drive
                push    af
                ld      a, e
                ld      (CURDRV_CELL), a
                pop     af
                ret

; dsel_bdos: fat_mount's drive select (mnt_keep's; the DOS arm's swap invalidates the FAT image before its prompt). A = the drive
; the operation named (DK_FCB_DRV: 0 the default, 1 A:, 2 B:). The default is the current drive, $F247 + 1: 0 under BASIC
; unless a $F37D SELDSK moved it. With the BIOS in page 0 (BASIC) it is drv_select, the DSKIB prompt. Under MSX-DOS (RAM
; in page 0; a machine with its RAM in primary slot 0 would read as BASIC here) the CF-3300 prints, after a CR LF even at
; a line's start, "Insert diskette for drive B:" / "and strike a key when ready", CR LF, and waits for a key,
; through the BDOS console here, since CHPUT and drv_select's calbak into main's page 1 are
; not there. Drives past B: under MSX-DOS are left alone. Under MSX-DOS DK_FCB_DRV is the FCB's own drive (fcb_drv, at every
; BDOS FCB body's head).
; Evidence: scratchpad/XB2_stock.out.
dsel_bdos:
                or      a
                jr      nz, dsb_named
                ld      a, (CURDRV_CELL)
                inc     a                   ; the default: the current drive
dsb_named:
                push    af
                in      a, ($A8)
                and     3                   ; page 0's primary slot: 0 = the BIOS
                jr      nz, dsb_dos
                pop     af
                jp      drv_select          ; BASIC: the DSKIB prompt
dsb_dos:
                pop     af
                cp      3
                ret     nc
                dec     a                   ; 0 A:, 1 B:
                ld      hl, DSK_CURDRV
                cp      (hl)
                ret     z                   ; the drive already holds it: silent
                ld      (hl), a
                call    dsl_say             ; the text; the key, no echo, then CR LF
; dsb_key -- dsel_bdos's tail under MSX-DOS: the key (no echo), then CR LF, as the CF-3300 waits with the
; cursor after "ready". A: fmt_pr's (no caller reads the key).
dsb_key:
                call    innoe_body
dsb_nl:                                     ; fmt_key_nl's CR LF too
                ld      hl, dsl_text_nl
                jp      fmt_pr

; The conversion and verb hooks, each one of the 35 slots the CF-3300's disk ROM claims (black box)
; and each named in the MSX2 TH table. A row is the cell's index in the hook area (one byte; every cell here is an MSX hook,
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
; hook_tab. Evidence: scratchpad/AE_posd_cell.out.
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
                hookrow HPHYD, DSKIO_ENTRY   ; a foreign MSX-BASIC or MSX-DOS host reaches DSKIO here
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

