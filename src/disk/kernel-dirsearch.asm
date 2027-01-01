; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
; Part of zerobas-disk, included by disk.asm in layout order (build with `pasmo -I disk`).
; Directory search (SFIRST / SNEXT), GETALLOC and the FCB-close bodies.
; CLEAN-ROOM: every constant, address and algorithm here traces to a public source
; or a black-box oracle probe; nothing is derived from disassembly. See zerobas's disk/PROVENANCE.md.

; ===== runtime directory search (BDOS SFIRST $11 / SNEXT $12) =============
; sfirst_body / snext_body / dirscan_match: the bodies behind the $4FB8 (SFIRST) / $5006 (SNEXT) page-1 kernel
; entries. They walk our own root directory (fat_mount, then the same sector / entry loops as fat_find), match
; each 8.3 name against the search-FCB pattern (`?` = any one character), copy the found entry (drive byte +
; 32-byte image) to the runtime DTA, and keep the scan position in BDOS_SRCHIDX so SNEXT resumes where the
; prior call stopped. Return A=$00 found / A=$FF exhausted (flags irrelevant to the caller;
; tier2-m19-spec.md §2.4).
;
; Black-box contract (tier2-m19-spec.md §2/§4, call-sequence captures):
;   - entry DE -> the kernel's search-FCB copy: drive byte at +0, 11-byte 8.3 name pattern at +1..+11
;     (DIR issues all-? and lists every entry) (§2.3/§4.5).
;   - the runtime DTA base is the kernel's current-DTA pointer, the work-area word DOS_DTAPTR ($F23D),
;     read fresh each call (§4.1). It receives one drive byte (current drive + 1) then the entry (§4.4).
;   - which entries are seen by their attribute: attr_hl's rule. COMMAND.COM's formatter does the
;     "nn files" count (§4.4/§7).
; CLEAN-ROOM: our own dir walk over our own fat_* layer and the published FCB / directory-entry /
; SFIRST-SNEXT contract; the stock routine's internals were never decoded, only entry/exit registers, call
; counts and one-sided DATA reads of our own memory. See docs/tier2-m19-spec.md.

; setdta_cache_body: the $5058 kernel SETDTA-time entry. Stores the new DTA pointer into DOS_DTAPTR ($F23D),
; so the SFIRST/SNEXT bodies read the runtime DTA from a fixed cell. Reached from the fixed $5058 veneer
; (jp setdta_cache_body).
; CLEAN-ROOM: our own DE->$F23D store plus the observed entry DE=DTA / write-$F23D contract; no stock
; routine internals decoded. See docs/tier2-m19-spec.md.
;   in:  DE = new DTA pointer ; out: ($F23D) := DE ; all registers preserved


; sf_dev -- SFIRST's first act: the scan starts at entry 0. A device name (dev_name: CON, AUX, NUL, LST, PRN,
; whatever the extension) is found here, as the CF-3300 finds it: A 0 and the DTA from a made-up entry -- the
; name, a blank extension, the device code where the attribute goes (the DTA's +13), today's date, zeros --
; through dsm_found, with the index 0, so SNEXT goes on past it. The search FCB is not written.
; Evidence: evidence/DEVNX3_run1.out (COMMAND.COM's COPY CON X searches its source first:
; evidence/COPYCON_bdoswatch.out).
sf_dev:
                ld      a, $FF
                ld      (BDOS_SRCHIDX), a
                call    dev_name            ; Z: a device; HL = its row's end in dev_tab, C
                ret     nz
                pop     af                  ; the body's return: answered here
                ld      a, c
                push    af                  ; the device code
                push    hl
                call    dtag_clr            ; the entry is built over FAT_MBUF
                ld      hl, FAT_MBUF
                ld      bc, 31
                xor     a
                ld      (BDOS_SRCHIDX), a
                call    fill                ; the entry := 32 zeros
                ld      de, FAT_MBUF + 3
                ld      b, 8
                ld      a, ' '
                call    fca_lp              ; +3..10 blanks; DE = +11
                pop     hl                  ; the row's end
                pop     af
                ld      (de), a             ; +11 the device code
                dec     hl
                dec     hl
                dec     hl
                ld      de, FAT_MBUF
                ld      c, 3                ; (B = 0)
                ldir                        ; +0..2 the name
                call    date_fat_word
                ld      (FAT_MBUF + 24), de ; +24..25 the date
                ld      hl, FAT_MBUF
dsm_found:
                ; HL = the matched 32-byte directory entry. The program gets the MSX-DOS "found FCB" (drive + unopened FCB):
                ;   DTA[0]      = the searched drive + 1: DSK_CURDRV, which the mount above set (0 A:, 1 B:), so `B>` with an
                ;                 FCB naming A: gives 1; COMMAND.COM runs a program by opening this entry
                ;   DTA[1..32]  = the entry, then over it DTA[12] = 0, DTA[13] = the attribute, DTA[14] = 0 and DTA[15] = the
                ;                 record count. DIR takes the attribute from DTA[13]
                ; The entry goes to the RAM also in page 1. The other five bytes are stored while this ROM is in page 1, as the
                ; originals do it, so a DTA there keeps its first byte and has the plain entry in the four.
                ; Evidence: evidence/page1dta_probe.out, evidence/srchfcb_ref.out.
                push    hl
                ld      de, (DOS_DTAPTR)
                push    de
                inc     de
                ld      bc, 32
                call    p1_copy
                pop     hl                  ; HL = the DTA
                pop     de                  ; DE = the entry
                ld      a, h
                cp      $7F
                jr      nz, dsm_top
                ld      a, l
                cp      $BD
                jr      c, dsm_done         ; $7FB8-$7FBC are the disk interface's registers
dsm_top:
                ld      a, (DSK_CURDRV)
                inc     a
                ld      (hl), a
                inc     hl
                ld      a, 5                ; a first character 229 is 5 in the directory (name_set)
                call    name_e5
                ld      c, 11               ; (B = 0)
                add     hl, bc
                ex      de, hl              ; DE = DTA + 12
                add     hl, bc              ; HL = entry + 11
                xor     a
                ld      (de), a
                inc     de
                ldi
                ld      (de), a
                inc     de
                push    de
                ld      c, 16               ; (B = 0)
                add     hl, bc              ; HL = entry + 28, the size
                call    rec_cnt
                pop     de
                ld      (de), a
dsm_done:
                xor     a                   ; A = $00 = found
                ret



; --- relocated bodies (tier2-m24-fclose-multicluster-spec.md §6) --

; xb_inst -- copy the transfer block to XFER. Clobbers BC, DE, HL.
xb_inst:
                call    put_block
                dw      xb_end - xb_blk, XFER
; xb_blk .. xb_end, the transfer block, is position-independent: inside it only `jr` / `djnz`, and the absolute `call`s of xb_ram are
; made at XFER, where nothing else runs them. The same bytes move a sector from this ROM (xb_go, IY = FDC_STATUS)
; and, copied to XFER ($EF95, xb_inst) for a buffer in pages 0-1, through the page-2 window (IY = FDC_STATUS +
; $4000). Both references move such a sector with code in that page-3 area, page 1 RAM and the interface in page
; 2, and switch both pages with ENASLT. Evidence: evidence/AE_pagecase_ram.out, evidence/AE_pagecase_slotw.out.
xb_blk:
; xb_ram -- (at XFER only) page 2 := this ROM (its registers at $BFxx), page 1 := the RAM, both with ENASLT ($0024:
; the BIOS's under BASIC, BR_ENASLT's page-3 switch under MSX-DOS); xb_go with C = 0 (no windows: an interrupt's
; slot restore would undo the switch); then page 1 := this ROM, page 2 := the RAM. In: B = the command, HL = the
; buffer. Clobbers every register but IX; IY = FDC_STATUS + $4000.
                push    hl
                push    bc
                ld      a, (HOOK_SLOT)
                ld      h, $80
                call    $0024               ; page 2 := this ROM
                pop     bc
                pop     hl
                call    WA_SEG_RAM          ; page 1 := the RAM
                ld      c, 0                ; masked: page 1 is not this ROM (IY: dskio_route's)
                call    XFER + (xb_go - xb_blk)
                call    WA_SEG_ROM          ; page 1 := this ROM
                ld      a, (RAMAD0 + 2)
                ld      h, $80
                jp      $0024               ; page 2 := the RAM
; xb_go -- the data phase of the command B just issued (CMD_READ or CMD_WRITE): 512 bytes from / to (HL), HL past them.
; Ends at the 512th byte or when the command ends first (the status then says why). IY = the registers (+0 status,
; +3 data). C = 0: interrupts stay off. Else D is how often (0: 256), and the wait for the FIRST byte lets a pending interrupt in after 256 looks at the
; status, 4.4 ms: the next sector on the track has come by then (4.2 ms), so a run of sectors is never disturbed. An interrupt
; that meets the first byte costs the sector and a turn of the disk. On an MSX2 it takes 2 ms, on an MSX1 mostly 0.6. So on
; an MSX1 it is let in every 4.4 ms, as keys are read at each third one only, and else once: the CF-3300 lets
; interrupts in while it waits, the NMS 8250 does not. A byte has to be taken within 32 us (114 T-states) of its DRQ: a look and
; the way to the byte take 109. Clobbers A - E but keeps IX, IY.
; Evidence: evidence/diskwait_probe.out, evidence/fdcseq_win_diag.out, evidence/fdcdi_full.out.
xb_go:
                ld      e, 2                ; two 256-byte halves
                ld      a, b
                ld      b, 0                ; djnz 0 -> 256 iterations
                cp      CMD_WRITE           ; Cy: a read, kept until the first byte
                inc     c
                dec     c
                jr      z, xb_masked
xb_poll:
                ld      a, (iy+0)
                bit     1, a                ; DRQ?
                jr      z, xb_none
                jr      nc, xbw_byte
xbr_byte:
                ld      a, (iy+3)
                ld      (hl), a
                inc     hl
                djnz    xbr_wait
                dec     e
                ret     z
xbr_wait:
                ld      a, (iy+0)
                bit     1, a                ; DRQ?
                jr      nz, xbr_byte
                bit     0, a                ; BUSY?
                jr      nz, xbr_wait
                ret                         ; ended without a DRQ
xb_none:
                dec     c
                jr      nz, xb_poll
                bit     0, a                ; BUSY?
                ret     z                   ; ended without a DRQ
                ei
                nop                         ; a pending interrupt is taken here
                di
                dec     d
                jr      nz, xb_poll         ; (Cy as it was)
xb_masked:
                jr      c, xbr_wait
xbw_wait:
                ld      a, (iy+0)
                bit     1, a                ; DRQ?
                jr      nz, xbw_byte
                bit     0, a                ; BUSY?
                jr      nz, xbw_wait
                ret
xbw_byte:
                ld      a, (hl)
                ld      (iy+3), a
                inc     hl
                djnz    xbw_wait
                dec     e
                jr      nz, xbw_wait
                ret
xb_end:

; dskio_route -- where this sector's 512 bytes at HL go. Keeps BC, DE, HL.
;   pages 2-3: IY = FDC_STATUS (from this ROM), Cy = 0;
;   wholly in pages 0-1: IY = FDC_STATUS + $4000 (through XFER), Cy = 0;
;   across $8000: IY = FDC_STATUS, Cy = 1: through FAT_MBUF (the caller moves the
;   bytes with P1_BLIT).
dskio_route:
                ld      iy, FDC_STATUS
                ld      a, h
                add     a, a
                ccf
                ret     nc                  ; pages 2-3
                call    gate
                jp      nz, drt_g           ; (disk/driver.asm) behind another disk ROM XFER is not ours
                ld      a, l
                add     a, $FF              ; Cy: L <> 0
                ld      a, h
                adc     a, 0                ; the buffer's last byte is below $8000 iff this is below $7F
                cp      $7F
                ccf                         ; Cy: across $8000
                call    c, dtag_clr         ; the bounce overwrites FAT_MBUF
                ret     c
                ld      iy, FDC_STATUS + $4000
                ret
; rnd_rec -- HL = the channel's RECORD, its block's +9 (FCH_HDRSZ): where the CF-3300
; keeps it and where FIELD points a variable's descriptor. IX = the row (dout_blk
; finds the block through FILTAB). Clobbers nothing else.
rnd_rec:
                call    dout_pos            ; HL = block+6
                jp      hl_3                ; block+9
; bdos_seqwrite_body: bdos_seqwrite (tier2-m26-spec.md); disk/fat.asm's bdos_seqwrite is a 3-byte `jp` thunk
; to here, so the body stays clear of the canonical $30 WRABS dispatch address $4720. No external code jumps
; into bsw_ok/bsw_full/bsw_err/wrbytes_add_recsize's middle.
; Evidence: evidence/diskngram.py@75c35e018.
bdos_seqwrite_body:
                ; The writer's state comes from this FCB, per call, as WRBLK's (mnt_if + wrblk_seek): a
                ; mount if never mounted; then swr_pos
                ; (disk/driver.asm) walks to sector n. Nothing of a writer survives in a cell between calls:
                ; two FMAKE'd writers alternate, with BASIC's disk operations in between.
                ; No write mode: the CF-3300 takes SEQWRITE on an FCB that FOPEN opened, and writes at the FCB's
                ; record R (EX * 128 + CR), not at the size. The record goes to sector n = R >> 2 at
                ; (R AND 3) * 128; the sector is read first when it holds file bytes, and the size becomes
                ; max(size, (R + 1) * 128).
                call    mnt_if              ; IX = the FCB (wrseq_body)
                jp      c, bsw_err          ; the mount failed
                ; SEQWRITE's record: HL = R, the FCB's EX * 128 + CR (fcb_rec), Cy: it is past the file's end, size >> 7. The size's
                ; byte 3 is ignored (a 720 KB disk). In: IX = the FCB. Clobbers A, DE.
                call    fcb_rec             ; HL = R
                push    hl
                ld      l, (ix+17)
                ld      h, (ix+18)
                ld      a, (ix+16)
                rla
                adc     hl, hl              ; HL = size >> 7
                pop     de
                or      a
                sbc     hl, de
                ex      de, hl
                jp      c, swr_gap          ; past the end
                call    swr_pos
; HL := the file's bytes in sector n (WRBLK_CURSEC, swr_pos's): 512 before the size's sector, size AND 511 in it, 0
; past it. The sector is read first when it is not 0 (the record may land among file bytes: SEQWRITE writes at the
; FCB's record).
                ld      l, (ix+17)
                ld      h, (ix+18)
                call    hl_shr1             ; HL = size >> 9
                ld      de, (WRBLK_CURSEC)  ; DE = n
                or      a
                sbc     hl, de
                ld      hl, 0
                jr      c, sh_set           ; n past the size's sector: 0
                ld      h, 2
                jr      nz, sh_set          ; before it: 512
                ld      l, (ix+16)
                ld      a, (ix+17)
                and     1
                ld      h, a                ; in it: size AND 511
sh_set:
                push    hl                  ; [the file's bytes in it]
                ; Eager disk-full onset (tier2-m34-wrseq-diskfull-spec.md §3.1): at a sector start that would
                ; need a NEW cluster, confirm one is available before buffering/counting this record, as
                ; ffds_nopad_body's own needs-a-new-cluster test does, so the real allocation (at flush time)
                ; never fails after we have answered A=$00.
                ld      a, h
                or      l
                jr      nz, bsw_mid         ; mid-sector: cluster already validated
                ld      hl, (FAT_CURCLUS)
                ld      a, h
                or      l
                jr      z, bsw_first        ; no cluster yet (fresh file)
                call    spc_a
                dec     a
                ld      hl, FAT_CLUSSEC
                cp      (hl)
                jr      nc, bsw_m34_buffer  ; sector index < sectors per cluster: room in the current cluster
bsw_m34_needclus:
                ; is there ANY free ($000) cluster? Cy = 0 yes, Cy = 1 none (disk
                ; full), nothing claimed. FAT_CURCLUS / CLUSSEC untouched (bdos_seqwrite_body calls it mid-write). Clobbers A, BC, DE, HL.
                ld      bc, 1
                call    wf_count            ; Cy = fewer than one
                jr      nc, bsw_m34_buffer
bsw_full:                                   ; disk full before any buffering: A = 1, Cy = 1 on every way in
                jp      drv_one
                ; The FIRST cluster is claimed at record 0, not at the first sector flush: the CF-3300's FCB has
                ; +26 / +28 from its first SEQWRITE. The flush then finds FAT_CURCLUS set and FAT_CLUSSEC 0
                ; (FMAKE's) and writes into it. No free cluster: A = 1 before any buffering.
                ; Evidence: evidence/bdosfcb_run5.out.
bsw_mid:
                ; FAT_DBUF := the sector at (FAT_CURCLUS, FAT_CLUSSEC). Cy = I/O error. The address
                ; arithmetic is clus_sec, shared with the random record engine's chain walk (frnd_locate).
                call    fwr_sec             ; DE = the sector
                call    rs_dbuf
                jr      c, bsw_full
                jr      bsw_copy
; ms_bins -- H.BINS, SAVE tokenised. Contract: disk/docs/hooks/H.BINS.md. The file is $FF, then the text from
; TXTTAB up to VARTAB (its $0000 end link included): two WRBLKs, as the CF-3300's. On a full disk the marker's
; write has stamped a 1-byte file, as the CF-3300's (evidence/AE_diskfullstamp.out). HL kept.
ms_bins:
                ei
                push    hl
                call    ms_rowp
                ld      a,$FF               ; the tokenised file's marker
                push    af
                ld      de,1
                call    wr_sp               ; the marker alone, one WRBLK
                pop     af
                ld      de,(TXTTAB)
                ld      hl,(VARTAB)
                or      a
                sbc     hl,de
                call    wr_blk              ; the text, one WRBLK straight from TXTTAB
                call    bin_cls
                pop     hl
                jp      ms_iy2              ; BASIC's return word: past its own code for a device it lacks
bsw_first:
                ld      hl, 0               ; a new file: from cluster 2
                call    alloc_link          ; marked end-of-chain, the FCB's first and the iterator's
                jr      c, bsw_full
                ; The writer keeps nothing in the shared buffer between calls: a record buffered here would be
                ; overwritten by another file's RDBLK (SECTOR_BUF is everyone's). Every record is written
                ; through; a mid-sector record re-reads the sector as far as it is written (dout_write's
                ; pattern).
                ; Evidence: evidence/seqmix_run1.out.
bsw_m34_buffer:
                call    dbuf_flush          ; a new sector: the held one is written first, as the CF-3300 does at this call
bsw_copy:
                ; copy RECSIZE bytes DTA -> SECTOR_BUF + (R AND 3) * 128 (the record's place in sector n, not
                ; the size's)
                call    fcb_rec             ; HL = R
                ld      a, l
                and     3
                rra                         ; (Cy = 0 from the `and`, as srl's)
                ld      h, a
                ld      a, 0
                rra
                ld      l, a                ; HL = (R AND 3) * 128
                call    dta_rec             ; DE = SECTOR_BUF + the record's end
                ld      hl, -SECTOR_BUF
                add     hl, de
                ex      de, hl              ; DE = the record's end in the sector
                pop     hl
                push    hl                  ; HL = the file's bytes in it
                or      a
                sbc     hl, de
                add     hl, de              ; Cy: the record ends past them, exactly when the file grows
                jr      nc, bsw_hold
                ex      de, hl
bsw_hold:                                   ; HL = where the rest of the sector is zeroed from
                push    af
                ; the sector is held, not written: the CF-3300 writes it when the writes leave it, at FCLOSE,
                ; DSKRST or WRBLK.
                call    wrseq_flush
                pop     de                  ; D's Cy in E
                jr      c, bsw_full         ; disk full / write error: the size stands
                pop     hl
                push    de
                pop     af
                call    c, swr_grow
                ; (no post-write fix-up: the next call re-derives FAT_CLUSSEC)
bsw_ok:
                xor     a                   ; A = $00 success
                ret
ep_byte:                                    ; the byte E
                push    hl
                call    ed_at
                ld      (hl), e
                pop     hl
                inc     b
; cinl_echo -- conin_line_body's echo of a STORED key (E): a control key shows as caret + letter (^E, ^S),
; under MSX-DOS and under Disk BASIC alike as on the CF-3300; TAB and printable keys as they are.
cinl_echo:
                ld      a, e
                cp      $20
                jr      nc, ce_out          ; to the `jp` below
                cp      $09
                jr      z, ce_out
                dec     a                   ; $01, the first byte of a graphic character, as it is
                jr      z, ce_out
                push    de
                ld      e, '^'
                call    conout_body
                pop     de
                ld      a, e
                add     a, $40
                ld      e, a
ce_out:
                jp      conout_body
; hke_pr -- print the 0-ended string at HL through CHPUT; A = 0, HL past the 0.
hke_pr:
                ld      a, (hl)
                inc     hl
                or      a
                ret     z
                call    CHPUT
                jr      hke_pr
; --- conin_line_body - the $50E0 CONIN line routine (disk/docs/bdos/BUFIN.md) ---
; BDOS $0A's line read, with the template keys, as the CF-3300 does it (evidence/AE_buftmpl.out, AE_buftmpl_watch.out):
; the template is the buffer as it arrives ([DE+1] the count, [DE+2..] the characters; a count above the length [DE+0]
; is none), left untouched while keys are typed; the line is built at ED_LINE ($F459, the CF-3300's own address) and
; written into the buffer at Enter -- count, characters, CR. The state is in registers, as the CF-3300's:
; B the line's length, C the maximum, D the insert flag, E the template characters left, HL the template pointer.
; A graphic character is two bytes, $01 and $40..$5F, in the line and in the template alike: typed, copied, skipped and
; erased as one, and dropped when only one place is left. The searches of SELECT and CLS count bytes: they can stop
; between the two. Evidence: evidence/conkeys_probe.py.
; CLEAN-ROOM: the published BDOS $0A buffer layout and black-box readings (keys in; the buffers, the screen, and the
; write addresses and registers of the copy into the buffer out). No stock routine read or decoded.
;   in:  DE = buffer base ; out: buffer filled (func-$0A layout); BC/DE/HL preserved
conin_line_body:
                push    bc
                push    hl
                push    de                  ; the buffer, on top of the stack while keys are typed
                ex      de, hl
                ld      a, (hl)
                ld      c, a                ; C = the maximum
                inc     hl
                cp      (hl)
                jr      c, ed_none          ; a count above the maximum
                push    hl
                ld      e, (hl)
                ld      d, 0
                add     hl, de
                inc     hl
                ld      a, (hl)
                pop     hl
                cp      $0D                 ; the template ends in a CR
                jr      z, ed_top
ed_none:
                ld      (hl), 0             ; no template
ed_top:                                     ; (ESC / ^U / HOME start over here)
                pop     hl
                push    hl                  ; HL = the buffer
                inc     hl
                ld      e, (hl)             ; E = the template's length
                inc     hl                  ; HL = its first character
                ld      b, 0                ; an empty line
                ld      d, b                ; insert off
ed_key:
                call    ed_one
                jr      ed_key
; cf_at -- HL = L bytes above the caller's SP less 2, over CALLF's frame; A = the byte there. BC, DE kept.
cf_at:
                call    cf_frame
                add     a,l
                ld      l,a
                ld      h,0
                add     hl,sp
                ld      a,(hl)
                ret



