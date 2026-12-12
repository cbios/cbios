; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
; Part of zerobas-disk, included by disk.asm in layout order (build with `pasmo -I disk`).
; The date and time kernel entries, MKI$'s coercion and COPY's sector loop.
; CLEAN-ROOM: every constant, address and algorithm here traces to a public source
; or a black-box oracle probe; nothing is derived from disassembly. See zerobas's disk/PROVENANCE.md.

; ===== Relocated Disk-BASIC routine bodies ($5456-$5FE4 gap) =====
; Each colliding routine's body lives here; its low-region slot holds `entry: jp entry_body`, and each
; body ends with a `jp` back to the label that followed it, so fall-through is preserved. Callers reach
; the routine through its unchanged low-region entry label.
; (fat_find_body is in runtime.asm; tier2-m22-cpmver-spec.md §4.6.)


; boot_call0 -- step 5: calls the boot sector's code at $C01E with Cy = 0 ("custom boot") under the DOS_TRY
; mark, so a boot loader that falls back to $4022 from this call asks the date as the references do.
; As in dos_handoff, the mark as it was comes back if the code returns.
; Evidence: scratchpad/diskcorpus_rerun2.out.
boot_call0:
                ld      hl, (BASENT_REQ)
                push    hl
                ld      hl, DOS_TRY
                ld      (BASENT_REQ), hl
                ld      de, $F368       ; DE / HL as the CF-3300 hands them
                ld      hl, $F323       ; to the boot code at both steps
                or      a               ; Cy = 0 -> step-5 "custom boot" call
                ; z80flow: targets external reads=DE,HL,F
                call    BOOT_ENTRY      ; (data-disk default RET NC returns here)
bt_req:                                         ; (dos_boot's tail too, disk/runtime.asm)
                pop     hl
                ld      (BASENT_REQ), hl
                ret

; --- random record multiply for hk_dget (own code) ---

; mul_reclen -- A:HL := HL * GP_RECLEN, a 24-bit product (k = HL is 0..65535, reclen 1..256). reclen == 256
; is k << 8, moved by bytes; reclen < 256 is 8 MSB-first steps with k in BC and the product doubling in
; A:HL. Clobbers BC, DE.
mul_reclen:
                ld      b, h
                ld      c, l                ; BC = k
                ld      de, (GP_RECLEN)
                ld      a, d
                or      a
                jr      z, mr_lt256
                ld      a, b                ; reclen == 256: A:HL = k << 8
                ld      h, c
                ld      l, e                ; E = 0 here (DE = 256)
                ret
mr_lt256:                                   ; A = 0; E = reclen (1..255)
                ld      h, a
                ld      l, a
                ld      d, 8
mr_loop:
                add     hl, hl
                rla                         ; A:HL <<= 1
                sla     e                   ; reclen's top bit -> CF
                jr      nc, mr_skip
                add     hl, bc
                adc     a, 0                ; A:HL += k
mr_skip:
                dec     d
                jr      nz, mr_loop
                ret

bdos_seqread_body:                      ; falls into bsr_have
                ; EOF once every file byte has been delivered (BYTESLEFT == 0).
                ld      hl, (BDOS_BYTESLEFT)        ; low word
                ld      de, (BDOS_BYTESLEFT + 2)    ; high word
                ld      a, h
                or      l
                or      d
                or      e
                jp      z, bsr_eof                  ; no bytes left -> EOF
                                            ; sector and RECIDX are set by RDRND (rrnd_pos_hl)
bsr_have:
                ; n = real bytes this record = min(RECSIZE, BYTESLEFT).
                ; BYTESLEFT is nonzero here; if the high word is set or low word
                ; >= RECSIZE then a full RECSIZE record; otherwise n = low byte.
                ld      hl, BDOS_BYTESLEFT + 3
                ld      a, (hl)
                dec     hl
                or      (hl)
                dec     hl
                or      (hl)
                jr      nz, bsr_full                ; >= 256 left -> full record
                dec     hl
                ld      a, (hl)                     ; < 256 bytes left
                cp      RECSIZE
                jr      c, bsr_partial              ; < 128 -> partial record
bsr_full:
                ld      a, RECSIZE                  ; full 128-byte record
bsr_partial:
                ; A = n (real bytes, 1..128). Compute source in SECTOR_BUF.
                push    af                          ; save n (for the pad and the decrement)
                ld      c, a
                ld      b, 0            ; BC = n real bytes
                ld      a, (BDOS_RECIDX)
                ld      h, b
                ld      l, a
                call    hl_x128            ; HL = RECIDX * 128
                call    hl_plus_dbuf    ; HL = source record in SECTOR_BUF
                ld      de, (BDOS_DTA)  ; settable DTA (BDOS $1A); default $0080
                call    P1_BLIT         ; copy n real bytes to the DTA via P1_BLIT (page 1 = RAM,
                                        ; so a page-1 DTA gets them too)
                ; zero-fill the remaining RECSIZE - n bytes of the record (DE now
                ; points just past the real bytes in the DTA).
                pop     af              ; A = n
                push    af              ; keep n for the decrement
                neg
                add     a, RECSIZE      ; A = RECSIZE - n (pad count, 0..127)
                jr      z, bsr_nopad
                ld      b, a            ; B = pad byte count
bsr_padloop:
                push    bc              ; each pad byte through P1_BLIT too
                xor     a               ; a $00 source byte (oracle: MSX-DOS pads with $00)
                call    blit1           ; DE advances
                pop     bc
                djnz    bsr_padloop
bsr_nopad:
                ; BYTESLEFT -= n (n in A on stack); 4-byte LE subtract.
                pop     af              ; A = n
; bl_sub_a -- BDOS_BYTESLEFT -= A (1..255); also used by k47b2_run's run copy (disk/kernel.asm).
; Out: A = 0, Cy = 0, B = 0, C = the A given (BC = n).
bl_sub_a:
                ld      hl, BDOS_BYTESLEFT
                ld      c, a
                ld      a, (hl)
                sub     c
                ld      (hl), a
                inc     hl
                ld      b, 3            ; propagate borrow through the upper 3 bytes
bsr_borrow:
                ld      a, (hl)
                sbc     a, 0
                ld      (hl), a
                inc     hl
                djnz    bsr_borrow
                                        ; no RECIDX ++: SEQREAD and RDRND each set RECIDX before every record
                xor     a               ; A = $00 success
                ret



; cr_copy1 / cr_copy2 -- copy the closed FCB's first cluster and size (wrblk_fcbstate loaded them into
; FAT_FIRSTCLUS / FAT_FILESIZE) into BDOS_WRFIRST / BDOS_WRBYTES before fat_dir_update, which writes
; FWR_FIRST / FWR_BYTES: at a close those still hold the last-written file's values. Entered only by
; `call` (cr_dir).
; Evidence: scratchpad/mb_5e10.out, scratchpad/mbtime_run.out.
cr_copy1:
                call    wrblk_set_wrfirst   ; BDOS_WRFIRST := FAT_FIRSTCLUS
; Evidence: scratchpad/AE_bfiles_u1.out, scratchpad/padwatch_4ede.out.
cr_copy2:                                   ; (cr_copy1's second half, disk/kernel.asm)
                ld      hl, FAT_FILESIZE
                call    to_wrbytes
                jp      fat_dir_patch       ; patch only: close_read writes once (fdu_write)
; bb_setrnd -- SETRND from $F37D: the same RR; A = L = $12 there, on all three references
bb_setrnd:
                call    setrnd_body
                ld      a, (ix+14)
                rrca
                and     $80
                ld      h, a                ; H = RS's low bit, at bit 7 (RS 1: HL = $8012)
                ; Evidence: scratchpad/setrnd_run2.out.
                ld      a, $12              ; A = L = $12
                ld      l, a
                ret
; dout_secread -- FAT_DBUF := the sector at (FWR_CLUS, FWR_SECIDX). Cy = I/O error. The address
; arithmetic is clus_sec, shared with the random record engine's chain walk (frnd_locate).
dout_secread:
                call    fwr_sec             ; DE = the sector
                jp      rs_dbuf
                ds      $553C - $, $00      ; pad to the _GDATE entry
; --- MSX-DOS-1 kernel _GDATE entry: $553C ($4000 + $153C) ---
; The kernel BDOS dispatcher routes _GDATE ($2A) here after paging in the disk ROM via the $F368 hook;
; gdate_handler jumps to gdate_body, which returns the stored date. Return contract (black-box, at the
; GDATE return $CC04): HL=year, D=month, E=day, A=day-of-week(0=Sun), BC=0, F=$44.
; `xor a` yields A=$00 and F=$44 (Z|P/V) exactly; the preceding loads do not disturb the flags.
; Documented default + black-box return contract; no stock bytes. See disk/docs/bdos/GDATE.md.
gdate_handler:
                jp      gdate_body          ; the stored date
; install_f365 -- copies f365_iord_tmpl to $F365. build_resident (init.asm) reaches it by a single 3-byte
; `call`: an inline copy there overflows that region's canonical-address budget and 3-pass assembly
; silently emits an empty object file (tier2-m15-spec.md §7.1/§7.2).
; Evidence: scratchpad/sdatemem.out.
install_f365:
                ld      hl, f365_iord_tmpl
                ld      de, F365_STUB
; ldir3 -- (HL..) -> (DE..), 3 bytes: install_f365's tail (the template is 3 bytes, asserted at
; f365_iord_end) and k47b2_body's RR copy.
ldir3:
                ld      bc, f365_iord_end - f365_iord_tmpl
                ldir
                ret
; --- MSX-DOS-1 kernel _SDATE entry: $5552 ---
; Measured (oracle) on our own ROM: the first page-1 PC during SDATE is $5552. The entry must hold the jump: zero padding
; would NOP-slide into the pinned `jp gtime_body` at $55DB and return A = 0 for every date.
; at $55DB and return A = 0 for every date.
; ff_ix -- fat_find on the 8.3 name at IX+1 (an FCB, or its copy).
ff_ix:
                push    ix
                pop     hl
                inc     hl
                jp      fat_find
                ds      $5552 - $, $00
k_5552:         jp      sdate_body

; --- MSX-DOS-1 kernel GTIME/STIME/VERIFY entries: $55DB/$55E6/$55FF ----
; BDOS GTIME ($2C) / STIME ($2D) / VERIFY ($2E) call these page-1 entries. The bodies (gtime_body/stime_body/
; verify_body) reproduce the pinned oracle contracts (tier2-m22-cpmver-spec.md §5.1); none clear $F306: every
; exit HL is the kernel's own H:=B,L:=A mirror (§5.2).
; Sources: published GTIME/STIME/VERIFY contracts (map.grauw.nl, MSX2 TH §BDOS) + the black-box-pinned
; oracle register buffer; no stock code decoded.
; frnd_off -- A:HL := k * GP_RECLEN, k the row's +33..36 (= n - 1 during the I/O, rnd_loc);
; CF = 1 when the product passes 2^24. k's low word goes through mul_reclen (exact: < 2^24); its
; third byte adds k2 * reclen into A, which must not carry. IX = the row. Clobbers BC, DE.
frnd_off:
                ld      a, (ix+36)
                or      a
                scf
                ret     nz                  ; k >= 2^24
                call    get_rr
                call    mul_reclen          ; A:HL = k[0..15] * reclen
                ld      b, (ix+35)
                inc     b
                dec     b
                ret     z                   ; k < 2^16: done (CF = 0, mul_reclen's)
                ld      de, (GP_RECLEN)
                dec     d
                scf
                ret     z                   ; reclen 256 and k >= 2^16: past 2^24
fof_add:
                add     a, e
                ret     c                   ; past 2^24
                djnz    fof_add
                ret                         ; CF = 0

; rnd_tab -- HL = DE + 2*A. Clobbers A.
rnd_tab:
                add     a, a
                ld      l, a
                ld      h, 0
                add     hl, de
                ret

; choice_txt -- CHOICE's menu (disk/driver.asm `choice`): the CF-3300's text, with the $00. The CR LF in
; front is fmt_dlg's, after the drive echo (choice_txt - 2): the CF-3300 leaves a blank line there.
; there (scratchpad/AE_sliceC_fmtrow.out).
                db      13, 10
choice_txt:
                db      13, 10, "1 - 1 side"
                db      13, 10, "2 - 2 sides"
                db      13, 10, "3 - 1 side, double track"
                db      13, 10, "4 - 2 sides,double track"
                db      13, 10, 13, 10, 0
; dta_rec_w -- WRSEQ's record copy. A record that starts a new sector (no bytes of it buffered:
; BDOS_WRBUFLEN 0, so bsw read nothing) writes the held sector first, as the CF-3300 does at that
; WRSEQ. HL kept.
dta_rec_w:
                push    hl
                ld      hl, (BDOS_WRBUFLEN)
                ld      a, h
                or      l
                call    z, dbuf_flush
                pop     hl
                jp      dta_rec
                ds      $55DB - $, $00  ; pad to the $55DB GTIME entry
k_55DB:
                jp      gtime_body      ; BDOS $2C GTIME entry
; hl_x128 / hl_x32 -- HL := HL x 128 / x 32.
hl_x128:
                add     hl, hl
                add     hl, hl
hl_x32:
                add     hl, hl
                add     hl, hl
                add     hl, hl
                add     hl, hl
                add     hl, hl
                ret
                ds      $55E6 - $, $00  ; pad to the $55E6 STIME entry
k_55E6:                                     ; BDOS $2D STIME entry
; stime_body -- BDOS $2D STIME ($55E6's body, and bdos_tab's row for $F37D): H hour,
; L minute, D second, E hundredths. Refuses hour 24, minute 60, second 60 and hundredths 100
; with A $FF, as the VG-8020 + NMS 1200 and the CF-3300 (disk/docs/bdos/STIME.md, Errors), and
; takes 23:59:59. An MSX1 keeps no clock: nothing is stored (GTIME still reads 0,
; R-BS-TIME).
; Out: A = 0 / $FF; BC = HL as before.
stime_body:
                ld      a, 23
                cp      h
                jr      c, st_res           ; hour > 23
                ld      a, 59
                cp      l
                jr      c, st_res           ; minute > 59
                cp      d                   ; second > 59 -> Cy
                jr      c, st_res
                ld      a, 99               ; hundredths > 99 -> Cy: the CF-3300 answers $FF to 100
                cp      e                   ; under MSX-DOS too (BDOSXT row 11)
; Evidence: scratchpad/XT_stock.out.
st_res:
                sbc     a, a                ; A = $FF refused / 0 taken
                ld      b, h
                ld      c, l
                ret
dxw_bad:
                pop     af
                ld      a, 2
                scf
                ret
                ds      $55FF - $, $00  ; pad to the $55FF VERIFY entry
k_55FF:                                     ; BDOS $2E VERIFY entry
; verify_body -- BDOS $2E VERIFY ($55FF's and bdos_tab's): VERIFY_F := E; A = E, E kept (published contract).
; Evidence: scratchpad/AE_dc_padwatch.out, scratchpad/AE_verify1.out.
verify_body:
                ld      a, e                ; E kept for DSKIO's write
                ld      (VERIFY_F), a
                ret

; ===== COMMAND.COM-load kernel entries: veneer scaffold =====
; The relocated MSX-DOS-1 kernel + COMMAND.COM call ~21 disk-ROM entry points at fixed page-1 addresses
; (spec-diskrom-kernel.md §5). Each is exposed as a 3-byte `jp k_XXXX` veneer at its canonical address, with
; the contract body behind it; a stub body only preserves the registers.
; Clean-room: exposing ABI entry points + own contract code, never shared-kernel bytes -- the same
; legitimacy class as the $4010 BIOS jump table. Veneer safety confirmed by a probe.

; fac_mag32 -- DE:HL = |FAC| truncated toward zero, for a float FAC: the integer digits of FAC's
; BCD (sign|exp-64, then two digits a byte, high nibble first). CF = 1 when the magnitude passes
; 2^32 - 1 (11+ integer digits, or a carry out of DE:HL*10+d); |x| < 1 (zero included) is 0,
; CF = 0. Serves GET / PUT's 32-bit record number (rnd_parse; the CF-3300's record is 1 .. 2^32-1,
; measured). The digit cursor lives in the alternate set (HL' the byte, C' the nibble, B' the
; count). Clobbers A, BC, BC', DE', HL'.
fac_mag32:
                ld      hl,0
                ld      d,h
                ld      e,l
                ld      a,(FAC)
                and     $7F
                sub     $41                 ; A = integer digits - 1
                ccf
                ret     nc                  ; |x| < 1 (zero included): 0, CF = 0
                cp      10
                ccf
                ret     c                   ; 11+ integer digits: out of range
                inc     a
                exx
                ld      b,a                 ; B' = digits to take
                ld      hl,FAC+1
                ld      c,0                 ; C' bit 0 clear = high nibble next
fmg_dig:
                ld      a,(hl)
                bit     0,c
                jr      nz,fmg_lo
                rrca
                rrca
                rrca
                rrca
                jr      fmg_nib
fmg_lo:
                inc     hl                  ; low nibble: this byte is done
fmg_nib:
                inc     c
                and     $0F
                exx
                push    de
                push    hl                  ; x
                add     hl,hl
                rl      e
                rl      d
                jr      c,fmg_ovf2
                add     hl,hl
                rl      e
                rl      d                   ; 4x
                jr      c,fmg_ovf2
                pop     bc
                add     hl,bc
                ex      de,hl
                pop     bc
                adc     hl,bc
                ex      de,hl               ; 5x
                jr      c,fmg_ovf
                add     hl,hl
                rl      e
                rl      d                   ; 10x
                jr      c,fmg_ovf
                ld      c,a
                ld      b,0
                add     hl,bc               ; + the digit
                jr      nc,fmg_next
                inc     de
                ld      a,d
                or      e
                jr      z,fmg_ovf           ; a carry out of the top
fmg_next:
                exx
                djnz    fmg_dig
                exx                         ; CF = 0 (both ways in leave it clear)
                ret
fmg_ovf2:
                pop     bc
                pop     bc                  ; x, discarded
fmg_ovf:
                scf
                ret

; --- hkc_body: COPY's sector loop ---------
; Entered by hk_copy's absolute `call` (disk/docs/hooks/H.COPY.md).
; Sources: our own FAT12 engine and our own COPY semantics (basic/PROVENANCE.md §COPY, docs/spec-basic-copy.md
; §3); the refusals are black-box readings on the CF-3300, not decoded code.
;
;   in : COPY_SRC = the source 8.3 name, DISK_FCB_NAME = the destination
;   out: A = 0 source not found (ERR 53) / 1 copied / 2 mount, full or I-O
;        (load_error) / 3 refused (ERR 5)
;
; The order is forced: mount; hand a wildcard source to hkc_resolve, which runs this same path once per
; match; refuse a self-copy (measured, ERR 5); `fat_find` the source first -- it records the entry location
; in FWR_DIRSEC/FWR_DIROFF, which the destination's create must own afterwards -- and stash its first
; cluster and size, because the destination's delete and create clobber FAT_FIRSTCLUS/FAT_FILESIZE through
; fat_find; delete an old destination (the reference overwrites); create the new one and reset the write
; cursor exactly as fat_io_create does; reopen the source; then per sector read, clamp to what is left, and
; flush. The read iterator (FAT_CURCLUS/FAT_CLUSSEC) and the write cursor (FWR_*) are disjoint cells;
; FAT_DBUF is the one shared buffer (main's buffer and ours are one address).
hkc_body:
                call    fat_mount
                jp      c,hkc_io            ; A = 2
                ; a '?' source goes to hkc_resolve: one match copies (`A1.*` / `A1.T?T`), no match is 53, two or more copy
                ; every match
                ; Evidence: scratchpad/copywild_run6.out.
                ld      hl,COPY_SRC
                ld      b,11
hkc_wild:       ld      a,(hl)
                cp      '?'                 ; pdfcb turns '*' into '?'s too
                jp      z,hkc_resolve
                inc     hl
                djnz    hkc_wild
hkc_fill:
                ; ...and every '?' in the destination takes the source's character at that position, for a plain source too,
                ; as the CF-3300: `COPY "A1.TXT" TO "H?.TXT"` makes H1.TXT.
                ld      hl,COPY_SRC
                ld      de,DISK_FCB_NAME
                ld      b,11
hkc_df:         ld      a,(de)
                cp      '?'
                jr      nz,hkc_dk
                ld      a,(hl)
                ld      (de),a
hkc_dk:         inc     hl
                inc     de
                djnz    hkc_df
                ld      b,11                ; compare backwards from where hkc_df left HL / DE
hkc_same:       dec     hl
                dec     de
                ld      a,(de)              ; case-folded
                call    toupper_cmp
                jr      nz,hkc_differ
                djnz    hkc_same
                                            ; all 11 bytes equal: a self-copy
; hkc_body's result tails (A = hk_copy's status).
hkc_ill:        ld      a,3                 ; refused -> ERR 5
                ret
hkc_differ:     ld      hl,COPY_SRC
                call    fat_find
                jp      c,hkc_nf            ; A = 0
                ld      de,22               ; keep the source's time/date
                add     hl,de               ; (+22..25) for the destination
                ld      de,COPY_STAMP
                call    copy4               ; (its ldir leaves B = 0)
                ld      hl,FAT_FIRSTCLUS    ; first cluster + 32-bit size in one block copy
                ld      de,COPY_CLUS        ; both pairs are 2 + 4 contiguous bytes
                ld      c,6                 ; (guarded below)
                ldir
    IF (FAT_FILESIZE - FAT_FIRSTCLUS - 2) or (COPY_LEFT - COPY_CLUS - 2)
                db      HKC_BLOCK_COPY_NEEDS_CLUS_THEN_SIZE_CONTIGUOUS
    ENDIF
                call    fat_delete          ; an old destination; Cy = 1 "none" is fine
                ld      hl,DISK_FCB_NAME
                call    fat_dir_create
                jp      c,hkc_io
                call    wr_reset            ; also FWR_BUFLEN := 0: a fresh destination
                ld      hl,(COPY_CLUS)
                ld      (FAT_FIRSTCLUS),hl
                call    fat_open
hkc_loop:
                ld      hl,(COPY_LEFT)
                ld      a,(COPY_LEFT+2)
                or      h
                or      l
                jr      z,hkc_fin
                call    fat_read_file_sector    ; -> FAT_DBUF
                jr      c,hkc_fin           ; chain ended before the size did:
                                            ; stamp what arrived
                ld      de,512
                ld      hl,(COPY_LEFT)
                ld      a,(COPY_LEFT+2)
                or      a
                jr      nz,hkc_n            ; >= 65536 left: a whole sector
                or      a
                sbc     hl,de
                jr      nc,hkc_n            ; >= 512 left: a whole sector
                ld      de,(COPY_LEFT)      ; the tail: n = left
hkc_n:          ld      (FWR_BUFLEN),de
                ld      hl,(COPY_LEFT)      ; left -= n
                or      a
                sbc     hl,de
                ld      (COPY_LEFT),hl
                jr      nc,hkc_nb
                ld      hl,COPY_LEFT+2
                dec     (hl)
hkc_nb:         ld      hl,(FWR_BYTES)      ; FWR_BYTES += n
                add     hl,de
                ld      (FWR_BYTES),hl
                jr      nc,hkc_fl
                ld      hl,FWR_BYTES+2
                inc     (hl)
hkc_fl:         call    fat_flush_data_sector   ; allocates/extends, writes FAT_DBUF
                jp      c,hkc_io
                jr      hkc_loop
hkc_fin:        call    fat_dir_update      ; true size + first cluster
                jp      c,hkc_io
                ; the CF-3300's COPY carries the source's time/date to the destination (a source dated 0 copies as 0), where
                ; fat_dir_update just stamped 0821h. Patch the entry in the buffer fat_dir_update wrote, and write it once more.
                ld      hl,(FWR_DIROFF)
                ld      de,FAT_MBUF+22
                add     hl,de
                ex      de,hl               ; DE -> the entry's +22
                ld      hl,COPY_STAMP
                call    copy4
                ld      de,(FWR_DIRSEC)
                ld      hl,FAT_MBUF
                call    write_sector
                jp      c,hkc_io
bsr_eof:                                    ; (also SEQREAD's end-of-file, bdos_seqread_body)
                ld      a,1                 ; copied
                ret

; hkc_resolve -- copy every root entry the '?' source matches, as the CF-3300 does. The reference walks the
; root directory in slot order and copies each match through the ordinary one-file path; the walk is live,
; so a destination appended after the cursor is visited again, and when its name also matches the source
; pattern the per-position fill maps it onto itself: the self-copy refusal, `Illegal function call`, after
; every real copy (`*.BAS` -> `Z.BAS`, `*.*` -> `N*.*`). A destination that lands in a freed slot before the
; cursor is never revisited and the statement ends without an error. Both fall out of this walk with no
; special case: it re-reads the directory from the top after each copy and takes the first match at or
; after `next`.
; No new RAM: the two patterns, the cursor and the found flag live in a 24-byte frame on the
; stack for the length of the statement.
;   frame +0..10 the source pattern, +11..21 the destination pattern (as typed, restored before
;   each copy: hkc_fill fills it in place), +22 next slot, +23 1 once anything matched (0 at the
;   end -> 53, A = 0).
; Out (to hk_copy, via the frame-freeing ret): A = 0 no match / 1 all copied / 2 mount, full or
; I-O / 3 refused (ERR 5) -- hkc_body's own contract. Entered by `jp`, so it returns straight to
; hkc_body's caller.
hkc_resolve:
                ld      hl,-24
                add     hl,sp
                ld      sp,hl               ; SP = the frame
                ex      de,hl
                ld      hl,COPY_SRC
                call    ldir_11
                ld      hl,DISK_FCB_NAME
                call    ldir_11             ; +11: the destination pattern
                xor     a
                ld      (de),a              ; +22: next slot = 0
                inc     de
                ld      (de),a              ; +23: nothing matched yet
hkm_walk:       call    fat_dir_start       ; DIRSEC / DIRREM: the whole root
                ld      c,0                 ; C = the slot index of HL's entry
hkm_sec:        call    dirrem_z
                jr      z,hkm_end           ; every root sector scanned
                push    bc
                ld      de,(FAT_DIRSEC)
                call    rs_dbuf
                pop     bc
                jp      c,hkm_io
                ld      hl,FAT_DBUF
                ld      b,16                ; 512 / 32 entries per sector
hkm_ent:        ld      a,(hl)
                or      a
                jr      z,hkm_end           ; $00 = end of directory
                cp      $E5
                jr      z,hkm_next          ; deleted entry
                push    hl
                ld      hl,22+2             ; frame +22, past the pushed HL
                add     hl,sp
                ld      a,c
                cp      (hl)
                pop     hl
                jr      c,hkm_next          ; before the cursor: already visited
                push    bc
                push    hl
                ld      hl,4                ; the frame, past BC and HL
                add     hl,sp
                ex      de,hl               ; DE = the source pattern
                pop     hl
                push    hl
                call    name_cmp            ; trashes A, BC, DE, HL
                ld      a,(hl)              ; on a MATCH name_cmp has walked all 11
                pop     hl                  ; bytes: HL = the attribute (+11); the
                pop     bc                  ; flags are name_cmp's
                jr      nz,hkm_next
                and     $18                 ; volume label / directory: skip
                jr      z,hkm_hit
hkm_next:       ld      de,32
                add     hl,de
                inc     c
                djnz    hkm_ent
                call    dir_nextsec         ; FAT_DIRSEC += 1, FAT_DIRREM -= 1
                jr      hkm_sec
hkm_hit:        ld      a,c                 ; SP = the frame again
                inc     a
                push    hl
                ld      hl,22+2
                add     hl,sp
                ld      (hl),a              ; next = this slot + 1
                inc     hl
                ld      (hl),1              ; something matched
                pop     hl
                ld      de,COPY_SRC
                call    ldir_11
                ld      hl,11
                add     hl,sp
                ld      de,DISK_FCB_NAME
                call    ldir_11             ; the destination pattern, afresh (HL = SP+11 taken before the call)
                call    hkc_fill            ; one copy: A = 1 ok / 2 / 3 / 0
                dec     a
                jr      z,hkm_walk          ; copied: on from the next slot
                inc     a
                jr      hkm_out             ; the first failure ends the statement
hkm_end:        ld      hl,23
                add     hl,sp
                ld      a,(hl)              ; 1 = copied, 0 = no match -> 53
hkm_out:        ld      hl,24
                add     hl,sp
                ld      sp,hl               ; free the frame (A, flags aside, kept)
                ret



