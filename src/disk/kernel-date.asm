; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
; Part of zerobas-disk, included by disk.asm in layout order (build with `pasmo -I disk`).
; The date and time kernel entries, MKI$'s coercion and COPY's body.
; CLEAN-ROOM: every constant, address and algorithm here traces to a public source
; or a black-box oracle probe; nothing is derived from disassembly. See zerobas's disk/PROVENANCE.md.

; ===== Relocated Disk-BASIC routine bodies ($5456-$5FE4 gap) =====
; Each colliding routine's body lives here; its low-region slot holds `entry: jp entry_body`, and each
; body ends with a `jp` back to the label that followed it, so fall-through is preserved. Callers reach
; the routine through its unchanged low-region entry label.
; (fat_find_body is in runtime.asm; tier2-m22-cpmver-spec.md §4.6.)


; boot_call0 -- step 5: calls the boot sector's code at $C01E with Cy = 0 ("custom boot") under the DOS_TRY
; mark, so a boot loader that falls back to $4022 from this call asks the date as the references do.
; As in dos_go, the mark as it was comes back if the code returns.
; Evidence: evidence/diskcorpus_rerun2.out.
boot_call0:
                or      a               ; Cy = 0 -> step-5 "custom boot" call
boot_callc:
                ld      hl, (BASENT_REQ)
                push    hl
                ld      hl, DOS_TRY
                ld      (BASENT_REQ), hl
                ld      de, $F368       ; DE / HL as the CF-3300 hands them
                ld      hl, $F323       ; to the boot code at both steps
                ; z80flow: targets external reads=DE,HL,F
                call    BOOT_ENTRY      ; (data-disk default RET NC returns here)
                pop     hl
                ld      (BASENT_REQ), hl
                ret

; --- random record multiply for hk_dget (own code) ---

; bsr_have -- the record to the DTA: SEQREAD's and RDRND's, after srd_pos set the sector and RECIDX.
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
; FAT_FIRSTCLUS / FAT_FILESIZE) into BDOS_WRFIRST / BDOS_WRBYTES before fat_dir_patch, which writes
; FWR_FIRST / FWR_BYTES: at a close those still hold the last-written file's values. Entered only by
; `call` (cr_dir).
; Evidence: evidence/mb_5e10.out, evidence/mbtime_run.out.
cr_copy1:
                call    wrblk_set_wrfirst   ; BDOS_WRFIRST := FAT_FIRSTCLUS
; Evidence: evidence/AE_bfiles_u1.out, evidence/padwatch_4ede.out.
cr_copy2:                                   ; (cr_copy1's second half, disk/kernel.asm)
                ld      hl, FAT_FILESIZE
                call    to_wrbytes
                jp      fat_dir_patch       ; patch only: close_read writes once (fdu_write)
; bb_setrnd -- SETRND from $F37D: the same RR; A = L = $12 there, on all three references
bb_setrnd:
                push    de
                call    setrnd_body
                pop     ix                  ; the FCB
                ld      a, (ix+14)
                rrca
                and     $80
                ld      h, a                ; H = RS's low bit, at bit 7 (RS 1: HL = $8012)
                ; Evidence: evidence/setrnd_run2.out.
                ld      a, $12              ; A = L = $12
                ld      l, a
                ret
; dout_secread -- FAT_DBUF := the sector at (FWR_CLUS, FWR_SECIDX). Cy = I/O error. The address
; arithmetic is clus_sec, shared with the random record engine's chain walk (frnd_locate).
dout_secread:
                call    fwr_sec             ; DE = the sector
                jp      rs_dbuf
; ms_cvs -- H.CVS: ms_cv with C = 4 (disk/kernel-rdblk.asm).
ms_cvs:
                ld      c,4
                jp      ms_cv
; k402d_body -- the $402D entry MSXDOS.SYS calls: the disk ROM's slot. Out: A = the slot ID (DRVTBL+0) with
; the flags of `or a`, B = 0, C = $80 + its primary slot, HL = that primary slot's SLTTBL cell ($FCC5 + it);
; DE kept. The CF-3300's answers, measured as a black box (it never calls HL).
; Evidence: evidence/K402D_run.out.
k402d_body:
                ld      a, (HOOK_SLOT)
                push    af
                and     3
                ld      c, a
                ld      b, 0
                ld      hl, $FCC5           ; SLTTBL
                add     hl, bc
                set     7, c
                pop     af
                or      a
                ret
; sdate_body -- BDOS $2B SDATE: HL = year, D = month, E = day; out: A = 0 set / $FF not a date. A date goes to
; DATE_DAYS and to the clock chip, whose day of the week stays as it is, as on the references.
; $F306 is left as the dispatcher set it: A is the result, mirrored into L.
; Evidence: evidence/AE_xclkdos_msx2.out.
sdate_body:
                push    hl
                push    de
                call    sd_days
                pop     de
                pop     hl
                or      a
                ret     nz
                ld      a, l
                sub     low 1980
                ld      h, a                ; H = year - 1980
                ld      l, d
                ld      d, e
                ld      c, CLK_YEAR
                jp      clk_put             ; A = 0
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
; Evidence: evidence/sdatemem.out.
install_f365:
                ld      hl, f365_iord_tmpl
                ld      de, F365_STUB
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

; rnd_tab -- HL = DE + 2*A. Clobbers A.
rnd_tab:
                add     a, a
                ld      l, a
                ld      h, 0
                add     hl, de
                ret

; choice_txt -- CHOICE's menu (disk/driver.asm `choice`): the CF-3300's text, with the $00. The CR LF in
; front is fmt_dlg's, after the drive echo (choice_txt - 2): the CF-3300 leaves a blank line there.
; there (evidence/AE_sliceC_fmtrow.out).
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
; dl_here -- DIR_LAST := the index of the directory entry at HL (in FAT_MBUF, sector FAT_DIRSEC): where a search
; stopped, carried between calls as the CF-3300 carries it (evidence/DLOC_run.out). Keeps every register.
dl_here:
                push    af
                push    bc
                push    de
                push    hl
                ld      de, FAT_MBUF
                or      a
                sbc     hl, de              ; HL = the entry's byte offset
                ld      de, (FAT_DIRSEC)
                call    dir_index
                ld      (DIR_LAST), a
                pop     hl
                pop     de
                pop     bc
                pop     af
                ret
dxw_bad:
                pop     af
                ld      a, 2
                scf
                ret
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
; takes 23:59:59. The time goes to the clock chip; without one nothing is stored (GTIME still
; reads 0, R-BS-TIME).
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
; Evidence: evidence/XT_stock.out.
st_res:
                sbc     a, a                ; A = $FF refused / 0 taken
                ld      c, CLK_HOUR
                call    z, clk_put          ; A = 0
                ld      b, h
                ld      c, l
                ret
                ds      $55FF - $, $00  ; pad to the $55FF VERIFY entry
k_55FF:                                     ; BDOS $2E VERIFY entry
; verify_body -- BDOS $2E VERIFY ($55FF's and bdos_tab's): VERIFY_F := E; A = E, E kept (published contract).
; Evidence: evidence/AE_dc_padwatch.out, evidence/AE_verify1.out.
verify_body:
                ld      a, e                ; E kept for DSKIO's write
                ld      (VERIFY_F), a
                ret
                jp      k5604_body          ; $5604: MSXDOS.SYS's name-field copy (kernel-errtext.asm)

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
                add     hl,hl
                rl      e
                rl      d                   ; 4x: no carry, at most 10 digits make x < 10^9 < 2^30 here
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
fmg_ovf:
                scf
                ret

; --- hkc_body: COPY through the kernel, as the CF-3300's Disk BASIC ---------
; Entered by hk_copy's absolute `call` (disk/docs/hooks/H.COPY.md).
;
;   in : COPY_SRC = the source pattern, DISK_FCB_NAME = the destination's (as typed); DK_FCB_DRV = the
;        destination's drive, COPY_SRCDRV the source's
;   out: A = 0 no match (ERR 53) / 1 copied / 2 the code pending in DISKOP_ERR / 3 a self-copy (ERR 5)
;
; The CF-3300's kernel calls, measured with their registers (evidence/AE_copyregs.out): SFIRST of the source
; pattern, the found entry opened in place as the source's FCB (FOPEN), FMAKE of the destination (an old one is
; made again: no FDEL), then RDBLK of as much as the free RAM holds and WRBLK of what was read, until the source
; is read; the source's date and time into the destination's FCB, FCLOSE, then SNEXT for the next match. The
; walk is live: a destination appended after the cursor is found again, and when its name maps onto itself it is
; the self-copy refusal, after every real copy; one that takes a freed slot before the cursor is not
; (evidence/copymulti_run1.out). A device name is a device: COPY "X" TO "CON" prints X, COPY "NUL" TO "X" makes
; an empty X (evidence/AE_copydev.out).
; The buffer runs from STREND+1 to 536 bytes under STKTOP, the CF-3300's bound (its RDBLK asks $597C at $8003
; with an empty program). Ours keeps the array area's $0000 terminator at STREND (basic/sysvars.inc).
; The drives: each FCB carries its own (+0), and every call asks for its diskette (fcb_drv), in the CF-3300's
; order and number (evidence/AE_copyab2_twodisks.out); on one drive the selects are silent.
; No new RAM: a frame on the stack for the statement: +0 the source's FCB (SFIRST's DTA), +37 the
; destination's, +74 0 until a match, then 1, 3 once the destination is made, +75 a pass's byte count; above it
; the caller's DTA.
HKC_FRAME       equ     77
hkc_body:
                ld      a,(DK_FCB_DRV)
                ld      (COPY_DSTDRV),a     ; (the calls below move DK_FCB_DRV)
                ld      hl,(DOS_DTAPTR)
                push    hl                  ; [DTA]
                ld      hl,-HKC_FRAME
                add     hl,sp
                ld      sp,hl
                ld      (DOS_DTAPTR),hl     ; SFIRST / SNEXT fill the source's FCB
                xor     a
                ld      (DISKOP_ERR),a      ; a failed read leaves its code; the end of the root none
                ld      hl,74
                add     hl,sp
                ld      (hl),a              ; nothing matched yet
                ld      de,COPY_SRCDRV      ; the source as an FCB: drive, name
                call    sfirst_body
hkc_lp:
                or      a
                jp      nz,hkc_done2        ; no more
                ld      hl,74
                add     hl,sp
                ld      (hl),1              ; a match
                ld      hl,37
                add     hl,sp
                ld      a,(COPY_DSTDRV)
                ld      (hl),a              ; the destination's drive
                inc     hl
                push    hl                  ; [the destination's name]
                ex      de,hl
                ld      hl,DISK_FCB_NAME
                call    ldir_11             ; the pattern as typed
                ex      de,hl
                ld      b,25
hkc_z:          ld      (hl),c              ; +12..36 := 0 (C = 0: ldir's)
                inc     hl
                djnz    hkc_z
                pop     de
                ld      hl,1
                add     hl,sp               ; the source's name, as found
                ld      b,11
hkc_df:         ld      a,(de)              ; each '?' takes the source's character there, for a plain source too:
                cp      '?'                 ; `COPY "A1.TXT" TO "H?.TXT"` makes H1.TXT
                jr      nz,hkc_dk
                ld      a,(hl)
                ld      (de),a
hkc_dk:         inc     hl
                inc     de
                djnz    hkc_df
                ld      a,(COPY_SRCDRV)     ; the same name on the other drive is no self-copy (a drive
                ld      c,a                 ; code's bit 1: 2 = B:, 0 / 1 = A:)
                ld      a,(COPY_DSTDRV)
                xor     c
                and     2
                jr      nz,hkc_open
                ld      b,11                ; compare backwards from where hkc_df left HL / DE
hkc_same:       dec     hl
                dec     de
                ld      a,(de)              ; case-folded
                call    toupper_cmp
                jr      nz,hkc_open
                djnz    hkc_same
                ld      a,3                 ; all 11 equal: a self-copy, refused -> ERR 5
                jp      hkc_out
hkc_open:
                ld      ix,0
                add     ix,sp               ; IX = the source's FCB
                push    ix
                pop     de
                call    fopen_fill_body
                or      a
                jp      nz,hkc_fail
                call    msn_rs              ; record size 1
                xor     a
                call    rr_set              ; from the first byte
hkc_pass:
                ld      ix,0
                add     ix,sp               ; IX = the source's FCB
                ld      hl,(STKTOP)
                ld      de,-536
                add     hl,de
                ld      de,(STREND)
                inc     de                  ; the buffer: STREND+1 up to 536 B under STKTOP
                or      a
                sbc     hl,de
                call    rd_blk              ; HL = the bytes read
                ld      a,(DISKOP_ERR)
                or      a
                jp      nz,hkc_fail
                ex      de,hl
                ld      hl,75
                add     hl,sp
                ld      (hl),e
                inc     hl
                ld      (hl),d              ; +75 := the bytes read
                ld      ix,37
                add     ix,sp               ; IX = the destination's FCB
                ld      hl,74
                add     hl,sp
                bit     1,(hl)
                jr      nz,hkc_made
                set     1,(hl)              ; made on the first pass
                push    ix
                pop     de
                call    bdos_create_body    ; FMAKE: an old file's chain freed, the entry made or truncated
                or      a
                jp      nz,hkc_fail
                call    msn_rs
                xor     a
                call    rr_set
hkc_made:
                ld      hl,75
                add     hl,sp
                ld      a,(hl)
                inc     hl
                ld      h,(hl)
                ld      l,a                 ; HL = the bytes read
                or      h
                jr      z,hkc_last          ; nothing more (a chain shorter than the size stamps what arrived)
                ld      de,(STREND)
                inc     de
                call    wr_blk0             ; from the buffer
                jr      nz,hkc_fail
                ld      ix,0
                add     ix,sp               ; the source: read up to its size? (RR - size, 24 bits)
                ld      a,(ix+33)
                sub     (ix+16)
                ld      a,(ix+34)
                sbc     a,(ix+17)
                ld      a,(ix+35)
                sbc     a,(ix+18)
                jp      c,hkc_pass
hkc_last:
                ld      hl,37+20
                add     hl,sp
                ex      de,hl
                ld      hl,20
                add     hl,sp
                call    copy4               ; the source's date and time (+20..23): FCLOSE writes them
                ld      hl,37
                add     hl,sp
                ex      de,hl
                call    bdos_close          ; the entry, then the FAT
                or      a
                jr      nz,hkc_fail
                ld      hl,0
                add     hl,sp
                ld      (DOS_DTAPTR),hl     ; (RDBLK and WRBLK moved it to the buffer)
                ld      de,COPY_SRCDRV
                call    snext_body          ; the walk goes on from its cursor
                jp      hkc_lp
hkc_done2:
                ld      a,(DISKOP_ERR)
                or      a
                jr      nz,hkc_fail
                ld      hl,74
                add     hl,sp
                or      (hl)                ; 0: nothing matched -> 53
                jr      z,hkc_out
                ld      a,1                 ; copied
hkc_out:
                ld      hl,HKC_FRAME
                add     hl,sp
                ld      sp,hl               ; (A kept)
                pop     hl
                ld      (DOS_DTAPTR),hl     ; the caller's DTA back
                ret
hkc_fail:       ld      a,2                 ; the code pending in DISKOP_ERR
                jr      hkc_out



