; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
; Part of zerobas-disk, included by disk.asm in layout order (build with `pasmo -I disk`).
; RANDOM file channels (ms_dget's engine) and the DOS date (gdate_core).
; CLEAN-ROOM: every constant, address and algorithm here traces to a public source
; or a black-box oracle probe; nothing is derived from disassembly. See zerobas's disk/PROVENANCE.md.

; ===== a RANDOM channel is the same FCB row, and its record I/O runs here ========
; (disk/docs/overview/file-channels.md) A RANDOM channel's row is the FCB row of the output channels: name
; +1..11 (hkk_open_check), size +16..19 (LOF), DOUT_FIRST, DOUT_DIRSEC / DOUT_DIROFF (CLOSE's stamp),
; DOUT_BLK. ms_nulo fills it and ms_dget's engine keeps it through IX.
; The record lives at the channel's block +9 (FCH_HDRSZ), as measured on the CF-3300: FIELD points
; each variable's descriptor at block+9+offset, and nothing copies it on a channel switch. The engine
; reads and writes it through the row's cached block address (rnd_rec); FAT_MBUF is the sector it
; overlays, and FAT_DBUF is no channel's record.

; hfr_copy -- the FCB's +16..19 := FAT_FILESIZE, the whole 32-bit size. hk_finp calls it, then reads
; one ahead before hfm_ok.
; Evidence: scratchpad/fieldram_run.out.
hfr_copy:
                push    ix
                pop     hl
                ld      de, 16
                add     hl, de
                ex      de, hl              ; DE = the FCB's size, +16
                ld      hl, FAT_FILESIZE
                jp      copy4
; set_first -- the row's DOUT_FIRST := FAT_FIRSTCLUS (HL = it on return). Shared by hk_frnd and hk_fapp.
set_first:
                ld      hl, (FAT_FIRSTCLUS)
set_hl_first:                               ; (dk_clus: HL = FWR_FIRST)
                ld      (ix+DOUT_FIRST), l
                ld      (ix+DOUT_FIRST+1), h
                ret

; toupper_cmp -- flags of upper(A) against upper((HL)). Names keep the typed case, and
; `COPY "a.txt" TO "A.TXT"` is a self-copy: compared byte-wise it would delete the source and copy
; from its freed chain.
toupper_cmp:
                call    toupper
                ld      c,a
                ld      a,(hl)
                call    toupper
                cp      c
                ret
; fcb_ix / fcb_drv -- under MSX-DOS an FCB function follows the FCB's own drive: the CF-3300 asks
; "Insert diskette for drive B:" for `DIR B:MSX*.*`, then for `DIR A:..` (measured). The DOS
; kernel's FCB copy (DE $DA40) arrives with drive byte $80 + the named drive ($80 the default, $81 A:,
; $82 B:); DK_FCB_DRV (mnt_keep's input to dsel_bdos) is otherwise written only by BASIC's parser. Each
; BDOS FCB body calls one of these at its head, before anything can mount: FOPEN, FCLOSE, FMAKE, FDEL,
; FREN, FSIZE, SFIRST, RDSEQ / WRSEQ, RDRND / WRRND, RDBLK / WRBLK, WRZER and SNEXT (its DE is the search
; FCB the DOS kernel kept from SFIRST, so an FCB call on the other drive in between does not move the
; search; the CF-3300 asks for the search's drive again, measured). Not SETRND (no disk access). A
; drive past B: is stored as it is and dsel_bdos's DOS arm leaves the selection alone.
; With the BIOS in page 0 (BASIC; a $F37D call) nothing is written: DK_FCB_DRV stays BASIC's.
; GETALLOC (no FCB) takes its drive from E (getalloc_body).
;   in  DE = the FCB. out (fcb_ix) IX = DE. Clobbers AF only.
; Evidence: scratchpad/AE_xd_snext_scr.out, scratchpad/drvb_probe.py.
fcb_ix:
                push    de
                pop     ix
fcb_drv:
                in      a, ($A8)
                and     3                   ; page 0's primary slot: 0 = the BIOS (dsel_bdos's test)
                ret     z                   ; BASIC: DK_FCB_DRV is its parser's
                ld      a, (de)
                and     $7F                 ; $80 + n from the DOS kernel -> n: 0 default, 1 A:, 2 B:
                                            ; DK_FCB_DRV := it AND the drive selected there, so a call that
                                            ; does not mount asks for its drive, as the CF-3300
; dsel_keep -- fcb_drv's tail under MSX-DOS: DK_FCB_DRV := A (the FCB's drive code), then
; dsel_bdos (the swap prompt) with HL / DE / BC kept: fcb_drv's callers hold the FCB in DE. (IX: dsel_bdos's DOS
; path keeps it -- img_inval saves it; CHPUT, CHGET and innoe_body do not touch it.) Reached by `jp` from fcb_drv.
dsel_keep:
                ld      (DK_FCB_DRV), a
                push    hl
                push    de
                push    bc
                call    dsel_bdos
                jp      dbf_out             ; pop bc / de / hl, ret
; --- ig_dpb: init_gate's DPBLIST tail -------------------------------------------
; ig_dpb -- DPBLIST ($F355) := the drive-A DPB: $F195 as the CF-3300 at N = 0; one byte lower only at N = 473,
; where $F1A7 (its last byte) is the claim's. The CF-3300 moves its DPB by N (measured); ours stays put
; and $F355 says where it is.
;   in: HL = GETWRK_AREA - N.   out: HL kept; A, DE clobbered
; A claim past NMAX declines as SHIFT held does (init_gate's ig_out), as the CF-3300 ends up at 474: at its
; BASIC prompt HIMEM is the cartridge's $F380 - N, SLTWRK empty, no drive (measured). Its
; HIMEM = SLTWRK = $F1BF - N at 25 s is a transient on the way there, not the end state.
; CLEAN-ROOM: HIMEM, SLTWRK, $F355, DRVINF -- published cells read as RAM on the CF-3300; own code.
; Evidence: scratchpad/AE_claim473_guard1.out, scratchpad/AE_claim_dpb.out.
ig_dpb:
                push    hl
                ld      de, -(GETWRK_AREA - CLAIM_NMAX)
                add     hl, de              ; 0 iff N = NMAX
                ld      a, h
                or      l
                ld      hl, DRVA_DPB
                jr      nz, igd_put
                dec     hl
igd_put:
                ld      (DPBLIST), hl
                pop     hl
                ret
f83_bad:
                db      '+', ',', '/', ':', ';', '=', '[', $5C, ']', $FF
; kr_clip_sub / kr_clip: k47b2_run's limits: B := min(B, HL - DE) / min(B, HL), HL unsigned (B <= 255). Trash A, H.
kr_clip_sub:
                or      a
                sbc     hl, de
kr_clip:
                inc     h
                dec     h
                ret     nz                  ; 256 or more: no limit
                ld      a, l
                cp      b
                ret     nc
                ld      b, a
                ret
; rh_flush -- write the sector a PUT left in FAT_MBUF (RND_HSEC) and forget it. CF / A as
; fatprim_write_sector's (the tag is cleared either way: a failed write is reported once, not
; retried at every read after). Keeps BC, DE.
rh_flush:
                ld      hl, (RND_HSEC)
                ld      a, h
                or      l
                ret     z                   ; nothing held (CF = 0)
                ei                          ; the write's rotational wait runs with the ISR, as the PUT
                                            ; that left it did: this runs inside whatever hook reads
                                            ; next, and a hook arrives masked. Only with a sector held:
                                            ; BDOS / DOS paths never hold one, and return above.
                push    bc
                push    de
                ex      de, hl              ; DE = the held sector
                ld      hl, 0
                ld      (RND_HSEC), hl
                call    fws_mbuf
                pop     de
                pop     bc
                ret
; dbuf_drop -- forget the held sector unwritten (BASENT's trampoline overwrites FAT_DBUF; the
; unclosed file's last sector is lost there, as ruled). HL kept.
dbuf_drop:
                push    hl
                ld      hl, 0
                ld      (DBUF_DIRTY), hl
                pop     hl
                ret
; swr_pos -- SEQWRITE positions itself from ITS FCB on every call, as WRBLK does
; (bdos_seqwrite_body ran wrblk_fcbstate just before: FAT_FIRSTCLUS / FAT_FILESIZE from
; +26 / +16..19). WRFIRST := +26, WRBYTES := the size, WRBLK_CURSEC := n, the sector the
; record goes to (wrseq_wr_writeback's +30 is n's cluster index, through wfk_cache), and
; wrblk_seek walks to n: FAT_CURCLUS / FAT_CLUSSEC = n's cluster and sector in it, or the
; chain's last cluster and SPC ("exhausted": the flush extends) when n starts a cluster the
; chain does not have yet.
; n = R >> 2, R = the FCB's record EX * 128 + CR: the CF-3300 writes AT THE RECORD, not at
; the size (measured: FOPEN on a 4-record A.DAT, two SEQWRITEs, FCLOSE left "abCD", 512 B).
; For a file written only by SEQWRITE from FMAKE the two agree (CR = size / 128).
; Size 0 after FMAKE: n = 0, +28 / +30 = 0 / 0 (fcb_clear_tail), so the walk takes 0 steps
; from +26 = 0, and the body's WRCLUS = 0 test allocates (bsw_first). A record past the
; chain's end + 1 cluster (CR set beyond the size by hand) is not handled -- not measured
; on the CF-3300. In: IX = the FCB. Clobbers all but IX.
; Evidence: scratchpad/AE_s4wrmode.out.
swr_pos:
                call    wrblk_set_wrfirst   ; BDOS_WRFIRST := FAT_FIRSTCLUS
                ld      hl, FAT_FILESIZE
                call    to_wrbytes          ; BDOS_WRBYTES := FCB +16..19
                call    swr_r               ; HL = R (or the end)
                call    hl_shr1
                call    hl_shr1             ; HL = n = R >> 2
                ld      b, h
                ld      c, l
                ld      (WRBLK_CURSEC), hl  ; for the write-back's +30 (no WRBLK runs between)
                jp      wrblk_seek          ; FAT_CURCLUS / FAT_CLUSSEC := n's place
; bin_open -- file 0 (BASIC's own for LOAD / SAVE) opened in mode A on BSV_DRV: msn_open. IX = its row.
bin_open:
                ld      hl,(FILTAB)
                ld      e,(hl)
                inc     hl
                ld      d,(hl)
                ex      de,hl
                ld      e,a                 ; the mode asked: the mode it gets
                ld      bc,(BSV_DRV-1)      ; B = the drive
                call    msn_open
                ld      hl,(PTRFIL)
; ms_row -- IX = HL = the FCB row of the block at HL: its file number is its place in FILTAB's list, and
; file 0 (LOAD, SAVE) has FCB #0. Clobbers A, BC, DE.
ms_row:
                call    ms_chn
                jp      z,a0_ix
                call    dout_row            ; A = the file number: HL = its row
                push    hl
                pop     ix
                ret
; new_taken -- is DISK_FCB_NAME (the NEW name) already in the directory? fat_find,
; with FWR_DIRSEC / FWR_DIROFF (the OLD entry, which a rename then rewrites) kept.
; Out: CF clear = taken; HL clobbered (POP and LD (nn),HL touch no flag).
new_taken:
                ld      hl, (FWR_DIRSEC)
                push    hl
                ld      hl, (FWR_DIROFF)
                push    hl
                call    ff_name
                pop     hl
                ld      (FWR_DIROFF), hl
                pop     hl
                ld      (FWR_DIRSEC), hl
                ret
; ms_close -- the file at PTRFIL closed: its block's mode := 0, PTRFIL := 0. Out A = 0, HL = 0.
ms_close:
                ld      hl,(PTRFIL)
                xor     a
                ld      (hl),a
                ld      h,a
                ld      l,a
                ld      (PTRFIL),hl
                ret
; bsv_chk -- BSAVE's range check, before the file is made: an end below the start, or a RAM save that starts
; below $8000 (a ,S save of VRAM may start anywhere), is Illegal function call, as the CF-3300 and the NMS 1200
; answer (scratchpad/AE_namescout.out). Returns when the range is good.
bsv_chk:
                ld      de,(BSV_ARG)
                ld      hl,(BSV_ARG+2)
                or      a
                sbc     hl,de
                jr      c,bsv_fc            ; end < start
                ld      a,(BSV_FL)
                and     2
                ret     nz                  ; ,S
                ld      a,d
                cp      $80
                ret     nc
bsv_fc:
                jp      fc_if_cy            ; CF = 1 on both ways in: Illegal function call
; ms_cvi -- H.CVI: ms_cv with C = 2 (disk/kernel-rdblk.asm).
ms_cvi:
                ld      c,2
                jp      ms_cv
                ds      $5C11 - $, $00
; k_5C11 -- a CF-3300 disk-kernel address that software calls: ROBOCOP.DSK's boot code CALSLTs $5C11
; (IY $87) with A $F1, BC 0, DE $8780, HL $8680. There it returns with no effect our own calls
; could see: registers out the same for every input, no byte of the caller's buffers changed
; (measured). A bare `ret`, as the other bodiless canonical entries (k_4919 ..). Must stay at $5C11.
; Evidence: scratchpad/k5c11_run2.out, disk/docs/fixed/5C11.md.
k_5C11:         ret

; mdg_xfer -- ms_dget's transfer (disk/fat.asm): the verb from the hook's C (in GP_FLAGS: bit 7 set for
; GET's $91, clear for PUT's $06), the record moved, the exit.
mdg_xfer:
                ld      a,(GP_FLAGS)
                rlca                        ; CF = GET
                sbc     a,a
                inc     a                   ; 0 GET, 1 PUT
                ld      (GP_FLAGS),a        ; 1 = PUT extends the chain
                jr      z,mdg_get
                call    fat_rand_put
                jr      mdg_fin
mdg_get:
                call    fat_rand_get
mdg_fin:
                jp      c,hkd_chk         ; the pending code (70 with the disk out)
                call    rnd_loc             ; done: LOC := n
                xor     a
                ld      h,a
                ld      l,a
                ld      (PTRFIL),hl         ; PTRFIL := 0, A = 0, as the reference leaves them
                pop     hl                  ; the text past the record
                pop     de                  ; slot 4
                ld      iy,6
; ch_drop -- a channel hook's return: IY = the bytes of BASIC's stack to drop under the inter-slot
; call's frame (3 words, 7 when this ROM's slot is expanded): BASIC's return word and the registers it
; pushed before the call, so the hook cell's `ret` lands on BASIC's next return. AF, BC, DE and HL reach
; BASIC as they are (BC, DE, HL wait in the alternate set). The frame slides up over the dropped bytes, so
; the call still returns through it.
; The drops and which pushed word each register is: disk/docs/overview/file-channels.md, "How a channel
; handler returns".
; Evidence: scratchpad/AE_chanret_ref.out.
ch_drop:
                exx
                push    af
                ld      bc,2+6              ; AF + the frame
                ld      a,(HOOK_SLOT)
                rla                         ; CF = this ROM's slot is expanded
                jr      nc,chd_n
                ld      c,2+14
chd_n:
                ld      hl,-1
                add     hl,sp
                add     hl,bc               ; HL = the top byte to move
                push    iy
                pop     de
                ex      de,hl
                add     hl,de
                ex      de,hl               ; DE = that byte's new place, IY bytes higher
                lddr                        ; DE ends one below the new SP
                ex      de,hl
                inc     hl
                ld      sp,hl
                pop     af
                exx
                ret
; ms_rlen -- GP_RECLEN := the record length of the block at HL (FCH_RECLENS, by file number). HL kept.
ms_rlen:
                push    hl
                call    ms_chn
                ld      de,FCH_RECLENS
                call    rnd_tab
                ld      e,(hl)
                inc     hl
                ld      d,(hl)
                ld      (GP_RECLEN),de
                pop     hl
                ret
; ms_chn -- A = the file number of the block at HL, Z for file 0. Clobbers BC, DE, HL.
ms_chn:
                ex      de,hl
                ld      hl,(FILTAB)
                ld      b,0
msr_lp:
                ld      a,(hl)
                inc     hl
                cp      e
                ld      a,(hl)
                inc     hl
                jr      nz,msr_nx
                cp      d
                jp      z,msr_have
msr_nx:
                inc     b
                jr      msr_lp


; frnd_calc -- split the record's offset into GP_SEC (the file sector) and GP_WITHIN
; (the offset in it): offset = k * reclen (frnd_off; CF = 1 past 2^24, which no
; disk holds -- PUT's Disk full, GET's Input past end), reclen = GP_RECLEN (OPEN's LEN=, 1..256,
; set by ms_dget) -- and arm the pass cursor: GP_SRC := the record (block+9, rnd_rec), GP_LEFT := its
; length. IX = the row.
;   out: A:HL = the offset (GET's EOF bound reads it). Clobbers BC, DE.
frnd_calc:
                ld      de, (GP_RECLEN)
                ld      (GP_LEFT), de       ; the pass cursor: all of the record...
                call    rnd_rec
                ld      (GP_SRC), hl        ; ...from its first byte (block+9)
                call    frnd_off            ; A:HL = k * reclen
                ret     c                   ; past any disk
                ld      c, a
                ld      e, l
                ld      a, h
                and     1
                ld      d, a
                ld      (GP_WITHIN), de     ; offset & 511
                ld      e, h
                ld      d, c
                srl     d
                rr      e
                ld      (GP_SEC), de        ; offset >> 9: 16 bits on any disk that holds it
                ld      a, c
                or      a                   ; CF = 0
                ret


; ===== the DOS date, kept as the CF-3300 keeps it ====
; DATE_DAYS ($F33B) is a day count since 1980-01-01 (a Tuesday): 1461 from boot
; (1984-01-01). Measured on the CF-3300 (black-box oracle): SDATE stores
; 1980-01-01 .. 2099-12-31 with real month lengths and leap years (A = 0) and
; rejects anything else with A = $FF, leaving the count alone; GDATE returns it
; with the day of week; every file stamp is it. Over 1980..2099 every fourth year
; is a leap year, exactly.

; sdate_body -- in: HL = year, D = month, E = day; out: A = 0 stored / $FF not.
; $F306 is left as the dispatcher set it: A is the result, mirrored into L.
; Evidence: scratchpad/sdatebad.out.
sdate_body:
                ld      bc, -1980
                add     hl, bc
                jr      nc, sd_bad          ; before 1980
                ld      a, h
                or      a
                jr      nz, sd_bad
                ld      a, l
                cp      120
                jr      nc, sd_bad          ; after 2099
                ld      c, a                ; C = year - 1980
                ld      a, d
                dec     a
                cp      12
                jr      nc, sd_bad          ; month not 1..12 (0 wraps to 255)
                ld      b, a                ; B = month - 1
                dec     e                   ; E = day - 1 (day 0 wraps to 255)
                call    month_len           ; A = this month's length (keeps DE)
                dec     a
                cp      e                   ; length - 1 < day - 1, tested in E
                jr      c, sd_bad           ; past the month's last day
                ld      l, e
                ld      h, 0                ; HL = day - 1
sd_mon:
                ld      a, b
                or      a
                jr      z, sd_yr
                dec     b
                call    month_len           ; + every earlier month of this year
                ld      e, a
                ld      d, 0
                add     hl, de
                jr      sd_mon
sd_yr:                                      ; one loop, tested at the top
                ld      a, c
                or      a
                jr      z, sd_store
                dec     c                   ; + every earlier year
                ld      de, 365
                ld      a, c
                and     3
                jr      nz, sd_yadd
                inc     de                  ; 1980 + C is a leap year
sd_yadd:
                add     hl, de
                jr      sd_yr
sd_store:
                ld      (DATE_DAYS), hl
                xor     a
                ret
sd_bad:
                ld      a, $FF
                ret

; gdate_body -- _GDATE's contract (docs/tier2-gdate-spec.md §4): HL = year,
; D = month, E = day, A = day of week (0 = Sunday), BC = 0, F = $44, and $F306
; cleared so the kernel passes HL through.
gdate_body:
                call    gdate_core
                ld      b, a
                call     clr_f306   ; F = $44 (Z, P/V) from the xor
                ld      a, b                ; A = day of week, flags untouched
                ld      bc, 0
                ret

; gdate_core -- DATE_DAYS as a date. No side effects outside the registers (the
; stamps call it mid-BDOS, where $F306 must stay as the dispatcher set it).
;   out: HL = year, D = month, E = day, A = day of week; trashes BC, F
gdate_core:
                ld      hl, (DATE_DAYS)
                push    hl
                inc     hl
                inc     hl                  ; days + 2: 1980-01-01 was a Tuesday
                ld      e, l
                ld      l, h
                ld      h, 0
                add     hl, hl
                add     hl, hl              ; high byte x 4 (256 = 4 mod 7)
                ld      d, 0
                add     hl, de              ; + low byte: the same remainder mod 7
                ld      de, -7
gc_mod7:
                add     hl, de
                jr      c, gc_mod7
                ld      de, 7
                add     hl, de              ; L = (days + 2) mod 7
                pop     de                  ; DE = days
                push    hl                  ; [day of week]
                ex      de, hl              ; HL = days
                ld      c, 0                ; C = year - 1980
gc_yr:
                ld      de, 365
                ld      a, c
                and     3
                jr      nz, gc_yl
                inc     de
gc_yl:                                      ; no `or a`: CF = 0 from `and 3`, which `jr nz` / `inc de` keep
                sbc     hl, de
                jr      c, gc_yrd           ; inside this year
                inc     c
                jr      gc_yr
gc_yrd:
                add     hl, de              ; HL = the day of the year, from 0
                ld      b, 0                ; B = month - 1
gc_mon:
                call    month_len
                ld      e, a
                ld      d, 0
                or      a
                sbc     hl, de
                jr      c, gc_mond          ; inside this month
                inc     b
                jr      gc_mon
gc_mond:
                add     hl, de              ; L = the day of the month, from 0
                inc     l                   ; through L, not A (L is overwritten next)
                ld      e, l                ; E = day
                ld      d, b
                inc     d                   ; D = month
                ld      l, c
                ld      h, 0
                ld      bc, 1980
                add     hl, bc              ; HL = year
                pop     bc                  ; C = day of week
                ld      a, c
                ret

; month_len -- A := the length of month B (0 = January) in year 1980 + C.
; Keeps BC, DE, HL.
month_len:
                push    hl
                ld      hl, month_days
                ld      a, l
                add     a, b
                ld      l, a
                jr      nc, ml_nc
                inc     h
ml_nc:
                ld      a, (hl)
                pop     hl
                cp      28
                ret     nz                  ; not February
                bit     0, c
                ret     nz
                bit     1, c
                ret     nz                  ; not a leap year
                inc     a                   ; 29
                ret
month_days:     db      31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31

; date_fat_word -- DE := DATE_DAYS as a FAT date word: (year - 1980) << 9 |
; month << 5 | day (1984-01-01 = 0821h, 1999-12-31 = 279Fh). Trashes AF, BC, HL.
date_fat_word:
                call    gdate_core          ; HL = year, D = month, E = day
                ; built in place in DE, one rotate of the month serving both bytes, and year - 1980
                ; from L alone (1980 = $07BC; year - 1980 < 120)
                ld      a, l
                sub     $BC
                add     a, a                ; (year - 1980) << 1: bits 15..9
                ld      h, a
                ld      a, d
                rrca
                rrca
                rrca                        ; bit 0 = month >> 3, bits 7..5 = month << 5
                ld      l, a
                and     1                   ; month >> 3: bit 8
                or      h
                ld      d, a
                ld      a, l
                and     $E0                 ; (month << 5) & $E0: bits 7..5
                or      e                   ; day: bits 4..0
                ld      e, a
                ret

