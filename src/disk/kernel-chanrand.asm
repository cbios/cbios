; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
; Part of zerobas-disk, included by disk.asm in layout order (build with `pasmo -I disk`).
; RANDOM file channels (ms_dget's engine) and the DOS date (gdate_core).
; CLEAN-ROOM: every constant, address and algorithm here traces to a public source
; or a black-box oracle probe; nothing is derived from disassembly. See zerobas's disk/PROVENANCE.md.

; ===== a RANDOM channel is the same FCB row, and its record I/O runs here ========
; (disk/docs/overview/file-channels.md) A RANDOM channel's row is the FCB row of the output channels: name
; +1..11 (hkk_open_check), size +16..19 (LOF), DOUT_FIRST, DOUT_DIRSEC / DOUT_DIROFF (CLOSE's stamp).
; ms_nulo fills it and ms_dget's engine keeps it through IX.
; The record lives at the channel's block +9 (FCH_HDRSZ), as measured on the CF-3300: FIELD points
; each variable's descriptor at block+9+offset, and nothing copies it on a channel switch. The engine
; reads and writes it through the row's cached block address (rnd_rec); FAT_MBUF is the sector it
; overlays, and FAT_DBUF is no channel's record.

; hfr_copy -- the FCB's +16..19 := FAT_FILESIZE, the whole 32-bit size. hk_finp calls it, then reads
; one ahead before hfm_ok.
; Evidence: evidence/fieldram_run.out.
hfr_copy:
                ld      de, FAT_FILESIZE
; fcb16_de -- the FCB's +16..19 := the 4 bytes at DE. Clobbers BC, DE, HL.
fcb16_de:
                push    ix
                pop     hl
                ld      bc, 16
                add     hl, bc
                ex      de, hl              ; DE = the FCB's size, +16
                jp      copy4
; --- ig_dpb: init_gate's DPBLIST tail -------------------------------------------
; ig_dpb -- DPBLIST ($F355) := the drive-A DPB: $F195 as the CF-3300 at N = 0; one byte lower only at N = 473,
; where $F1A7 (its last byte) is the claim's. The CF-3300 moves its DPB by N (measured); ours stays put
; and $F355 says where it is.
;   in: HL = GETWRK_AREA - N.   out: HL kept; A, DE clobbered
; A claim past NMAX declines as SHIFT held does (init_gate's ig_out), as the CF-3300 ends up at 474: at its
; BASIC prompt HIMEM is the cartridge's $F380 - N, SLTWRK empty, no drive (measured). Its
; HIMEM = SLTWRK = $F1BF - N at 25 s is a transient on the way there, not the end state.
; CLEAN-ROOM: HIMEM, SLTWRK, $F355, DRVINF -- published cells read as RAM on the CF-3300; own code.
; Evidence: evidence/AE_claim473_guard1.out, evidence/AE_claim_dpb.out.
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
                ; Each DPB's +19..20 names its drive's FAT buffer, and the list's next word is drive B's DPB, 21 bytes
                ; on: all written here once, disk or not, as the CF-3300's INIT does (evidence/DPBFATPTR_cf.out).
                ld      de, 19
                add     hl, de
                ld      (hl), low FAT_IMG
                inc     hl
                ld      (hl), high FAT_IMG
                inc     hl
                ld      (DPBLIST + 2), hl
                add     hl, de
                ld      (hl), low FAT_IMG_B
                inc     hl
                ld      (hl), high FAT_IMG_B
                pop     hl
                ret
k56_sep:                                    ; $5604's ten: '"' '.', then the eight shared
                db      '"', '.'
f83_bad:
                db      '+', ',', '/', ':', ';', '=', '[', ']', $5C, $FF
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
; Evidence: evidence/AE_s4wrmode.out.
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
; ms_rowp -- ms_row for the block PTRFIL names.
ms_rowp:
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
; bsv_chk -- BSAVE's range check, before the file is made: an end below the start, or a RAM save that starts
; below $8000 (a ,S save of VRAM may start anywhere), is Illegal function call, as the CF-3300 and the NMS 1200
; answer (evidence/AE_namescout.out). Returns when the range is good.
bsv_chk:
                call    bsv_len
                jr      c,bsv_fc            ; end < start
                ret     nz                  ; ,S
                ld      a,d
                cp      $80
                ret     nc
bsv_fc:
                jp      fc_if_cy            ; CF = 1 on both ways in: Illegal function call
; dnb_z -- a ^Z from CON (dnb, disk/runtime.asm): first on its line it is the last byte delivered, the line's
; LF echoed (not delivered), and +24 := $BF; after other keys it is an ordinary key. E = its index.
dnb_z:
                inc     e
                dec     e
                jr      nz, dnb_ok_x
                ld      hl, BDOS_BYTESLEFT + 3
                ld      (hl), e             ; BYTESLEFT 0: the next fetch is the end
                pop     de
                pop     bc
                pop     ix                  ; IX = k47b2_body's FCB (the stack under the loop's two returns)
                push    ix
                push    bc
                push    de
                res     6, (ix+24)
                ld      e, 10
                call    conout_echo         ; the ^Z line ends with its LF echoed, as the CF-3300
                ld      a, $1A
dnb_ok_x:
                jp      dnb_ok
dke_bad:        db      "Bad ", 0           ; hk_errp's prefix for 60..63 (disk/kernel-errtext.asm)
; mdg_xfer -- ms_dget's transfer (disk/fat.asm), through the kernel's block I/O as the CF-3300's Disk BASIC
; does it: the FCB's record size := the file's LEN, its random record already n - 1 (mdg_have), the DTA :=
; the record (block+9), then one record by WRBLK (PUT, bit 7 of GP_FLAGS set) or RDBLK (GET). A refusal raises the pending disk error, else Disk full (PUT) or Input past end (GET: nothing
; at the record; a record that runs past the end comes back padded, as RDBLK pads it).
; Evidence: evidence/AE_basbdos_regs.out (record size 32, RR = n - 1, HL = 1).
mdg_xfer:
                call    dc_ok               ; nothing pending
                ld      hl,(GP_RECLEN)
                ld      (ix+14),l
                ld      (ix+15),h           ; the record size := LEN
                call    rnd_rec             ; HL = the record
                ld      (DOS_DTAPTR),hl
                push    ix
                pop     de
                ld      hl,1
                ld      a,(GP_FLAGS)
                push    ix
                rla                         ; CF = PUT
                jr      nc,mdg_get
                call    wrblk_body          ; A = 0 written, 1 full, 2 I/O
                ld      c,66                ; Disk full
                jr      mdg_fin
mdg_get:
                call    k47b2_body          ; A = 0 read, 1 nothing there
                ld      c,55                ; Input past end
mdg_fin:
                pop     ix                  ; (RDBLK leaves IX on the DPB)
                or      a
                jp      z,mdg_ok
                call    derr
                jr      nz,mdg_raise        ; a disk error is pending
                ld      a,c
mdg_raise:      jp      hk_err_exit
; (The ROM header's CALL handler, disk/kernel-basent.asm.)
; stmt_hdl -- the ROM header's STATEMENT handler ($4004): a BASIC's CALL, the CF-3300's way. PROCNM = the name,
; 0-terminated, HL = the text after it; out CF = 0 done (HL kept), CF = 1 not ours.
; FORMAT here; any other name goes to sys_stmt (CALL SYSTEM).
stmt_hdl:
                push    hl
                ld      de,fmt_word
                call    nm_cmp
                jp      nz,sys_stmt         ; (which answers CF = 1 for any other name)
                call    fmt_basic
                pop     hl
                or      a                   ; done, even if the format failed
                ret
; din_fetch -- A = an INPUT channel's next record byte, +6 moved onto it; at the record's last index (255, or
; (size - 1) mod 256 once the random record has reached the size: the file's last record) the next record is
; loaded first (din_fill, disk/fat.asm). CF = none (the end, a failed read). In HL = the block's +3 (din_peek's
; lookup, so a byte costs one). IX = the row. Clobbers BC, DE, HL.
; +6 is the index of the last byte fetched, as on the CF-3300.
din_fetch:
                inc     hl
                inc     hl
                inc     hl                  ; HL = +6, the index
                call    rr_at_size          ; Z = the file's last record (kernel-errtext.asm)
                ld      c, 255
                jr      nz, dft_cmp
                ld      c, (ix+16)
                dec     c                   ; its last index: (size - 1) mod 256
dft_cmp:
                ld      a, (hl)
                cp      c
                jr      nz, dft_next
                push    hl
                call    din_fill            ; the next record
                pop     hl
                ret     c                   ; none: the index stays at the end, so the next fetch asks again
                ld      a, 255              ; index 0
dft_next:
                inc     a
                ld      (hl), a
                inc     hl
                inc     hl
                inc     hl                  ; HL = +9, the record
                add     a, l
                ld      l, a
                jr      nc, dft_nc
                inc     h
dft_nc:
                ld      a, (hl)
                or      a                   ; CF clear
                ret
; clk_put -- the chip's three numbers below and at register C := H, L, D (as clk_get reads them); without a chip
; nothing. The clock stands still meanwhile, as on the references. Out: A = 0, Z; HL, DE kept.
clk_put:
                ld      a, (CLK_FOUND)
                or      a
                ret     z
                xor     a
                call    clk_mode
                ld      a, h
                call    clk_wr2
                ld      a, l
                call    clk_wr2
                ld      a, d
                call    clk_wr2
                jp      clk_run
; f83_char -- may the character A = (HL) follow C in a field of a name? Cy = no: f83_chk refuses it, or C is a
; blank and A is not. A, BC, DE, HL kept.
f83_char:
                call    f83_chk
                ret     c
                cp      ' '
                ret     z                   ; NC
                ld      a, c
                sub     ' '
                sub     1                   ; Cy = C is a blank
                ld      a, (hl)
                ret
; dsl_say -- the swap prompt's text (dsel_bdos). CR LF first, at column 1
; too: the CF-3300's blank row. fmt_pr prints from BASIC and from MSX-DOS alike.
;   in   A = the new drive's letter. Keeps IX.
dsl_say:
                push    af
                ld      hl,dsl_text_1
                call    fmt_pr
                pop     af
                call    fmt_echo            ; the drive letter
                ld      hl,dsl_text_2
                jp      fmt_pr              ; ":" CR LF "and strike a key when ready"
; wrblk_size_max -- BDOS_WRBYTES(32) := max(FAT_FILESIZE, WRBLK_MULACC): a 32-bit unsigned
; compare (MSB byte first); copies the winner into BDOS_WRBYTES.
wrblk_size_max:
                call    mulacc_cmp
                ld      hl, WRBLK_MULACC
                jr      nc, to_wrbytes      ; MULACC >= FILESIZE: the new size
                ld      hl, FAT_FILESIZE    ; MULACC < FILESIZE: the old size wins
; to_wrbytes -- BDOS_WRBYTES := the 4 bytes at HL; copy4 -- (DE) := the 4 bytes at HL.
; Clobber BC; HL / DE end past the copy.
to_wrbytes:
                ld      de, BDOS_WRBYTES
copy4:
                ld      bc, 4
                ldir
                ret
bsw_err:                                    ; BDOS SEQWRITE's failure (kernel-dirsearch.asm): A = $FF
                ld      a, $FF
                ret
                ds      $5C11 - $, $00
; k_5C11 -- a CF-3300 disk-kernel address that software calls: ROBOCOP.DSK's boot code CALSLTs $5C11
; (IY $87) with A $F1, BC 0, DE $8780, HL $8680. There it returns with no effect our own calls
; could see: registers out the same for every input, no byte of the caller's buffers changed
; (measured). A bare `ret`, as the other bodiless canonical entries (k_4919 ..). Must stay at $5C11.
; Evidence: evidence/k5c11_run2.out, disk/docs/fixed/5C11.md.
k_5C11:         ret

mdg_ok:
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
; Evidence: evidence/AE_chanret_ref.out.
ch_drop:
                exx
                push    af
                call    cf_frame
                add     a,2                 ; AF + the frame
                ld      c,a
                ld      b,0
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


; sd_days -- DATE_DAYS := the date HL = year, D = month, E = day; out: A = 0 stored / $FF not a date.
; sd_year: the same with L = year - 1980.
; Evidence: evidence/sdatebad.out.
sd_days:
                ld      bc, -1980
                add     hl, bc
                jr      nc, sd_bad          ; before 1980
                ld      a, h
                or      a
                jr      nz, sd_bad
sd_year:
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
                call    yr_len              ; DE = the days in 1980 + C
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
; D = month, E = day, A = day of week (0 = Sunday), BC = GTIME's hour and minute (0 without
; a clock), F = $44, and $F306 cleared so the kernel passes HL through.
; Evidence: evidence/AE_xclkdos_msx2.out.
gdate_body:
                call    gtime_body
                push    bc
                call    gdate_core
                ld      b, a
                call     clr_f306   ; F = $44 (Z, P/V) from the xor
                ld      a, b                ; A = day of week, flags untouched
                pop     bc
                ret

; gdate_core -- today as a date: DATE_DAYS, brought up to the clock chip's date first. A chip that holds no date,
; and no chip (clk_get's zeros: month 0), leave DATE_DAYS as it is. $F306 stays as the dispatcher set it (the
; stamps call this mid-BDOS).
;   out: HL = year, D = month, E = day, A = day of week; trashes BC, F
gdate_core:
                ld      c, CLK_YEAR
                call    clk_get             ; H = year - 1980, L = month, D = day
                ld      e, d
                ld      d, l
                ld      l, h
                call    sd_year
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
                call    yr_len
                                            ; no `or a`: yr_len leaves CF = 0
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
; yr_len -- DE := the days in year 1980 + C (365, 366 when C mod 4 = 0); CF = 0, A = C and 3.
yr_len:
                ld      de, 365
                ld      a, c
                and     3
                ret     nz
                inc     de
                ret

; month_len -- A := the length of month B (0 = January) in year 1980 + C.
; Keeps BC, DE, HL.
month_len:
                ld      a, b
                dec     a
                jr      z, ml_feb
                inc     a
                cp      7                   ; 31 days: the even ones up to July (6), the odd ones from August
                adc     a, 0                ; bit 0 set for those
                or      30                  ; 30 or 31
                ret
ml_feb:
                ld      a, c
                and     3
                ld      a, 28
                ret     nz
                inc     a                   ; a leap year
                ret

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

