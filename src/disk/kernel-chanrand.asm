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

k56_sep:                                    ; $5604's ten: '"' '.', then the eight shared
                db      '"', '.'
f83_bad:
                db      '+', ',', '/', ':', ';', '=', '[', ']', $5C, '"'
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
; bin_open -- file 0 (BASIC's own for LOAD / SAVE) opened in mode A on the drive H.PARD left in BSV_DRV: msn_open. IX = its row.
bin_open:
                ld      de,(BSV_DRV-1)      ; D = the drive
                ld      e,a
                xor     a                   ; file 0
                ld      ix,$6AFA            ; BASIC's own open: H.NULO
                call    hkd_calbas
; ms_rowp -- ms_row for the block PTRFIL names.
ms_rowp:
                ld      hl,(PTRFIL)
; ms_row -- IX = HL = the FCB row of the block at HL: its file number is its place in FILTAB's list, and
; file 0 (LOAD, SAVE) has FCB #0. Clobbers A, BC, DE.
ms_row:
                call    ms_chn
                jp      z,a0_ix
                call    dout_row            ; A = the file number: HL = its row
                jp      hl_ix
; dskio_bump -- the frame moved on by one sector: its buffer, its number, the count left.
dskio_bump:
                inc     (ix+DF_DEST+1)
                inc     (ix+DF_DEST+1)      ; + 512
                inc     (ix+DF_LSEC)
                jr      nz, dbp_cnt
                inc     (ix+DF_LSEC+1)
dbp_cnt:
                dec     (ix+DF_CNT)
                ret
; din_fetch -- A = an INPUT channel's next record byte, +6 moved onto it; at the record's last index (255, or
; (size - 1) mod 256 once the random record has reached the size: the file's last record) the next record is
; loaded first (din_fill, disk/kernel.asm). CF = none (Z and A as din_fill's). In HL = the block's +3 (din_peek's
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
; wrblk_size_max -- the FCB's size := max(it, WRBLK_MULACC): a 32-bit unsigned compare (MSB byte first).
; wrblk_size_set -- the FCB's size := WRBLK_MULACC; HL = past WRBLK_MULACC. Both clobber BC, DE, HL.
wrblk_size_max:
                call    mulacc_cmp
                ret     c                   ; below the FCB's size: that stands
wrblk_size_set:
                ld      de, WRBLK_MULACC
; fcb16_de -- the FCB's +16..19 := the 4 bytes at DE. Clobbers BC, DE, HL.
fcb16_de:
                call    fcb_16
                ex      de, hl              ; DE = the FCB's size, +16
; copy4 -- (DE) := the 4 bytes at HL. Clobbers BC; HL / DE end past the copy.
copy4:
                ld      bc, 4
                ldir
                ret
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
; (The ROM header's CALL handler, disk/kernel-basent.asm.)
; BLOAD: BASIC's $4AFF (H.FINP; A = 0), then its own end of a BLOAD ($6EF4), which closes file 0, calls the loaded code for `,R` and
; goes on with the text on the stack. That one is entered by the CALLF's return, with the caller's slots in place: the frame goes one
; word down, the text above it, and the frame's return word becomes $6EF4.
bin_ld:
                pop     hl
                call    bin_fin
                push    hl
                push    hl                  ; the text
                ld      hl,4
                add     hl,sp
                ld      d,h
                ld      e,l
                dec     de
                dec     de
                call    cf_frame
                ld      c,a
                ld      b,0
                ldir                        ; the frame down
                pop     bc
                ex      de,hl
                ld      (hl),c              ; the text
                inc     hl
                ld      (hl),b
                dec     hl
                dec     hl
                ld      (hl),high $6EF4
                dec     hl
                ld      (hl),low $6EF4
                ld      h,b
                ld      l,c
                xor     a
                ret
; fac_free -- for fat_alloc_cluster (basic/fat-prim-body.inc). Z: cluster HL is free; NC, NZ: there is no cluster HL. Keeps BC, DE and HL.
fac_free:
                push    de
                call    fat_total_clusters  ; DE = total clusters, Cy = 0
                sbc     hl, de
                add     hl, de              ; Cy = HL < total
                jp      nc, ff_none
                push    hl
                call    fat_next_cluster    ; HL = the entry
                ld      a, h
                or      l
                pop     hl
                scf
                pop     de
                ret
; bde_err -- A = the disk error's code after a call through $F37D (bde_ret; the answer's AF on the stack). While Disk BASIC runs
; ($F368 a RET, hrunc_tail's) and no program has put a handler at DISKVE, it is BASIC's error, as on the original machines.
; Not a full disk (66): that is an answer. Nor in a boot sector or MSX-DOS. Evidence: evidence/bdosprot_probe.out.
bde_err:
                cp      66
                jr      z, bde_no
                ld      a, (DISKVE + 1)
                or      a
                jr      nz, bde_no
                ld      a, (WA_JMPTAB)
                cp      $C9
                jp      z, bde_go
bde_no:
                pop     af
                ret
; setrnd_body: BDOS $24 SETRND ($50C8's body; $F37D's through bb_setrnd). Measured as a black box on three disk systems
; (the CF-3300, the VG-8020 + NMS 1200, the NMS 8250 (MSX2)) through $F37D and, on the CF-3300, through MSX-DOS's $0005 too:
; RR := 1 + (RS >> 1) x 65536: r0 = 1, r1 = 0, r2..r3 = RS / 2 (only RS's low byte counts, r3 = 0), whatever EX (+12),
; CR (+32), +13, +24 or the previous RR, and after any sequential reads. It does not compute the current record (the
; CP/M rule).
; Entry DE = the FCB (the kernel's copy). Exit as the CF-3300's at its return address, under both Microsoft's and
; zerobas-dos's MSXDOS.SYS: A as it came in (the $25 a program sees under Microsoft's is its dispatcher's A), F 0,
; BC 2, DE 0, HL 1, IX and IY kept; $F306 left as it is (a DOS that finds it still set returns HL := B, A).
; Evidence: evidence/setrnd_probe.py@75c35e018, evidence/SETRND_exit.out.
setrnd_body:
                push    af                  ; the entry A
                ; r2 = RS's low byte / 2 and r3 = 0, not the 16-bit RS / 2: on the CF-3300 RS = $0181 / $0200 / $0400 / $1234 / $FFFF give
                ; r2 = $40 / 0 / 0 / $1A / $7F and r3 = 0 every time.
                ; Evidence: evidence/setrnd_rs_probe.py@75c35e018.
                ld      hl, 14
                add     hl, de
                ld      a, (hl)
                srl     a                   ; A = RS's low byte / 2
                ld      hl, 33
                add     hl, de
                ld      (hl), 1             ; r0 = 1
                inc     hl
                ld      (hl), 0             ; r1 = 0
                inc     hl
                ld      (hl), a             ; r2
                ; $F306 is left as it is, and +36 too, as on the CF-3300 (evidence/SETRND_exit.out)
                xor     a
                ld      d, a
                ld      e, a                ; DE = 0
                inc     a                   ; F = 0
                ld      h, d
                ld      l, a                ; HL = 1
                pop     bc
                ld      a, b                ; the entry A
                ld      bc, 2
                ret
; --- getdpb: the Drive Parameter Block of the disk in the drive ---
; For this ROM itself: INIT, and DSKCHG's reading answer. The mount (fat_mount) reads the FAT's media byte and fills the
; mounted drive's DPB for it (dpb_mnt); the caller gets a copy. The published entry is gdp_ext, below.
; Fields: MSX2 Technical Handbook, 3, figure 3.11, checked against a black-box GETDPB of the CF-3300 for a 720 KB disk
; (disk/PROVENANCE.md, DPB).
;   in:  HL = the DPB (its drive byte stays)
;   out: Cy = 0, DE = HL + 19; Cy = 1: the FAT could not be read, or holds no media byte
getdpb:
                inc     hl                  ; HL -> DPB +1 (media ID), = caller HL + 1
                push    hl                  ; keep DPB+1 pointer across fat_mount
                call    fat_mount           ; fills the mounted drive's DPB (dpb_mnt)
                call    nc, dpb_ptr         ; HL = the mounted drive's DPB, Cy = 0
                pop     de                  ; DE = the caller's DPB +1
                ret     c                   ; the FAT could not be read
                inc     hl                  ; +1 .. +18: media through the first root sector
                ld      bc, 18
                ldir
                ret                         ; Cy = 0
; ms_getp -- H.GETP. Contract: disk/docs/hooks/H.GETP.md.
ms_getp:
                dec     hl
                dec     hl
                dec     hl
                dec     hl
                ld      a,(hl)
                and     a                   ; Z = not open, CF clear: the flags the reference leaves
                ld      iy,4
                jr      ch_drop
; dnb_z -- a ^Z from CON (dnb, disk/runtime.asm): first on its line it is the last byte delivered, the line's
; LF echoed (not delivered), and +24 := $BF; after other keys it is an ordinary key. E = its index.
dnb_z:
                inc     e
                dec     e
                jr      nz, dnb_ok_x
                call    fcb_wrote           ; the next fetch is the end (fcb_left: the FCB's size is 0)
                ld      e, 10
                call    conout_body         ; the ^Z line ends with its LF echoed, as the CF-3300
                ld      a, $1A
dnb_ok_x:
                jp      dnb_ok
fmt_t_paren:    db      ") ",0              ; (disk/kernel-dskfmt.asm)
; hke_cp -- the string at HL goes behind what is at DE, without its 0; A = 0, HL past the 0, DE behind the copy.
hke_cp:
                ld      a, (hl)
                inc     hl
                or      a
                ret     z
                ld      (de), a
                inc     de
                jr      hke_cp
; ed_save -- the line into the buffer: [+1] := B, [+2..] := ED_LINE's B characters. Out: HL past the last.
; Keeps BC; trashes A, DE.
ed_save:
                pop     de                  ; [return], [the buffer]
                pop     hl
                push    hl
                push    de
                inc     hl
                ld      (hl), b
                inc     hl
                ex      de, hl
                ld      hl, ED_LINE
                ld      a, b
                or      a
                jr      z, esv_0
                push    bc
                ld      c, b
                ld      b, 0
                ldir
                pop     bc
esv_0:          ex      de, hl
                ret
dke_bad:        db      "Bad ", 0           ; hk_errp's prefix for 60..63 (disk/kernel-dskfmt.asm)
; wrblk_off24 -- WRBLK_REC (24 bits) := RR x RS, BC = RS. Cy: 16 MB or more. RR has a fourth byte when RS is under 64, as on
; the references (probes/basic/answers/farrecord.out).
wrblk_off24:
                call    wmr_core
                ld      (WRBLK_REC), hl
                ld      a, e
                ld      (WRBLK_REC + 2), a
                ld      a, b
                or      a
                ld      a, (ix+35)
                jr      nz, wo_top          ; RS 256 or more: from record 65536 on it is 16 MB
                ld      a, c
                cp      64
                ld      a, (ix+36)
                jr      c, wo_top
                xor     a
wo_top:
                or      d
                ret     z
                scf
                ret
                ds      $5C11 - $, $00
; k_5C11 -- a CF-3300 disk-kernel address that software calls: ROBOCOP.DSK's boot code CALSLTs $5C11
; (IY $87) with A $F1, BC 0, DE $8780, HL $8680. There it returns with no effect our own calls
; could see: registers out the same for every input, no byte of the caller's buffers changed
; (measured). A bare `ret`, as the other bodiless canonical entries (k_4919 ..). Must stay at $5C11.
; Evidence: evidence/k5c11_run2.out, disk/docs/fixed/5C11.md.
k_5C11:         ret
; --- dos_clear_screen: blank the SCREEN-1 name table and home the cursor -----
; (tier2-oi3-spec.md §2) Stock's DOS boot handoff clears the leftover BASIC power-on banner before the DOS
; sign-on with a direct name-table fill of spaces (characterised black-box: 0 CHPUT form-feeds, no mode
; switch) and homes the cursor (stock's CSRY/CSRX = $01/$01 at COMMAND.COM $0100), so A> lands at ROW09 as
; on stock.
;   (i) FILVRM ($0056): A=byte, BC=length, HL=VRAM addr -> VRAM[$1800..$1AFF] := $20 (768 = 32*24 SCREEN-1
;       name-table cells; base $1800 as on both machines). Page 0 is still the main BIOS here: INIT calls this
;       before dos_go maps RAM in.
;   (ii) cursor-home: CSRY ($F3DC) := 1, CSRX ($F3DD) := 1 (documented work-area sysvars).
; CLEAN-ROOM: FILVRM $0056 + the $1800/768 SCREEN-1 name-table geometry + CSRY/CSRX
; $F3DC/$F3DD are all documented MSX BIOS ABI / work-area sysvars (cited, not decoded).
dos_clear_screen:
                ld      a, $20              ; A = space
                ld      bc, $0300           ; BC = 768 = 32*24 name-table cells
                ld      hl, $1800           ; HL = SCREEN-1 name-table base
                call    $0056               ; FILVRM: VRAM[$1800..$1AFF] := $20
                ld      hl, $0101           ; one word store
                ld      ($F3DC), hl         ; CSRY := 1, CSRX := 1 (home row/col, 1-based)
                ret
mdg_ok:
                ld      hl,0
                ld      (PTRFIL),hl         ; PTRFIL := 0, A = 0, as the reference leaves them
                pop     hl                  ; the text past the record
                pop     de                  ; slot 4
                pop     af                  ; the verb
                xor     a
                ld      b,a
                ld      c,a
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
; dck_wr -- dbuf_chk's held sector written before a read into its buffer: when that fails, so does the read (Cy = 1).
dck_wr:
                pop     hl
                call    dbuf_flush          ; keeps HL, DE
                ret     nc
                inc     sp                  ; the read's own return
                inc     sp
                ret
; fcb_first -- HL = the FCB's +26 (IX), the file's first cluster. Clobbers nothing else.
fcb_first:
                ld      l, (ix+26)
                ld      h, (ix+27)
                ret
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
; dp_err -- dskio_phy's F for a failure code A: 2 (past the disk) $41, 8 (a write past it) $11, 12 (a media byte
; not taken) $89, as both references. A write past the disk also leaves B = the count as entered (H), as the
; CF-3300 does after writing the sectors before the end (the VG-8020's NMS 1200 leaves the sectors not written).
; The other codes were not measured: the carry alone. Out: E = F.
dp_err:
                ld      e, $41
                cp      2
                ret     z
                ld      e, $11
                cp      8
                jp      z, dpe_8
                ld      e, $89
                cp      12
                ret     z
                ld      e, $01
                ret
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
; spc_a -- A := the mounted drive's sectors per cluster: its DPB's cluster mask (+6) + 1, where the CF-3300 keeps
; it (no cell of its own). Keeps BC, DE, HL; trashes F.
spc_a:
                push    de
                ld      e, DPB_CLUMSK
                call    dpb_w
                ld      a, e
                inc     a
                pop     de
                ret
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
; basent_pending -- Z when a BASENT restart is pending (BASENT_REQ = 'B','S' from
; MSX-DOS, 'B','T' from a boot loader's fallback, 'B','B' from a program). All keep the date and skip the
; DOS boot; skipping stops a boot loader that falls back to $4022 from looping.
; Out: HL = the mark (H tells the two apart); A = H when L is 'B', else L.
; Evidence: evidence/d06e_trace.out, evidence/initstate.out.
basent_pending:
                ld      hl, (BASENT_REQ)
                ld      a, l
                cp      'B'
                ret     nz
                ld      a, h
                cp      high DOS_SIG
                ret     z
                cp      'B'                 ; from a running program
                ret     z
                cp      high DOS_TRY
                ret
; spc_div -- HL = a sector's index in the file -> HL = its cluster's index in the
; chain (sectors per cluster is a power of two). Out A = 0, Cy = 1.
spc_div:
                call    spc_a
spd_lp:
                srl     a
                ret     c
                call    hl_shr1
                jr      spd_lp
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
; gin_dpb -- DPBLIST's word at HL := DE, a DPB there for drive C, a 720 KB disk's as on the references: a kernel sizes
; its sector buffer by them. HL, DE and C past it.
gin_dpb:
                call    st_de_inc
                push    hl
                ex      de, hl
                ld      (hl), c
                push    bc
                ld      b, $F9
                call    gdp_ext             ; DE = the byte behind the DPB
                pop     bc
                inc     de
                inc     de
                inc     c
                pop     hl
                ret
; dskio_any -- dskio for the selected drive: our own, or a later ROM's.
dskio_any:
                push    af
                ld      a, (DSK_CURDRV)
                call    own_drv
                jp      nc, far_io
                jp      db_go
; rr_rec -- CR / EX := the random record (+33..34): what RDRND, WRRND and WRZER leave in the FCB, when they are refused too.
; IX = the FCB; out HL = the random record (r0 / r1).
rr_rec:
                call    get_rr
; ...and CR (+32) := HL AND $7F, EX := HL >> 7, the bits above it at +14, those of the record's third byte (+35)
; included (IX = the FCB; HL kept, A clobbered). HL = the random record's low word (rr_rec).
                ld      a, l
                and     $7F
                ld      (ix+32), a
                ld      a, l                ; A = low byte of HL >> 7 = H << 1 | L's bit 7:
                rla                         ; two rotates, not a 7-step shift of a saved HL
                ld      a, h                ; (HL kept; neither caller tests a flag)
                rla
                ld      (ix+12), a
                ld      a, (ix+35)
                rla
                ld      (ix+14), a
                ret
wf_count:
                call    fcf_count           ; DE = the free clusters, counted up to BC (kept), in the FAT image as
                ex      de, hl              ; FOPEN / FMAKE left it: no mount, as the CF-3300 (no FAT read at a
                or      a                   ; growing WRBLK, evidence/AE_blkseccache_grow.out); a disk taken out
                sbc     hl, bc              ; fails at the first sector read instead. CF iff free < needed
                ret




