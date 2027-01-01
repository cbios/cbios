; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
; Part of zerobas-disk, included by disk.asm (build with `pasmo -I disk`).
; The sector engine and the BDOS front door: dskio (the $4010 DSKIO entry), the WD2793
; drivers (fdc_*), bdos_entry (hands the function number to bdos_tab in kernel.asm), the
; DTA cells, calbak (the one inter-slot call back into the main ROM's page 1) and
; install_p1blit (the page-1 mover).
; DSKCHG, GETDPB and DSKFMT are elsewhere: dskchg_body (kernel-errtext.asm), dskfmt_body (kernel-filecmd.asm),
; getdpb (kernel-chanrand.asm) and gdp_ext (fat.asm).
; CLEAN-ROOM: every constant, address and algorithm here traces to a public source
; or a black-box oracle probe; nothing is derived from disassembly. See zerobas's disk/PROVENANCE.md.

; --- Disk entry-point handlers ---------------------------------------------

dskio_rd:
                call    fdc_read_phys
                jr      c, dr_err
dr_bump:
                call    dskio_bump      ; advance for the next sector
                jr      dskio_next
; dskio_head -- the loop head for both directions. Count left: C = sector, D = track,
; E = side (lsec_chs), HL = the sector's buffer, return. Count 0: leaves DSKIO through dskio_err, which takes
; the stack from IX, with A = 0 and F from `or a` on 0 (Z, NC, PE), B = 0.
dskio_head:
                ld      a, (ix+DF_CNT)
                or      a
                jr      z, dskio_err
                ld      l, (ix+DF_LSEC)
                ld      h, (ix+DF_LSEC+1)
                ; lsec_chs: logical sector HL -> CHS
                ;   in:  HL = logical sector
                ;   out: C = sector (1..), D = track, E = side
                ; Geometry from the frame's media ID: bit 1 set = 8 sectors a track (else 9), bit 0 set =
                ; two sides (track = q / 2, side = q & 1), clear = one side (track = q, side 0).
                ; A 16-bit `sbc hl,de` loop with the divisor in DE (free on entry: the tail
                ; below rewrites D and E). `inc b` keeps the carry, and after a looping `sbc`
                ; it is 0, so the one `or a` serves every pass; the overshoot is added back.
                ld      a, (ix+DF_MEDIA)
                ld      de, 9
                bit     1, a
                jr      z, lc_div
                dec     e                   ; 8 sectors a track
lc_div:
                ld      b, $FF
                or      a
fdc_div_loop:
                inc     b
                sbc     hl, de
                jr      nc, fdc_div_loop
                add     hl, de              ; L = remainder, H = 0
fdc_div_done:                               ; B = q, L = sector - 1
                inc     l
                ld      c, l                ; C = sector
                ld      e, 0
                rra                         ; bit 0: two sides? (A = the media ID still: nothing above writes A)
                jr      nc, lc_one
                srl     b                   ; track = q / 2 ...
                rl      e                   ; ... side = q & 1
lc_one:
                ld      d, b                ; D = track
                ld      l, (ix+DF_DEST) ; (the track >= 80 test is the read path's)
                ld      h, (ix+DF_DEST+1)
                ret
; dr_err -- a failed READ: record not found (8) answers 2 (NOT READY), as the CF-3300's DSKIO does for a sector
; missing from its track, IDs of another cylinder and a cylinder past the disk (sectors 1440 / 2000 of a 720 KB
; disk); every other code as the FDC gave it. A WRITE keeps 8, as there. Cy set on the way out.
; Evidence: disk/docs/bios/DSKIO.md, evidence/AE_dskiocyl1.out.
dr_err:
                cp      8
                call    z, gate         ; NZ: under another disk ROM's kernel it stays 8, as the HB-F700P
                scf
                jr      nz, dskio_err
                ld      a, 2            ; NOT READY (Cy kept)
dskio_err:                          ; the error code and the carry are kept from here on
                ld      hl, MOTOR_CNT
                ld      (hl), MOTOR_FRAMES  ; the motor goes off MOTOR_FRAMES interrupts on (ms_timi)
                ld      b, (ix+DF_CNT)  ; B = sectors not transferred
                ld      sp, ix          ; whatever is on the stack above the frame goes
                pop     hl              ; the frame
                pop     hl
                pop     hl
                pop     hl              ; H = DF_IFF
                pop     ix
                pop     iy
; fdc_io_done -- the end of a transfer: interrupts back on when they were on at its first sector (H not 0). A, F kept.
fdc_io_done:
                push    af
                ld      a, h
                or      a
                jr      z, fdc_iod_x    ; the caller had them off
                ei
fdc_iod_x:
                pop     af
                ret                     ; Cy still set, A = error code (dh_none: A = 0, NC)
; --- write path -------------------------------------------------------------
; Mirrors the read loop: each logical sector -> CHS via lsec_chs, then fdc_phys.
; Entered from dskio's shared setup.
dskio_write:
                call    dskio_head      ; count 0: leaves DSKIO; else C/D/E = CHS, HL = dest
                call    dskio_route     ; IY; Cy: through FAT_MBUF
                jr      nc, dw_go
                ld      de, (SECBUF)
                ld      bc, 512
                call    WA_BLOCK        ; the source to FAT_MBUF, page 1 RAM
                call    dskio_head      ; C / D / E again
                ld      hl, (SECBUF)
dw_go:
                ld      b, CMD_WRITE
                call    fdc_phys
                jr      c, dskio_err
                call    dskio_bump      ; advance for the next sector
                jr      nz, dskio_write
; All are written. With VERIFY on (VERIFY_F) they are read back now, the whole stretch at once, as the CF-3300 does:
; a read behind each write costs a turn of the disk every time. An error of the reading is the write's.
; Evidence: evidence/dos2verify_probe.py. CLEAN-ROOM: the published VERIFY function, the commands to the disk chip watched.
                ld      a, (VERIFY_F)
                or      a
                jr      z, dskio_err    ; off: done, A = 0 and NC
                pop     bc              ; the count and the first sector again,
                pop     hl
                pop     de              ; into the frame
                pop     de
                push    hl
                push    bc
dskio_back:
                call    dskio_head      ; count 0: leaves DSKIO
                ld      iy, FDC_STATUS  ; from this ROM, whatever the write used
                ld      h, $40          ; into this ROM: the bytes are dropped
                call    fdc_read_phys
                jr      c, dskio_err
                call    dskio_bump
                jr      dskio_back
; fdc_prep: interrupts masked (fdc_di_save), drive A + side (E bit 0) + motor, no settle
; wait (the drive reports ready itself; a wait here costs the next sector's slot), DSKCHG_CNT := DSKCHG_FRAMES. Keeps HL. fdc_seek: seek to track D, wait. fdc_again: A / Cy =
; a failed attempt's result; with a try left, recalibrate and return (the caller
; re-attempts); on the last, drop the caller's return and end the transfer through
; fdc_io_done with that result.
fdc_prep:
                ; mask interrupts across the transfer
; --- fdc_di_save / fdc_io_done: bracket a sector op with a DI..(EI) guard ---
; The WD2793 data transfer is a tight DRQ poll: a foreign interrupt (the 50 Hz
; VDP IRQ, live once MSX-DOS / COMMAND.COM run with EI) preempting the loop drops
; an FDC byte -> LOST DATA, an endless restore-retry livelock. fdc_di_save
; records the caller's IFF2 then masks; fdc_io_done restores it on every exit,
; leaving the result (A = error code, Cy, HL) untouched. (`ld a,i` puts IFF2 in
; P/V; the entry clobbers A, but fdc_read_phys/fdc_phys take no A input.)
; On an NMOS Z80 (and openMSX) an interrupt accepted during `ld a,i` makes P/V
; read 0 although interrupts were on; recording that would leave the CPU masked
; for every later sector. A wrong read is only ever a false 0, and by the second
; read the handler has returned with EI, so a 1 from either is the truth. The
; last read's flags survive the `di` and the `ld a,0`.
; Evidence: disk/docs/overview/hardware-and-driver.md.
fdc_di_save:
                call    di_get
                jp      po, fdc_dis_st  ; masked: by the caller, or since this transfer's first sector
                ld      (ix+DF_IFF), 1
fdc_dis_st:
                xor     a
                ld      (MOTOR_CNT), a  ; no switch-off while the drive works
                ld      a, (DRV_SEL)        ; CTRL_DRIVE_A, or CTRL_DRIVE_B one higher
                add     a, e                ; the side, 0 or 1, times CTRL_SIDE
                add     a, e
                add     a, e
                add     a, e
                add     a, CTRL_DRIVE_A + CTRL_MOTOR
                ld      (FDC_CTRL), a
                ld      a, DSKCHG_FRAMES
                ld      (DSKCHG_CNT), a ; DSKCHG's clock: every sector command starts here
                ret


; rr_at_size: Z = an FCB row's random record (+33..35) has reached its size (+16..18): 24 bits, a
; floppy file never reaches +19. din_fill's "the end" and din_fetch's last-record test. IX = the row.
; Clobbers A.
rr_at_size:
                ld      a, (ix+33)
                cp      (ix+16)
                ret     nz
                ld      a, (ix+34)
                cp      (ix+17)
                ret     nz
                ld      a, (ix+35)
                cp      (ix+18)
                ret

FAR_PART        defl    11
                include "far.asm"
                ds      $436C - $, $00      ; pad up to the pinned canonical entry
k_436C:
                                            ; $436C: BDOS $13 FDEL canonical entry
; fdel_body: MSX-DOS-1 kernel FDEL ($13), the body of canonical entry $436C.
; Contract: disk/docs/bdos/FDEL.md.
; CLEAN-ROOM. One walk of the root, as the references: every entry with the name gets $E5, its sector is written once, when the walk
; leaves it, and the FAT goes out once at the end. The chains are freed in the FAT image before the sector is written; the image
; counts as clean during that write, so after a failed one or an Abort it is read again and the disk's FAT stays as it was. What was
; still to be written of it goes out first. Entry: DE = the kernel's FCB copy
; (IX from fcb_ix, the name at IX+1). A miss -- nothing matched, no disk, or a read error before any match --
; answers $FF as SFIRST's (ds_none); a read error after a match ends the walk there. A failed write: A = 2.
; fat_find keeps its own rules: the name with `?`, and attr_hl's (the label, hidden and system entries).
; Evidence: probes/disk/dosl/d5rendel.asm, evidence/dosl_d5_2.out, evidence/killmany_probe.out.
fdel_body:
                call    fcb_ixn             ; IX = the FCB, its drive
                call    mnt_find            ; the first match: HL = it; none: A $FF, carry set, HL $00FF, as the CF-3300
                call    img_fl2
                jp      nc, fdx_find        ; the first match again: a later disk ROM may have used the buffer to write the FAT
                jr      fdx_err
fdx_end:
                call    img_fl2             ; the FAT, every copy, once; then A = HL = 0, or the I/O error
fdx_err:
                jp      c, fren_ioerr       ; clr_f306, CF, A = 2
                jp      fw_hl0              ; $F306 := 0, A = HL = 0
; ms_strvar -- PTRGET from the name's first letter (blanks skipped): DE = the variable. ms_strfrm -- FRMEVL.
; Both: anything but a string is Type mismatch. HL past the text read.
ms_strvar:
                call    skip_sp
                ld      ix,$5EA4            ; PTRGET
                call    hkd_calbas
                jp      ms_strchk
FAR_PART        defl    10
                include "far.asm"
                ds      $4392 - $, $00      ; pad remainder up to the next canonical entry
k_4392:
                jp      fren_wild           ; $4392: BDOS $17 FREN canonical entry

; dsl_say's text (kernel.asm).
dsl_text_1:     db      13,10,"Insert diskette for drive ",0
dsl_text_2:     db      ":",13,10,"and strike a key when ready",0     ; the wait comes before the CR LF
dsl_text_nl     equ     disk_crlf
; wroe_ext -- WRBLK's chain extension (wroe_need_extend, kernel.asm): the new cluster's EOC
; mark and the link from the previous cluster. Both only dirty the RAM image; the FAT goes
; out once, at the end of the WRBLK call (rrnd_finish -> img_flush), as the CF-3300.
;   out: HL = the new cluster; Cy = 1 disk full / I/O (A = the code)
; Evidence: evidence/fdclog7_1108.out.
wroe_ext:
                ld      hl, (WRBLK_PREVCLUS) ; from the chain's last cluster
; alloc_link -- a new cluster after HL (0: none, the file's first), linked from HL in the image; a first one goes into the
; FCB (IX). The iterator stands at its first sector then.
; Out HL = the new cluster, Cy = disk full / drive B's write failed.
alloc_link:
                push    hl
                call    fat_alloc_cluster   ; HL = the new cluster, its EOC in the image
                pop     de
                ret     c
                call    fat_open_at         ; FAT_CURCLUS := HL, FAT_CLUSSEC := 0
                ld      a, d
                or      e
                jp      z, set_hl_first     ; the file's first cluster: nothing to link (Cy = 0)
                push    hl
                ex      de, hl              ; HL = the previous cluster, DE = the new one
wroe_link:                                  ; (fac_claim's tail too)
                call    fat_write_fat_entry ; link it (in the image)
                pop     hl
                ret
; f83_chk -- CF = A is not allowed in a name: below $20, or one of f83_bad.
; k56_chk -- the same test with $5604's ten (k56_sep). Both keep A, BC, DE, HL; out: below $20 Cy, S, NZ;
; in the table Cy, Z; else NC, NZ.
k56_chk:
                push    hl
                ld      hl, k56_sep
                jp      f83_tab
; mls_bl -- B blanks at DE (DE advances; B := 0).
mls_bl:
                inc     b
mbl_lp:
                dec     b
                ret     z
                ld      a,' '
                ld      (de),a
                inc     de
                jr      mbl_lp
rrnd_eof:
                ld      hl, 1               ; past the end of the file: A = HL = 1, as the CF-3300
                ld      a, l
                jp      rrnd_finish
; wrseq_flush -- WRSEQ's fat_flush_data_sector (HL = where its zero fill starts). Cy = 1 comes only from before the
; sector is held (no cluster: disk full / the FAT entry): then nothing is held and the tag is stale. Cy kept; A is
; bsw_full's to set.
wrseq_flush:
                call    fat_flush_data_sector
                ret     nc
                push    af
                call    dbuf_lose
                pop     af
                ret
; fcb_clear_tail -- FMAKE's FCB +14..31 := 0, the record size too (as both references; FILES.md R-BF-MAKE2).
; WRBLK positions from +28/+30 (wrblk_seek), so an FCB reused for a new file would otherwise walk the old
; file's clusters.
;   in: HL = the FCB; out: HL kept; trashes A, B, DE
fcb_clear_tail:
                push    hl
                ld      de, 14
                add     hl, de
                ld      b, 18
fct_lp:
                ld      (hl), 0
                inc     hl
                djnz    fct_lp
                pop     hl
                ret
; dbt_clr: the data buffer's tag := nothing ($FFxx: no logical sector reaches it), unless a sector is held there
; (DBUF_HELD 1 or 2: a read into the buffer writes it first, dbuf_chk). The tag names the sector SECTOR_BUF holds for
; fat_read_file_sector (RDBLK, SEQREAD, LOAD's last sector): called by dskio at every transfer, and by bb_mark,
; which overwrites SECTOR_BUF with the text typed behind it. Trashes AF.
; dbuf_lose: the same, and the held sector is forgotten.
dbuf_lose:
                call    dbuf_drop
dbt_clr:
                ld      a, (DBUF_HELD)
                or      a
                ret     nz
                ld      a, $FF
                ld      (DBUF_TAG + 1), a
                ret
; --- MSX-DOS-1 kernel SETDTA-time entry: $5058 (M19) --------------------------
; The relocated kernel CALLs this page-1 entry while processing BDOS SETDTA ($1A), to cache the new
; DTA pointer (entry DE) in the disk work area. The CF-3300 stores it at the fixed cell $F23D (on it
; $F23D=$D403 for DIR, and SFIRST reads it), so SFIRST/SNEXT (which read DOS_DTAPTR=$F23D) target the
; real runtime DTA (black-box callseq/capture/callwatch). Body =
; setdta_cache_body (free tail). CLEAN-ROOM: our own DE->$F23D store + the observed
; entry-register / write-target contract; no stock routine internals decoded.
kc_ldir:
                ldir
kc_put:
                ld      (RDBLK_DST), de
                ret
; cc_basic -- ^C at a $F37D line input under Disk BASIC: to READYR ($409B), the BASIC ROM's
; published warm start (MSX2 TH ch. 2), in the main ROM's slot (EXPTBL's first byte -- an
; expanded slot 0 too). Never returns: READYR rebuilds the stack and prints the prompt.
cc_basic:
                ld      ix, $409B           ; READYR
                                            ; CALSLT, IYh = the main ROM's slot
; --- calbak: ONE inter-slot call back into main page 1 (MSX2 TH) ------------
; IX = the main page-1 target, an MS-BASIC published address. A / HL / DE / BC
; pass through in both directions (measured on the references); IY is ours and IX is consumed.
; It returns with interrupts ON: CALSLT returns DI and the FDC driver keeps the caller's state per
; sector, so without the `ei` every disk verb that called back would run masked to its end (TIME
; stands still, typed keys are lost). Every caller is a BASIC-facing hook handler; the one that hands
; over to MSX-DOS masks again itself (ss_yes).
; Evidence: evidence/verbclock_run.out, evidence/xslot_abi.py@75c35e018.
calbak:
                ld      iy,(EXPTBL-1)   ; IYh = main-ROM slot id (MSX2 TH idiom)
                call    CALSLT
                ei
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
ms_strfrm:
                call    hkd_frm             ; FRMEVL
ms_strchk:
                ld      a,(FACTYP)
                cp      3
                ret     z
                jp      mls_tm
; udb_sng -- DAC := the single at DAC: MS-BASIC's $46FF through CALBAS (ms_udbl, disk/kernel-rdblk.asm).
udb_sng:
                ld      ix,$46FF
                jr      hkd_calbas



                ds      $4462 - $, $00      ; pad up to the pinned FOPEN dir-fill entry
                jp      fopen_fill_body     ; real FOPEN dir-fill (fat.asm)
; install_p1blit -- put P1_BLIT in the fixed area, every host.
install_p1blit:
                call    put_block
                dw      p1_blit_end - p1_blit_tmpl, P1_BLIT
; p1_blit_tmpl -- the resident page-1 mover, LDIR'd to P1_BLIT by install_p1blit. Code in this ROM calls it to
; copy to or from a page-1 address of the RAM, which this ROM covers: page 1 goes to the RAM (RAMAD1) with ENASLT,
; the LDIR runs, and page 1 comes back to this ROM (HOOK_SLOT) with ENASLT. Both references move their bytes this
; way: a resident mover in the fixed area, page 1 switched with ENASLT a few times per BDOS call, never per byte.
; ENASLT is $0024: the BIOS's under BASIC, BR_ENASLT's page-3 switch under MSX-DOS. It leaves interrupts off, so
; the copy runs masked (a hook that switched page 1 mid-copy would lose the rest), and the caller's interrupt
; state comes back after.
; IFF is read twice: on an NMOS Z80 (and openMSX) an interrupt accepted during `ld a,i` reads P/V 0 though
; interrupts were on; only a false 0 is possible, so PE from either read is the truth. The pushed F carries it
; and the caller's carry (`ld a,i` leaves Cy alone), and comes back on the way out.
; CLEAN-ROOM: ENASLT and RAMAD1 are MSX2 TH ch.2 / work area; the references as black boxes (slot writes and
; BIOS-entry arrivals only); own code.
;   in:  HL = source, DE = destination, BC = the length
;   out: HL / DE past the copy, BC = 0, F as it came in; A not kept
; Evidence: evidence/AE_pagecase_slotw2.out, evidence/AE_pagecase_bytes.out.
p1_blit_tmpl:
                ld      a, i                ; P/V = IFF2: were interrupts on?
                jp      pe, P1_BLIT + (pb_iff - p1_blit_tmpl) ; the RAM copy (absolute)
                ld      a, i                ; a false 0 is possible: ask again
pb_iff:         push    af
                call    WA_SEG_RAM          ; page 1 := the RAM
                ldir
                call    WA_SEG_ROM          ; page 1 := this ROM
                pop     af
iff_back:                                   ; called in the ROM too (g_sel): P/V = 1: EI. Keeps all
                ret     po                  ; they were off: leave them off
                ei
                ret
; wa_seg_*_tmpl -- page 1 := this ROM / the RAM, right behind the mover and resident with it. P1_BLIT and the transfer
; block (xb_ram) call them, and under MSX-DOS $F368 / $F36B jump to them (p0_env_tab): the relocated kernel CALLs
; $F368 to map the disk ROM into page 1 and $F36B to map RAM there. Each goes through page 0's ENASLT ($0024) with the
; disk ROM's slot (DRVTBL+0) or page 1's RAM (RAMAD1) and H = $40, as the CF-3300's do (measured: the call, its A and H).
; ENASLT changes every register, so AF, BC, DE, HL and IX are kept around it. The bodies run from page-3 RAM, so the
; switch never unmaps them.
;   in:  -            ; out: page 1 switched, interrupts off (ENASLT's); all registers preserved
; Evidence: evidence/PG0SVC_run.out.
wa_seg_rom_tmpl:
                push    af
                ld      a, (HOOK_SLOT)      ; the disk ROM's slot
                jr      wa_seg_set_tmpl     ; PC-relative
wa_seg_ram_tmpl:
                push    af
                ld      a, (RAMAD0 + 1)     ; page 1's RAM
wa_seg_set_tmpl:
                push    bc
                push    de
                push    hl
                push    ix
                ld      h, $40
                call    ENASLT
                pop     ix
pop_all:
                pop     hl                  ; (no jump into this ROM: page 1 may be the RAM now)
                pop     de
                pop     bc
                pop     af
                ret
p1_blit_end:
                ret
; root_pos_ix -- where the entry of the FCB at IX is, from its root index (+25); root_pos: where entry A is.
; Out: DE = its sector, HL = its offset in it, NC. BC kept.
root_pos_ix:
                ld      a, (ix+25)
root_pos:
                push    af
                rrca
                rrca
                rrca
                rrca
                and     $0F                 ; A = index / 16
                ld      l, a
                ld      h, 0
                ld      e, DPB_FIRDIR
                call    dpb_w
                add     hl, de
                ex      de, hl              ; DE = the entry's sector
                pop     af
                and     $0F
                ld      l, a                ; (H = 0: the root begins below sector 256)
                jp      hl_x32            ; HL = (index mod 16) x 32 (tail call)
; dac_adr -- DE = the value in DAC, of type VALTYP, as an address: BASIC's $5432. Clobbers all, IX and IY too.
dac_adr:
                ld      ix,$5432
                jr      hkd_calbas
; CALBAS helpers for hk_dski / hk_dsko
hkd_frm:                                    ; FRMEVL ($4C64) at HL (fb_fstr's too)
                ld      ix, $4C64
hkd_calbas:
                call    $0159               ; CALBAS
                ei                          ; C-BIOS's CALSLT returns DI: the clock runs during the I/O
                ret
; auto_find -- is there an AUTOEXEC.BAS? CF = 1: no disk, a bad BPB, or not found;
; CF = 0: found. Shared with boot_date (fat.asm), which asks
; no date when the file is there, whatever its size.
auto_find:
                ld      hl,af_name          ; (not through DISK_FCB_NAME: the hand-over's line is there)
; hk_srcfind -- mount, then look the 8.3 name at HL up. NAME's no-AS and COPY's no-TO paths need it:
; the CF-3300 looks the source up before refusing the missing connective.
;   out: CF=0 found; CF=1 with A = 2 (mount failed -> I/O) or 0 (missing -> 53)
hk_srcfind:
                ei                          ; as hk_ochk (disk/driver.asm): the mount's reads are
                                            ; masked otherwise
                push    hl
                call    fat_mount
                pop     hl
                ld      a,2                 ; (flags kept) mount failure -> I/O
                ret     c
                call    fat_find
                ld      a,0                 ; (flags kept) 0 = not found -> 53
                ret
; ff_none -- the end of fac_free (disk/kernel-chanrand.asm): there is no such cluster.
ff_none:
                inc     d                   ; NZ (a disk has not that many clusters)
                pop     de
                ret
; ed_ins -- INS, a key of the line input (conin_line_body, disk/kernel-dirsearch.asm): insert on / off.
ed_ins:
                ld      a, d
                xor     1
                ld      d, a
                ret
; ===== k47b2_body: BDOS RDBLK ($27), disk/docs/bdos/RDBLK.md =====
; Reached only via the k_47B2 veneer's `jp`.
;
; Positions to the FCB's random-record field (FCB+33..35), then transfers up to HL records of the FCB's record
; size (FCB+14..15, 0 -> 128), zero-padding a final partial record, and reports the true delivered count. RR is
; advanced by the delivered count on return (§2/§3.2). Entry DE = FCB ptr, HL = requested count; both registers are
; reused for FCB-field reads, so the count is parked in RDBLK_REQ and the FCB ptr stays on the stack (popped for the
; RR write-back and the IY return).
k47b2_body:
                call    fcb_ix              ; selects the FCB's drive (mnt_if may mount)
                push    de                  ; save the FCB ptr (RR write-back, IY return)
                call    k47b2_init
                ; position from the FCB
                ; No re-mount, re-find or per-byte skip: the CF-3300 keeps a running cluster in the FCB (published layout, read
                ; as data after FOPEN / block 0 / block 5): +26 first cluster, +28 the last cluster accessed, +30 its index in the
                ; chain. Size from +16..19 and first cluster from +26 are both filled by FOPEN, so two FCBs stay two files. Start
                ; offset O = RR x RS, target cluster index ci = O / (512 x spc); walk the chain from +28/+30 when that is at or
                ; before ci (else from +26), write ci's cluster back to +28/+30, prime the iterator at O's sector. Geometry is
                ; mounted only when it has never been read.
                call    dev_seek            ; Cy = 1 -> nothing to deliver (CON: typed lines)
                ld      a, 1
                call    nc, k47b2_xfer_fcb
                ld      e, a                ; E = the 0/1 result (A is clobbered by the 24-bit add)
                ; RR (FCB+33..35, untouched during the call) += the delivered count, 24 bits; a count of 0 leaves RR unchanged (§3.2
                ; step 9). The entry FCB ptr is popped into IY: the IY-return contract (§5.4/§8.50), and iy+33..35 addressing.
                pop     iy                  ; IY = entry FCB ptr
                push    iy
                pop     ix
                ld      bc, (RDBLK_DONE)    ; BC = records delivered
                call    rr_add_bc
                ld      h, b
                ld      l, c                ; HL = BC = records delivered
                ld      ix, (DPBLIST)       ; IX = the drive-A DPB (§8.50), as published at $F355
                call     clr_f306   ; dispatcher-flag rule
                ld      a, e                ; A = the 0/1 EOF result
                ret
; rp_rom -- RES_PRINT's loop ($F1C9's RAM part jumps here with the disk ROM in page 1, kernel-errtext.asm): each byte
; of the '$'-terminated string at DE through conout_body, which keeps DE but takes the byte in E.
rp_rom:
                ld      a, (de)
                inc     de
                cp      '$'
                ret     z
                push    de
                ld      e, a
                call    conout_body
                pop     de
                jr      rp_rom
; stmt_hdl -- the ROM header's STATEMENT handler ($4004): a BASIC's CALL, the CF-3300's way. PROCNM = the name,
; 0-terminated, HL = the text after it; out CF = 0 done (HL kept), CF = 1 not ours.
; FORMAT here; any other name goes to sys_stmt (CALL SYSTEM).
stmt_hdl:
                push    hl
                ld      de,fmt_word
                call    nm_cmp
                jp      nz,sys_stmt         ; (which answers CF = 1 for any other name)
                pop     hl
                push    hl
                call    call_end
                call    ram_ours
                ; the dialogue from BASIC: the work area is ram_room's.
                call    ram_room            ; none: DSKFMT answers 14
                ld      b,h
                ld      c,l
                ex      de,hl
                call    fmt_dlg
                pop     hl
                or      a                   ; done, even if the format failed
                ret
; bdos_entry — BDOS dispatcher (written into the SYSTEM sysvar by INIT).
; CP/M-compatible calling convention (MSX2 TH, MSX-DOS BDOS conventions):
;   in:  C = call number, DE = FCB pointer (for FCB calls)
;   out: A = result
; Every function goes through ONE table, bdos_tab (kernel.asm); one not in it answers
; A = $FF. The table scan hands the handler DE, C and the caller's HL; A and B are the
; scan's -- every handler loads them before use. The file state lives in the caller's FCB,
; as MSX-DOS keeps it. See disk/PROVENANCE.md §BDOS interface.
bdos_entry:
                ei                          ; also for a caller that had interrupts off: evidence/callints_probe.out
                push    hl
                ld      hl, bde_ret         ; the function returns there
                ex      (sp), hl
                call    dc_ok               ; only this call's disk error counts
                ld      a, c
                jp      bdos_more2          ; bdos_tab's scan (kernel.asm)
; NAME's old file not found (hkn_a, disk/kernel-filecmd.asm).
hkn_nf:
                xor     a                   ; 0 = old file not found -> ERR 53
                jp      hkn_done
; fr_entry -- HL = a root-directory entry index -> HL = that entry in FAT_MBUF (its sector read; rs_mbuf skips the
; read when FAT_MBUF holds it, DIR_TAG); Cy = past the root, or the read failed. Clobbers A, BC, DE.
fr_entry:
                ld      a, h
                or      a
                scf
                ret     nz                  ; an index is a byte: no root goes on past 255
                ld      a, l
fr_index:                                   ; the index A
                call    root_pos            ; DE = its sector, HL = its place in it
                push    hl
                call    dir_rd
                jr      c, sh_no            ; pop hl / scf / ret (disk/kernel-sysstmt.asm; out of jr reach)
                pop     hl
fre_mbuf:                                   ; (frnd_pass_len's tail too)
                ld      de, FAT_MBUF
                add     hl, de              ; Cy = 0
                ret
FAR_PART        defl    9
                include "far.asm"
                ds      $4558 - $, $00      ; anchor the canonical address
                ret                         ; $4558: a COMMAND.COM-load kernel entry, no body: returns at once
; --- MSX-DOS-1 kernel FCLOSE-finaliser entry: $456F (disk/docs/bdos/FCLOSE.md, Kernel entry) ---
; The RAM kernel implements the FCB write tier (FMAKE/WRSEQ/FCLOSE) itself and calls three
; page-1 canonical worker entries for it. This one, the FCLOSE finaliser, runs our own
; bdos_close (nothing to do for a file only read, else the held sector, the entry and the FAT); only the call-target address was pinned black-box (ret = $D88A dispatcher
; class, DE = IY = $DA40 kernel FCB pointer), no stock algorithm decoded.
k47b2_eof:
                pop     de
                ld      a, 1                ; A = $01: EOF first
                ret
; dta_rec / dta_chunk -- SECTOR_BUF + HL := RECSIZE (dta_rec) or BC (dta_chunk) bytes from the DTA
; (BDOS_DTA). Out: HL / DE past the source / the destination, BC = 0.
; The copy goes through p1_copy (page 1 = RAM): a plain LDIR would read a DTA in $4000-$7FFF from
; this ROM in page 1, not the caller's bytes.
; CLEAN-ROOM: our own code and the typed COPY's disk image against the CF-3300's.
; Evidence: evidence/AE_bigcopy32_new.out.
dta_rec:
                ld      bc, RECSIZE
dta_chunk:
                call    hl_plus_dbuf        ; HL += SECTOR_BUF
                ex      de, hl              ; DE = SECTOR_BUF + HL
                ld      hl, (BDOS_DTA)      ; HL = the caller's bytes
; p1_copy -- LDIR, with page 1 = RAM when an address is below $8000. Not always: where the RAM is in the BIOS's slot the switch
; leaves slot 0's page 1 on the RAM, and BASIC, whose own bytes all lie higher, would be gone. HL / DE past, BC = 0; clobbers A.
p1_copy:
                ld      a, h
                and     d
                jp      p, P1_BLIT
                ldir
                ret
                ds      $456F - $, $00      ; pad up to the pinned $456F FCLOSE-finaliser entry
k_456F:                                     ; $456F: BDOS $10 FCLOSE canonical entry
; bdos_close: FCLOSE's body.
; A file written since FOPEN / FMAKE (+24's 40h cleared, fcb_mark_written): the held sector out, then the root entry at
; the FCB's index (+25), when it still carries the FCB's name in any case: +22 the time, +24 the date, +26 the first
; cluster, +28 the size, all from the FCB; the entry's one write, then the FAT. A never-opened FCB whose entry 0 has
; another name: $FF, nothing written (evidence/bdosunop_run3.out).
;   in: DE = the FCB; out: A = $00 ok (or nothing to do) / $FF, with the carry
bdos_close:
                call    fcl_ix              ; IX = the FCB, its drive
                jr      nz, cr_end          ; not written, or a device
                ld      h, d
                ld      l, e
                call    has_q               ; a `?` in the name fits no entry. Evidence: probes/basic/answers/closewild.out
                scf
                jr      z, cr_end
                call    dbuf_flush          ; an error ends the call here: reading the directory would clear it
                call    nc, mnt_if          ; a mount if one is due
                jr      c, cr_end
                call    root_pos_ix         ; the entry's sector and its place in it
                push    hl
                call    rs_mbuf
                pop     hl
                jr      c, cr_end
                call    fre_mbuf            ; HL = the entry
                call    ent_ix              ; (disk/kernel-wrblk.asm)
                scf
                jr      nz, cr_end          ; another name: not this file's entry
                ld      bc, 22
                add     hl, bc
                ex      de, hl              ; DE = the entry + 22
                push    ix
                pop     hl
                call    bc_ldi2             ; the FCB + 22: the time
                ld      bc, -4
                call    bc_ldi2             ; +20: the date
                ld      bc, 4
                call    bc_ldi2             ; +26: the first cluster
                ld      bc, -12
                add     hl, bc
                call    copy4               ; +16: the size
                call    root_pos_ix         ; DE = the entry's sector again
                call    fws_mbuf
                call    nc, img_flush
cr_end:
                sbc     a, a                ; A = $00, or $FF with the carry
                ret
; sys_stmt -- CALL SYSTEM, reached from the header's STATEMENT handler (stmt_hdl).
; In: stmt_hdl's frame (text pointer pushed), PROCNM = the name. On a match jumps to the CALL SYSTEM
; body (ss_yes, disk/kernel-basent.asm) with HL = the text after the name; otherwise CF = 1 (not ours).
sys_stmt:
                ld      de,hsy_name         ; "SYSTEM",0
                call    nm_cmp
                jp      z,ss_yes
sh_no:                                      ; (also disk/fat.asm's `pop hl / scf / ret` exit)
                pop     hl
                scf
                ret
; swr_grow -- the record (FCB record R) ended past the file's bytes: the FCB's size becomes (R + 1) * 128 (3 bytes: a
; 720 KB disk; byte 3 stays 0). Never called for a record inside the file, whose size stands. Clobbers A, DE, HL.
swr_grow:
                call    fcb_rec
                inc     hl
                xor     a
                call    hl_shr1
                rra                         ; H:L:A = (R + 1) * 128
                ld      (ix+16), a
                ld      (ix+17), l
                ld      (ix+18), h
                ret
; bc_ldi2 -- HL += BC, then ldi2.
bc_ldi2:
                add     hl, bc
; ldi2 -- two LDIs (Cy kept).
ldi2:
                ldi
                ldi
                ret
; drt_g -- dskio_route behind another disk ROM: HL = the address.
drt_g:
                ld      a, h
                cp      $3E
                ccf                         ; NC: wholly in page 0. Cy: (SECBUF) = FAT_MBUF, the first disk ROM's own buffer
                ret
; off_sec -- HL := (A with the carry added : HL) >> 9, a byte offset's sector.
off_sec:
                adc     a, 0
                ld      l, h
                ld      h, a
; hl_shr1 -- HL >>= 1 (Cy = the bit shifted out; A and the rest kept).
hl_shr1:
                srl     h
                rr      l
                ret
; --- const_body - the $543C CONST canonical entry (M22a) -------------------------
; A = $FF with a key held or waiting, else 0, as the references: a waiting key is TAKEN out of the BIOS buffer
; (CHGET) into the hold (HOLD_F / HOLD_K, the CF-3300's cells), which every input call serves first; with one
; held already nothing more is taken. Z iff A = 0. B / C / D / E / HL kept. Console output calls it too
; (con_chk): any output takes a waiting key into an empty hold, as on the references.
; Evidence: evidence/HOLDCELL_run.out, evidence/XBCON2_run2.out.
; CLEAN-ROOM: published CONST contract (map.grauw.nl) + CHSNS / CHGET; the hold measured black-box; no oracle bytes.
const_body:
                ld      a, (HOLD_F)
                or      a
                ret     nz                  ; one held: $FF, nothing taken
                call    bios_in
                call    $009C               ; CHSNS: A=$00 empty / nonzero ready (BIOS ABI)
                or      a
                call    nz, const_take      ; take it: A = $FF (below)
                jp      dirioin_done
; clk_wr2 -- the number A as two digits: the high one to the clock chip's register C, the low one below it; C - 2.
; Trashes A, B.
clk_wr2:
                ld      b, -1
cw_ten:
                inc     b
                sub     10
                jr      nc, cw_ten
                add     a, 10
                push    af
                ld      a, b
                call    clk_wr1
                pop     af
; clk_wr1 -- the clock chip's register C := A (its low four bits), C - 1. A, B kept. clk_wr_a: register A, the value pushed.
clk_wr1:
                push    af
                ld      a, c
                dec     c
clk_wr_a:
                out     (CLK_REG), a
                pop     af
                out     (CLK_DATA), a
                ret
; --- MSX-DOS-1 kernel FMAKE-worker entry: $461D (disk/docs/bdos/FMAKE.md, Kernel entry) ---
; The RAM kernel's BDOS $16 FMAKE handling calls this page-1 entry with the convention
; bdos_create already expects (DE = FCB pointer, FCB+1 = 11-byte 8.3 name; pinned black-box,
; ret = $D88A dispatcher class, DE = IY = $DA40), so the body is a direct tail call.
                include "kernel-sysstmt.asm"  ; sys_stmt: CALL SYSTEM under another BASIC
                ds      $461D - $, $00      ; pad up to the pinned $461D FMAKE-worker entry
k_461D:                                     ; $461D: BDOS $16 FMAKE canonical entry
; bdos_create_body ($16) -- FMAKE. Contract: disk/docs/bdos/FMAKE.md (the oracle's entry
; fields). Mounts the volume, then finds or makes a root-directory slot for the fresh entry.
bdos_create_body:                       ; [bdos_create, bdos_create_failpop) — ends in ret
                call    dev_open        ; the FCB's drive (a device name: answered there)
                push    de              ; FCB across fat_mount
                call    fat_mount
                pop     hl              ; HL = FCB (pop leaves the flags alone)
                jr      c, bsw_err      ; A = $FF
                call    fcb_clear_tail  ; FCB +16..31 := 0 (HL kept)
                push    hl
                call    has_q
                pop     hl
                inc     hl              ; HL = FCB+1 = 8.3 name
                jr      z, bsw_err      ; no file is made with a `?` in its name. Evidence: probes/basic/answers/fcbnames.out
                call    fmk_dir         ; free an old file's chain, find/make a dir slot, write the entry
                jr      c, bsw_err                  ; A = $FF
                call    fmake_fcb_fill  ; FCB +20..21, +24, +25
                ; SEQWRITE derives its state per call (swr_pos): no cursor reset here.
                xor     a                   ; A = $00 success
                ret
; dout_row -- A = file number -> HL = its FCB slot. There are six, as on the CF-3300: a disk file above #6 is
; Bad file number, and a seventh slot would lie in drive B's FAT image. OPEN is the only caller that can come
; with a higher number; its block (PTRFIL) is closed again before the error.
; Clobbers A, B, DE. With CTRL held at boot (one drive, DRVCNT 1) slot 6 lives at SLOT6_CTRL
; (docs/ram-atlas.md) instead of the CF-3300's slot, which would overlap the FAT image;
; slots 1-5 stay the CF's.
; Evidence: disk/docs/overview/work-area.md.
dout_row:
                ld      b, a
                cp      7
                ld      a, 52               ; Bad file number
                jp      nc, msn_fail
                call    dout_slot0          ; HL = slot 0 (37 below slot 1); Z: one drive -- CTRL held at power-on
                jp      nz, drb_n
                ld      a, b
                cp      6
                jp      nz, drb_n
                ld      hl, SLOT6_CTRL
                ret
fdc_again:
                push    af
                bit     0, b
                set     0, b
                jp      nz, bcs_tail    ; that was the second: AF is the error, and the caller's return goes: the transfer ends
                pop     af
                                            ; falls into fdc_restore: recalibrate; the caller retries
; fdc_restore — recalibrate the head to track 0 (Type I restore).
fdc_restore:
                ld      a, CMD_RESTORE
fdc_cmd:                                ; (fdc_seek's command store too)
                ld      (FDC_STATUS), a
                ; fall through to fdc_wait_ready

; fdc_wait_ready — wait for the WD2793 to finish (BUSY clear).
fdc_wait_ready:
                ; let BUSY assert before polling

; fdc_settle — short busy-wait (~0.9 ms) for command latency / motor spin-up.
                push    bc
                ld      b, 0            ; 256 iterations
fdc_st_loop:
                djnz    fdc_st_loop
                pop     bc
fdc_wr_loop:
                ld      a, (FDC_STATUS)
                bit     0, a            ; BUSY?
                jr      nz, fdc_wr_loop
                ret
; fdc_seek -- seek to track D, wait. Entered only by `call`.
fdc_seek:
                ; No seek when the head is already on track D: with verify, each seek's ID read
                ; lets the wanted sector pass (about a rotation lost per sector): a 32 KB COPY issued
                ; 380 seeks for 380 sector commands, the CF-3300 5, and took 86.5 s to its 21.8. A stale Track
                ; register costs one failed attempt, which restores and seeks again (fdc_again).
                ; CLEAN-ROOM: WD2793 datasheet; own code.
                ; Evidence: evidence/AE_copyslow_fdc32.out.
                ld      a, (FDC_TRACK)
                cp      d
                ret     z               ; on track: nothing to do
                ld      a, d            ; track number via the Data register
                ld      (FDC_DATA), a
                ld      a, CMD_SEEK
                jp      fdc_cmd         ; fdc_restore's store



