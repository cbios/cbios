; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
; Part of zerobas-disk, included by disk.asm (build with `pasmo -I disk`).
; The sector engine and the BDOS front door: dskio (the $4010 DSKIO entry), the WD2793
; drivers (fdc_*), bdos_entry (hands the function number to bdos_tab in kernel.asm), the
; DTA cells, calbak (the one inter-slot call back into the main ROM's page 1) and
; install_p1blit (the page-1 mover).
; DSKCHG, GETDPB and DSKFMT are elsewhere: dskchg_body and dskfmt_body (kernel.asm),
; getdpb and gdp_ext (fat.asm).
; CLEAN-ROOM: every constant, address and algorithm here traces to a public source
; or a black-box oracle probe; nothing is derived from disassembly. See zerobas's disk/PROVENANCE.md.

; --- Disk entry-point handlers ---------------------------------------------

; dskio — DSKIO, the sector read / write (the $4010 entry and H.PHYD's target). Contract:
; disk/docs/bios/DSKIO.md; the MSX2 TH interface, PROVENANCE.md §FDC / §DSKIO interface. One
; physical drive: the drive number is not looked at; the media byte sets the seating (below).
dskio:
                push    iy                  ; the transfer's register base (dskio_route); the caller's back at the end
                ; The media byte (C) decides the seating -- bit 0 two sides, bit 1 eight
                ; sectors a track -- as on both references, which read a single-sided disk
                ; past its first tracks. A C below $F8 is not a media ID: our own FAT layer
                ; passes 0 for the mounted disk's (fat_geom_read records it), so the last
                ; one stays.
                push    af                  ; Cy = the direction
                ld      a, c
                cp      $F8
                jr      c, dskio_keep
                ld      (DSK_MEDIA), a
dskio_keep:
                ; One setup for both directions (no `ld` touches the flags); a zero count
                ; leaves by the loop head's own test.
                call    dio_set
                call    gate            ; (A is dead until the pop)
                call    z, dio_own
                pop     af              ; Cy = the direction
                jr      c, dskio_write
                ; --- read path ---
dskio_next:
                call    dskio_head      ; count 0: leaves DSKIO; else C/D/E = CHS, HL = dest
                call    dskio_route     ; IY; Cy: through FAT_MBUF
                jr      nc, dskio_rd
                call    fdc_read_phys   ; into FAT_MBUF
                jr      c, dr_err
                ld      hl, (SECBUF)
                ld      de, (P1_DEST)
                ld      bc, 512
                call    WA_BLOCK        ; to the buffer, page 1 RAM
                jr      dr_bump
dskio_rd:
                call    fdc_read_phys
                jr      c, dr_err
dr_bump:
                call    dskio_next_hl   ; HL = the buffer + 512; advance for the next sector
                jr      dskio_next
; dio_own -- the file system is in this ROM too: any transfer invalidates the sequential-read data buffer's tag, and the
; transfer block goes to XFER for a buffer HL that starts below $8000 (the page-2 window opens).
dio_own:
                call    dbt_clr
                ld      a, h
                add     a, a
                jp      nc, xb_inst
                ret
; dio_set -- the transfer's count B, first sector DE and buffer HL in the driver's cells, and no interrupts to give
; back yet: FDC_IFF, the byte below FDC_CNT, is 0 until fdc_di_save finds them on. Flags kept; clobbers DE.
dio_set:
                ld      (FDC_LSEC), de
                ld      (FDC_DEST), hl
                ld      d, b
                ld      e, 0
                ld      (FDC_IFF), de
                ret
; dskio_head -- the loop head for both directions. Count left: C = sector, D = track,
; E = side (lsec_chs), HL = FDC_DEST, return. Count 0: drops the loop's return and leaves
; DSKIO through dskio_err with A = 0 and F from `or a` on 0 (Z, NC, PE); FDC_CNT = 0
; gives B = 0.
dskio_head:
                ld      a, (FDC_CNT)
                or      a
                jr      z, dh_none
                ld      hl, (FDC_LSEC)
                call    lsec_chs        ; C = sector, D = track, E = side
                ld      hl, (FDC_DEST)  ; (the track >= 80 test is the read path's)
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
                jr      dskio_err
dh_none:
                pop     hl              ; drop the loop's return (flags kept): DSKIO ends
dskio_err:
                push    af              ; save error code + carry
                ld      a, MOTOR_FRAMES ; the motor goes off MOTOR_FRAMES interrupts on (ms_timi)
                ld      (MOTOR_CNT), a
                ld      a, (FDC_CNT)
                ld      b, a            ; B = sectors not transferred
                pop     af
                pop     iy
; fdc_io_done -- the end of a transfer: interrupts back on when they were on at its first sector. A, F kept.
fdc_io_done:
                push    af
                ld      a, (FDC_IFF)
                or      a
                jr      z, fdc_iod_x    ; the caller had them off
                ei
fdc_iod_x:
                pop     af
                ret                     ; Cy still set, A = error code (dh_none: A = 0, NC)
; --- write path -------------------------------------------------------------
; Mirrors the read loop: each logical sector -> CHS via lsec_chs, then fdc_write_phys.
; Entered from dskio's shared setup, Cy = 1.
dskio_write:
                call    dskio_head      ; count 0: leaves DSKIO; else C/D/E = CHS, HL = dest
                call    dskio_route     ; IY; Cy: through FAT_MBUF
                jr      nc, dw_go
                ld      de, (SECBUF)
                ld      bc, 512
                call    WA_BLOCK        ; the source to FAT_MBUF, page 1 RAM
                call    dskio_head      ; C / D / E again; HL = FAT_MBUF
dw_go:
                call    fdc_write_phys
                jr      c, dskio_err
                call    dskio_verify    ; VERIFY on: the sector is read back; Cy its error
                jr      c, dskio_err
                call    dskio_next_hl   ; HL = the source + 512; advance for the next sector
                jr      dskio_write

; fdc_read_phys / fdc_write_phys -- one physical sector to / from the buffer at FDC_DEST; fdc_phys the same with the
; WD2793 command in B (CMD_READ / CMD_WRITE, single record).
;   in:  D = track, E = side (0/1), C = sector (1..9), IY = the register base (dskio_route)
;   out: Cy = 0 ok, HL = the buffer + 512; Cy = 1 error, A = DSKIO error code
; Selects drive A + side + motor, seeks and moves the sector, retrying once via a restore if the first attempt fails
; (a stale Track register). A drive that is not ready ends a write at once; a read finds out from its own command.
fdc_write_phys:
                ld      b, CMD_WRITE
                jr      fdc_phys
fdc_read_phys:
                ld      b, CMD_READ
fdc_phys:
                call    fdc_prep        ; DI, select, two attempts
fdc_try:
                call    fdc_seekrdy     ; seek; Cy, A = 2 when the drive is not ready
                jr      nc, fdc_go
                bit     5, b
                ret     nz              ; a write
fdc_go:
                ld      a, b
                call    fdc_xfer
                ret     nc              ; success: Cy = 0, HL = buffer + 512
                ; failure: A = error code, Cy = 1
                ; A = 0 is write-protect. `inc a / dec a` tests A = 0 and leaves Cy alone
                ; (`cp 0` would clear the carry and report a failed write as success).
                ; Evidence: evidence/errkeep2_run3.out, evidence/wptrace_probe.py.
                inc     a
                dec     a               ; Z iff A = 0 (write protected); Cy KEPT
                ret     z
                call    fdc_again       ; last try: ends at fdc_io_done; else restored
                jr      fdc_try

; fdc_prep: interrupts masked (fdc_di_save), drive A + side (E bit 0) + motor, no settle
; wait (the drive reports ready itself; a wait here costs the next sector's slot), FDC_TRY = 2, DSKCHG_CNT := DSKCHG_FRAMES. fdc_seek: seek to track D, wait. fdc_again: A / Cy =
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
; P/V; the entry clobbers A, but fdc_read_phys/fdc_write_phys take no A input.)
; On an NMOS Z80 (and openMSX) an interrupt accepted during `ld a,i` makes P/V
; read 0 although interrupts were on; recording that would leave the CPU masked
; for every later sector. A wrong read is only ever a false 0, and by the second
; read the handler has returned with EI, so a 1 from either is the truth. The
; last read's flags survive the `di` and the `ld a,0`.
; Evidence: disk/docs/overview/hardware-and-driver.md.
fdc_di_save:
                call    di_get
                jp      po, fdc_dis_st  ; masked: by the caller, or since this transfer's first sector
                ld      a, 1
                ld      (FDC_IFF), a
fdc_dis_st:
                xor     a
                ld      (MOTOR_CNT), a  ; no switch-off while the drive works
                ld      a, e                ; the side, 0 or 1
                add     a, a
                add     a, a                ; CTRL_SIDE
                ld      hl, DRV_SEL
                add     a, (hl)             ; CTRL_DRIVE_A, or CTRL_DRIVE_B one higher
                add     a, CTRL_DRIVE_A + CTRL_MOTOR
                ld      (FDC_CTRL), a
                ld      a, 2
                ld      (FDC_TRY), a    ; up to two attempts
                ld      a, DSKCHG_FRAMES
                ld      (DSKCHG_CNT), a ; DSKCHG's clock: every sector command starts here
                ret
fdc_again:
                push    af
                ld      a, (FDC_TRY)
                dec     a
                ld      (FDC_TRY), a
                jr      z, fdc_ag_last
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
fdc_ag_last:
                pop     af              ; the error code + carry
                pop     hl              ; drop the caller's return: the transfer ends
                ret

; fdx_del -- fdel_body's one deleted entry: HL = the entry in FAT_MBUF (sector FAT_DIRSEC). $E5, the sector
; written at once, then the entry's chain freed in the FAT image (ffr_first). BC, HL kept. Cy: the write or the
; free failed.
fdx_del:
                ld      (hl), $E5           ; CP/M delete marker (Microsoft FAT spec sec 3)
                push    hl
                ld      de, 26
                add     hl, de
                ld      e, (hl)
                inc     hl
                ld      d, (hl)
                ld      (FAT_FIRSTCLUS), de ; its chain, for ffr_first
                ld      de, (FAT_DIRSEC)
                call    fws_mbuf            ; the directory first
                call    nc, ffr_first       ; then the chain, in the image
                pop     hl
                ret
; fmt_basic -- the dialogue from BASIC: the work area is ram_room's.
fmt_basic:
                call    ram_room            ; none: DSKFMT answers 14
                ld      b,h
                ld      c,l
                jp      fmt_dlg
; fmt_ask -- the text at HL, then a key; fmt_key the key alone: A = it, Z for Ctrl-C.
fmt_ask:
                call    fmt_pr
fmt_key:
                call    key_fresh
                cp      3
                ret
FAR_PART        defl    11
                include "far.asm"
                ds      $436C - $, $00      ; pad up to the pinned canonical entry
k_436C:
                                            ; $436C: BDOS $13 FDEL canonical entry
; fdel_body: MSX-DOS-1 kernel FDEL ($13), the body of canonical entry $436C.
; Contract: disk/docs/bdos/FDEL.md.
; CLEAN-ROOM. One walk of the root (fat_find, then ff_resume after each match), as both references (evidence/AE_dirkeepdos.out, DKD): each entry that matches
; the name gets $E5, its sector is written at once, and only then is its
; chain freed in the FAT image, so a refused write (Abort) leaves the FAT untouched (evidence/AE_wpdel.out); the
; walk goes on to the end for more matches, and the FAT goes out once after it. Entry: DE = the kernel's FCB copy
; (IX from fcb_ix, the name at IX+1). A miss -- nothing matched, no disk, or a read error before any match --
; answers $FF as SFIRST's (ds_none); a read error after a match ends the walk there. A failed write: A = 2.
; fat_find keeps its own rules: the name with `?`, and attr_hl's (the label, hidden and system entries).
; Evidence: probes/disk/dosl/d5rendel.asm, evidence/dosl_d5_2.out.
fdel_body:
                call    fcb_find            ; the first match: HL = it; none: A $FF, carry set, HL $00FF, as the CF-3300
fdx_lp:
                call    fdx_del             ; $E5, the sector written, the chain freed (disk/driver.asm)
                jp      c, fren_ioerr       ; clr_f306, CF, A = 2
                call    ff_resume           ; the walk goes on past it (disk/kernel.asm)
                jr      nc, fdx_lp
; The end after a deletion: the FAT, every copy, once; then A = HL = 0, or the I/O error.
                call    img_flush
                jp      c, fren_ioerr       ; clr_f306, CF, A = 2
                jp      fw_hl0              ; $F306 := 0, A = HL = 0
; hl_plus_dbuf -- HL += FAT_DBUF (= SECTOR_BUF), DE = FAT_DBUF; Cy as the add leaves it.
hl_plus_dbuf:
                ld      de,FAT_DBUF
                add     hl,de
                ret
FAR_PART        defl    10
                include "far.asm"
                ds      $4392 - $, $00      ; pad remainder up to the next canonical entry
k_4392:
                jp      fren_wild           ; $4392: BDOS $17 FREN canonical entry
; dta_put_cnt -- dta_put, then RDBLK_CNT := RDBLK_CNT - 1.
; Evidence: evidence/AE_dc_padwatch.out.
dta_put_cnt:
                call    dta_put             ; a page-1 DTA under MSX-DOS too
                ld      hl, (RDBLK_CNT)
                dec     hl
                ld      (RDBLK_CNT), hl
                ret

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
; alloc_link -- a new cluster after HL (0: none, the file's first), linked from HL in the image.
; Out HL = the new cluster, Cy = disk full / drive B's write failed.
alloc_link:
                push    hl
                call    fat_alloc_cluster   ; HL = the new cluster, its EOC in the image
                pop     de
                ret     c
                ld      a, d
                or      e
                ret     z                   ; the file's first cluster: nothing to link (Cy = 0)
                push    hl
                ex      de, hl              ; HL = the previous cluster, DE = the new one
wroe_link:                                  ; (fac_claim's tail too)
                call    fat_write_fat_entry ; link it (in the image)
                pop     hl
                ret
; f83_chk -- CF = A is not allowed in a name: below $20, or one of bn_badchars.
; k56_chk -- the same test with $5604's ten (k56_sep). Both keep A, BC, DE, HL; out: below $20 Cy, S, NZ;
; in the table Cy, Z; else NC, NZ.
k56_chk:
                push    hl
                ld      hl, k56_sep
                jr      f83_tab
f83_chk:
                push    hl
                ld      hl, f83_bad
f83_tab:
                cp      ' '
                jr      c, f83_out
                push    bc
                ld      bc, 10
                cpir
                pop     bc
                scf
                jr      z, f83_out
                or      a
f83_out:
                pop     hl
                ret
; wrseq_flush -- WRSEQ's fat_flush_data_sector, held: DBUF_HELD $FF asks ffds_haveclus to keep the sector.
; Cy = 1 comes only from before that point (no cluster: disk full / the FAT entry), with $FF left -- then
; nothing is held and the tag is stale. Cy kept; A is bsw_full's to set.
wrseq_flush:
                ld      hl, DBUF_HELD
                ld      (hl), $FF
                call    fat_flush_data_sector
                ret     nc
                push    af
                call    dbuf_drop
                call    dbt_clr
                pop     af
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
; mtoff — MTOFF. Contract: disk/docs/bios/MTOFF.md (MSX2 TH). Clears the National control latch:
; deselects the drive and drops the motor line.
mtoff:
                xor     a
                ld      (FDC_CTRL), a
                ret

; str_at -- HL := the word behind the byte at HL: a string descriptor's address. Clobbers A.
str_at:
                inc     hl
hl_at:                                      ; HL := the word at HL
                ld      a, (hl)
                inc     hl
                ld      h, (hl)
                ld      l, a
                ret

; fcb_next -- the FCB's record + 1: CR / EX := R + 1, HL = it.
fcb_next:
                call    fcb_rec
                inc     hl
; fcb_setrec -- +32 CR := HL AND $7F, +12 EX := HL >> 7 (IX = the FCB; HL kept, A
; clobbered). SEQREAD's and SEQWRITE's write-backs call it with HL = R + 1.
fcb_setrec:
                ld      a, l
                and     $7F
                ld      (ix+32), a
                ld      a, l                ; A = low byte of HL >> 7 = H << 1 | L's bit 7:
                rla                         ; two rotates, not a 7-step shift of a saved HL
                ld      a, h                ; (HL kept; neither caller tests a flag)
                rla
                ld      (ix+12), a
                ret
; fcb_size_keep -- FCB (IX) +16..19 := BDOS_WRBYTES, the file's size so far. Clobbers BC, DE, HL, F.
fcb_size_keep:
                ld      de, BDOS_WRBYTES
                jp      fcb16_de
; dsm_last -- DIR_LAST := the scan cursor's entry. Trashes A.
dsm_last:
                ld      a, (BDOS_SRCHIDX)
                ld      (DIR_LAST), a
                ret
                                            ; was before (disk/kernel-date.asm)

; bdos_entry — BDOS dispatcher (written into the SYSTEM sysvar by INIT).
; CP/M-compatible calling convention (MSX2 TH, MSX-DOS BDOS conventions):
;   in:  C = call number, DE = FCB pointer (for FCB calls)
;   out: A = result
; Every function goes through ONE table, bdos_tab (kernel.asm); one not in it answers
; A = $FF. The table scan hands the handler DE, C and the caller's HL; A and B are the
; scan's -- every handler loads them before use. The file state lives in the caller's FCB,
; as MSX-DOS keeps it. See disk/PROVENANCE.md §BDOS interface.
bdos_entry:
                ld      a, c
                jp      bdos_more2          ; bdos_tab's scan (kernel.asm)
; ms_cvi -- H.CVI: ms_cv with C = 2 (disk/kernel-rdblk.asm).
ms_cvi:
                ld      c,2
                jp      ms_cv
wr_full:                                    ; the chain could not be extended: the loop's own exit for that
                pop     af                  ; (wr_run's return)
                jp      wrblk_full
                ds      $4462 - $, $00      ; pad up to the pinned FOPEN dir-fill entry
                jp      fopen_fill_body     ; real FOPEN dir-fill (fat.asm)
; dta_put -- store A at (RDBLK_DST) and advance it, for CON's bytes and a record's padding: a run of one (kr_copy), so
; a page-1 DTA goes to the RAM there too. P1_DEST is dskio's bounce word, idle while a block read copies.
;   in: A = the byte   clobbers A, BC, DE, HL
; Evidence: evidence/p1dta_run.out, evidence/starsh2_p1.out.
dta_put:
                ld      hl, P1_DEST
                ld      (hl), a
                ld      bc, 1
                jp      kr_copy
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
                ret     po                  ; they were off: leave them off
                ei
                ret
; wa_seg_*_tmpl -- page 1 := this ROM / the RAM, right behind the mover and resident with it. P1_BLIT and the transfer
; block (xb_ram) call them, and under MSX-DOS $F368 / $F36B jump to them (install_dos_env): the relocated kernel CALLs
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
                pop     hl                  ; (no jump into this ROM: page 1 may be the RAM now)
                pop     de
                pop     bc
                pop     af
                ret
p1_blit_end:
                ret
; wrseq_rd -- page-1 worker entry $4775: BDOS $14 SEQREAD. SEQWRITE's is $477D; each entry is
; its own branch (no register at entry tells the direction; callwatch, black-box). Reached
; from the RAM kernel with DE = IY = $DA40, and from bdos_entry ($F37D) with the caller's FCB.
; IX = the FCB (DE at entry, kept across the body). SEQREAD positions itself from the FCB on
; every call: srd_pos (kernel.asm) walks to record R = EX * 128 + CR and loads its sector
; unless DBUF_TAG says SECTOR_BUF holds it, so no iterator survives between calls and a call
; in between (FSIZE, SFIRST, another file's read) cannot leave a stale buffer. The size-0
; test is srd_pos's "R x 128 >= size". On a delivered record the write-back is CR / EX :=
; R + 1 (fcb_setrec) and A = $00; B = 0, as the kernel mirrors H := B,
; L := A. On end of file A = $01 and the FCB is untouched. $F306 is left untouched.
; Evidence: probes/disk/dosl/d3copy.asm, evidence/bdosfcb_run3.out.
wrseq_rd:                                   ; $4775: BDOS $14 SEQREAD
                call    fcb_ix              ; IX = the FCB, its drive
                push    de
                call    srd_pos             ; Cy: end of file (or unreadable): nothing changes
                call    nc, bsr_have        ; the record to the DTA; A = 0, Cy = 0
                pop     ix                  ; IX = the FCB (POP keeps the flags)
                ld      a, 1
                ret     c
                call    fcb_next            ; CR / EX := R + 1
                xor     a                   ; A = $00 delivered
                ld      b, a
                ret
; CALBAS helpers for hk_dski / hk_dsko
hkd_frm:                                    ; FRMEVL ($4C64) at HL (fb_fstr's too)
                ld      ix, $4C64
hkd_calbas:
                call    $0159               ; CALBAS
                ei                          ; C-BIOS's CALSLT returns DI: the clock runs during the I/O
                ret
; fmt_err: the motor off, A / F kept (FORMAT's error exit).
fmt_err:
                push    af
                call    mtoff
                pop     af
                ret
; dpb_fm -- dpb_fill for the disk that was just mounted: its media byte.
dpb_fm:
                ld      a, (DSK_MEDIA)
                ld      b, a
                jp      dpb_fill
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
; ms_close -- the file at PTRFIL closed: its block's mode := 0, PTRFIL := 0. Out A = 0, HL = 0.
ms_close:
                ld      hl,(PTRFIL)
                xor     a
                ld      (hl),a
                ld      h,a
                ld      l,a
                ld      (PTRFIL),hl
                ret
; fgr_bad -- no media ID. Under MSX-DOS (DISKVE's high byte non-zero) the disk-error handler is asked first, as on
; the references: A = the drive, B = the byte, C = $0A, the VG-8020's and the NMS 8250's "Unsupported media type"
; (the CF-3300 passes $0C, "Disk error": a split, the VG-8020's value). Its answer as bdos_dskio's: 1 Retry (the
; media sector read again), 2 Abort (the warm boot), 0 Ignore (the mount fails). Then, and under BASIC, the
; failure: DSKIO's "other error" (69).
fgr_bad:
                ld      a, (DISKVE + 1)
                or      a
                jr      z, fgr_fail
                ld      a, (FAT_MBUF)
                ld      b, a
                ld      c, $0A
                ld      a, (DSK_CURDRV)     ; the drive the mount selected
                ld      hl, (DISKVE)
                call    vec_call            ; the handler (disk/pageenv.asm); C = its answer
                ld      a, c
                dec     a
                jp      z, fat_geom_read    ; 1 Retry
                jp      p, $0000            ; 2 Abort: the warm boot
fgr_fail:
                ld      a, 12               ; no media ID: DSKIO's "other error" (69)
                jp      dc_fail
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
; a0_ix -- IX = FCB #0 (dout_slot0), channel #0's FCB (ASCII LOAD / MERGE / SAVE ,A).
; Clobbers A, DE, HL.
a0_ix:
                call    dout_slot0
                push    hl
                pop     ix
                ret
; g_prm -- the prompt for drive A, in a routine of its own: a kernel of MSX-DOS 2 has its prompt at $F24F, drops one return
; address and goes back to g_sel. The RET that MSX-DOS 1 has there comes back here. Evidence: evidence/dos2k_second_hbf700p.out.
g_prm:
                add     a, 'A'
                call    $F24F
                jp      dsl_ask
FAR_PART        defl    9
                include "far.asm"
; dnb_file -- dnb's (disk/kernel-basent.asm) next sector of a file, back into RDBLK's transfer loop.
dnb_file:
                pop     hl                  ; the loop's return
                call    fat_read_file_sector
                jp      c, k47b2_xfer_eofcheck ; the chain ended
                ld      hl, 0
                ld      (RDBLK_BUFPOS), hl
                jp      k47b2_xfer_byteloop
                ds      $4558 - $, $00      ; anchor the canonical address
                ret                         ; $4558: a COMMAND.COM-load kernel entry, no body: returns at once
; dp_out -- dskio_phy's tail: D = A, the entry HL advanced to the last sector attempted, the entry A / F in DE.
dp_out:
                ld      d, a
                ld      a, h
                sub     b                   ; the count less B
                bit     0, e                ; the carry, in the F to return
                jr      nz, dp_hl
                dec     a
dp_hl:
                add     a, a                ; 512 x (attempted - 1), its high byte
                push    de
                pop     hl                  ; HL = the A / F to return
                pop     de                  ; DE = the entry A / F
                ex      (sp), hl            ; HL = the entry HL
                add     a, h
                ld      h, a
                pop     af
                ret
; --- MSX-DOS-1 kernel FCLOSE-finaliser entry: $456F (disk/docs/bdos/FCLOSE.md, Kernel entry) ---
; The RAM kernel implements the FCB write tier (FMAKE/WRSEQ/FCLOSE) itself and calls three
; page-1 canonical worker entries for it. This one, the FCLOSE finaliser, runs our own
; bdos_close (nothing to do for a file only read, else the held sector, the entry and the FAT); only the call-target address was pinned black-box (ret = $D88A dispatcher
; class, DE = IY = $DA40 kernel FCB pointer), no stock algorithm decoded.
; derr -- A = the pending disk error's code (DISKOP_ERR), Z: none.
derr:
                ld      a, (DISKOP_ERR)
                or      a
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
                call    fcb_ix              ; IX = the FCB, its drive
                ld      a, (ix+24)
                and     $C0                 ; Cy = 0
                jr      nz, cr_end          ; not written, or a device
                call    dbuf_flush
                call    wrblk_fcbstate      ; a mount if one is due; FWR_DIRSEC / FWR_DIROFF = the entry
                jr      c, cr_end
                ld      de, (FWR_DIRSEC)
                call    rs_mbuf
                jr      c, cr_end
                ld      hl, (FWR_DIROFF)
                call    fre_mbuf            ; HL = the entry
                push    ix
                pop     de
                ld      b, 11
ccd_lp:
                inc     de
                ld      a, (de)
                call    toupper
                cp      (hl)
                inc     hl
                scf
                jr      nz, cr_end          ; another name: not this file's entry
                djnz    ccd_lp
                ld      bc, 11
                add     hl, bc
                ex      de, hl              ; DE = the entry + 22, HL = the FCB + 11
                add     hl, bc              ; the FCB + 22
                call    ldi2                ; the time
                ld      bc, -4
                add     hl, bc
                call    ldi2                ; +20: the date
                ld      bc, 4
                add     hl, bc
                call    ldi2                ; +26: the first cluster
                ld      bc, -12
                add     hl, bc
                call    copy4               ; +16: the size
                call    fdir_wrback
                call    nc, img_flush
cr_end:
                sbc     a, a                ; A = $00, or $FF with the carry
                ret
; --- MSX-DOS-1 kernel FMAKE-worker entry: $461D (disk/docs/bdos/FMAKE.md, Kernel entry) ---
; The RAM kernel's BDOS $16 FMAKE handling calls this page-1 entry with the convention
; bdos_create already expects (DE = FCB pointer, FCB+1 = 11-byte 8.3 name; pinned black-box,
; ret = $D88A dispatcher class, DE = IY = $DA40), so the body is a direct tail call.
                include "kernel-sysstmt.asm"  ; sys_stmt: CALL SYSTEM under another BASIC
; wrblk_off24 -- WRBLK_REC (24 bits) := RR x RS, its low three bytes: the same product.
wrblk_off24:
                call    wmr_core
                ld      (WRBLK_REC), hl
                ld      a, e
                ld      (WRBLK_REC + 2), a
                ret
; fdc_seekrdy -- seek, then the write path's NOT READY test: the write path's and Write Track's first two
; steps. Out: Cy and A = 2 when not ready, else NC.
fdc_seekrdy:
                call    fdc_seek
                ld      a, (FDC_STATUS)
                and     ST_NOTRDY
                ret     z
                ld      a, 2
                scf
                ret
; dbuf_drop -- forget the held sector unwritten (BASENT's trampoline overwrites FAT_DBUF; the
; unclosed file's last sector is lost there, as ruled). HL kept.
dbuf_drop:
                xor     a
                ld      (DBUF_HELD), a
                ret
; ed_save -- the line into the buffer: [+1] := B, [+2..] := ED_LINE's B characters. Out: HL past the last.
; Keeps BC; trashes A, DE.
ed_save:
                ld      hl, (CONIN_BUF)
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
; swr_grow -- the record (FCB record R) ended past the file's bytes in its sector: the pad
; starts at its end (HL, BDOS_WRBUFLEN), and the size becomes (R + 1) * 128 (BDOS_WRBYTES,
; 3 bytes: a 720 KB disk; byte 3 stays the FCB's 0). Never called for a record inside the
; file, whose size stands. Clobbers A, DE, HL.
swr_grow:
                ld      (BDOS_WRBUFLEN), hl
                call    swr_r
                inc     hl
                xor     a
                call    hl_shr1
                rra                         ; H:L:A = (R + 1) * 128
                ld      (BDOS_WRBYTES), a
                ld      (BDOS_WRBYTES + 1), hl
                ret
                ds      $461D - $, $00      ; pad up to the pinned $461D FMAKE-worker entry
k_461D:                                     ; $461D: BDOS $16 FMAKE canonical entry
; bdos_create_body ($16) -- FMAKE. Contract: disk/docs/bdos/FMAKE.md (the oracle's entry
; fields). Mounts the volume, then finds or makes a root-directory slot for the fresh entry.
bdos_create_body:                       ; [bdos_create, bdos_create_failpop) — ends in ret
                call    dev_open        ; the FCB's drive (a device name: answered there)
                push    de              ; FCB across fat_mount
                call    fat_mount
                pop     hl              ; HL = FCB (pop leaves the flags alone)
                jp      c, bsw_err      ; A = $FF
                call    fcb_clear_tail  ; FCB +16..31 := 0 (HL kept)
                inc     hl              ; HL = FCB+1 = 8.3 name
                call    fmk_dir         ; free an old file's chain, find/make a dir slot, write the entry
                jp      c, bsw_err                  ; A = $FF
                call    fmake_fcb_fill  ; FCB +20..21, +24, +25
                ; SEQWRITE derives its state per call (swr_pos): no cursor reset here.
                xor     a                   ; A = $00 success
                ret



