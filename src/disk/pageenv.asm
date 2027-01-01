; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
; Part of zerobas-disk, included by disk.asm (build with `pasmo -I disk`).
; The page-0 MSX-DOS environment. dos_go writes a JP vector into each
; page-0 cell listed in p0_env_tab (kernel.asm): the inter-slot entries $000C,
; $0014, $001C, $0024, $0030 and the interrupt vector $0038. The slot entries
; point at the page-3 bridges whose templates (br1_tmpl: RDSLT / WRSLT /
; CALSLT / ENASLT) live here; the interrupt vector points at the int_h_hiram
; template in runtime.asm. install_bridges (runtime.asm) copies them all
; into RAM first.
; Also here: srd_load (sequential-read sector load), din_fetch, wzp_seed, hkn_up,
; wrblk_off24, the $41EF CPMVER entry and gtime_body.
; CLEAN-ROOM: every constant, address and algorithm here traces to a public source
; or a black-box oracle probe; nothing is derived from disassembly. See zerobas's disk/PROVENANCE.md.

; --- step 6: the page-0 MSX-DOS environment (provider-oracle-scope.md §8.4/§8.6)
; With RAM switched into page 0 the page-0 BIOS ROM is gone, so the standard
; inter-slot primitives ($000C RDSLT, $0014 WRSLT, $001C CALSLT, $0024 ENASLT,
; $0030 CALLF) and the maskable-interrupt vector ($0038) no longer exist.
; sw_adr -- HL = SLTWRK's word for page 1 of slot A. Clobbers AF.
sw_adr:
                ld      l, a
                and     $03
                rrca
                rrca
                rrca                        ; PP * 32
                ld      h, a
                ld      a, l
                and     $0C
                add     a, a                ; SS * 8
                or      h
                add     a, low (SLTWRK + 2) ; + page 1's word
                ld      l, a
                ld      h, high SLTWRK
                ret
; brk_go: a Ctrl-C break under MSX-DOS (cc_break, disk/runtime.asm): BREAKV's handler, entered as the CF-3300
; enters it: every page RAM, interrupts off, nothing printed yet. The handler echoes `^C` through $535D (ctl_echo,
; disk/kernel-console.asm) and ends the program itself: the warm start, or in a batch "Terminate batch file (Y/N)?"
; (N ends the program and keeps the batch). It never returned on the CF-3300; one that does gets the warm boot.
; Evidence: evidence/AE_breakctx.out.
brk_go:
                ld      hl, (BREAKV)
                call    vec_call
                rst     $00                 ; page 0 is RAM under MSX-DOS: the warm boot
vec_call:
                call    hl_word
; bdd_call -- bdos_dskio's call into MSX-DOS's disk-error handler, entered as on the references (every page RAM; the
; handler's own BDOS calls may switch page 1 through $F368 / $F36B and leave it on RAM): $F36B puts page 1 on RAM and
; returns into the handler, whose RET goes to $F368, which puts the disk ROM back and returns to the caller. Both are
; register-transparent (wa_seg_*_tmpl), so A, BC, DE and HL = the handler reach it and C comes back.
; Evidence: evidence/DSKERR_ownhandler.out (an MSX-DOS whose handler prints through $F368 / our console entries).
bdd_call:
                push    hl
                ld      hl, $F368
                ex      (sp), hl            ; the handler's RET: page 1 back to the disk ROM
                push    hl                  ; $F36B's RET: into the handler
                jp      $F36B
; p0_env_tab (cell, handler pairs; terminated by a 0 cell) lives in kernel.asm. DE above is
; the page-0 cell address. The BDOS $0C CPMVER page-1 entry at $41EF is called directly by
; the shared kernel, so it must not fall into the table's terminator or a veneer
; (docs/tier2-m22-cpmver-spec.md §4.1).
; vec_call -- HL = a handler vector's cell (DISKVE's or BREAKV's): its handler through bdd_call below, HL = the
; handler and DE = the cell + 1, the registers the CF-3300 enters both handlers with. Clobbers DE, HL.
; ram_ours -- after a CLEAR to $EC00 or above, this ROM's memory is the program's (BASIC's mem_layout): Disk offline (70),
; before anything is written there. The originals restart or hang at the first disk statement then. Changes AF.
; Evidence: evidence/clearhigh_ref.out.
ram_ours:
                ld      a, (HIMEM + 1)
                cp      $EC
                ret     c
                ld      a, 70
                jp      hk_err_exit
; bdos_seqread ($14) — read the next 128-byte record into the DTA (BDOS_DTA).
; The stream is bounded by the true file size: the final partial record is delivered whole,
; n real bytes followed by zeros, with code $00; EOF ($01) comes on the NEXT read.
;   out: A = $00 record delivered / $01 end-of-file (MSX2 TH, BDOS conventions)
; Partial-record zero-fill: observed on real MSX-DOS 1.03 as a black box, on a 1500-byte
; file: the last record is 92 real bytes + 36 bytes of $00 (with the DTA pre-filled with $FF
; the tail still returns $00, so MSX-DOS zero-fills), code $00; the following read returns
; $01. The CP/M FCB sequential-I/O record model (MSX2 TH) supplies the record framing.
lr_stk:
                ld      de, (STKTOP)
                push    de
                call    lr_abs
                pop     hl
                ld      de, (STKTOP)
stk_move:
                or      a
                sbc     hl, sp
                ld      b, h
                ld      c, l
                ld      a, b
                or      a
                ret     nz
                ex      de, hl
                sbc     hl, bc
                ex      de, hl
                ld      hl, 0
                add     hl, sp
                ex      de, hl
                ld      sp, hl
                ex      de, hl
                ldir
                ret
; fmd_ent -- DE = the entry of format A, 0 to 7, C = A. A clobbered.
fmd_ent:
                ld      c, a
                add     a, a
                add     a, a
                add     a, c                ; A = 5 * index
                add     a, low fmd_tab
                ld      e, a
                ld      d, high fmd_tab
                ret
; dos_go writes a JP-vector table into those cells pointing at our own
; handlers. None may live in page 1: MSX-DOS runs programs with RAM there, and
; $0038 fires asynchronously, including after COMMAND.COM reclaims page 1 as the
; TPA. So all of them are page-3 RAM code copied from templates by
; install_bridges: the slot entries are the bridges described at br1_tmpl below,
; and $0038 points at the INT_H_HIRAM handler.
;
; CLEAN-ROOM: the vector shape is the documented MSX inter-slot layout (MSX2 TH
; ch.2; the §8.6 black-box trace confirmed live cells $000C/$001C/$0024/$0030/
; $0038 in the working boot's page 0). The targets are our own RAM-resident code.
;
; Each bridge pages the main BIOS into page 0 and enters the BIOS's own RDSLT /
; WRSLT / CALSLT / ENASLT / CALLF with the caller's registers, so a slot argument
; is honoured as on a stock machine.
; img_inval -- the image may not be this disk's FAT any more: bit 0 of its state := 0, so the next fat_mount loads in full
; and mnt_if (WRBLK / RDBLK) mounts again. Not the geometry cells: Disk BASIC's output channel
; (hk_chout / hk_chclose -> dout_write) mounts once at OPEN and uses them at every later PRINT# / CLOSE
; without a test. Called by FORMAT (dskfmt_body), WRABS (wrabs_body), DSKO$ (hk_dsk) and a write through the $4010 entry (dskio_ext). (bdos_dskio's failed transfer
; and mnt_keep's full mount use mk_full, which keeps a dirty image.)
; A dirty image is written back first (img_flush), while its disk is still in the drive, and then dropped
; whatever the write-back answered. A failed write-back leaves its code pending (DISKOP_ERR; DISKVE's
; Retry / Ignore / Abort under MSX-DOS) and the FAT on disk as it was; nothing here returns it (no caller
; has an error path at these points).
; img_drop: the same but for the data buffer's held sector, which stays: a change of the drive with more than two drives (cur_set).
; img_off: the image is not trusted any more, and nothing is written: a change of the drive with one or two.
;   out: A = 0, Cy = 0. Keeps BC, DE, HL (IX as MSX-DOS's error handler leaves it, when a write fails).
img_inval:
                call    dbuf_out
img_drop:
                push    hl
                push    de
                push    bc
                call    img_fl2
                pop     bc
                pop     de
                pop     hl
img_off:
                push    hl
                call    mk_full
                ld      hl, DBUF_TAG + 1
                set     7, (hl)             ; the buffer's sector is another drive's now: no read matches it
                pop     hl
                xor     a
                ret
; bdos_open ($0F) -- open the file named in the FCB (bdos_tab's row).
;   in:  DE = FCB pointer
;   out: A = $00 opened / $FF not found or I/O error (MSX2 TH, BDOS conventions)
; The FCB is filled as the kernel's FOPEN fills it -- +14..31, size, first cluster, the
; cluster cache, +24 / +25 -- so the kernel's random and block bodies work on a file opened
; from BASIC, as on the CF-3300. IX is clobbered. The body is fopen_fill_body (fat.asm).

; med_c -- C := the media ID in the selected drive's DPB when C gives none (below $F8). Clobbers AF.
med_c:
                ld      a, c
                cp      $F8
                ret     nc
                push    de
                ld      e, DPB_MEDIA
                call    dpb_w
                ld      c, e
                pop     de
                ret

; rd_blkc -- rd_blk, and an error as rd_chk treats it.
rd_blkc:
                call    rd_blk
; rd_chk -- a read that failed in RDBLK: the block closed, then its disk error. Flags and HL kept otherwise.
rd_chk:
                call    derr
                ret     z
msn_fail_x:
                jp      msn_fail
; dskio_phy -- the $4010 DSKIO entry, and H.PHYD's through it: dskio_ext, then the registers the CF-3300's DSKIO
; leaves (the VG-8020's NMS 1200 the same but C $32 on a good transfer). DE = the entry A / F; a good transfer A 0,
; F $42, B 0, C $3C; a failure C 0, B the sectors not transferred, and F (and for a write past the disk B) by the
; code (dp_err). HL = the buffer + 512 x (the sectors attempted - 1), a failed sector counting: the count less B,
; plus the carry (docs/disk/DSKIO.md R-DI-HL; PHYDIO in the main BIOS keeps HL as entered).
; Our own engine calls dskio directly and keeps its working registers.
; Evidence: evidence/XDSK1_cf3300.out .. XDSK6_cf3300.out (all 73 cases the same), docs/bios/PHYDIO.md.
dskio_phy:
                push    hl
                push    af
                push    bc
                call    dio_drv             ; A = the code, Cy = failed, B = the sectors left
                pop     hl                  ; H = the entry B (dp_err, dp_out)
                ld      c, $3C
                ld      e, $42
                jr      nc, dp_out_x
                ld      c, 0
                call    dp_err
dp_out_x:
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

                ds      $41EF - $, $00      ; pad
k_41EF:                                     ; $41EF: BDOS $0C CPMVER canonical entry
; cpmver_body -- BDOS $0C CPMVER. Entered only by `jp` from the BDOS dispatch.
cpmver_body:
                ld      a, $22
                ld      b, 0
                ret
; di_get -- interrupts off; P/V = 1: they were on. A false 0 is possible once, so it asks twice. Clobbers A.
di_get:
                ld      a, i
                jp      pe, dig_x
                ld      a, i
dig_x:
                di
                ret
                ds      $41FD - $, $00      ; anchor the canonical address
                ret                         ; $41FD: a COMMAND.COM-load kernel entry, no body: returns at once

; --- D-TPAP1 (2026-10-23): THE PAGE-0 INTER-SLOT ENTRIES, BRIDGED TO THE MAIN BIOS ---
; CLEAN-ROOM: the entry addresses and their register contract are MSX2 TH ch.2; the
; CF-3300 is a black-box oracle (our own .COM, slot state and answers); own code.
; MSX-DOS runs a program with RAM in page 1 (the CF-3300: slot 3's subslots $00 at
; the program's first instruction), so the $000C / $0014 / $001C / $0024 / $0030
; entries cannot live in this ROM. Each is a stub in page-3 RAM that pages the main
; BIOS into page 0 and enters the BIOS's own RDSLT / WRSLT / CALSLT / ENASLT / CALLF
; with the caller's registers; br_back puts page 0 back. ENASLT of PAGE 0 is done
; here (br_p0in): the BIOS cannot switch the page it runs in. Their templates and the
; interrupt handler's are one block (int_h_hiram_tmpl, runtime.asm), copied to
; high RAM by install_bridges. Measured
; on the CF-3300 as a black box: it runs all five from the TPA.
; Where each part of the block lands in RAM. All here, above every
; use: pasmo 0.5.3 assembles a use of a label-derived equ above its own line as 0
; (tools/check_alias_order.py).
; Evidence: probes/disk/p1vec.asm.
BR_MAININ       equ     BR_BASE + (br_mainin_tmpl - int_h_hiram_tmpl)
BR_P0IN         equ     BR_BASE + (br_p0in_tmpl - int_h_hiram_tmpl)
BR_P0OUT        equ     BR_BASE + (br_p0out_tmpl - int_h_hiram_tmpl)
BR_PNIN         equ     BR_BASE + (br_pnin_tmpl - int_h_hiram_tmpl)
BR_GO           equ     BR_BASE + (br_go_tmpl - int_h_hiram_tmpl)
BR_BACK         equ     BR_BASE + (br_back_tmpl - int_h_hiram_tmpl)
BR_BACK_DI      equ     BR_BASE + (br_back_di_tmpl - int_h_hiram_tmpl)
BR_RDSLT        equ     BR_BASE + (br_rdslt_tmpl - int_h_hiram_tmpl)
BR_WRSLT        equ     BR_BASE + (br_wrslt_tmpl - int_h_hiram_tmpl)
BR_ENASLT       equ     BR_BASE + (br_enaslt_tmpl - int_h_hiram_tmpl)
BR_CALLF        equ     BR_BASE + (br_callf_tmpl - int_h_hiram_tmpl)
WA_SEG_ROM      equ     P1_BLIT + (wa_seg_rom_tmpl - p1_blit_tmpl)     ; NOT-A-CELL: the $F368 body, inside P1_BLIT's block
WA_SEG_RAM      equ     P1_BLIT + (wa_seg_ram_tmpl - p1_blit_tmpl)     ; NOT-A-CELL: the $F36B body, there too
BR_TGT          equ     BR_BASE + (br_call_tmpl - int_h_hiram_tmpl) + 1 ; the operand of br_go's call
; BR_CALS: the page-1 / page-2 CALSLT. The block ends inside our own DOS reservation (DOS_RESV_TOP $DF93).
BR_CALS         equ     BR_BASE + (br_cals_tmpl - int_h_hiram_tmpl)
BC_P12          equ     BR_BASE + (bcs_p12 - int_h_hiram_tmpl)
BC_FIELD        equ     BR_BASE + (bc_field_tmpl - int_h_hiram_tmpl)
BC_SLOT         equ     BR_BASE + (bc_slot_tmpl - int_h_hiram_tmpl)
RAM_TST         equ     BR_BASE + (ram_tst_tmpl - int_h_hiram_tmpl)
BC_JPIX         equ     BR_BASE + (bc_jpix_tmpl - int_h_hiram_tmpl)
BC_TMP          equ     BR_BASE + (int_h_hiram_end - int_h_hiram_tmpl) ; behind the copy: written before it is read
; --- dos_go — the DOS-only cells + the step-7 "load the system" call ---
; The date-format cell $F30E := the BIOS's order of a date, 0 year first, 1 month first, 2 day first: COMMAND.COM prints and
; reads dates by it (DATE, DIR). Evidence: evidence/dosdateorder_probe.out.
; Also zeroes the printer-echo cell $F23B: the main-BIOS RAM scan leaves it $FF, and
; COMMAND.COM's DIR line-end code then treats it as "a list device is attached" and echoes
; each line's CR/LF through BDOS $05 LSTOUT (2 extra calls per file). Stock zeroes it once in
; this boot phase (black-box write at $57BE, docs/archive/disk/tier2-m27-lstout-spec.md);
; COMMAND.COM's own save/restore keeps it 0 afterwards.
; dos_go is step 7 for INIT and CALL SYSTEM (hk_system, kernel-basent.asm): RAM into page 0, the page-0
; vectors and the $F368 table, IX = the drive-A DPB, then the boot call; a data disk returns and page 0 is
; the BIOS again (boot_back, the caller's). INIT clears the screen first (dos_clear_screen); the CF-3300 returns to MSX-DOS from
; CALL SYSTEM without clearing it. boot_callc marks BASENT_REQ for the call. The mark is DOS_TRY, not DOS_SIG: a boot code that
; cannot open MSXDOS.SYS jumps to $4022 from INSIDE this call, and $4022 must tell that apart
; from MSX-DOS's own `BASIC`. DOS_SIG is set when MSX-DOS really starts: MSXDOS.SYS calls
; $50A9 (w50a9_stub, kernel.asm), which no failing boot code does.
; Evidence: evidence/bootdate_run.out, evidence/callsystem_warm.out.
dos_go:
                di
                call    bd_ord
                rrca
                rrca
                rrca
                rrca
                ld      ($F30E), a

; page0_ram_in -- page 0's RAM (RAMAD0) into page 0 with the bridges' own switch (br_p0in_tmpl, disk/runtime.asm),
; so the boot code/MSXDOS see RAM where the BIOS ROM was. Caller must DI (while page 0 is RAM the $0038 int vector
; is not the BIOS). page0_ram_out goes back. Clobbers A..L. (provider-oracle-scope.md §8.2)
                ld      hl, (RAMAD0)
                ld      a, h
                or      l
                add     a, a
                ret     m                   ; page 0 or 1 has no RAM (NO_RAM): no MSX-DOS
                ld      c, l
                call    br_p0in_tmpl
                ; page 0 for MSX-DOS and the block of p0_env_tab and int_h_hiram_tmpl in high RAM, before page 1 can be the program's.
                ; Interrupts are off, page 1 is this ROM, page 3 RAM.
                ld      bc, $003F           ; page 0 zeroed first
                ld      h, b
                ld      l, b
                xor     a
                call    fill
                call    dos_top             ; what $4030 answers MSX-DOS: under the reserved top, which a program may have lowered,
                ld      de, GETWRK_AREA - DOS_RESV_TOP  ; as on the references. Evidence: evidence/ctrltop_ref.out.
                add     hl, de
                ld      (CLAIM_D), hl
                ld      de, INT_H_HIRAM - GETWRK_AREA - (int_h_hiram_tmpl - p0_env_tab)
                add     hl, de
                ex      de, hl
                call    install_bridges     ; HL = p0_env_tab's copy
lpe_loop:
                ld      e, (hl)
                inc     hl
                ld      d, (hl)
                inc     hl
                ld      a, d
                or      e
                jp      z, lpe_end      ; the table's end
                ld      a, $C3          ; JP opcode
                ld      (de), a
                inc     de
                call    ldi2            ; the target
                jr      lpe_loop
; rr_set -- the row's random record := A: the byte the next RDBLK reads first.
rr_set:
                ld      (ix+33),a
                xor     a
                ld      (ix+34),a
                ld      (ix+35),a
                ld      (ix+36),a
                ret
; dskio — DSKIO, the sector read / write (the $4010 entry and H.PHYD's target). Contract:
; disk/docs/bios/DSKIO.md; the MSX2 TH interface, PROVENANCE.md §FDC / §DSKIO interface. One
; physical drive: the drive number is not looked at; the media byte sets the seating (below).
; g_io: the same behind g_sel, registers as dio_drv's.
g_io:
                call    g_sel
dskio:
                push    iy                  ; the transfer's register base (dskio_route); the caller's back at the end
                push    ix
                ld      a, 0                ; no interrupts to give back until fdc_di_save finds them on (Cy kept)
                push    af                  ; the frame: DF_DIR, and DF_IFF in A's place
                ; The media byte (C) decides the seating -- bit 0 two sides, bit 1 eight
                ; sectors a track -- as on both references, which read a single-sided disk
                ; past its first tracks. A C below $F8 is not a media ID: our own FAT layer
                ; passes 0 for the one in the selected drive's DPB (med_c), so two drives
                ; may hold disks of different formats.
                call    med_c
                push    hl                  ; DF_DEST
                push    de                  ; DF_LSEC
                push    bc                  ; DF_CNT, DF_MEDIA
                ld      ix, 0
                add     ix, sp
                push    de                  ; the first sector and the count once more, for VERIFY (dskio_write)
                push    bc
                ; One setup for both directions; a zero count
                ; leaves by the loop head's own test.
                call    gate
                call    z, dio_own
                bit     0, (ix+DF_DIR)      ; the entry's Cy: the direction
                jp      nz, dskio_write
                ; --- read path ---
dskio_next:
                call    dskio_head      ; count 0: leaves DSKIO; else C/D/E = CHS, HL = dest
                call    dskio_route     ; IY; Cy: through FAT_MBUF
                jr      nc, dskio_rd
                ld      hl, (SECBUF)
                call    fdc_read_phys   ; into FAT_MBUF; HL kept
                jr      c, dr_err
                ld      e, (ix+DF_DEST)
                ld      d, (ix+DF_DEST+1)
                ld      bc, 512
                call    WA_BLOCK        ; to the buffer, page 1 RAM
                jr      dr_bump
