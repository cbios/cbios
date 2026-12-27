; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
; Part of zerobas-disk, included by disk.asm (build with `pasmo -I disk`).
; The page-0 MSX-DOS environment. lay_page0_env writes a JP vector into each
; page-0 cell listed in p0_env_tab (kernel.asm): the inter-slot entries $000C,
; $0014, $001C, $0024, $0030 and the interrupt vector $0038. The slot entries
; point at the page-3 bridges whose templates (br1_tmpl: RDSLT / WRSLT /
; CALSLT / ENASLT) live here; the interrupt vector points at the int_h_hiram
; template in runtime.asm. install_dos_env (runtime.asm) copies the templates
; into RAM first.
; Also here: srd_load (sequential-read sector load), din_fetch, wzp_seed, hkn_up,
; wrblk_off24, the $41EF CPMVER entry and gtime_body.
; CLEAN-ROOM: every constant, address and algorithm here traces to a public source
; or a black-box oracle probe; nothing is derived from disassembly. See zerobas's disk/PROVENANCE.md.

; --- step 6: the page-0 MSX-DOS environment (provider-oracle-scope.md §8.4/§8.6)
; With RAM switched into page 0 the page-0 BIOS ROM is gone, so the standard
; inter-slot primitives ($000C RDSLT, $0014 WRSLT, $001C CALSLT, $0024 ENASLT,
; $0030 CALLF) and the maskable-interrupt vector ($0038) no longer exist.
; lay_page0_env writes a JP-vector table into those cells pointing at our own
; handlers. None may live in page 1: MSX-DOS runs programs with RAM there, and
; $0038 fires asynchronously, including after COMMAND.COM reclaims page 1 as the
; TPA. So all of them are page-3 RAM code copied from templates by
; install_dos_env: the slot entries are the bridges described at br1_tmpl below,
; and $0038 points at the INT_H_HIRAM handler.
;
; CLEAN-ROOM: the vector shape is the documented MSX inter-slot layout (MSX2 TH
; ch.2; the §8.6 black-box trace confirmed live cells $000C/$001C/$0024/$0030/
; $0038 in the working boot's page 0). The targets are our own RAM-resident code.
;
; Each bridge pages the main BIOS into page 0 and enters the BIOS's own RDSLT /
; WRSLT / CALSLT / ENASLT / CALLF with the caller's registers, so a slot argument
; is honoured as on a stock machine.
lay_page0_env:
                ; Install the maskable-interrupt handler into always-mapped high RAM
                ; ($DDAE) before pointing $0038 at it, so the first interrupt after the
                ; COMMAND.COM handoff (page 1 -> RAM) has a live handler (tier2-a3-spec.md).
                ; Interrupts are off; page 1 (LDIR source) is mapped; page 3 (dest) is RAM.
                ; Clobbers A/BC/DE/HL like the loop below. Also installs the slot bridges
                ; and the $F368 table (install_dos_env, kernel.asm).
                call    install_dos_env
                ld      hl, p0_env_tab
lpe_loop:
                ld      e, (hl)
                inc     hl
                ld      d, (hl)
                inc     hl
                ld      a, d
                or      e
                ret     z               ; cell 0 -> table end
                ld      a, $C3          ; JP opcode
                ld      (de), a
                inc     de
                ld      a, (hl)         ; target low
                ld      (de), a
                inc     hl
                inc     de
                ld      a, (hl)         ; target high
                ld      (de), a
                inc     hl
                jr      lpe_loop
; p0_env_tab (cell, handler pairs; terminated by a 0 cell) lives in kernel.asm. DE above is
; the page-0 cell address. The BDOS $0C CPMVER page-1 entry at $41EF is called directly by
; the shared kernel, so it must not fall into the table's terminator or a veneer
; (docs/tier2-m22-cpmver-spec.md §4.1).
; wzp_seed -- the end of every WRBLK with HL = 0 (wrblk_zero_path, disk/kernel.asm), grow, hold or shrink:
; BDOS_WRFIRST := FAT_FIRSTCLUS (wrblk_set_wrfirst), and the FCB's cluster cache +28/+29 := that first
; cluster, +30/+31 := 0, as the VG-8020 + NMS 1200 and the CF-3300 both leave it (measured). WRBLK_CURVALID := 0, so
; wrblk_fcb_keep keeps its hands off +28..+31 (a grow's positioning set it). IX = the FCB. Clobbers A, HL.
wzp_seed:
                call    wrblk_set_wrfirst   ; HL = FAT_FIRSTCLUS
wzp_c28:                                    ; (an FCB's cluster cache := HL / 0 -- fopen's too)
                call    set_c28
                xor     a
                ld      (ix+30), a
                ld      (ix+31), a
                ld      (WRBLK_CURVALID), a
                ret
; cinl_echo -- conin_line_body's echo of a STORED key (E): a control key shows as caret + letter (^E, ^S),
; under MSX-DOS and under Disk BASIC alike as on the CF-3300; TAB and printable keys as they are.
cinl_echo:
                ld      a, e
                cp      $20
                jr      nc, ce_out          ; to the `jp` below
                cp      $09
                jr      z, ce_out
                push    de
                ld      e, '^'
                call    conout_echo
                pop     de
                ld      a, e
                add     a, $40
                ld      e, a
ce_out:
; conout_echo -- conout_body for an ECHO of a key just read (BUFIN's echo and its CR, CONIN's, CON read as a file,
; the disk-error answer's CR LF): the waiting key is taken into the hold as for any output, but a pending ^C / ^S
; is not acted on -- the CF-3300 stores a ^S typed at the prompt (evidence/AE_bufinctl_keys.out). Every other
; output makes co_ctl's checks. E = the character; as conout_body (A := E; a TAB answers 0).
conout_echo:
                push    af
                call    const_body          ; a waiting key into an empty hold
                jp      cnd_echo            ; conout_not_dispatch past co_ctl (runtime.asm)
; img_inval -- the image may not be this disk's FAT any more: IMG_ST := 0, so the next fat_mount loads in full
; and mnt_if (WRBLK / RDBLK) mounts again. IMG_ST only, not the geometry cells: Disk BASIC's output channel
; (hk_chout / hk_chclose -> dout_write) mounts once at OPEN and uses them at every later PRINT# / CLOSE
; without a test. Called at every swap prompt (dsel_bdos), by FORMAT (dskfmt_body), WRABS
; (wrabs_body), DSKO$ (hk_dsk) and a write through the $4010 entry (dskio_ext). (bdos_dskio's failed transfer
; and mnt_keep's full mount clear bit 0 inline, keeping a dirty image.)
; A dirty image is written back first (img_flush), while its disk is still in the drive, and then dropped
; whatever the write-back answered. A failed write-back leaves its code pending (DISKOP_ERR; DISKVE's
; Retry / Ignore / Abort under MSX-DOS) and the FAT on disk as it was; nothing here returns it (no caller
; has an error path at these points).
;   out: A = 0, Cy = 0. Keeps BC, DE, HL, IX.
img_inval:
                push    hl
                push    de
                push    bc
                push    ix
                call    img_flush
                pop     ix
                pop     bc
                pop     de
                pop     hl
                xor     a
                ld      (IMG_ST), a
                ret
; vec_call -- HL = a handler vector's cell (DISKVE's or BREAKV's): its handler through bdd_call below, HL = the
; handler and DE = the cell + 1, the registers the CF-3300 enters both handlers with. Clobbers DE, HL.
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
                ld      e, (hl)
                inc     hl
                ld      d, (hl)
                ex      de, hl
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
; dbuf_hold -- the sector DE, written into FAT_DBUF, is held there unwritten: the buffer's header names it (the
; tag, the drive) and DBUF_HELD := 1, as the CF-3300 (evidence/WSEQHELD_cf.out). Out: Cy = 0; A trashed.
dbuf_hold:
                ld      (DBUF_TAG), de
                ld      a, (DSK_CURDRV)
                ld      (DBUF_DRV), a
                ld      a, 1
                ld      (DBUF_HELD), a
                or      a
                ret
; clk_rd2 -- A := the two-digit number whose high digit is the clock chip's register C, C - 2. Trashes B.
clk_rd2:
                call    clk_rd1
                ld      b, a
                add     a, a
                add     a, a
                add     a, b
                add     a, a
                ld      b, a                ; the high digit x 10
                call    clk_rd1
                add     a, b
                ret
; bdos_open ($0F) -- open the file named in the FCB (bdos_tab's row).
;   in:  DE = FCB pointer
;   out: A = $00 opened / $FF not found or I/O error (MSX2 TH, BDOS conventions)
; The FCB is filled as the kernel's FOPEN fills it -- +14..31, size, first cluster, the
; cluster cache, +24 / +25 -- so the kernel's random and block bodies work on a file opened
; from BASIC, as on the CF-3300. IX is clobbered. The body is fopen_fill_body (fat.asm).

; bdos_seqread ($14) — read the next 128-byte record into the DTA (BDOS_DTA).
; The stream is bounded by the true file size: the final partial record is delivered whole,
; n real bytes followed by zeros, with code $00; EOF ($01) comes on the NEXT read.
;   out: A = $00 record delivered / $01 end-of-file (MSX2 TH, BDOS conventions)
; Partial-record zero-fill: observed on real MSX-DOS 1.03 as a black box, on a 1500-byte
; file: the last record is 92 real bytes + 36 bytes of $00 (with the DTA pre-filled with $FF
; the tail still returns $00, so MSX-DOS zero-fills), code $00; the following read returns
; $01. The CP/M FCB sequential-I/O record model (MSX2 TH) supplies the record framing.
; fmt_sec -- one sector of the track: sync, the ID mark ($F5 writes A1), C H R (set per
; track by fmt_track) N = 2, the CRC ($F7), gap 2, sync, the data mark, 512 fill bytes, the
; CRC, gap 3. 14 runs; read by address (dskfmt_body).
fmt_sec:
                db      12, $00, 3, $F5, 1, $FE, 3, $00, 1, $02, 1, $F7, 22, $4E
                db      12, $00, 3, $F5, 1, $FB, 0, $40, 0, $40, 1, $F7, 80, $4E  ; data fill $40: the CF-3300's
set_rr:
                ld      (ix+33), l
                ld      (ix+34), h
                ret

; fwr_sec -- DE = the absolute sector of the write cursor (FWR_CLUS / FWR_SECIDX); falls into
; clus_sec. Also entered by ffds_haveclus (basic/fat-prim-body.inc, disk.rom).
fwr_sec:
                ld      hl, (FWR_CLUS)
                ld      a, (FWR_SECIDX)
; clus_sec -- DE = the absolute sector of sector A of cluster HL:
; FIRSTDATA + (cluster - 2) * secPerClus + A. Clobbers A, B, HL.
clus_sec:
                dec     hl
                dec     hl
                ex      de, hl              ; DE = cluster - 2 (1 gives -1: the two sectors before the first)
                ld      l, a
                ld      h, 0                ; HL = the sector in the cluster
                call    spc_a
                ld      b, a
cs_mul:
                add     hl, de
                djnz    cs_mul              ; + (cluster - 2) * secPerClus
                ld      de, (FAT_FIRSTDATA)
                add     hl, de
                ex      de, hl
                or      a                   ; Cy = 0 (cluster 1 passes through -1)
                ret
; g_adr -- HL = our RAM: the copy of the driver's cells. Clobbers AF, BC.
g_adr:
                call    k402d_body          ; A = our slot
                call    sw_adr
                jp      hl_at
                ds      $41EF - $, $00      ; pad
k_41EF:                                     ; $41EF: BDOS $0C CPMVER canonical entry
; cpmver_body -- BDOS $0C CPMVER. Entered only by `jp` from the BDOS dispatch.
cpmver_body:
                ld      a, $22
                ld      b, 0
                ret
; hkn_up: upcase A. Six bytes of our own rather than a call-back for one
; character -- own-design.
hkn_up:
                cp      'a'
                ret     c
                cp      'z' + 1
                ret     nc
                sub     32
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
; INT_H_HIRAM by install_dos_env. Measured
; on the CF-3300 as a black box: it runs all five from the TPA.
; Where each part of the block lands in RAM. All here, above every
; use: pasmo 0.5.3 assembles a use of a label-derived equ above its own line as 0
; (tools/check_alias_order.py).
; Evidence: probes/disk/p1vec.asm.
BR_MAININ       equ     INT_H_HIRAM + (br_mainin_tmpl - int_h_hiram_tmpl)
BR_P0IN         equ     INT_H_HIRAM + (br_p0in_tmpl - int_h_hiram_tmpl)
BR_PNIN         equ     INT_H_HIRAM + (br_pnin_tmpl - int_h_hiram_tmpl)
BR_BACK         equ     INT_H_HIRAM + (br_back_tmpl - int_h_hiram_tmpl)
BR_BACK_DI      equ     INT_H_HIRAM + (br_back_di_tmpl - int_h_hiram_tmpl)
BR_RDSLT        equ     INT_H_HIRAM + (br_rdslt_tmpl - int_h_hiram_tmpl)
BR_WRSLT        equ     INT_H_HIRAM + (br_wrslt_tmpl - int_h_hiram_tmpl)
BR_ENASLT       equ     INT_H_HIRAM + (br_enaslt_tmpl - int_h_hiram_tmpl)
BR_CALLF        equ     INT_H_HIRAM + (br_callf_tmpl - int_h_hiram_tmpl)
WA_SEG_ROM      equ     P1_BLIT + (wa_seg_rom_tmpl - p1_blit_tmpl)     ; NOT-A-CELL: the $F368 body, inside P1_BLIT's block
WA_SEG_RAM      equ     P1_BLIT + (wa_seg_ram_tmpl - p1_blit_tmpl)     ; NOT-A-CELL: the $F36B body, there too
BR_TGT          equ     INT_H_HIRAM + (br_tgt_tmpl - int_h_hiram_tmpl)
BR_HL           equ     INT_H_HIRAM + (br_hl_tmpl - int_h_hiram_tmpl)
; BR_CALS: the page-1 / page-2 CALSLT. The block ends inside our own DOS reservation (DOS_RESV_TOP $DF93).
BR_CALS         equ     INT_H_HIRAM + (br_cals_tmpl - int_h_hiram_tmpl)
BC_FIELD        equ     INT_H_HIRAM + (bc_field_tmpl - int_h_hiram_tmpl)
BC_JPIX         equ     INT_H_HIRAM + (bc_jpix_tmpl - int_h_hiram_tmpl)
BC_TMP          equ     INT_H_HIRAM + (bc_tmp_tmpl - int_h_hiram_tmpl)
; --- dos_go — the DOS-only cells + the step-7 "load the system" call ---
; Defaults the date-format cell $F30E to 0 (as stock's disk ROM, observed black-box; the cell
; below it is VERIFY's): COMMAND.COM reads $F30E at PC $CDA7 to format the boot date, and left $FF the
; date prints malformed and the prompt loops. (tier2-gdate-spec.md)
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

; page0_ram_in -- the RAM (page 3's slot, RAMAD0) into page 0 with the bridges' own switch (br_p0in_tmpl, disk/runtime.asm),
; so the boot code/MSXDOS see RAM where the BIOS ROM was. Caller must DI (while page 0 is RAM the $0038 int vector
; is not the BIOS). Saves the originals for page0_ram_out. Clobbers A..L. (provider-oracle-scope.md §8.2)
                ld      a, ($FFFF)          ; slot secondary reg (reads inverted)
                cpl                         ; -> live value
                ld      (BOOT_SV_SEC), a
                ld      a, (RAMAD0)
                ld      c, a
                call    br_p0in_tmpl
                ld      a, (PG_SV_A8)       ; the primary slot config as it was
                ld      (BOOT_SV_A8), a
                call    lay_page0_env
                ld      ix,(DPBLIST)
dos_handoff_keep:
                xor     a
                ld      ($F23B), a          ; no printer echo
                ld      ($F237), a          ; the console's column: TAB expansion starts clean
                ld      ($F30E), a          ; the date format
                scf                         ; Cy = 1 -> step-7 "load the system" entry
                jp      boot_callc          ; a DOS disk JPs into MSXDOS.SYS (no return), a data disk returns to our caller
