; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
; Part of zerobas-disk, included by disk.asm in layout order (build with `pasmo -I disk`).
; The disk ROM kernel, in ROM address order across disk/kernel*.asm (disk.asm has the topic index).
; The MSX-DOS-1 kernel entries at their fixed addresses ($4FB8 SFIRST .. $50E0 CONIN),
; the $F37D BDOS door and media-ID geometry.
; CLEAN-ROOM: every constant, address and algorithm here traces to a public source
; or a black-box oracle probe; nothing is derived from disassembly. See zerobas's disk/PROVENANCE.md.

; the CALL names stmt_hdl and hk_system compare against (disk/kernel-basent.asm)
fmt_word:       db      "FORMAT",0
hsy_name:       db      "SYSTEM",0          ; (the 0 ends sys_stmt's whole-name compare)
; mnt_find: IX = an FCB: fat_mount, then fat_find its name (+1). Found: returns, HL = the entry, Cy = 0.
; Unreadable or not found: DROPS its return address and goes to fren_miss (A = $FF, Cy = 1), so the
; caller's own caller gets that answer; nothing else may be on the stack.
mnt_find:
                call    fat_mount
                jr      c, mf_miss
                call    ff_ix               ; the 8.3 name at IX+1
                ret     nc
mf_miss:
                pop     af                  ; (A and the flags are fren_miss's)
                jp      ds_none
; boot_rd -- read drive A's boot sector (sector 0) to BOOT_LOAD ($C000) and test its
; signature. Out: CF = the read failed; else Z = $EB or $E9 (A = that byte, NC), NZ / NC = not
; a boot sector. Clobbers BC, DE, HL as DSKIO does.
boot_rd:
                xor     a               ; drive A, Cy = 0 -> read
                ld      b, 1            ; one sector
                ld      c, a            ; media byte (ignored, single-drive)
                ld      d, a
                ld      e, a            ; logical sector 0 (the boot sector)
                ld      hl, BOOT_LOAD   ; -> $C000 (page-3 RAM)
                call    dskio
                ret     c
                ld      a, (BOOT_LOAD)  ; first byte = boot signature?
                cp      $EB
                ret     z
                cp      $E9
                ret     z
                or      $FF             ; neither: NZ, NC
                ret
; dw_con -- a device write: the DTA's first BC bytes (0: 65536), up to a ^Z, each to dw_char (the screen, or
; the printer for PRN / LST). Each byte comes through p1_copy, so a DTA in page 1 is the RAM's. Trashes AF,
; BC, DE, HL.
dw_con:
                ld      hl, (DOS_DTAPTR)
dwc_lp:
                push    bc
                push    af                  ; a place for the byte
                ex      de, hl
                ld      hl, 1
                add     hl, sp
                ex      de, hl              ; DE = its high half
                ld      bc, 1
                call    p1_copy             ; := (HL), HL + 1
                pop     af
                cp      $1A
                jr      z, dwc_end          ; ^Z: the end of the text
                push    hl
                ld      e, a
                call    dw_char
                pop     hl
                pop     bc
                dec     bc
                ld      a, b
                or      c
                jr      nz, dwc_lp
                ret
bde_go:
                ld      a, (DISKOP_ERR)
                jp      hk_err_exit         ; ERROR, as a statement's
dwc_end:
                pop     bc
                ret
; dskio_verify -- with VERIFY on (VERIFY_F), read the sector just written back and hand its
; result to the write, as the CF-3300 does (9 READs to 9 WRITEs measured; the count is what
; matters, not the order). The data lands in this ROM's own page, so the stores are dropped.
; Unmeasured: the CF-3300's answer when the read-back fails (here: that read's error).
; CLEAN-ROOM: the published VERIFY function, the FDC's command register watched; no stock routine read.
; out: Cy / A = the read's result.
dskio_verify:
                ld      a, (VERIFY_F)
                or      a
                ret     z               ; off: Cy = 0
                ld      iy, FDC_STATUS      ; from this ROM, whatever the write used
                call    dskio_head          ; C / D / E for this sector again
                ld      hl, $4000           ; into this ROM: the bytes are dropped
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
                res     0, a
                call    fdc_xfer
                ret     nc              ; success: Cy = 0
                ; failure: A = error code, Cy = 1
                ; A = 0 is write-protect. `inc a / dec a` tests A = 0 and leaves Cy alone
                ; (`cp 0` would clear the carry and report a failed write as success).
                ; Evidence: evidence/errkeep2_run3.out, evidence/wptrace_probe.py.
                inc     a
                dec     a               ; Z iff A = 0 (write protected); Cy KEPT
                ret     z
                call    fdc_again       ; last try: ends at fdc_io_done; else restored
                jr      fdc_try



; g_chg -- DSKCHG: B = 1 (unchanged) for the drive in the mechanism within 60 interrupts of its last transfer, else 0
; (unknown). The DPB is left alone: a DOS 2 kernel reads the boot sector itself.
g_chg:
                push    hl
                push    de
                push    bc
                push    af
                call    g_adr
                inc     hl
                ld      e, (hl)             ; our DSKCHG_CNT
                ld      bc, G_DRV - DSKCHG_CNT
                add     hl, bc
                pop     af
                cp      (hl)
                scf
                jr      nz, g_ok
                ld      a, e
                sub     1                   ; dsk_aged's rule
g_ok:
                pop     bc
                pop     de
                pop     hl
                sbc     a, a
                inc     a
                ld      b, a
                or      a
                ret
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

; hkd_frestr -- FRESTR ($67D0): HL = the string's descriptor, its temporary freed; interrupts on after.
hkd_frestr:
                ld      ix, $67D0
                jp      hkd_calbas
; drv_sel -- the DSKIO, DSKCHG and DSKFMT entries' drive: A = 0 A:, 1 B:, with the caller's AF on the stack. One the
; machine does not have ends the caller: AF dropped, A 12, Cy, B as it is, nothing read or written. The one the drive
; does not hold gets the swap prompt first. Out: Cy = 1 after a swap. BC, DE, HL, IX kept.
; Evidence: evidence/AE_xdrvb.out, evidence/phydrv.out.
drv_sel:
                push    hl
                ld      hl, DRVTBL_S        ; our own drives
                cp      (hl)
                pop     hl
                inc     a                   ; (Cy kept) the drive code
                jp      c, dsel_keep
                pop     af                  ; the call in the entry
                                            ; its AF dropped; back to the entry's caller
dxe_bad:
                pop     af
dxe_12:
                ld      a, 12
                scf
                ret


; seldsk_set: BDOS $0E SELDSK: E = the drive (0 A:, 1 B:) -> A = the logical-drive count (DRVCNT, $F347). The drive is stored in
; $F247 (CURDRV_CELL) as on the CF-3300 (measured), so CURDRV answers it. An E past the count leaves $F247
; alone (not measured on the reference). Every register but A / F kept.
; Evidence: evidence/XB_stock.out.
seldsk_set:
                ld      a, (DRVCNT)
                cp      e
                ret     c
                ret     z               ; E >= the count: not a drive
                push    af
                ld      a, e
                ld      (CURDRV_CELL), a
                pop     af
                ret
FAR_PART        defl    1
                include "far.asm"
; hk_patarg -- the file name of FILES and COPY, an expression at HL (may raise 13 / 24): a name of blanks alone, with a point
; behind them or not, means every file, as on the original machines (`COPY "A.TXT" TO "B:"`, `FILES " "`, `FILES " ."`).
; `""`, a name that begins with the point and a drive behind a blank stay Bad file name, `"Q:"` Bad drive name; KILL, NAME,
; LOAD and SAVE take fb_fname, which refuses the empty name.
; out: the drive and DISK_FCB_NAME, FILNAM = the name; HL = the text past the expression.
; Evidence: evidence/copydrive_probe.py, probes/disk/disk_probe_filesbare.py, evidence/blankname_probe.out.
hk_patarg:
                call    fb_name
                jr      nc,fb_keep          ; FILNAM too
                ld      a,(DISK_FCB_NAME + 8)
                cp      ' '
                jp      nz,fbf_bad
                call    fcb_all
; fb_keep -- fb_fname's end: the name to FILNAM as well, and +12 and +14 of its block zero, as the original machines
; leave them. HL (the text) kept, CF clear.
fb_keep:
                push    hl
                ld      hl,DISK_FCB_NAME
                ld      de,FILNAM
                call    ldir_11
                xor     a
                ld      (hl),a              ; $F574
                inc     l
                inc     l
                ld      (hl),a              ; $F576
                pop     hl
                ret
; fat_geom_read -- fat_mount's read: logical sector 1, whose first byte is the disk's media ID. It goes where the FAT's
; copy will be read to, so FAT_MBUF, the buffer of DSKI$ and DSKO$, stays as it is; over a copy that is not written yet
; (IMG_ST bit 7) it goes to FAT_MBUF after all. Out: CF = 1 on a read error or no media ID (DISKOP_ERR set, as a DSKIO
; "other error"), B = the media ID.
; The drive is selected by mnt_keep, which runs first: the swap prompt must come before the skip's
; test (a swap invalidates the image).
; Evidence: evidence/dskibuf_probe.out.
fat_geom_read:
                ld      a, (IMG_ST)
                rla
                ld      hl, FAT_MBUF
                call    dtag_clr            ; whatever it holds is the old disk's (flags kept)
                jr      c, fgr_read
                call    img_base
                ex      de, hl
fgr_read:
                ld      de, 1
                push    hl
                call    read_sector
                pop     hl
                ret     c
                ld      b, (hl)
                ld      a, b
                cp      $F8
                ret     nc
                                            ; not a media ID
; fgr_bad -- B is no media ID. Under MSX-DOS (DISKVE's high byte non-zero) the disk-error handler is asked first, as on
; the references: A = the drive, B = the byte, C = $0A, the VG-8020's and the NMS 8250's "Unsupported media type"
; (the CF-3300 passes $0C, "Disk error": a split, the VG-8020's value). Its answer as bdos_dskio's: 1 Retry (the
; media sector read again), 2 Abort (the warm boot), 0 Ignore (the mount fails). Then, and under BASIC, the
; failure: DSKIO's "other error" (69).
fgr_bad:
                ld      a, (DISKVE + 1)
                or      a
                jr      z, fgr_fail
                ld      c, $0A
                ld      a, (DSK_CURDRV)     ; the drive the mount selected
                ld      hl, (DISKVE)
                call    vec_call            ; the handler (disk/pageenv.asm); C = its answer
                ld      a, c
                dec     a
                jr      z, fat_geom_read    ; 1 Retry
                jp      p, $0000            ; 2 Abort: the warm boot
fgr_fail:
                ld      a, 12               ; no media ID: DSKIO's "other error" (69)
                jp      dc_fail
; own_text -- DE = a string variable. When its text lies in the program (below VARTAB), it gets a copy in the string space, so
; that LSET and RSET don't write into the program: STRINI ($6627), as ms_mkstr. DE and DAC kept.
; Evidence: evidence/lsetown_probe.out.
own_text:
                push    de                  ; [the variable]
                ex      de,hl
                ld      a,(hl)
                inc     hl
                ld      e,(hl)
                inc     hl
                ld      d,(hl)              ; DE = its text
                or      a
                jr      z,own_end           ; an empty string
                ld      hl,(VARTAB)
                scf
                sbc     hl,de
                jr      c,own_end
                push    de
                ld      ix,$6627            ; A bytes: DE = the new place, DSCTMP = [length, place]
                call    hkd_calbas
                pop     bc                  ; the old text
                pop     hl
                push    hl
                inc     hl
                ld      (hl),e
                inc     hl
                ld      (hl),d
                ld      h,b
                ld      l,c
                ld      bc,(DSCTMP)
                ld      b,0
                ldir
own_end:
                pop     de
                ret
; mul16 -- HL := (HL * DE) & $FFFF, MSB-first shift-and-add. Trashes A, BC, DE.
mul16:
                ld      b, h
                ld      c, l                ; BC = the multiplicand
                ld      hl, 0
                ld      a, 16
wm16_lp:
                add     hl, hl
                ex      de, hl
                add     hl, hl              ; DE <<= 1, CY = its old MSB
                ex      de, hl
                jr      nc, wm16_no
                add     hl, bc
wm16_no:
                dec     a
                jr      nz, wm16_lp
                ret
; hkd_chr -- CHRGTR ($4666, through CALBAS): HL past blanks to the next byte, A = it.
hkd_chr:
                ld      ix, $4666
                jp      hkd_calbas
; cart_basic -- NZ: a cartridge is what the machine starts, so nothing starts from the disk, no date is asked and BASIC starts by
; itself, without our line and AUTOEXEC.BAS. That is one that has taken H.STKE, which BASIC calls when its start-up is over, or one
; with a BASIC program (bit 7, the TEXT word, of a slot's page 2 in SLTATR, the published table the slot scan fills).
; Clobbers AF, B, DE, HL. Evidence: evidence/stkeboot_probe.out.
cart_basic:
                call    basent_pending
                jr      z, cb_prog          ; BASIC is started anew: H.STKE belongs to the program that does it
                ld      a, (H_STKE)
                cp      $C9
                ret     nz
cb_prog:
                ld      hl, SLTATR + 2
                ld      de, 4
                ld      b, 16
cb_lp:
                bit     7, (hl)
                ret     nz
                add     hl, de
                djnz    cb_lp
                ret
; ed_second -- the key behind a $01 -> A. Cy = 1: $40..$5F, the two are a graphic character.
ed_second:
                call    innoe_hold
                cp      $60
                ret     nc
                cp      $40
                ccf
                ret
; ram_ours -- after a CLEAR to $EC00 or above, this ROM's memory is the program's (BASIC's mem_layout): Disk offline (70),
; before anything is written there. The originals restart or hang at the first disk statement then. Changes AF.
; Evidence: evidence/clearhigh_ref.out.
ram_ours:
                ld      a, (HIMEM + 1)
                cp      $EC
                ret     c
                ld      a, 70
                jp      hk_err_exit
; root_ix -- A := L - the low byte of the root directory's first sector. BC, DE and HL are kept.
root_ix:
                push    de
                ld      e, DPB_FIRDIR
                call    dpb_w
                ld      a, l
                sub     e
                pop     de
                ret
; drv_count -- DRVCNT := the drives of all entries of DRVTBL, and a later disk ROM's DPBs (dpb_far). Clobbers AF, BC, DE, HL.
drv_count:
                xor     a
                call    ent_of              ; C = the drives before the first free entry
                ld      a, c
                ld      (DRVCNT), a
; dpb_far -- the DPBs past A:'s, a later disk ROM's (it fills them at its INIT) too: +0 := the drive of the whole machine,
; and +19 := its FAT buffer, one for every drive but A:. In: A = DRVCNT. Leaves DSK_CURDRV changed; clobbers AF, DE, HL.
; Evidence: evidence/fardrive_calls.out.
dpb_far:
                dec     a
                ret     z
                ld      (DSK_CURDRV), a
                call    dpb_ptr             ; A = the drive
                ld      (hl), a
                ld      de, 19
                add     hl, de
                ld      (hl), low FAT_IMG_B
                inc     hl
                ld      (hl), high FAT_IMG_B
                jr      dpb_far
; ext_bio -- HOKVLD's bit 0 (HL), "EXTBIO is valid": the first ROM to set it lays the three hooks EXTBIO, DISINT and
; ENAINT as RETs. An MSX1 BIOS leaves them as the RAM came up, and a disk driver calls DISINT and ENAINT around a
; transfer. Software that extends the BIOS (MemMan's installer) asks through EXTBIO only when the bit says it may.
; Without a disk ROM the VG-8020 leaves the bit 0 (evidence/AE_hokvld_owner.out, evidence/strout_run.out).
; In: A = $C9, B = 0.
ext_bio:
                bit     0, (hl)
                set     0, (hl)
                ret     nz
                ld      hl, EXTBIO
                ld      c, 14
; fill -- BC + 1 bytes from HL := A. Out: BC = 0, HL and DE = the last byte and the one behind it; A and flags' Cy kept.
fill:
                ld      d, h
                ld      e, l
                inc     de
                ld      (hl), a
                ldir
                ret
; hl_cur_isdata / hl_isdata: NC iff HL (FAT_CURCLUS) can be read, 1 .. $0FF7: one unsigned add for both bounds.
; Cluster 1 is the two sectors in front of the first real one, the end of the directory: the CF-3300, the NMS 8250
; and the HB-F700P read a file that starts there, and some disks hide their start program that way
; (evidence/cluster1_probe.py). Out: HL = cluster - $0FF8, DE = -$0FF7. For wf_walk; a read takes 0 too (frs_head, basic/fat-prim-body.inc).
hl_isdata:                                  ; HL kept, DE clobbered
                push    hl
                dec     hl
                ld      de, -$0FF7
                add     hl, de
                pop     hl
                ret
                ds      $4E4B - $, $00  ; the $4E4B kernel veneer
                ret                     ; $4E4B: a COMMAND.COM-load kernel entry, no body: returns at once

; --- login_body - the $504E LOGIN canonical entry -------------------------
; A := the online-drive bitmap (1 << DRVCNT) - 1, the published LOGIN contract (map.grauw.nl), from
; our own DRVCNT cell ($F347). B := 0. Only B (the shift's loop counter) is clobbered besides A/HL;
; C/D/E are never touched (§5.3).

; --- verify_body - the $55FF VERIFY canonical entry -----------------------
; A := E (the published VERIFY contract: echo the requested on/off flag); B passes through untouched
; (§5.3). A no-op setter on purpose: stock MSX-DOS 1 has no verify-after-write effect (black-box: a
; VERIFY-on WRABS issues the same single $4010 DSKIO write as a VERIFY-off WRABS, no read-back:
; probes/disk/verifyx.asm; remaining-spec §5.4).
; fmt_boot: the boot sector a format writes -- the BPB (each choice's fields set by dskfmt_body), then
; our loader at $C01E: with Cy = 0 nothing to set up; with Cy = 1 it loads MSXDOS.SYS at $0100 through
; the BDOS at $F37D (FOPEN, SETDTA, RDBLK of up to $3F01 bytes at a record size of 1) and jumps there,
; IX (the DPB pointer the disk ROM hands MSXDOS.SYS) kept; without MSXDOS.SYS it returns and the disk
; ROM goes on to BASIC. Written for this format; nothing of the CF-3300's boot code.
; Evidence: evidence/padwatch_4ede.out.
fmt_boot:
                db      $EB, $FE, $90, "MSX_01  "
                dw      512
                db      0                   ; sectors / cluster (set)
                dw      1                   ; reserved
                db      2                   ; FATs
                dw      0, 0                ; root entries, total sectors (set)
                db      0                   ; the media ID (set)
                dw      0, 9, 0, 0          ; sectors / FAT (set), / track, sides (set), hidden
                ret     nc
                push    ix
                ld      de, BOOT_LOAD + fmt_bfcb - fmt_boot
                ld      c, $0F
                call    $F37D               ; FOPEN
                inc     a
                jr      z, fmt_bnone
                ld      de, $0100
                ld      c, $1A
                call    $F37D               ; SETDTA
                ld      hl, 1
                ld      (BOOT_LOAD + fmt_bfcb - fmt_boot + 14), hl
                ld      h, $3F              ; HL = $3F01 records of 1 byte
                ld      de, BOOT_LOAD + fmt_bfcb - fmt_boot
                ld      c, $27
                call    $F37D               ; RDBLK
                pop     ix
                jp      $0100
fmt_bnone:
                pop     ix
                ret
fmt_bfcb:
                db      0, "MSXDOS  SYS"
FMT_BOOTLEN     equ     $ - fmt_boot
; rh_init: INIT (disk/init.asm's init_p2), A = 0: no WRSEQ sector held, no MSX-DOS 2 kernel. Keeps A (the 0 is still
; needed after the call). After FMT_BOOTLEN: not part of the boot template.
rh_init:
                ld      (DBUF_HELD), a
                ld      (DOSVER), a
                ret
; dpb_boot_b: INIT, right after drive A's GETDPB: drive B's DPB at $F1AA from the same mount -- the
; CF-3300 has both DPBs built at boot (dpbb_probe.py@75c35e018: B = A's fields, +0 = 1). One physical drive, so B
; starts as the disk A just read. Out: DSK_CURDRV = 0 again (A holds the drive).
dpb_boot_b:
                ld      a, 1
                ld      (DSK_CURDRV), a
                ld      b, $F9
                call    dpb_mnt             ; dpb_ptr -> $F1AA, +0 = 1, the encoding
                xor     a
                ld      (DSK_CURDRV), a
                ret
; din_fill -- the record := the file's next (up to) 256 bytes, read by the kernel's RDBLK as the CF-3300's Disk
; BASIC reads its buffer: the DTA := the record (block+9), DE := the channel's FCB (record size 1, so the random
; record is the byte offset), HL = 256. RDBLK delivers what the size leaves, moves the random record past it
; and walks the chain from the FCB's running cluster (+28 / +30). The position (+6) is the caller's. out: CF =
; nothing read: Z = the end, NZ = this read failed, A = its code. An older failure's code in DISKOP_ERR does not count, so it is
; cleared first. IX = the row (kept).
; Evidence: evidence/AE_basbdos_regs.out (RDBLK HL = 256, DTA = the buffer).
din_fill:
                ; The end is answered without a read: the random record never passes the size, so "equal" is the
                ; end, and a read there would still seek its sector (a wasted sector read per EOF(), a wrong
                ; error 70 in an ejected drive). 24 bits: a floppy file's size never reaches +19.
                call    rr_at_size          ; (kernel-errtext.asm)
                scf
                ret     z                   ; RR = the size: the end
                call    dc_ok
                call    rnd_rec             ; HL = the record
                ex      de, hl
                ld      hl, 256
                call    rd_blk              ; HL = the bytes delivered
                ld      a, h
                or      l
                ret     nz                  ; CF clear: bytes to read
din_err:
                call    derr
                scf
                ret
; fnc_eoc -- HL := cluster HL's link (fat_next_cluster: clobbers A/BC/DE); Cy iff it is $0FF8 or more, the end of
; the chain.
fnc_eoc:
                call    fat_next_cluster
                ld      a, l
                add     a, 8
                ld      a, h
                adc     a, $F0
                ret
                ds      $4EDE - $, $00  ; pad to the $4EDE kernel veneer
                ret                     ; $4EDE: a COMMAND.COM-load kernel entry, no body: returns at once
; --- more BDOS functions for $F37D (oracle; MSX2 TH BDOS table)
; A boot loader running in the boot code's environment (page 1 = this ROM) calls these too: ROBOCOP
; calls $09, $1A, $11, $0F, $27 and runs on the CF-3300 (evidence/bootpath_robocop_bdos.out).
; SFIRST / SNEXT are the kernel's own root walk, which fills the DTA through the work-area cell $F23D --
; the cell the CF-3300's own SETDTA writes from BASIC (evidence/bdos_dtacell.out: $D100), so SETDTA
; sets it too. STROUT is the resident '$'-string printer. Anything else: A = $FF.
; rec_add -- the position WRBLK_REC (24 bits) += BC. Clobbers HL; Cy undefined.
rec_add:
                ld      hl, (WRBLK_REC)
                add     hl, bc
                ld      (WRBLK_REC), hl
                ret     nc
                ld      hl, WRBLK_REC + 2
                inc     (hl)
                ret
; dcu_fail -- DSKCHG's read failed: that does not start its clock, so the next call reads again, as on the references. A, the
; flags, BC and DE kept.
dcu_fail:
                ld      hl, DSKCHG_CNT
                ld      (hl), 0
                ret
; dir_rd -- root-directory sector DE into FAT_MBUF (skipped when it holds it: DIR_TAG).
; Cy = past the root (sector >= the DPB's FIRREC), or the read failed.
dir_rd:
                ex      de, hl
                ld      e, DPB_FIRREC
                call    dpb_w
                ex      de, hl              ; HL = the first data sector, DE = the sector
                scf
                sbc     hl, de
                ret     c
; rs_mbuf -- logical sector DE into FAT_MBUF, the metadata buffer (directory sectors, the mount's
; sector 1). The read is skipped when FAT_MBUF holds that sector already (DIR_TAG) and the mount is
; kept (IMG_ST bit 0): a full mount, a swap, FORMAT, DSKO$ and the $4010 writes clear the bit, and the
; full mount reads sector 1 through here before img_load sets it again, so a tag from another disk
; never survives. Both references skip the same reads.
; Out: Cy = 0, A = 0 held or read; Cy = 1 the read failed (A = the DSKIO code), no tag.
; Evidence: evidence/AE_dirtag.out, evidence/AE_closedir.out.
rs_mbuf:
                ld      l, e
                call    root_ix             ; A = the sector, counted from the directory's first
                ld      hl, IMG_ST
                bit     0, (hl)
                jp      z, rsm_rd           ; no kept mount: read
                ld      hl, DIR_TAG
                cp      (hl)
                jp      nz, rsm_rd
                xor     a                   ; held: A = 0, Cy = 0, as a read's success
                ret
; --- a disk's geometry comes from its media ID, not its BPB (oracle) ---
; Both references (the CF-3300; the VG-8020 + NMS 1200) read a disk whose boot
; sector BPB is damaged or ALL ZERO, and lose one whose FAT starts with another
; media ID than the layout's (evidence/bpbrule_probe.py). The geometry is the
; standard format of the media ID in the FAT's first byte -- logical sector 1,
; the format's single reserved sector before it -- and the BPB is not read.
; A first byte that is no media ID ($00 on an unformatted disk) fails the mount
; after that one read, good BPB or not: Disk I/O error on both references
; (evidence/AE_zerodisk.out).
; write_sector -- one sector from HL to logical sector DE of drive A: fatprim_write_sector (basic/fat-prim-body.inc).
write_sector    equ     fatprim_write_sector
bb_version:
                ld      hl, $0022           ; MSX-DOS 1 answers version 2.2
                ld      b, h
                ld      a, l
                ret
; --- the $F37D door: a 5-byte CALLF at $F331, as on the CF-3300 (oracle: evidence/door_probe.py; MSX2 TH CALLF) ---
; $F37D jumps to F37D_DOOR = `RST 30h / HOOK_SLOT / bdos_entry / RET`. The CF-3300's door at $F331 reads
; page 0's $0030-$0032 and, with page 0 = RAM holding our own trap at $0030, runs that trap: a plain CALLF
; through whatever page 0 offers, no page-0 test (evidence/door_probe.py). The caller provides the CALLF:
; the BIOS from BASIC, MSX-DOS's page 0 (BR_CALLF, p0_env_tab) and a boot code's page 0 (the same table).
; IX / IY come back as the host's CALLF leaves them (the CF-3300's door returned IX = $F195 too).
install_f37d:
                ld      hl, F37D_DOOR
                ld      de, bdos_entry
                call    install_hook        ; RST 30h / this ROM's slot / bdos_entry / RET
                jp      install_p1blit  ; dskio's page-1 bounce, every host
; dpb_ptr -- HL = the selected drive's DPB, by DPBLIST: A: $F195, B: 21 bytes above, a later disk ROM's where that one put
; them. The drive is DSK_CURDRV, set by dsel_bdos from the operation's drive; not DK_FCB_DRV, whose numbering is 0 =
; default / 1 A: / 2 B:. Out: A = the drive. Trashes F, DE.
dpb_ptr:
                ld      a, (DSK_CURDRV)
                ld      e, a
                ld      d, 0
                ld      hl, DPBLIST
                add     hl, de
; dpb_at -- HL := the word at HL + DE; DE := that address + 1. hl_word: the word at HL.
dpb_at:
                add     hl, de
hl_word:
                ld      e, (hl)
                inc     hl
                ld      d, (hl)
                ex      de, hl
                ret
fmd_02c:
                ld      (hl), 0
                inc     hl
                ld      (hl), 2
                inc     hl
fmd_copy:
                ld      a, (de)
                ld      (hl), a
                inc     de
                inc     hl
                ret
; img_base -- DE = the current drive's FAT image: A's at FAT_IMG, B's at FAT_IMG_B (the CF-3300's places,
; evidence/ALLOCIXIY_run.out). Clobbers AF.
img_base:
                ld      de, FAT_IMG
                ld      a, (DSK_CURDRV)
                or      a
                ret     z
                ld      de, FAT_IMG_B
                ret
; The standard formats: sectors per cluster, root entries, total sectors (LE), sectors per FAT.
; Measured on both references with the BPB all zero: where the root is (sectors per FAT) for all
; eight; where the data starts (root entries) for $F8, $F9, $FD and $FE. $FA / $FB / $FC / $FF's data
; start stayed unmeasured: openMSX did not seat those images' tracks where the format puts them.
fmd_tab:        db      2, 112, low 720,  high 720,  2  ; $F8 1 side, 80 tracks, 9 sectors
                db      2, 112, low 1440, high 1440, 3  ; $F9 2 sides, 80 tracks, 9 sectors
                db      2, 112, low 640,  high 640,  1  ; $FA 1 side, 80 tracks, 8 sectors
                db      2, 112, low 1280, high 1280, 2  ; $FB 2 sides, 80 tracks, 8 sectors
                db      1, 64,  low 360,  high 360,  2  ; $FC 1 side, 40 tracks, 9 sectors
                db      2, 112, low 720,  high 720,  2  ; $FD 2 sides, 40 tracks, 9 sectors
                db      1, 64,  low 320,  high 320,  1  ; $FE 1 side, 40 tracks, 8 sectors
                db      2, 112, low 640,  high 640,  1  ; $FF 2 sides, 40 tracks, 8 sectors
                IF (high fmd_tab) - (high ($ - 1))
FMD_TAB_CROSSES_A_PAGE: equ fmd_ent_adds_to_its_low_byte_only
                ENDIF
; --- MSX-DOS-1 kernel SFIRST/SNEXT dir-search entries: $4FB8/$5006 -------
; The relocated kernel CALLs these two page-1 entries while processing BDOS SFIRST ($11) / SNEXT
; ($12), to walk the root directory for entries matching the search FCB's 8.3 pattern. Black-box
; entry contract (docs/tier2-m19-spec.md §2): DE -> the kernel's search-FCB copy (drive byte +
; 11-byte 8.3 pattern, ?=$3F wildcard); the runtime DTA base is in the work-area cell $F23D (the
; kernel's current-DTA pointer, set via SETDTA before the search). Bodies: sfirst_body /
; snext_body / dirscan_match, our own fat_mount/fat_find root-dir walk + the published contract.
; fcb_rec: HL = the FCB's current record R = EX * 128 + CR (IX = the FCB). CR counts modulo 128 and is left so. EX has 16 bits,
; +12 and +14; a disk has no record that needs +14: HL = $FFFF then, past every end. Clobbers A.
; Evidence: evidence/seqpos_probe.out.
fcb_rec:
                res     7, (ix+32)
                ld      a, (ix+14)
                or      a
                ld      hl, $FFFF
                ret     nz
                ld      h, (ix+12)          ; EX
                ld      a, (ix+32)          ; CR (bit 7 clear)
                add     a, a
                srl     h                   ; H = EX >> 1, CF = EX bit 0
                rra
                ld      l, a                ; HL = EX * 128 + CR
                ret
; con_chk -- the look at the keyboard that every console call but DIRIO and DIRIN makes: CONST, AUXIN, and before each
; character of CONOUT, STROUT, LSTOUT, AUXOUT and of every echo; under MSX-DOS and from BASIC alike. A key held already:
; nothing is looked at. Else the waiting key: Ctrl-P / Ctrl-N switches the printer echo and is gone (one a call); Ctrl-S is
; taken, the next key waited for and gone too, and the look made again; Ctrl-C breaks (cc_break); any other key goes into the
; hold for the next input call. Out: A = $FF, NZ a key is held; A = 0, Z none. BC, DE, HL kept.
; Evidence: evidence/conkeys_probe.out.
con_chk:
                ld      a, (HOLD_F)
                or      a
                ret     nz
cch_look:
                call    const_body          ; the waiting key into the hold; Z: none
                ret     z
                ld      a, (HOLD_K)
                cp      $13
                jr      nz, cch_key
                call    hold_get            ; the Ctrl-S goes
                call    innoe_hold          ; and the key after it
cch_key:
                call    con_sw
                jp      z, cch_gone
                cp      $03
                jr      z, cch_brk          ; (disk/fat.asm)
                ld      a, (HOLD_F)
                or      a
                ret     nz
                jr      cch_look            ; it was the key after a Ctrl-S
; bin_wr -- NZ: the file in use is written (BSAVE), Z: read (BLOAD). HL := its block.
bin_wr:
                ld      hl,(PTRFIL)
                bit     1,(hl)
                ret
FAR_PART        defl    5
                include "far.asm"
                ds      $4FB8 - $, $00  ; pinned: SFIRST entry
sfirst:
                                        ; find the first matching dir entry
sfirst_body:
                call    sf_dev              ; from the start; a device name is found there
                ; falls into snext_body

; snext_body: BDOS SNEXT ($12): resume from BDOS_SRCHIDX, find the NEXT match.
;   in:  DE -> search FCB (name pattern at DE+1) ; out: A=$00 found / $FF exhausted
snext_body:
                call    fcb_drv             ; the search's drive (SNEXT's DE is the search FCB, as SFIRST's)
                ex      de, hl
                inc     hl                  ; HL -> the 11-byte 8.3 pattern (FCB+1)
                call    name_set            ; dirscan_match compares against this
                ld      a, (BDOS_SRCHIDX)   ; $FF: SFIRST (sf_dev), which mounts as any call: past the 1 s
                inc     a                   ; window the CF-3300 reads the media sector and the FAT again
                jp      z, snx_full
                call    dsel_img            ; SNEXT: the drive select first (the swap prompt, as fat_mount's);
                                            ; then a mount SFIRST left loaded is kept, however old: the CF-3300
                                            ; and the VG-8020 read no media sector between a DIR's root sectors,
                jp      nc, snx_full        ; 2.7 s apart (evidence/AE_dirsnext.out)
                jp      snx_go
; WRBLK's exits (disk/kernel-wrblk.asm): an I/O error answers A = 2; every exit returns HL = the requested count.
wrblk_ioerr:
wrblk_ioerr2:
                ld      a, 2                ; generic FDC I/O error (fdc_read_data convention)
wrblk_fin_req:
                ld      hl, (WRBLK_REQ)     ; (= 0 on the zero path)
wrblk_finish:                              ; shared tail: dispatcher-flag rule, A / HL preserved
                jp      rrnd_finish         ; clr_f306 touches only A / F / $F306, so HL needs no push / pop
; bb_sfirst / bb_snext -- SFIRST and SNEXT through $F37D. SNEXT has no FCB of its own: it goes on with the last SFIRST's, where
; that one is, whatever DE holds. MSX-DOS's kernel passes it in DE. The cell is where the original machines write at an SFIRST
; (evidence/doscells_writes.out). Evidence: evidence/bdosprot_probe.out.
bb_sfirst:
                ld      (SRCH_FCB), de
                jr      sfirst_body
; ce_col -- conout_emit_e's logical column ($F237) after the char in E, the
; CF-3300's rule (black-box, BDOSXL): printable +1; CR, FF and HOME ($0B) -> 0; BS,
; cursor-left ($1D) and DEL ($7F) -1 (also at 0: $FF, as the CF-3300); every other control
; code (LF, BEL, ESC ...) leaves it. DIRIO's output does not count at all (conout_dirio_out,
; disk/kernel.asm).
; CLEAN-ROOM: the published column cell and black-box readings (BDOSXL's ($F237) per case).
; Entered by conout_emit_e's JP, with bios_in's frame on the stack: it takes that back and returns for it.
; Out: A = the column.
; Evidence: evidence/XL2_stock.out.
ce_col:
                ld      hl, $F237
                ld      a, e
                cp      $7F
                jr      z, cec_dec          ; DEL: -1
                cp      $20
                jr      nc, cec_inc         ; printable: +1
                cp      $08
                jr      z, cec_dec          ; BS
                sub     $0B
                cp      3
                jr      c, cec_zero         ; HOME, FF, CR ($0B .. $0D; below $0B wraps high)
                cp      $1D - $0B
                jr      nz, cec_done        ; other control codes: unchanged
cec_dec:        dec     (hl)                ; BS, cursor-left, DEL: -2 here, +1 below
                dec     (hl)
cec_inc:        inc     (hl)
                jr      cec_done
cec_zero:       ld      (hl), 0
cec_done:       ld      a, (hl)
                jp      dirioin_done        ; page 0 back, EI, the pops
                ds      $5006 - $, $00  ; pinned: SNEXT entry
snext:
                jr      snext_body      ; find the next matching dir entry
; own_drv -- Cy = 1: drive A is one of our own (with CTRL held at power-on that is A: alone, and B: a later ROM's), or none
; at all. A kept.
own_drv:
                push    hl
                ld      hl, DRVTBL_S
                cp      (hl)
                jp      nc, drv_cnt         ; (disk/kernel-chanrand.asm)
wz_out:                                     ; WRZER's zero fill failed
                pop     hl
                ret
; cch_brk: con_chk's Ctrl-C (disk/kernel.asm).
cch_brk:
                call    hold_get
                jp      cc_break
; bb_snext: disk/kernel.asm, bb_sfirst.
bb_snext:
                ld      de, (SRCH_FCB)
                jr      snext_body
; --- MSX-DOS-1 kernel FSIZE entry: $501E (disk/docs/bdos/FSIZE.md, Kernel entry) ---
; The relocated kernel CALLs this page-1 entry while processing BDOS FSIZE ($23) (same dispatcher
; class as $4788/$4793: DE=$DA40 kernel FCB copy, A=$25/B=$00/C=$00, ret=$D88A; tier2-m28-blockrandom-spec.md
; §3.1/§3.2). A 3-byte `jp fsize_body` wires it. Body = fsize_body: GET FILE SIZE (fat_mount +
; fat_find, ceil(size/128) -> copy+33..35).
                ds      $501E - $, $00  ; pinned: FSIZE entry
k_501E:
                jp      fsize_body      ; $501E: BDOS $23 FSIZE canonical entry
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
; wrblk_mul_rr_rs: its contract is at wmr_core.
; Evidence: evidence/seqmix_run3.out.
wrblk_mul_rr_rs:
                call    wmr_core
                call    dtag_clr            ; the product goes over FAT_MBUF's tail
                ld      (WRBLK_MULACC), hl
                ld      (WRBLK_MULACC + 2), de
                ret
; same_drv -- Z: the drive codes A and C name the same drive (0, the default, is A: under Disk BASIC). Clobbers A, B.
same_drv:
                cp      1
                adc     a, 0
                ld      b, a
                ld      a, c
                cp      1
                adc     a, 0
                cp      b
                ret
; ms_cvs -- H.CVS: ms_cv with C = 4 (disk/kernel-rdblk.asm).
ms_cvs:
                ld      c,4
                jp      ms_cv

                ds      $504E - $, $00  ; pinned: LOGIN entry
k_504E:
                                        ; $504E: BDOS $18 LOGIN canonical entry
                jr      login_body          ; (disk/far.asm)
; fw_refuse -- fren_wild's refusal (disk/kernel.asm): a built name already exists.
; [idx][cnt] dropped, A = $FF.
fw_refuse:
                pop     hl
                pop     hl                  ; (falls into fren_refuse: A $FF, carry CLEAR)

; fren_refuse -- FREN refusing a name that exists answers A $FF with the carry CLEAR (F $44,
; clr_f306's flags) on both references (disk/docs/bdos/FREN.md, Errors); a not-found
; answer sets it (fren_miss).
fren_refuse:
                call     clr_f306
                jp      frm_ff
                ds      $5058 - $, $00  ; pinned: SETDTA-cache entry
setdta_cache:
                                          ; ($F23D) := DE (the runtime DTA)
setdta_cache_body:                          ; $F23D := DE (runtime DTA pointer; the $5058 entry's body)
                ld      (DOS_DTAPTR), de    ; the fill goes to the scratch
                ret
; --- MSX-DOS-1 kernel GETALLOC entry: $505D (disk/docs/bdos/ALLOC.md, Kernel entry) ---
; The relocated kernel CALLs this page-1 entry while processing BDOS GETALLOC ($1B), for the DIR
; "nn bytes free" footer. Entry registers match the CF-3300's (C=$1B BC=$5D1B DE=$D100 HL=$C924
; IX=$F195; tier2-m20-spec.md §2). Exit (map.grauw.nl _ALLOC): A=sectors/cluster, BC=bytes/sector,
; DE=total data clusters, HL=free clusters. The kernel's common BDOS exit gates HL passthrough on the
; flag cell $F306 (set to $01 by the dispatcher on every BDOS call, tier2-gdate-spec.md): a handler
; that leaves it set has HL overwritten with H:=B,L:=A. So this body clears $F306 before `ret`,
; loading the final A after the clear (A must hold sectors/cluster at `ret`; the clear only needs
; A=0 as the store source). gdate_handler clears it for the same reason.
; CLEAN-ROOM: our own FAT scan (fat_mount + fcf_count over the image) + the published GETALLOC A/BC/DE/HL
; contract (map.grauw.nl) + the black-box-pinned $F306 dispatcher-flag semantics
; (register/memory VALUES + one narrow RAM-kernel byte read, no stock ROM decoded).
                ds      $505D - $, $00  ; pinned: GETALLOC entry
getalloc:
                                        ; FAT free-cluster scan
; getalloc_body: the $505D kernel GETALLOC-time entry (disk/docs/bdos/ALLOC.md).
; BDOS $1B GETALLOC: return the volume's allocation geometry.
;
; Counts the $000 (free) entries of clusters 2..(rawTotal-1) with fcf_count (basic/fat-prim-body.inc, DSKF's
; count) over the RAM image the mount just loaded.
;
; It clears the dispatcher's HL-passthrough flag ($F306) before `ret`, loading the final A value after the
; clear: otherwise the kernel's common BDOS-exit path overwrites our HL with a mirror of our own A/BC.
;
; Any FDC read error takes the fail-safe exit (A=0 BC=$0200 DE=0 HL=0), as fat_total_clusters' own
; "report no free space" error posture.
;
; CLEAN-ROOM: our own FAT scan (fat_mount + fcf_count over the image) + the published GETALLOC A/BC/DE/HL
; contract (map.grauw.nl MSX-DOS BDOS functions) + the black-box-pinned $F306 dispatcher-flag semantics (no
; stock code decoded).
;   out (success): A=sectors per cluster BC=$0200 DE=total data clusters
;                  HL=free-cluster count ; ($F306):=$00
;                  IX = the drive's DPB ($F195 A:, $F1AA B:, as the CF-3300), IY = its FAT image
;                  ($E595 A:, $DF94 B:, as the CF-3300; img_base)
;   out (fail-safe): A=0 BC=$0200 DE=0 HL=0
getalloc_body:
                ld      a, (DRVCNT)
                cp      e
                sbc     a, a                     ; a drive the machine does not have: A = $FF, nothing read, as both
                ret     c                        ; references (evidence/AE_xdrvb.out)
                ; Under MSX-DOS the drive E names (0 the current, 1 A, 2 B) is the operation's: fat_mount selects
                ; it (B's diskette is asked for on one drive, as the CF-3300 does), as fcb_drv does. Under BASIC
                ; the cell is its parser's: left alone.
                in      a, ($A8)
                and     3
                jr      z, ga_mnt
                ; Evidence: evidence/AE_getalloc_b_scr.out.
                call    hdb_set
ga_mnt:
                call    fat_mount               ; geometry -> FAT_* scratch, the FAT -> its image
                jp      c, ga_fail
                call    dpb_ptr                 ; HL = the drive's DPB
                push    hl
                call    img_base                ; IY := its FAT image (the published contract)
                push    de
                pop     iy
                ld      bc, $FFFF               ; no limit
                call    fcf_count               ; DE = free clusters
                ex      de, hl                  ; HL := free-cluster count (final)
                call    fat_total_clusters      ; DE := rawTotal
                dec     de
                dec     de                       ; DE := total data clusters (final)
                call     clr_f306   ; clear the dispatcher's HL-passthrough flag
                call    spc_a         ; A := sectors/cluster (final)
                pop     ix                       ; IX := the drive's DPB
                jp      ga_bc
; login_body -- BDOS $18 LOGIN: the online-drive bitmap, a 1 for each of DRVCNT drives; B = 0 is part of the answer.
login_body:
                ld      a, (DRVCNT)
                ld      b, a
                xor     a
lgn_lp:
                scf
                rla
                djnz    lgn_lp
                ld      h, b
                ld      l, a
                ret
; --- MSX-DOS-1 kernel DSKRST entry: $509F (disk/docs/bdos/DSKRST.md, Kernel entry) ---
; The relocated kernel CALLs this page-1 entry while processing BDOS DSKRST ($0D), to flush/reset the
; disk work area. k_509F sets the DTA to $0080 and runs into $50A9 (w50a9_stub), as the CF-3300's
; DSKRST does: $50A9's write-back and register answer are DSKRST's too.
DK_FCB_DRV      equ     $EF9B               ; the drive of the call that runs: 0 the default, 1 A:, 2 B: (1 B)

                ds      $509F - $, $00  ; pinned: DSKRST entry
; BDOS $0D DSKRST: the DTA cells := $0080, then the warm start's $50A9, as the CF-3300 (its DSKRST enters $50A9
; with the same return address and HL = $0080; evidence/AE_dskrst50.out).
k_509F:
                ld      hl, DTA_DEFAULT
                call    dta_set
                jr      w50a9_stub
                ds      $50A9 - $, $00  ; pinned: the kernel's $50A9 target
; $50A9: the MSX-DOS kernel calls it at every warm start (and DSKRST runs into it). The held WRSEQ sector and a
; dirty FAT image go out first (imf_clean), as the CF-3300 writes its FAT back here after an aborted COPY
; (evidence/AE_wpabort.out); the DTA is left alone (evidence/AE_dskrst50.out).
w50a9_stub:
                call    imf_clean       ; BC kept; A = $FF
                ld      (DOS_F346), a   ; MSX-DOS has been booted: the CF-3300 reads 255 after it (evidence/f346_run.out)
                sub     a               ; A=$00, F=$42 (Z+N) -- the exact exit AF
                ld      (DBUF_HELD), a  ; nothing held (imf_clean wrote it)
                ld      hl, DOS_SIG     ; MSXDOS.SYS is running: mark MSX-DOS as
                ld      (BASENT_REQ), hl ; booted (our own cell, not the contract's)
                ld      de, W50A9_RET_DE ; DE = $F1AA
                push    de              ; IX = $F1AA (= DE); push / pop touches no
                pop     ix              ; flag, the exit AF stays $0042
                ld      hl, W50A9_RET_HL ; HL = $F359
                ret                     ; AF=$0042, BC/IY untouched

; --- MSX-DOS-1 kernel CONIN line-read entry: $50E0 (disk/docs/bdos/BUFIN.md, Kernel entry) ---
; BUFIN (BDOS func $0A) has the relocated kernel CALL a disk-ROM console-line routine. Black-box
; contract (guarded callseq): entry $50E0, regs identical to the CF-3300's at first entry (DE=$DA40
; HL=$C924 ret=$D88A); DE -> buffer, [DE]=max length (the published func-$0A layout: [+0]=max /
; [+1]=count / [+2..]=chars). No return register: the result lives in the buffer. Body =
; conin_line_body: the func-$0A buffered-line read from the published CHGET ($009F) / CHPUT ($00A2)
; / func-$0A buffer ABI; the stock routine's internals were never read (tier2-conin-spec.md §3).
; --- MSX-DOS-1 kernel SELDSK-time entry: $50D5 (disk/docs/bdos/SELDSK.md, Kernel entry) ---
; The relocated kernel CALLs this page-1 entry while processing BDOS SELDSK (func $0E) (registers
; identical to the CF-3300's at entry: AF=0044 BC=D50E DE=D3FF HL=D349 IX=F459 IY=DC5B, ret=D88A;
; tier2-m17-spec.md §2.1). Contract: read the logical-drive count from $F347 into A, preserve
; BC/DE/HL/IX/IY (F irrelevant so far, §4). Body = seldsk_set, via seldsk_drv.
; --- MSX-DOS-1 kernel CURDRV-time entry: $50C4 (disk/docs/bdos/CURDRV.md, Kernel entry) ---
; The relocated kernel CALLs this page-1 entry while processing BDOS CURDRV (func $19) (registers
; identical to the CF-3300's at entry: AF=0044 BC=C419 DE=D3FF HL=D502 SP=DBFE IY=DC5B, ret=D88A;
; tier2-m18-spec.md §2.1). Contract (readwatch causal pin): read the current-drive index from $F247
; into A, preserve BC/DE/HL/IX/IY. Body = curdrv_body.
                ds      $50C4 - $, $00  ; pinned: kernel CURDRV entry
curdrv:                                     ; A = ($F247) current drive
; curdrv_body: A := the current-drive index.
curdrv_body:
                ld      a, (CURDRV_CELL) ; CURDRV_CELL = $F247 = current-drive index ($00)
                ret
; --- MSX-DOS-1 kernel SETRND entry: $50C8 (tier2-m33-m32-fcb-position-
; spec.md §3) --------------------------------------------------------------
; The relocated kernel CALLs this page-1 entry while processing BDOS $24 SETRND (same FCB-copy
; dispatcher class as RDRND/WRRND: entry A=$25, DE=IY=$DA40 kernel FCB copy, BC=HL=$0000, SP=$DBFE,
; captured black box on both machines). Body = setrnd_body: the CP/M func-36 rr = cr + ex*128 +
; s2*4096 from the FCB-copy position fields. This differs on purpose from the CF-3300's known-broken
; RR:=1 stub (§4, allowlisted). Hook address and register convention from black-box capture; rr
; formula from the published CP/M func-36 contract; no stock ROM code decoded.
                ds      $50C8 - $, $00  ; pinned: SETRND entry
setrnd:
                jp      setrnd_body     ; $50C8: BDOS $24 SETRND canonical entry
; innoe_hold -- innoe_body's ($07 / $08, and CONIN's and BUFIN's read): the held key, else wait for one.
innoe_hold:
                call    hold_get
                ret     z
                call    bios_in
                jp      dirio_chget
                ds      $50D5 - $, $00  ; pinned: SELDSK entry
seldsk_drv:
                jp      seldsk_set      ; A = ($F347) drive count
; fcb_16 -- HL := the address of the FCB's +16, its size. BC = 16; flags: only Cy = 0.
fcb_16:
                push    ix
                pop     hl
                ld      bc, 16
                add     hl, bc
                ret
                ds      $50E0 - $, $00  ; pinned: CONIN line-routine entry
conin:
                jp      conin_line_body ; buffered-line CHGET loop
; ff_ix -- fat_find on the 8.3 name at IX+1 (an FCB, or its copy).
ff_ix:
                push    ix
                pop     hl
                inc     hl
                jp      fat_find
mna_end:
                jp      nz,msn_fail         ; a failed read (Cy): the block closed, so nothing is written in the wrong place
mna_back:
                ld      l,(ix+34)
                ld      h,(ix+35)
                ld      a,(ix+33)
                or      a
                jr      nz,mna_set
                or      h
                or      l
                jr      z,mna_set           ; an empty file
                dec     hl                  ; it stood at the next record's start
mna_set:
                ld      (ix+35),h
                ld      h,l
                ld      l,0
                call    set_rr
                call    din_held
                ld      (hl),$1A
                call    hl_3
                ld      (hl),c
                ret
; dsl_bcheck -- E = the drive about to be selected, 0 / 1: `Bad drive name` when there are not that many logical
; drives; one drive after a CTRL boot, as on the CF-3300. Clobbers A.
; Evidence: evidence/bootctrl_run.out.
dsl_bcheck:
                ld      a, (DRVCNT)
                dec     a
                cp      e
                ret     nc
                ld      a, 62               ; Bad drive name
                jp      hdg_raise           ; raises; never returns
; dout_part -- the FCB at IX's partial last record, if any, to the disk (dout_write; a failure raises).
dout_part:
                call    dout_pos
                ld      a,(hl)
                or      a
                ret     z                   ; the record ended exactly: nothing partial
                ld      l,a
                ld      h,0
                jp      dout_write
; buf_room -- a buffer for BLOAD ,S, BSAVE ,S and COPY: HL = its size, 256 or more, DE = the buffer: the free RAM, or file 0's.
buf_room:
                call    ram_room
                inc     h
                dec     h
                ret     nz                  ; 256 B or more
                ld      de,(NULBUF)
                ld      l,h
                inc     h                   ; 256
                ret
; dhl_2 -- DE:HL := 2 x DE:HL, Cy the bit out.
dhl_2:
                add     hl, hl
                rl      e
                rl      d
                ret
; in_peek -- din_peek for the file at the block HL, with interrupts on (a refill is sector I/O). A file that is not open for input: Bad file
; mode, raised here, as our BASIC checks it but an original's leaves it to the disk ROM; so is a
; failed read's error. Evidence: probes/basic/answers/filemodes.out, evidence/diskout_probe.out.
in_peek:
                ei
                ld      a,(hl)
                dec     a
                jp      nz,filo_mode
                call    ms_row
                call    din_peek
                ret     nc
                ret     z                   ; the end
                jp      err_pend_x          ; the read failed: its own error, not the end
; ms_eof -- H.EOF. Contract: disk/docs/hooks/H.EOF.md. The integer goes through MAKINT ($2F99), as the NMS 1200's.
; ms_loc / ms_lof -- H.LOC / H.LOF. Contract: disk/docs/hooks/H.LOC.md, H.LOF.md. LOF reads the FCB's size
; (+16..19), LOC its random record (+33..35).
ms_eof:
                call    in_peek             ; CF = the end; raises 61
                sbc     a,a
                ld      l,a
                ld      h,a
                call    $2F99               ; MAKINT: DAC := HL, VALTYP 2
                jr      ms_iy2
boot_back:
                ld      hl, 0
                ld      (BASENT_REQ), hl
; page0_ram_out -- the BIOS back in page 0. Where the RAM has a primary slot of its own, page 0's subslot there stays the RAM's, as on
; the references after a disk's boot code: a program that puts that slot in page 0 by itself finds the RAM. Clobbers A..L.
; Evidence: evidence/subslot_ref.out.
page0_ram_out:
                jp      br_mainin_tmpl
; fdc_seekrdy -- seek, then the write path's NOT READY test: the write path's and Write Track's first two
; steps. Out: Cy and A = 2 when not ready, else NC.
fdc_seekrdy:
                call    fdc_seek
                ld      a, (FDC_STATUS)
                and     ST_NOTRDY
                ret     z
fsr_no:
                ld      a, 2
                scf
                ret
; timi_keep -- DRVINT := the slot and the address H.TIMI calls; three zeroes when it holds no `rst $30`, as the
; references (evidence/twodrives_ref.out). Zeroes too for a jump, which stops the references. timi_to: the same to DE. Out: interrupts off.
timi_keep:
                ld      de, DRVINT
timi_to:
                ld      hl, H_TIMI
                ld      bc, 3
                di
                ld      a, (hl)
                inc     hl
                cp      $F7
                jr      z, tk_copy
                ld      hl, $400A           ; the ROM header's zeroes
tk_copy:
                ldir
                ret
