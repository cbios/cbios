; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
; Part of zerobas-disk, included by disk.asm in layout order (build with `pasmo -I disk`).
; The disk ROM kernel, in ROM address order across disk/kernel*.asm (disk.asm has the topic index).
; The MSX-DOS-1 kernel entries at their fixed addresses ($4FB8 SFIRST .. $50E0 CONIN),
; the $F37D BDOS door and media-ID geometry.
; CLEAN-ROOM: every constant, address and algorithm here traces to a public source
; or a black-box oracle probe; nothing is derived from disassembly. See zerobas's disk/PROVENANCE.md.

; dskchg_body: A = the drive (drv_sel: a missing one answers A 12, Cy, B 1). After a swap the answer is "unknown"
; whatever the time. Else the window test (60 interrupts), dsk_aged, shared with mnt_keep (fat_mount's skip).
; Evidence: evidence/phydrv.out.
dskchg_body:
                ld      b, 1                ; "unchanged", and the refusal's; (dc_unk sets its own)
                push    af
                call    drv_sel
                inc     sp                  ; the entry AF dropped, Cy kept
                inc     sp
                call    nc, dsk_aged
                jp      dcg_end
; --- conin_body - the $5445 CONIN canonical entry --------------------------
; Contract: disk/docs/bdos/CONIN.md. innoe_body's CHGET, then the echo via conout_body (E = the char, its
; ABI); A is bb_conout's A := E return, and the caller's E is popped back. BC / DE / HL kept.
; CLEAN-ROOM: published CONIN contract (map.grauw.nl) + our own CHGET/conout_body
; primitives; no oracle bytes.
; The read is innoe_body's: the same CHGET with the same paging.
conin_body:
                push    de                  ; DE alone: innoe_body keeps BC/DE/HL, bb_conout BC/HL
                call    innoe_body          ; A := char, BIOS paged back out
                ld      e, a                ; echo: E = char (conout_body's ABI)
                call    bb_echo             ; an echo (disk/fat.asm): A := E after it
                                            ; conout_body's TAB answers A 0 (the DOS CONOUT's, measured); CONIN
                                            ; returns the key, $09 too (CONIN.md R-BC-CTRL)
                pop     de
                ret
; dop_fill: the FCB at IX as both OPENs build it: +0 the drive as named (0 the default, 1 A:, 2 B:), +1..11 the name
; (DISK_FCB_NAME), +12..+36 zero, RS (+14) = 1 -- a record is a byte, so the random record +33 is a
; byte offset. f0_fill builds FCB #0 the same way. Clobbers A, B, DE, HL.
dop_fill:
                push    ix
                pop     de
                ld      hl, DK_FCB_DRV      ; +0: the file's drive from here on (fcb_drv), as both references,
                ld      bc, 12              ; and the name behind it
                ldir
                ex      de, hl
                ld      b, 37-12            ; +12..+36: zero
                xor     a
dop_z:
                ld      (hl), a
                inc     hl
                djnz    dop_z
                inc     a
                ld      (ix+14), a          ; RS = 1
                ret
kc_ldir:
                ldir
kc_put:
                ld      (RDBLK_DST), de
                ret
; get_rr: HL := the FCB copy's random record r0 / r1 (+33 / +34). Flags kept.
get_rr:
                ld      l, (ix+33)
                ld      h, (ix+34)
                ret
; hke_pr -- print the 0-ended string at HL through CHPUT; A = 0, HL past the 0.
hke_pr:
                ld      a, (hl)
                inc     hl
                or      a
                ret     z
                call    CHPUT
                jr      hke_pr
; wh_pre: WRBLK's whole-sector chunk, before its copy: a held sector that is the target is dropped
; (the write covers it -- WRSEQ's record 0 held in sector 0, then a WRBLK of sector 0 whole; the
; CF-3300 writes it once), any other held sector is written first (nothing read the buffer in, so it
; would be overwritten). Keeps HL, BC. Cy = 0 for the sbc: rrnd_sector's clus_sec ends in an `add`
; that does not carry for a data sector, and `ld` keeps it. A failed flush is dropped, as dbuf_chk's.
wh_pre:
                push    hl
                push    bc
                call    rrnd_sector         ; DE = the target
                ld      a, (DBUF_HELD)
                dec     a                   ; (Cy kept)
                ld      hl, (DBUF_TAG)
                jr      nz, whp_fl
                sbc     hl, de
                call    z, dbuf_drop        ; the target itself: dropped (then dbuf_flush finds nothing)
whp_fl:
                call    dbuf_flush          ; another one: written (keeps BC, DE, HL)
                pop     bc
                pop     hl
                ret
; the CALL names stmt_hdl and hk_system compare against (disk/kernel-basent.asm)
fmt_word:       db      "FORMAT",0
hsy_name:       db      "SYSTEM",0          ; (the 0 ends sys_stmt's whole-name compare)
; mnt_find: IX = an FCB: fat_mount, then fat_find its name (+1). Found: returns, HL = the entry, Cy = 0.
; Unreadable or not found: DROPS its return address and goes to fren_miss (A = $FF, Cy = 1), so the
; caller's own caller gets that answer; nothing else may be on the stack.
mnt_find:
                push    ix
                pop     de
                call    fat_mount
                jr      c, mf_miss
                call    ff_ix               ; the 8.3 name at IX+1
                ret     nc
mf_miss:
                pop     af                  ; (A and the flags are fren_miss's)
                jp      fren_miss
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
; hkd_num -- FRMQNT ($542F, through CALBAS) at HL: the value as an integer in DE (-32768..65535, a fraction
; truncated; Overflow past it, Type mismatch for a string), HL past the expression. DSKI$ / DSKO$ convert both
; arguments this way on the CF-3300: 7.9 reads sector 7, 1E4 and 40000 are sectors, 70000 is Overflow.
; Evidence: evidence/dskiarg/ref.out.
hkd_num:
                ld      ix, $542F
                jp      hkd_calbas
; setrnd_body: BDOS $24 SETRND ($50C8's body; $F37D's through bb_setrnd). Measured as a black box on three disk systems
; (the CF-3300, the VG-8020 + NMS 1200, the NMS 8250 (MSX2)) through $F37D and, on the CF-3300, through MSX-DOS's $0005 too:
; RR := 1 + (RS >> 1) x 65536: r0 = 1, r1 = 0, r2..r3 = RS / 2 (only RS's low byte counts, r3 = 0), whatever EX (+12),
; CR (+32), +13, +24 or the previous RR, and after any sequential reads. It does not compute the current record (the
; CP/M rule).
; Entry DE = the FCB (the kernel's copy). Exit as the CF-3300's at its return address, under both Microsoft's and
; zerobas-dos's MSXDOS.SYS: A as it came in (the $25 a program sees under Microsoft's is its dispatcher's A), F 0,
; BC 2, DE 0, HL 1, IX and IY kept; $F306 left as it is (a DOS that finds it still set returns HL := B, A).
; Evidence: evidence/setrnd_probe.py, evidence/SETRND_exit.out.
setrnd_body:
                push    af                  ; the entry A
                ; r2 = RS's low byte / 2 and r3 = 0, not the 16-bit RS / 2: on the CF-3300 RS = $0181 / $0200 / $0400 / $1234 / $FFFF give
                ; r2 = $40 / 0 / 0 / $1A / $7F and r3 = 0 every time.
                ; Evidence: evidence/setrnd_rs_probe.py.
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

; --- hk_dskf: DSKF's body, run in the disk ROM ------------------------------
; Contract and errors: disk/docs/hooks/H.DSKF.md. The refusal boundary is `drive <= 2`, measured on the CF-3300 (oracle).
;
; The count is the kernel's GETALLOC (getalloc_body, fcf_count over the image the mount just loaded), so DSKF never
; leaves the slot.
; Evidence: evidence/kwt3_dskfchk.py.
hk_dskf:
                ; MS-BASIC's convention on any BASIC: the drive comes evaluated in DAC+2 (VALTYP 2; measured on the VG-8020), the
                ; count goes back there, errors through ERROR.
                ; Evidence: evidence/AE_fbhook1.out.
                ei                          ; the hook arrives DI (CALSLT); the FAT walk below reads sectors
                ld      de, (FAC + 2)       ; DAC+2: the drive
                ; A byte first, then a drive: on the CF-3300 `DSKF(-1)` / `DSKF(256)` are 5 and `DSKF(9)` is 62 (measured).
                ; Evidence: evidence/t6enum_b3.out.
                call    hkd_drv             ; 5 not a byte, 62 no such drive; dsel_bdos prompts for B: (2)
                ; The count is the kernel's GETALLOC, as the CF-3300's DSKF enters GETALLOC (evidence/AE_basdup.out):
                ; HL = the free clusters, 0 when the disk cannot be read: then the mount's error, as both
                ; references (69 on an unformatted disk; evidence/AE_zerodisk.out).
                xor     a
                ld      (DISKOP_ERR), a     ; only this mount's failure counts
                call    getalloc_body
                ld      a, (DISKOP_ERR)
                or      a
                jp      nz, hk_err_exit
                ld      (FAC + 2), hl       ; the answer: an integer in DAC+2
                ld      a, 2
dskf_fac:
                ld      (FACTYP), a         ; VALTYP 2 (ms_cv: A's type)
                jp      hk_fn_exit

; hkd_frestr -- FRESTR ($67D0): HL = the string's descriptor, its temporary freed; interrupts on after.
hkd_frestr:
                ld      ix, $67D0
                jp      hkd_calbas
; dw_con -- a device write: the DTA's first BC bytes (0: 65536), up to a ^Z, each to dw_char (the screen, or
; the printer for PRN / LST). Each byte comes through P1_BLIT, so a DTA in page 1 is the RAM's. Trashes AF,
; BC, DE, HL.
dw_con:
                ld      hl, (DOS_DTAPTR)
dwc_lp:
                push    bc
                ld      de, P1_DEST
                ld      bc, 1
                call    P1_BLIT             ; P1_DEST := (HL), HL + 1
                ld      a, (P1_DEST)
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
dwc_end:
                pop     bc
                ret
; set_first -- the row's DOUT_FIRST := FAT_FIRSTCLUS (HL = it on return). Shared by hk_frnd and hk_fapp.
set_first:
                ld      hl, (FAT_FIRSTCLUS)
set_hl_first:                               ; (dk_clus: HL = FWR_FIRST)
                ld      (ix+DOUT_FIRST), l
                ld      (ix+DOUT_FIRST+1), h
                ret

; ms_bins -- H.BINS, SAVE tokenised. Contract: disk/docs/hooks/H.BINS.md. The file is $FF, then the text from
; TXTTAB up to VARTAB (its $0000 end link included): two WRBLKs, as the CF-3300's. On a full disk the marker's
; write has stamped a 1-byte file, as the CF-3300's (evidence/AE_diskfullstamp.out). HL kept.
ms_bins:
                ei
                push    hl
                call    ms_rowp
                ld      a,$FF               ; the tokenised file's marker
                call    dout_put
                call    wr_head             ; the marker alone, one WRBLK
                ld      de,(TXTTAB)
                ld      hl,(VARTAB)
                or      a
                sbc     hl,de
                call    wr_blk              ; the text, one WRBLK straight from TXTTAB
                call    msc_ent
                call    ms_close
                pop     hl
                jp      ms_iy2              ; BASIC's return word: past its own code for a device it lacks
; dskio_verify -- with VERIFY on (VERIFY_F), read the sector just written back and hand its
; result to the write, as the CF-3300 does (9 READs to 9 WRITEs measured; the count is what
; matters, not the order). The data lands in this ROM's own page, so the stores are dropped.
; Unmeasured: the CF-3300's answer when the read-back fails (here: that read's error).
; CLEAN-ROOM: the published VERIFY function, the FDC's command register watched; no stock routine read.
; in: HL = the buffer + 512 (fdc_write_phys's). out: Cy / A = the read's result; HL kept.
dskio_verify:
                ld      a, (VERIFY_F)
                or      a
                ret     z               ; off: Cy = 0
                push    hl
                ld      hl, (FDC_DEST)
                push    hl
                ld      hl, $4000           ; into this ROM: the bytes are dropped
                ld      (FDC_DEST), hl
                ld      iy, FDC_STATUS      ; from this ROM, whatever the write used
                ld      hl, (FDC_LSEC)
                call    lsec_chs        ; C / D / E for this sector again
                call    fdc_read_phys
                pop     hl
                ld      (FDC_DEST), hl
                pop     hl
                ret

; ff_slot -- fat_find's free-slot note: the first $E5 or $00 entry its walk passes goes to FWR_DIRSEC /
; FWR_DIROFF (slot_rec), so FMAKE writes its entry there without a second walk, as both references
; (evidence/AE_dirkeepdos.out, DKM). A found entry overwrites it (ff_found). HL = the entry; AF, BC and HL
; kept, DE clobbered.
ff_slot:
                push    af
                ld      de, (FWR_DIRSEC)
                ld      a, d
                or      e
                call    z, slot_rec
                pop     af
                ret
; ff_resume -- fat_find's walk continued past the entry it found (HL = it; FWR_DIROFF its offset, ff_found's
; slot_rec; FAT_DIRSEC / FAT_DIRREM / FAT_NAMEPTR as it left them): the next match, as fat_find answers. B, the
; entries left in the sector, is rebuilt from the offset (ff_found's copy4 leaves BC = 0). FDEL's walk.
ff_resume:
                push    hl
                ld      hl, (FWR_DIROFF)
                add     hl, hl
                add     hl, hl
                add     hl, hl              ; H = the offset / 32, the entry's index in the sector
                ld      a, 16
                sub     h
                ld      b, a                ; B = the entries from it to the sector's end
                pop     hl
                push    bc
                push    hl
                jp      ff_skip
                ds      $4E4B - $, $00  ; the $4E4B kernel veneer
                ret                     ; $4E4B: a COMMAND.COM-load kernel entry, no body: returns at once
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
; rh_init: INIT (disk/init.asm's init_p2): no WRSEQ sector held. Keeps A (INIT's 0 is still needed after
; the call). After FMT_BOOTLEN: not part of the boot template.
rh_init:
                ld      hl, DBUF_HELD
                ld      (hl), 0
                ret
; dpb_boot_b: INIT, right after drive A's GETDPB: drive B's DPB at $F1AA from the same mount -- the
; CF-3300 has both DPBs built at boot (dpbb_probe.py: B = A's fields, +0 = 1). One physical drive, so B
; starts as the disk A just read. Out: DSK_CURDRV = 0 again (A holds the drive).
dpb_boot_b:
                ld      a, 1
                ld      (DSK_CURDRV), a
                call    dpb_mnt             ; dpb_ptr -> $F1AA, +0 = 1, the encoding; A = 0 back
                ld      (DSK_CURDRV), a
                ret
; dbt_clr: the data buffer's tag := nothing ($FFxx: no logical sector reaches it), unless a sector is held there
; (DBUF_HELD 1: a read into the buffer writes it first, dbuf_chk). The tag names the sector SECTOR_BUF holds for
; fat_read_file_sector (RDBLK, SEQREAD, LOAD's last sector): called by dskio at every transfer, and by bb_mark,
; which overwrites SECTOR_BUF with the BASIC-entry trampoline. Trashes AF.
dbt_clr:
                ld      a, (DBUF_HELD)
                dec     a
                ret     z
                ld      a, $FF
                ld      (DBUF_TAG + 1), a
                ret
; hr_rdmain: reached only by its two `call`s in hk_rdmain's caller.
hr_rdmain:
                ld      a, (EXPTBL)         ; the main ROM's slot (MSX2 TH: EXPTBL's first byte)
                jp      RDSLT
; bsv_put -- BSAVE's byte A to the file (dout_put), HL and BC kept (disk/kernel-binio.asm).
bsv_put:
                push    hl
                push    bc
                call    dout_put
                pop     bc
                pop     hl
                ret
; f365_iord_tmpl -- body for the fixed disk-work-area slot-read stub at $F365. Reads the PPI primary-slot-select
; register (port $A8) and returns; the disk-ROM work area's own per-char output loop CALLs this fixed address
; (observed black-box: reader PC = $F365 itself, an executed 2-instruction stub; docs/tier2-m15-spec.md §7.2).
; Installed at the FIXED address $F365 (the kernel calls it by that absolute address, like WA_JMPTAB) by
; install_f365.
; CLEAN-ROOM: IN A,(n) reading port $A8 is the documented i8255 PPI primary-slot-
; select register (MSX2 TH ch.2 / i8255 PPI datasheet, docs/allowed-sources.md class
; A) -- our own encoding of a public 2-instruction sequence, not read from the ROM.
;   in: - ; out: A = primary-slot register; other registers preserved
f365_iord_tmpl:
                in      a, ($A8)
                ret
f365_iord_end:
                ds      $4EDE - $, $00  ; pad to the $4EDE kernel veneer
                ret                     ; $4EDE: a COMMAND.COM-load kernel entry, no body: returns at once
; --- more BDOS functions for $F37D (oracle; MSX2 TH BDOS table)
; A boot loader running in the boot code's environment (page 1 = this ROM) calls these too: ROBOCOP
; calls $09, $1A, $11, $0F, $27 and runs on the CF-3300 (evidence/bootpath_robocop_bdos.out).
; SFIRST / SNEXT are the kernel's own root walk, which fills the DTA through the work-area cell $F23D --
; the cell the CF-3300's own SETDTA writes from BASIC (evidence/bdos_dtacell.out: $D100), so SETDTA
; sets it too. STROUT is the resident '$'-string printer. Anything else: A = $FF.
bdos_setdta_body:
                ld      (BDOS_DTA), de
                jp      setdta_cache_body   ; ($F23D) := DE; ret
; --- a disk's geometry comes from its media ID, not its BPB (oracle) ---
; Both references (the CF-3300; the VG-8020 + NMS 1200) read a disk whose boot
; sector BPB is damaged or ALL ZERO, and lose one whose FAT starts with another
; media ID than the layout's (evidence/bpbrule_probe.py). The geometry is the
; standard format of the media ID in the FAT's first byte -- logical sector 1,
; the format's single reserved sector before it -- and the BPB is not read.
; A first byte that is no media ID ($00 on an unformatted disk) fails the mount
; after that one read, good BPB or not: Disk I/O error on both references
; (evidence/AE_zerodisk.out).
; fat_geom_read -- fat_mount's read: logical sector 1 into FAT_MBUF and its
; format's BPB fields over it. Out: CF = 1 on a read error or no media ID
; (DISKOP_ERR set, as a DSKIO "other error").
; The drive is selected by mnt_keep, which runs first: the swap prompt must come before the skip's
; test (a swap invalidates the image).
fat_geom_read:
                ld      de, 1               ; logical sector 1: the FAT, media ID first
                call    rd_mbuf             ; the mount's sectors go to FAT_MBUF, not over file data
                ret     c
                call    fat_media
                jp      c, fgr_bad
                ld      a, (FAT_MBUF)       ; DSKIO seats by this media ID
                ld      (DSK_MEDIA), a      ; CF = 0 (fat_media's)
                ret
; rd_mbuf: read logical sector DE into FAT_MBUF (fat_geom_read's sector).
rd_mbuf:
                jp      rs_mbuf
; write_sector -- one sector from HL to logical sector DE of drive A. 📍 D-DISKROOM (2026-11-25): moved here from
; the $5E10..$5FE5 region (disk/kernel.asm), which needed the bytes for bt_keep's HIMEM reset; 10 B -> 8 B.
write_sector:
                jp      fatprim_write_sector    ; drive 0, Cy = 1 (write), BC = $0100 (media 0: the mounted disk's),
                                                ; then dskio_calslt: DISKVE's handler on an error, the code in DISKOP_ERR
; fat_media -- in: FAT_MBUF = logical sector 1. A media ID $F8..$FF there: its
; format's fields written over FAT_MBUF + 11 .. + 23 in the BPB's own layout (so
; fat_mount and getdpb read them as before), CF = 0. Otherwise CF = 1 and nothing
; written.
; Trashes AF, BC, DE, HL.
fat_media:
                call    dtag_clr            ; the BPB fields may be written over FAT_MBUF
                ld      a, (FAT_MBUF)
                ld      hl, FAT_MBUF + 11
                sub     $F8
                ret     c                   ; not a media ID
fmd_idx:                                    ; A = the index, HL = the BPB's +11 (dskfmt_body)
                ld      c, a
                add     a, a
                add     a, a
                add     a, c                ; A = 5 * index
                add     a, low fmd_tab
                ld      e, a
                adc     a, high fmd_tab
                sub     e
                ld      d, a                ; DE = the format's entry
                call    fmd_02c             ; +11 $0200 bytes per sector, +13 sectors per cluster
                ld      (hl), 1
                inc     hl                  ; +14 reserved sectors, 1
                call    fmd_02c             ; +15 0 (its high byte), +16 FATs 2, +17 root entries
                ld      (hl), 0
                inc     hl                  ; +18 root entries' high byte
                call    fmd_copy
                call    fmd_copy            ; +19 total sectors
                ld      a, c
                add     a, $F8
                ld      (hl), a             ; +21 the media ID
                inc     hl
                call    fmd_copy            ; +22 sectors per FAT
                ld      (hl), 0             ; +23
                ret                         ; CF = 0: nothing after the `sub $F8` sets it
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
; --- MSX-DOS-1 kernel SFIRST/SNEXT dir-search entries: $4FB8/$5006 -------
; The relocated kernel CALLs these two page-1 entries while processing BDOS SFIRST ($11) / SNEXT
; ($12), to walk the root directory for entries matching the search FCB's 8.3 pattern. Black-box
; entry contract (docs/tier2-m19-spec.md §2): DE -> the kernel's search-FCB copy (drive byte +
; 11-byte 8.3 pattern, ?=$3F wildcard); the runtime DTA base is in the work-area cell $F23D (the
; kernel's current-DTA pointer, set via SETDTA before the search). Bodies: sfirst_body /
; snext_body / dirscan_match, our own fat_mount/fat_find root-dir walk + the published contract.
; fcb_rec: HL = the FCB's current record R = EX * 128 + CR (IX = the FCB; CR is 0..127). Used by
; srd_pos and wrseq_rd's write-back. Clobbers A.
fcb_rec:
                ld      h, (ix+12)          ; EX
                ld      a, (ix+32)          ; CR (bit 7 clear)
                add     a, a
                srl     h                   ; H = EX >> 1, CF = EX bit 0
                rra
                ld      l, a                ; HL = EX * 128 + CR
                ret
; co_ctl: a key typed while OUTPUT runs, as the references. conout_not_dispatch calls it before each character.
; First, on every host, a waiting key is taken into an empty hold (const_body), as any console output does on the
; references (evidence/XBCON2_run2.out). Then, under MSX-DOS (DISKVE's high byte non-zero), the held key is looked at,
; as the CF-3300 (evidence/ctlout_probe.py, AE_ctlout1.out / AE_ctlout2.out; STROUT and TYPE alike): ^C is taken and
; the command aborts as the line input's ^C does (cc_break); ^S is taken and the next key waited for and eaten -- a
; ^C there aborts too; any other key stays held for the next input call (type-ahead: `A>x` on the CF-3300). Echoes
; of a key just read never get here (conout_echo, below): the CF-3300 stores a ^S typed at the prompt. DIRIO ($06)
; never gets here either (conout_body branches it off first). BC / DE / HL kept; AF clobbered (the caller's AF is on
; the stack). The tail is co_ctl2.
co_ctl:
                push    hl
                call    const_body          ; a waiting key into an empty hold (every host, every output); Z iff none
                jr      z, co_out
                ld      a, (DISKVE + 1)
                or      a
                jr      z, co_out           ; BASIC: no ^C / ^S check
                ld      a, (HOLD_K)         ; the key (the next input call serves it)
; co_ctl2: co_ctl's tail. A = the pending key, HL pushed.
co_ctl2:
                cp      $13
                jp      nz, co_c            ; not ^S
                push    bc
                call    innoe_hold          ; take the ^S (CHGET, the BIOS paged in)
                call    innoe_hold          ; wait for the next key; it is eaten
                pop     bc
                cp      $03
                jp      z, co_brk           ; ^S then ^C: abort
co_out:
                pop     hl
                ret
; bb_echo -- bb_conout (disk/fat.asm) without the console checks (conout_echo, runtime.asm): CONIN's echo, $F37D's DIRIO output.
bb_echo:
                call    conout_echo
                ld      a, e
                ret
; conout_echo -- conout_body for an ECHO of a key just read (BUFIN's echo and its CR, CONIN's, CON read as a file,
; the disk-error answer's CR LF): the waiting key is taken into the hold as for any output, but a pending ^C / ^S
; is not acted on -- the CF-3300 stores a ^S typed at the prompt (evidence/AE_bufinctl_keys.out). Every other
; output makes co_ctl's checks. E = the character; as conout_body (A := E; a TAB answers 0).
conout_echo:
                push    af
                call    const_body          ; a waiting key into an empty hold
                jp      cnd_echo            ; conout_not_dispatch past co_ctl (runtime.asm)
; hl_cur_isdata / hl_isdata: NC iff HL (FAT_CURCLUS) is a data cluster, 2 .. $0FF7: one unsigned add for both
; bounds. Out: HL = cluster - 2 - $0FF6, DE = -$0FF6. Shared by wroe_incluster, wf_walk and frs_head (basic/
; fat-prim-body.inc).
hl_cur_isdata:
                ld      hl, (FAT_CURCLUS)
hl_isdata:
                dec     hl
                dec     hl
                ld      de, -$0FF6
                add     hl, de
                ret
dxe_bad:
                pop     af
                ld      a, 12
                scf
                ret
; clk_mode -- the clock chip's mode register := A: its register block, bit 3 = the clock runs. All registers kept
; but A = A.
clk_mode:
                push    af
                ld      a, 13
                jp      clk_wr_a
                ds      $4FB8 - $, $00  ; pinned: SFIRST entry
sfirst:
                jp      sfirst_body     ; find the first matching dir entry
; br5: br2's shared tail. br_go / br_frame put the BIOS into page 0, then [target][frame][caller's
; $A8][caller's return], every register the caller's. BR_TGT / BR_FRM / BR_HL / BR_CFOP are read before
; the target runs; the BIOS's CALLF returns through BR_CFOP + 3.
br5_tmpl:
br_go_tmpl:
                ld      (BR_TGT), hl
                ld      hl, BR_BACK
br_frame_tmpl:                              ; HL = the frame; stack [HL][return]
                di
                ld      (BR_FRM), hl
                pop     hl
                push    af
                push    bc
                push    de
                push    hl
                call    BR_MAININ
                pop     hl
                pop     de
                pop     bc
                pop     af
                ld      (BR_HL), hl
                ld      hl, (PG_SV_A8 - 1)  ; H = the caller's $A8
                push    hl
                ld      hl, (BR_FRM)
                push    hl
                ld      hl, (BR_TGT)
                push    hl
                ld      hl, (BR_HL)
                ret                         ; -> the BIOS entry
br_tgt_tmpl:    dw      0
br_frm_tmpl:    dw      0
br_hl_tmpl:     dw      0
br_cfop_tmpl:   db      0, 0, 0
                jp      BR_BACK
br5_end:
; bd_step7 / bd_nosig: a disk in the drive that did not start MSX-DOS: its boot code returned from
; step 7 (a data disk's `RET NC` / `RET` stub), or it carries no boot signature. Both references then
; ask the date before BASIC (the CF-3300 `Enter date ( - - ):`, the VG-8020 + NMS 1200
; `Enter date (M-D-Y):`; evidence/stepret_plain_cf.out, evidence/stepret_plain_nms.out), and the
; CF-3300 for an all-zero image too. boot_date skips a disk with an AUTOEXEC.BAS, as both references
; do, and returns with interrupts masked.
; references do) and returns with interrupts masked.
bd_step7:
                call    boot_date
                ei
                ret                     ; -> the BIOS boot scan -> BASIC
; wrblk_mul_rr_rs: its contract is at wmr_core.
; Evidence: evidence/seqmix_run3.out.
wrblk_mul_rr_rs:
                call    wmr_core
                call    dtag_clr            ; the product goes over FAT_MBUF's tail
                ld      (WRBLK_MULACC), hl
                ld      (WRBLK_MULACC + 2), de
                ret
bsw_err:                                    ; BDOS SEQWRITE's failure (kernel-dirsearch.asm): A = $FF
                ld      a, $FF
                ret
                ds      $5006 - $, $00  ; pinned: SNEXT entry
snext:
                jp      snext_body      ; find the next matching dir entry
; --- MSX-DOS-1 kernel FSIZE entry: $501E (disk/docs/bdos/FSIZE.md, Kernel entry) ---
; The relocated kernel CALLs this page-1 entry while processing BDOS FSIZE ($23) (same dispatcher
; class as $4788/$4793: DE=$DA40 kernel FCB copy, A=$25/B=$00/C=$00, ret=$D88A; tier2-m28-blockrandom-spec.md
; §3.1/§3.2). A 3-byte `jp fsize_body` wires it. Body = fsize_body: GET FILE SIZE (fat_mount +
; fat_find, ceil(size/128) -> copy+33..35).
; fmt_buf: HL := IX + FMT_BUF.
fmt_buf:
                push    ix
                pop     hl
                ld      bc, FMT_BUF
                add     hl, bc
                ret
; cur_set -- a swap's first act: the held sector and a dirty FAT image written while the old diskette is still
; the drive's (img_inval), the image dropped (the other disk's FAT is not the image's), then DSK_CURDRV := A.
; The CF-3300 writes the cell after its writes: a two-disk COPY whose pass ends mid-sector keeps that sector
; on the destination's diskette (evidence/AE_copyab2_twodisks.out). In: HL = DSK_CURDRV. Keeps A, HL.
cur_set:
                push    af
                call    img_inval           ; (A, F only)
                pop     af
                ld      (hl),a
                ret
                ds      $501E - $, $00  ; pinned: FSIZE entry
k_501E:
                jp      fsize_body      ; $501E: BDOS $23 FSIZE canonical entry
; --- MSX-DOS-1 kernel LOGIN entry: $504E (disk/docs/bdos/LOGIN.md, Kernel entry) ---
; The relocated kernel CALLs this page-1 entry while processing BDOS LOGIN ($18), for the
; online-drive bitmap. Body = login_body.
; CLEAN-ROOM: published LOGIN online-drive-bitmap contract (map.grauw.nl) +
; our own DRVCNT cell; no stock routine internals decoded.
hdl_oom:                                    ; the file does not fit
                ld      a,7                 ; Out of memory
                jp      hk_err_exit
; fac_mag -- HL = |FAC| TRUNCATED toward zero, for a FLOAT FAC (FACTYP 4 / 8);
; CF = 1 when the magnitude passes 65535. hk_mki's range: fac_mag32's value with
; its high word required to be 0. Clobbers A, BC, DE, BC', DE', HL'.
fac_mag:
                call    fac_mag32
                ret     c
                ld      a,d
                or      e
                ret     z                   ; CF = 0 (or's)
                scf
                ret
; mpd_scan -- a name without a drive prefix: no `:` in it is a disk name on the default drive. HL = the
; name, E = its length; HL, DE and BC kept.
mpd_scan:
                ld      a,e
                or      a
                ret     z
                push    hl
                push    bc
                ld      b,e
mps_lp:
                ld      a,(hl)
                inc     hl
                cp      ':'
                jr      z,mps_no
                djnz    mps_lp              ; (NZ out of the loop: the last `cp`)
mps_no:
                pop     bc
                pop     hl
                ret     z                   ; a `:`: A = it, Z
                xor     a                   ; the default drive
                jp      mpd_div
; msr_have -- A = B, Z when it is 0: a tail of disk/kernel-chanrand.asm's record read.
msr_have:
                ld      a,b
                or      a
                ret

; dcg_end -- dskchg_body's answer.
dcg_end:
                jp      c, dc_unk           ; "unknown": the DPB refreshed, B = 0
                ld      a, (DSK_CURDRV)     ; A = the drive, as both references; Cy = 0
                ret
                ds      $504E - $, $00  ; pinned: LOGIN entry
k_504E:
                jp      login_body      ; $504E: BDOS $18 LOGIN canonical entry
; --- MSX-DOS-1 kernel SETDTA-time entry: $5058 (M19) --------------------------
; The relocated kernel CALLs this page-1 entry while processing BDOS SETDTA ($1A), to cache the new
; DTA pointer (entry DE) in the disk work area. The CF-3300 stores it at the fixed cell $F23D (on it
; $F23D=$D403 for DIR, and SFIRST reads it), so SFIRST/SNEXT (which read DOS_DTAPTR=$F23D) target the
; real runtime DTA (black-box callseq/capture/callwatch). Body =
; setdta_cache_body (free tail). CLEAN-ROOM: our own DE->$F23D store + the observed
; entry-register / write-target contract; no stock routine internals decoded.
; a0_ix -- IX = FCB #0 (dout_slot0), channel #0's FCB (ASCII LOAD / MERGE / SAVE ,A).
; Clobbers A, DE, HL.
a0_ix:
                call    dout_slot0
                push    hl
                pop     ix
                ret
                ds      $5058 - $, $00  ; pinned: SETDTA-cache entry
setdta_cache:
                jp      setdta_cache_body ; ($F23D) := DE (the runtime DTA)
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
                jp      getalloc_body   ; FAT free-cluster scan
; --- MSX-DOS-1 kernel DSKRST entry: $509F (disk/docs/bdos/DSKRST.md, Kernel entry) ---
; The relocated kernel CALLs this page-1 entry while processing BDOS DSKRST ($0D), to flush/reset the
; disk work area. k_509F sets the DTA to $0080 and runs into $50A9 (w50a9_stub), as the CF-3300's
; DSKRST does: $50A9's write-back and register answer are DSKRST's too.
DK_FCB_DRV      equ     DISK_FCB_NAME - 1   ; DISK_FCB+0 (basic/sysvars.inc DISK_FCB_DRV) (1 B)
; drv_sel -- the DSKIO, DSKCHG and DSKFMT entries' drive: A = 0 A:, 1 B:, with the caller's AF on the stack. One the
; machine does not have ends the caller: AF dropped, A 12, Cy, B as it is, nothing read or written. The one the drive
; does not hold gets the swap prompt first. Out: Cy = 1 after a swap. BC, DE, HL, IX kept.
; Evidence: evidence/AE_xdrvb.out, evidence/phydrv.out.
drv_sel:
                push    hl
                ld      hl, DRVCNT
                cp      (hl)
                pop     hl
                inc     a                   ; (Cy kept) the drive code
                jp      c, dsel_keep
                pop     af                  ; the call in the entry
                jp      dxe_bad             ; its AF dropped; back to the entry's caller
; dio_drv -- the DSKIO entry (dskio_phy): the drive, then dskio_ext with its registers.
dio_drv:
                push    af                  ; Cy = the direction
                call    drv_sel
                pop     af
                jp      dskio_ext
; kf_wait -- key_fresh's end: KILBUF, then the next key typed.
kf_wait:
                call    bios_in
                call    $0156               ; KILBUF
                jp      dirio_chget
; dsl_say -- the swap prompt's text (dsel_bdos). CR LF first, at column 1
; too: the CF-3300's blank row. fmt_pr prints from BASIC and from MSX-DOS alike.
;   in   A = the new drive, 0 / 1. Keeps IX.
dsl_say:
                push    af
                ld      hl,dsl_text_1
                call    fmt_pr
                pop     af
                add     a,'A'
                call    fmt_echo            ; the drive letter
                ld      hl,dsl_text_2
                jp      fmt_pr              ; ":" CR LF "and strike a key when ready"
hkf_io:
                ld      a,2
                ld      (FILES_HIT),a       ; hkn_done raises the pending disk code
                ret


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
; dpb_mnt: fat_mount's success tail: the drive number at +0, the encoding from +1 (dpb_fill), then
; A = 0 / Cy = 0 as fat_mount always returned. Trashes BC, DE, HL.
dpb_mnt:
                call    dpb_ptr
                ld      (hl), a             ; +0 = the drive (0 / 1)
                inc     hl
                call    dpb_fill
                xor     a
                ret
                ds      $50D5 - $, $00  ; pinned: SELDSK entry
seldsk_drv:
                jp      seldsk_set      ; A = ($F347) drive count
; bios_in (disk/runtime.asm's console code calls it; here for room) -- the console bodies' way into the main BIOS: BC, DE and HL saved on the stack under the
; caller's return address (dirioin_done and cec_done take them back: pop bc / de / hl), interrupts off,
; the main ROM paged into page 0. Clobbers A..L. The stack is as deep as the inline push / push /
; push / call it replaces: four words while br_mainin_tmpl runs.
bios_in:
                ex      (sp), hl            ; HL = the return address, the caller's HL in its place
                push    de
                push    bc
                push    hl                  ; br_mainin_tmpl returns to the caller
                di
                jp      br_mainin_tmpl

                ds      $50E0 - $, $00  ; pinned: CONIN line-routine entry
conin:
                jp      conin_line_body ; buffered-line CHGET loop

; msn_app -- APPEND's resume point. The FCB resumes at the last whole record: random record = the size
; rounded down to 256, and that record's bytes are re-loaded into the block. A size that is a whole number
; of records re-loads the last record entire at position 0, its offset one record back, so the next bytes
; overwrite it from its start. A trailing Ctrl-Z is stepped back onto, so the next byte overwrites it
; ("first\r\n\x1a" + APPEND "second" -> "first\r\nsecond\r\n\x1a"). The size field keeps the file's
; size (LOF). IX = the row, the file found (FAT_FIRSTCLUS / FAT_FILESIZE). Raises on a read failure.
; Evidence: evidence/AE_bfiles_u2.out, disk/docs/hooks/H.NULO.md (+6 = $28 for a 41 B file).
msn_app:
                call    set_first           ; the row's first cluster
                ld      hl,(FAT_FILESIZE)
                ld      a,(FAT_FILESIZE+2)
                ld      (ix+16),l
                ld      (ix+17),h
                ld      (ix+18),a           ; the size, 24 bits (a file may pass 64 KB)
                ld      e,a
                or      h
                or      l
                ret     z                   ; empty: nothing to resume
                ld      b,l                 ; B = bytes into the last record
                ld      l,0
                ld      a,b
                or      a
                jr      nz,mna_rr
                ld      a,h                 ; a whole last record: re-load it all
                or      a
                jr      nz,mna_dech
                dec     e
mna_dech:
                dec     h
mna_rr:
                call    set_rr              ; the random record: that record's start
                ld      (ix+35),e
                push    bc                  ; [B = the count, 0 = 256]
                ld      l,h
                ld      h,e
                call    hl_shr1             ; HL = the record's sector in the file
                call    spc_a
                dec     a
                and     l
                ld      (FWR_SECIDX),a      ; its sector in the cluster (a power-of-two count)
                call    spc_div             ; HL = its cluster's index in the chain
                ld      (ix+30),l
                ld      (ix+31),h
                ld      b,h
                ld      c,l
                ld      hl,(FAT_FIRSTCLUS)  ; = the row's DOUT_FIRST (set_first above)
mna_walk:
                ld      a,b
                or      c
                jr      z,mna_there
                call    fat_next_cluster    ; HL = the next cluster (BC kept)
                dec     bc
                jr      mna_walk
mna_there:
                call    set_c28
                ld      (FWR_CLUS),hl
                call    dout_secread        ; FAT_DBUF = the record's sector
                pop     bc
                jp      c,hkd_chk
                ld      hl,FAT_DBUF
                bit     0,(ix+34)           ; the sector's second half?
                jr      z,mna_src
                inc     h
mna_src:
                push    hl
                call    rnd_rec             ; dout_pos +3
                ex      de,hl               ; DE = the record
                pop     hl                  ; HL = its bytes on disk
                ld      c,b
                ld      b,0
                dec     c                   ; BC = B, or 256
                inc     bc                  ; for B = 0 (C $FF + 1 carries into B)
                push    bc
                ldir
                pop     bc
                dec     de
                ld      a,(de)              ; the last byte
                cp      $1A
                jr      nz,mna_pos
                dec     bc                  ; a Ctrl-Z: the next byte goes ON it
mna_pos:
                call    dout_pos
                ld      (hl),c              ; the position in the record (0 for a whole one)
                ret

; dout_part -- the FCB at IX's partial last record, if any, to the disk (dout_write; a failure raises).
dout_part:
                call    dout_pos
                ld      a,(hl)
                or      a
                ret     z                   ; the record ended exactly: nothing partial
                ld      l,a
                ld      h,0
                jp      dout_write
; ms_eof -- H.EOF. Contract: disk/docs/hooks/H.EOF.md. The integer goes through MAKINT ($2F99), as the NMS 1200's.
; ms_loc / ms_lof -- H.LOC / H.LOF. Contract: disk/docs/hooks/H.LOC.md, H.LOF.md. LOF reads the FCB's size
; (+16..19), LOC its random record (+33..35).
ms_eof:
                ei                          ; a refill is sector I/O
                ld      a,(hl)
                dec     a
                push    af                  ; [Z: an input file]
                call    ms_row
                pop     af
                call    z,din_peek          ; CF = the end
                sbc     a,a
                ld      l,a
                ld      h,a
                call    $2F99               ; MAKINT: DAC := HL, VALTYP 2
                jr      ms_iy2
                ds      $5183 - $, $00  ; entry at $5183
; k_5183 -- the kernel's CR LF entry: prints CR, then LF, through CONOUT. MSX-DOS's disk-error handler
; calls it straight after the answer key's echo, so the answer ends its row. Out: A = 10, F = $44
; (Z, P/V), as the CF-3300 leaves them; BC, DE, HL, IX, IY kept. Contract: disk/docs/fixed/5183.md.
; Evidence: evidence/CRLF5183_regs.out.
k_5183:
                push    de
                ld      de, $0A0D           ; E = CR, then D = LF
                call    conout_echo         ; the answer's echo ends: no console checks (runtime.asm)
                ld      e, d
                call    conout_echo
                pop     de
                xor     a                   ; F = $44
                ld      a, 10
                ret

ms_loc:
                ld      a,33
                db      $01                 ; ld bc,nn: skips ms_lof's load (BC is dead on this path)
ms_lof:
                ld      a,16
                push    af
                call    ms_row
                pop     af
                push    ix
                pop     hl
                ld      e,a
                ld      d,0
                add     hl,de
                ld      e,(hl)
                inc     hl
                ld      d,(hl)
                inc     hl
                ld      a,(hl)
                inc     hl
                ld      h,(hl)
                ld      l,a
                ex      de,hl               ; DE:HL = the value, all 32 bits (LOC after PUT #1,1E9: 999999999)
                call    u32_dbl
                ld      a,8
                ld      (FACTYP),a
ms_iy2:
                ld      iy,2                ; BASIC's return word
                jp      ch_drop
