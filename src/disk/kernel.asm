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
                call    gate
                jp      nz, g_chg
                ld      b, 1                ; "unchanged", and the refusal's; (dc_unk sets its own)
                push    af
                call    drv_sel
                inc     sp                  ; the entry AF dropped, Cy kept
                inc     sp
                call    nc, dsk_aged
; dskchg_body's answer.
                jp      c, dc_unk           ; "unknown": the DPB refreshed, B = 0
                ld      a, (DSK_CURDRV)     ; A = the drive, as both references; Cy = 0
                ret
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
; hke_pr -- print the 0-ended string at HL through CHPUT; A = 0, HL past the 0.
hke_pr:
                ld      a, (hl)
                inc     hl
                or      a
                ret     z
                call    CHPUT
                jr      hke_pr
; the CALL names stmt_hdl and hk_system compare against (disk/kernel-basent.asm)
fmt_word:       db      "FORMAT",0
hsy_name:       db      "SYSTEM",0          ; (the 0 ends sys_stmt's whole-name compare)
; mnt_find: IX = an FCB: fat_mount, then fat_find its name (+1). Found: returns, HL = the entry, Cy = 0.
; Unreadable or not found: DROPS its return address and goes to fren_miss (A = $FF, Cy = 1), so the
; caller's own caller gets that answer; nothing else may be on the stack.
; fcb_find: the same for the FCB at DE (IX := it, its drive selected).
fcb_find:
                call    fcb_ix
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
                call    err_pend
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
fmt_echo:
                ld      e,a
                jp      conout_emit_e
; hkd_num -- FRMQNT ($542F, through CALBAS) at HL: the value as an integer in DE (-32768..65535, a fraction
; truncated; Overflow past it, Type mismatch for a string), HL past the expression. DSKI$ / DSKO$ convert both
; arguments this way on the CF-3300: 7.9 reads sector 7, 1E4 and 40000 are sectors, 70000 is Overflow.
; Evidence: evidence/dskiarg/ref.out.
hkd_num:
                ld      ix, $542F
                jp      hkd_calbas
; dout_slot0 -- HL = slot 0, 37 B below channel 1's FCB slot: the disk claim + 62 - 37, the
; claim being HIMEM as this ROM set it -- the reserved top (DRVTBL + 1) + the boot's offset, DISK_HIMEM's
; or, with one logical drive (DRVCNT 1: CTRL held at power-on), CTRL_HIMEM's. Clobbers A, DE.
dout_slot0:
                ld      hl, (DRVTBL + 1)
                ld      de, DISK_HIMEM - DOS_RESV_TOP + 62 - 37
                ld      a, (DRVCNT)
                dec     a
                jr      nz, dso_add
                ld      de, CTRL_HIMEM - DOS_RESV_TOP + 62 - 37
dso_add:
                add     hl, de
                ret
; --- install_hook: write one 5-byte CALLF stub into a hook slot ---
; (MSX2 TH §2) The stub is `RST 30H ; slot byte ; addr-lo ; addr-hi ; RET`, as in all 35 hook
; slots of the CF-3300 (oracle; disk/docs/overview/basic-hooks.md).
; in:  HL = hook address (a RAM cell in $FD9A..$FFE7); DE = target address in THIS ROM; hook_a: A = the slot byte
; out: HL advanced past the stub. A = the slot byte (ibh_lp reloads it).
install_hook:
                ld      a, (HOOK_SLOT)      ; this ROM's slot byte
hook_a:
                ld      (hl), $F7           ; +0: RST 30h (CALLF)
                inc     hl
                ld      (hl), a             ; +1: the slot
                inc     hl
                call    st_de_inc           ; +2 / +3: the target
                ld      (hl), $C9           ; +4: RET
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
; fnc_eoc -- HL := cluster HL's link (fat_next_cluster: clobbers A/BC/DE); Cy iff it is $0FF8 or more, the end of
; the chain.
fnc_eoc:
                call    fat_next_cluster
                ld      a, l
                add     a, 8
                ld      a, h
                adc     a, $F0
                ret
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
; rh_init: INIT (disk/init.asm's init_p2), A = 0: no WRSEQ sector held, no MSX-DOS 2 kernel. Keeps A (the 0 is still
; needed after the call). After FMT_BOOTLEN: not part of the boot template.
rh_init:
                ld      (DBUF_HELD), a
                ld      (DOSVER), a
                ret
; dpb_boot_b: INIT, right after drive A's GETDPB: drive B's DPB at $F1AA from the same mount -- the
; CF-3300 has both DPBs built at boot (dpbb_probe.py: B = A's fields, +0 = 1). One physical drive, so B
; starts as the disk A just read. Out: DSK_CURDRV = 0 again (A holds the drive).
dpb_boot_b:
                ld      a, 1
                ld      (DSK_CURDRV), a
                call    dpb_mnt             ; dpb_ptr -> $F1AA, +0 = 1, the encoding
                xor     a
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
; cc_basic -- ^C at a $F37D line input under Disk BASIC: to READYR ($409B), the BASIC ROM's
; published warm start (MSX2 TH ch. 2), in the main ROM's slot (EXPTBL's first byte -- an
; expanded slot 0 too). Never returns: READYR rebuilds the stack and prints the prompt.
cc_basic:
                ld      ix, $409B           ; READYR
                jp      calbak              ; CALSLT, IYh = the main ROM's slot
                ds      $4EDE - $, $00  ; pad to the $4EDE kernel veneer
                ret                     ; $4EDE: a COMMAND.COM-load kernel entry, no body: returns at once
; --- more BDOS functions for $F37D (oracle; MSX2 TH BDOS table)
; A boot loader running in the boot code's environment (page 1 = this ROM) calls these too: ROBOCOP
; calls $09, $1A, $11, $0F, $27 and runs on the CF-3300 (evidence/bootpath_robocop_bdos.out).
; SFIRST / SNEXT are the kernel's own root walk, which fills the DTA through the work-area cell $F23D --
; the cell the CF-3300's own SETDTA writes from BASIC (evidence/bdos_dtacell.out: $D100), so SETDTA
; sets it too. STROUT is the resident '$'-string printer. Anything else: A = $FF.
bdos_setdta_body:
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
                call    rs_mbuf             ; the mount's sectors go to FAT_MBUF, not over file data
                call    dtag_clr            ; no directory sector (flags kept)
                ret     c
                ld      a, (FAT_MBUF)
                cp      $F8
                jp      c, fgr_bad          ; not a media ID
                ld      (DSK_MEDIA), a      ; DSKIO seats by it, dpb_fm fills the DPB from it; CF = 0
                ret
; write_sector -- one sector from HL to logical sector DE of drive A. 📍 D-DISKROOM (2026-11-25): moved here from
; the $5E10..$5FE5 region (disk/kernel.asm), which needed the bytes for bt_keep's HIMEM reset; 10 B -> 8 B.
write_sector:
                jp      fatprim_write_sector    ; drive 0, Cy = 1 (write), BC = $0100 (media 0: the mounted disk's),
                                                ; then dskio_calslt: DISKVE's handler on an error, the code in DISKOP_ERR
; fmd_idx -- the BPB fields of format A, 0 to 7, at HL (the boot sector's +11 .. +23). Trashes AF, BC, DE, HL.
fmd_idx:                                    ; A = the index, HL = the BPB's +11 (dskfmt_body)
                call    fmd_ent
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
; hl_cur_isdata / hl_isdata: NC iff HL (FAT_CURCLUS) can be read, 1 .. $0FF7: one unsigned add for both bounds.
; Cluster 1 is the two sectors in front of the first real one, the end of the directory: the CF-3300, the NMS 8250
; and the HB-F700P read a file that starts there, and some disks hide their start program that way
; (evidence/cluster1_probe.py). Out: HL = cluster - $0FF8, DE = -$0FF7. Shared by wroe_incluster, wf_walk and frs_head (basic/
; fat-prim-body.inc).
hl_isdata:                                  ; HL kept, DE clobbered
                push    hl
                dec     hl
                ld      de, -$0FF7
                add     hl, de
                pop     hl
                ret
; clk_mode -- the clock chip's mode register := A: its register block, bit 3 = the clock runs. All registers kept
; but A = A.
clk_mode:
                push    af
                ld      a, 13
                jp      clk_wr_a
; bget_w -- DE := the word at HL (low first) plus BLOAD's offset; HL += 2.
bget_w:
                ld      e,(hl)
                inc     hl
                ld      d,(hl)
                inc     hl
                push    hl
                ld      hl,(BSV_ARG)
                add     hl,de
                ex      de,hl
                pop     hl
                ret
FAR_PART        defl    5
                include "far.asm"
; dout_secread -- FAT_DBUF := the sector at (FWR_CLUS, FWR_SECIDX). Cy = I/O error. The address
; arithmetic is clus_sec, shared with the random record engine's chain walk (frnd_locate).
dout_secread:
                call    fwr_sec             ; DE = the sector
                jp      rs_dbuf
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
                call    dpb_geo             ; the geometry cells from the DPB, Cy = 0
                jp      snx_go
; ce_col -- conout_emit_e's logical column ($F237) after the char in CONOUT_CHAR, the
; CF-3300's rule (black-box, BDOSXL): printable +1; CR, FF and HOME ($0B) -> 0; BS,
; cursor-left ($1D) and DEL ($7F) -1 (also at 0: $FF, as the CF-3300); every other control
; code (LF, BEL, ESC ...) leaves it. DIRIO's output does not count at all (conout_dirio_out,
; disk/kernel.asm).
; CLEAN-ROOM: the published column cell and black-box readings (BDOSXL's ($F237) per case).
; Entered by conout_emit_e's JP, with its BC / DE / HL on the stack: it pops them and returns
; for it. Out: A = the column.
; Out: A = the column.
; Evidence: evidence/XL2_stock.out.
ce_col:
                ld      hl, $F237
                ld      a, (CONOUT_CHAR)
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
rrnd_eof:
                ld      hl, 1               ; past the end of the file: A = HL = 1, as the CF-3300
                ld      a, l
                jp      rrnd_finish
                ds      $5006 - $, $00  ; pinned: SNEXT entry
snext:
                jr      snext_body      ; find the next matching dir entry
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
; dhl_2 -- DE:HL := 2 x DE:HL, Cy the bit out.
dhl_2:
                add     hl, hl
                rl      e
                rl      d
                ret
ed_esc:                                     ; ESC / ^U (cinl_ctl): un-echo the line, start over
                call    ed_erase1
                jr      nc, ed_esc
                jp      ed_top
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
fw_end:
                pop     hl
                pop     de                  ; DE = how many renamed
                ld      a, d
                or      e                   ; Z: none
                jp      fw_done

                ds      $504E - $, $00  ; pinned: LOGIN entry
k_504E:
                                        ; $504E: BDOS $18 LOGIN canonical entry
                jp      login_body          ; (disk/far.asm)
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
                ld      a, e
                ld      (DK_FCB_DRV), a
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
fw_io:
                ld      hl, 16
                add     hl, sp
                ld      sp, hl
fren_ioerr:
                call    fren_miss           ; clr_f306, Cy = 1 (A $FF, overwritten)
                ld      a, 2                ; generic FDC I/O error (fdc_read_data convention)
                ret
; --- MSX-DOS-1 kernel DSKRST entry: $509F (disk/docs/bdos/DSKRST.md, Kernel entry) ---
; The relocated kernel CALLs this page-1 entry while processing BDOS DSKRST ($0D), to flush/reset the
; disk work area. k_509F sets the DTA to $0080 and runs into $50A9 (w50a9_stub), as the CF-3300's
; DSKRST does: $50A9's write-back and register answer are DSKRST's too.
DK_FCB_DRV      equ     DISK_FCB_NAME - 1   ; DISK_FCB+0 (basic/sysvars.inc DISK_FCB_DRV) (1 B)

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
                jp      dpb_fm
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
