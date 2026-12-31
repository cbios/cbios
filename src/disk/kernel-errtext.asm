; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
; Part of zerobas-disk, included by disk.asm in layout order (build with `pasmo -I disk`).
; The disk error texts, H.RUNC, the RANDOM chain walk and the kernel stub entries.
; CLEAN-ROOM: every constant, address and algorithm here traces to a public source
; or a black-box oracle probe; nothing is derived from disassembly. See zerobas's disk/PROVENANCE.md.

dke_txt:        db      "FAT", 0            ; 60 (the CF-3300's texts, 60..66 / 68..70)
                db      "file mode", 0      ; 61
                db      "drive name", 0     ; 62
                db      "sector number", 0  ; 63
                db      "still open", 0     ; 64
                db      "already exists", 0 ; 65
                db      "full", 0           ; 66
                db      "Too many files", 0 ; 67 (the NMS 1200's text)
                db      "write protected", 0    ; 68
                db      "I/O error", 0      ; 69
                db      "offline", 0        ; 70
                db      "Rename across disk", 0 ; 71 (the NMS 1200's text)
; hrunc_h: the H.RUNC ($FECB) handler INIT claims (hook_tab's H_RUNC row): this ROM's phase 2 and the DOS
; boot, once. The hook goes back to five RETs first (its RST 30h has run already, and the CALLF returns to the
; stub's own RET at $FECF), so later H.RUNC calls find a plain RET and phase 2 never repeats.
; $4022 enters at hr_again.
; Before phase 2 it calls the main ROM's start-up-screen routine and makes the second HIMEM claim.
hrunc_h:
                ld      hl, (STKTOP)
                ld      de, BOOT_STKTOP
                call    stk_move            ; back up: INIT moved it to where the sector buffers are
                ld      hl, $C9C9           ; $FECB..$FECE; $FECF is the stub's own RET:
                ld      (H_RUNC), hl        ; all five RET, as the CF-3300 and the
                ld      (H_RUNC + 2), hl    ; VG-8020 + HBD-F1 leave the hook
                xor     a                   ; the count of disk ROMs is for INIT alone: the next start (BASENT) counts anew,
                ld      (DEVICE), a         ; as the references' H.RUNC (evidence/dos2k_slave_late_220.out)
                ; --- host contract item 4: the start-up-screen routine whose address the host's main ROM keeps
                ; at $7D2F (disk/docs/overview/boot-and-init.md, "H.RUNC"): read the word with RDSLT from the main ROM's slot
                ; (EXPTBL) and CALSLT it there, as the HBD-F1 / NMS 1200 do. It sets up the machine's start-up screen
                ; (TEXT1 on the VG-8020, SCREEN 1 on the Japanese machines) before MSX-DOS starts. RDSLT keeps HL and IX.
                ; Evidence: evidence/AE_dosref_zbcalls.out.
hr_again:
                ld      hl, STARTUP_WORD + 1
                call    hr_rdmain           ; A = the high byte
                ld      ixh, a
                dec     hl
                call    hr_rdmain           ; A = the low byte
                ld      ixl, a
                call    calbak              ; CALSLT in the main ROM's slot (disk/driver.asm)
                ; --- the claims, in the CF-3300's moments (disk/docs/overview/boot-and-init.md, oracle):
                ; H.RUNC claims to DOS_RESV_TOP ($DF93), the HIMEM MSX-DOS runs with; only Disk BASIC's start takes the
                ; last piece, to $DE77 (CTRL held at power-on: the one-drive $E48D). Disk BASIC starts when init_p2
                ; returns; MSX-DOS never returns from it, so the DOS path keeps $DF93. CTRL is the one set_ramad sampled
                ; at INIT, while the key is still down (not after a date prompt), and kept in DRVCNT.
    IF DISK_HIMEM + 62 + 6*37 > $DF93
                db      SIX_FCB_SLOTS_PAST_DOS_RESV_TOP     ; the slots must end at DOS_RESV_TOP, as the CF's
    ENDIF
    IF CTRL_HIMEM + 62 + 5*37 > FAT_IMG                     ; CTRL's slots 1-5 must lie below the image
                db      CTRL_SLOTS_1_5_OVERLAP_THE_FAT_IMAGE
    ENDIF
                call    dos_claim           ; the H.RUNC claim: MSX-DOS runs with it
                call    init_p2             ; MSX-DOS: no return. Otherwise BASIC is next --
                call    dout_slot0          ; the reserved top + the HIMEM offset (DRVCNT: CTRL at set_ramad) + 25
                ld      de, -(62 - 37 + DISK_HIMEM - GETWRK_AREA)
                add     hl, de
                ld      (CLAIM_D), hl       ; $F34B follows BASIC's top: a start program tells by it that CTRL was held
                ld      de, DISK_HIMEM - GETWRK_AREA
                add     hl, de              ; HIMEM
                ; (falls into hrunc_tail; reached only by hook_tab's H_RUNC row, by label.)
; hrunc_tail -- hrunc_h's end. The last claim, then FCB #1's mode := 0 (closed: it held the RAM's $FF fill, and
; MS-BASIC's start-up would otherwise treat #1 and #0 as cassette files -- 5 s each, interrupts off, the motor
; on). Not in lr_abs: at INIT's claim FCB #1 lies on the boot-scan stack.
; Then, on any BASIC zerobas's main included, what both reference disk ROMs do (measured on the VG-8020 + NMS
; 1200, the CF-2000 + NMS 1200 and the NMS 8250's own): never returns; BASIC's stack from its top, the screen
; cleared, BASIC's version line through CALBAS ($7D31), ours under it, then BASIC runs BUF+10 ($4173).
; Evidence: evidence/AE_bootgap_vg.out.
hrunc_tail:
                call    dos_env_off
                call    lr_abs              ; the last claim; DE = FCB #1
                xor     a
                ld      (de), a             ; FCB #1's mode := 0 (closed)
                ld      (DSKCHG_CNT), a     ; our own look at the disk forgotten: the first DSKCHG of a cartridge reads it
                call    cart_basic          ; a cartridge that starts: the host sees to it, without a banner and
                ret     nz                  ; without AUTOEXEC.BAS (evidence/bootorder_probe.out)
                ; BUF+9 := 0, RUN"AUTOEXEC.BAS, 0 (BASIC reads to the 0), for either host, as the references' hand-over;
                ; the quote zeroed (plain RUN) when there is no AUTOEXEC.BAS, and after a running program's restart (the
                ; mark 'B','B'). From MSX-DOS ('D','S') what was typed behind BASIC takes the name's place, its leading
                ; spaces skipped, and without any it is a plain RUN. The mark counts once: it is cleared here.
                ; Evidence: evidence/AE_autoexec_ref.out, evidence/basent_autoexec.out, evidence/dosbasic_name_ref.out.
                call    put_block
                dw      ho_tpl_end - ho_tpl, LINEBUF + 9
ho_tpl:         db      0, "RUN", '"', "AUTOEXEC.BAS", 0
ho_tpl_end:
                call    basent_pending      ; Z: 'B','B'; else A = the mark's first byte
                ld      hl, BASENT_REQ
                ld      (hl), 0
                jr      z, hrt_plain
                cp      low DOS_SIG
                jr      nz, hrt_find
                ld      hl, SECTOR_BUF + 1  ; basent_body's copy, past the length
                call    skip_sp
                or      a
                jr      z, hrt_plain
                ld      de, LINEBUF + 9 + 5 ; behind the quote
                ld      bc, 128
                ldir
                xor     a
                jr      hrt_line
hrt_find:
                call    auto_find           ; CF: no disk, a bad boot sector, or no AUTOEXEC.BAS; A = 0 when found
                call    dcu_fail            ; the look-up's reads forgotten (CF kept): the first DSKCHG after
                                            ; start-up reads the disk, as on the references
                jr      nc, hrt_line
hrt_plain:
                xor     a
                ld      (LINEBUF + 9 + 4), a ; the quote: plain RUN
hrt_line:
                ld      hl, (TXTTAB)        ; the program area: both disk ROMs read the boot sector to $C000 -- on a
                dec     hl                  ; 16 KB machine (the CF-2000) TXTTAB-1 and the end link; the NMS 1200
                ld      (hl), a             ; writes 0, 0, 0 back here, else RUN reads
                inc     hl                  ; the boot sector as a program: "Syntax error"
                ld      (hl), a
                inc     hl
                ld      (hl), a
                dec     a                   ; A = $FF (the xor's 0)
                ld      (CNSDFG), a         ; the function-key row on, as the references
                ld      l, a
                ld      h, a
                ld      (CURLIN), hl        ; $FFFF: direct mode -- else an error reads "in 0"
                call    ho_stack            ; the H.RUNC frames abandoned
                ld      a, 12
                rst     $18                 ; OUTDO (published): the screen cleared
                ld      ix, HO_VERLINE
                call    CALBAS              ; BASIC's version line (+ "Bytes free" on MSX1), and back
                ld      hl, disk_banner     ; ours, under it, a CR LF first, as the references
                                            ; printed, and BASIC runs the line
; ho_run -- the end of hrunc_tail (disk/kernel-errtext.asm): the banner at HL printed, then BASIC runs the line at BUF+9,
; HL and A as both references leave them. Never returns.
ho_run:
                call    hke_pr
                ld      hl, LINEBUF + 9
                xor     a
                ld      ix, HO_RUNBUF
                jp      CALBAS
; hkd_ds -- `d,s` at HL (CHRGTR's state): the drive, a byte, then `,`, then the sector. out C = the drive, not looked at
; yet (dsk_phyd does that, when the whole statement is read, as on the originals), DE = the sector, HL past it, A = (HL).
hkd_ds:
                call    hkd_byt             ; E = the drive
                push    de
                ld      a, (hl)
                cp      ','
                jp      nz, hsy_syn
                call    hkd_chr             ; past `,`
                call    hkd_num             ; DE = the sector
                pop     bc
ram_chr:
                call    ram_ours
                ld      a, (hl)
                ret
; hkd_drv -- E = the drive (D = 0) into DK_FCB_DRV; else Illegal function call (not a byte) or Bad drive name
; (one the machine does not have), as on the CF-3300 for DSKF, DSKI$ and DSKO$. Out A = the drive.
hkd_drv:
                ld      a, d
                or      a
                ld      a, 5                ; (flags kept) not a byte: Illegal function call
                jp      nz, hkd_raise
hkd_drvb:                                   ; E is a byte
                ld      a, (DRVCNT)
                cp      e                   ; (2 is B:, the swap prompt; 1 drive with CTRL held at power-on)
                ld      a, 62               ; Bad drive name
                jp      c, hkd_raise
hdb_set:
                ld      a, e
                ld      (DK_FCB_DRV), a
                ret
; hl_neg -- HL := -HL; A = H, the flags of the last borrow.
hl_neg:
                xor     a
                sub     l
                ld      l, a
                sbc     a, a
                sub     h
                ld      h, a
                ret
; hkd_dse -- hkd_ds, and the statement has to end behind it: DSKO$ writes nothing otherwise.
hkd_dse:
                call    hkd_ds              ; (falls through)
; hkd_end -- the statement has to end at HL (blanks skipped), else Syntax error: GET, PUT and DSKO$ look before
; they do anything, as on the CF-3300 (evidence/before_error_disk.out). out A = 0 or `:`, Z. Keeps BC and DE.
hkd_end:
                call    at_end
                ret     z
                jp      hsy_syn
; ms_mki -- H.MKI. Contract: disk/docs/hooks/H.MKI.md. BASIC hands the argument unconverted (DAC / VALTYP). A single or
; a double is cut toward zero by BASIC's address conversion, which takes -32768 to 65535: the number goes in negative,
; and as a single, whose digits are not rounded.
ms_mki:
                call    dac_int
                ld      (FAC+2),hl          ; low byte first: MKI$'s packed form, at DAC+2 as an integer
                ld      c,2
                jp      ms_mkstr
; dac_int -- HL := the number in DAC of any type, cut toward zero: MKI$'s and DSKF's argument. Raises 13 and 6.
dac_int:
                call    num_chk
                ld      hl,(FAC+2)
                ret     c                   ; an integer: DAC+2
                ld      a,4
                ld      (FACTYP),a
                ld      hl,FAC
                bit     7,(hl)
                push    af                  ; [NZ = negative]
                set     7,(hl)
                call    dac_adr
                pop     af
                ex      de,hl               ; HL = -|x|
                ret     nz
                call    hl_neg
                ret     p
                ld      a,6                 ; 32768: Overflow
                jp      hkd_raise
; --- the MSX-DOS devices in FCB calls: CON, AUX, NUL, LST, PRN ---
; The CF-3300 (the oracle, read as a black box) opens a device name in FOPEN / FMAKE whatever the extension and drive (CON.TXT, B:CON): A 0, FCB
; +20..21 the date, +24 $F8 + the device (CON $FF, AUX $FE, NUL $FD, LST $FC, PRN $FB), +25 the carried
; directory index (DIR_LAST: where the last search stopped, evidence/DLOC_run.out), the rest of
; +14..31 zero, no disk access and no file made. A write to a device FCB answers A 0 and HL the count; CON
; prints the DTA up to a ^Z, the other devices take the data here. FCLOSE answers 0 (bdos_close: +24's $C0).
; Evidence: evidence/DEVNX_run1.out, evidence/DEVNX2_run1.out.
; dev_name -- Z iff the FCB at DE names a device; then C is its +24 code and HL its row's end in dev_tab.
; DE kept; trashes A, B, HL.
dev_name:
                push    de
                ld      hl, dev_tab
                ld      c, $FB              ; PRN's code; the last row's is $FF
dn_lp:
                pop     de
                push    de
                inc     de                  ; DE = the name
                ld      b, 3
                call    nmc_lp
                jr      z, dn_4th
                inc     hl
                djnz    $-1                 ; HL = the next row
                inc     c
                jr      nz, dn_lp
                db      $F6                 ; no device: or n over the ld, so that A has bit 1 set and the cp says NZ
dn_4th:
                ld      a, (de)
                cp      ' '                 ; NZ: a 4th name letter, not a device
                pop     de
                ret
dev_tab:        db      "PRNLSTNULAUXCON"   ; C = $FB .. $FF
; dev_open -- FOPEN / FMAKE's first act: IX := DE, the FCB. A device name is answered here, for the body's
; caller: the FCB filled as above, A 0, HL 0. Anything else goes on to fcb_drv (the drive select).
dev_open:
                push    de
                pop     ix
                call    dev_name
                jp      nz, fcb_drv
                pop     hl                  ; the body's return: answered here
                ld      a, c
                push    af                  ; A = the +24 code
                push    ix
                pop     hl
                call    fcb_clear_tail      ; +14..31 := 0
                call    fcb_mark_written    ; +20..23
                pop     af
                ld      (ix+24), a
                call    fcb_dirloc          ; +25: the carried index, left as it is
                ld      hl, 0
                jr      dw_done
; fmt_tail: the fill after the ninth sector, to the index and past it (768 x $4E).
fmt_tail:
                db      0, $4E, 0, $4E, 0, $4E
; g_adr -- HL = our RAM: the copy of the driver's cells. Clobbers AF, BC.
g_adr:
                call    k402d_body          ; A = our slot
                call    sw_adr
                jp      hl_at
; dev_wrseq / dev_wr128 / dev_wr -- a record write's first act (WRSEQ; WRRND and WRZER; WRBLK): IX := DE, the
; FCB. A file goes on to fcb_drv. A device FCB (+24 bit 7) is answered here, for the body's caller, as the
; CF-3300 answers it: the FCB's record fields move as a file's would -- WRSEQ advances CR / EX by one record,
; WRRND and WRZER set them from RR and clear +14, WRBLK adds HL to RR -- and the bytes go out: CON prints the
; DTA up to a ^Z, PRN and LST send the same bytes to the printer, AUX and NUL take them. A record write sends
; 128 bytes and answers HL = 0; WRBLK sends HL x the record size (0 is 128, written back to +14; a product of
; 0 sends up to the ^Z) and answers HL. A = 0. WRZER's zero records before RR are not sent (the CF-3300
; prints them). Evidence: evidence/DEVPRN_printer.out, evidence/DEVREC_fcb.out.
dev_wrseq:
                call    dw_chk
                call    fcb_next
                jr      dws_set
; con_echo -- CONIN's echo of E. A = the character, also for a TAB, after which CONOUT itself answers 0.
con_echo:
                call    conout_body
                ld      a, e
                ret
; clk_mode -- the clock chip's mode register := A: its register block, bit 3 = the clock runs. All registers kept
; but A = A.
clk_mode:
                push    af
                ld      a, 13
                jp      clk_wr_a
dev_wr128:
                call    dw_chk
                call    rr_rec
dws_set:
                ld      bc, 128             ; one record
                ld      h, b
                ld      l, b                ; answer HL = 0
                jr      dw_out
dev_wr:
                call    dw_chk
                call    fcb_rs
                ld      (ix+14), e          ; record size 0 is 128, kept in the FCB
                ld      bc, (WRBLK_REQ)     ; HL, the record count
                call    rr_add_bc           ; RR += it (BC, DE kept)
                push    bc                  ; the answer
                ld      hl, 0
dwb_mul:
                add     hl, de
                dec     bc
                ld      a, b
                or      c
                jr      nz, dwb_mul         ; HL := (count x size) & $FFFF; a count of 0 makes 0 too
                ld      b, h
                ld      c, l
                pop     hl
dw_out:                                     ; BC = the bytes to send, HL = the answer
                push    hl
                call    dw_dev
                cp      $3E                 ; C: CON, PRN or LST; AUX and NUL print nothing
                call    c, dw_con
                pop     hl
dw_done:
                jp      clr_f306            ; A 0, $F306 0
; ed_at -- HL := ED_LINE + B.
ed_at:
                ld      a, b
                add     a, low ED_LINE
                ld      l, a
                adc     a, high ED_LINE
                sub     l
                ld      h, a
                ret
; dw_chk -- IX := DE. A file: on to fcb_drv, back to the body. A device: the body's return is dropped and
; the entry's own step runs next, its caller's caller waiting.
dw_chk:
                push    de
                pop     ix
                bit     7, (ix+24)
                pop     hl                  ; the entry's step
                jr      z, fcb_rdv
                ex      (sp), hl            ; the body's return out, the step in
                ret
; k5604_body -- the $5604 entry MSXDOS.SYS calls: copy a name from HL to DE as an FCB's, the CF-3300's way
; (measured as a black box): two fields, 8 then 3 characters, a..z upper-cased, every other byte kept; a
; first character $E5 is stored as $05. The copy stops, copying nothing more, at a byte below $20 or one of
; k56_sep's; a space is copied, except as the very first byte, which returns at once with B = C = 0.
;   out: A = the byte at HL; HL, DE past the copy; C = the fields left (2, 1, 0), B = the characters left in
;        the one it stopped in (3 after a whole name); stopped Cy (S below $20, Z a separator), else NC NZ
; Evidence: evidence/K5604_run.out.
k5604_body:
                ld      bc, $0802
                ld      a, (hl)
                cp      ' '
                jp      z, k56_sp
                cp      $E5
                jr      nz, k56_lp
                ld      a, 5
                jr      k56_put
k56_lp:
                ld      a, (hl)
                call    k56_chk
                ret     c
                call    toupper
k56_put:
                ld      (de), a
                inc     hl
                inc     de
                djnz    k56_lp
                ld      b, 3
                dec     c
                jr      nz, k56_lp
                ld      a, b
                or      a                   ; NC, NZ
                ld      a, (hl)
                ret
; fcb_ix / fcb_drv -- an FCB function follows the FCB's own drive, BASIC's open files (dop_fill) as MSX-DOS's: the CF-3300 asks
; "Insert diskette for drive B:" for `DIR B:MSX*.*`, then for `DIR A:..` (measured). The DOS
; kernel's FCB copy (DE $DA40) arrives with drive byte $80 + the named drive ($80 the default, $81 A:,
; $82 B:); DK_FCB_DRV (mnt_keep's input to dsel_bdos) is otherwise written by BASIC's parser. Each
; BDOS FCB body calls one of these at its head, before anything can mount: FOPEN, FCLOSE, FMAKE, FDEL,
; FREN, FSIZE, SFIRST, RDSEQ / WRSEQ, RDRND / WRRND, RDBLK / WRBLK, WRZER and SNEXT (its DE is the search
; FCB the DOS kernel kept from SFIRST, so an FCB call on the other drive in between does not move the
; search; the CF-3300 asks for the search's drive again, measured). Not SETRND (no disk access). A
; drive that does not exist is answered at once for the body's caller, with nothing done: A = 1 from fcb_ix (the calls for
; records), $FF from fcb_ixn and fcb_drv (those for a name). Nothing else of the body may be on the stack.
; A file open on A: is written there after a use of B: (the swap prompt asks for it), as on both references.
; GETALLOC (no FCB) takes its drive from E (getalloc_body).
;   in  DE = the FCB. out (fcb_ix) IX = DE. Clobbers AF only.
; Evidence: evidence/AE_xd_snext_scr.out, evidence/drvb_probe.py, evidence/phydrv.out.
fcb_ix:
                push    de
                pop     ix
fcb_rdv:
                call    drv_1
fcb_go:
                ld      a, (de)             ; n: 0 default, 1 A:, 2 B:; + $80 asks for hidden / system entries
                                            ; too (attr_hl). DK_FCB_DRV := it AND the drive selected there
                                            ; (dsel_bdos drops bit 7), so a call that does not mount asks
                                            ; for its drive, as the CF-3300
; dsel_keep -- fcb_drv's tail: DK_FCB_DRV := A (the FCB's drive code), then
; dsel_bdos (the swap prompt) with HL / DE / BC kept: fcb_drv's callers hold the FCB in DE. (IX: dsel_bdos's DOS
; path keeps it -- img_inval saves it; CHPUT, CHGET and innoe_body do not touch it.) Reached by `jp` from fcb_drv.
dsel_keep:
                ld      (DK_FCB_DRV), a
                push    hl
                push    de
                push    bc
                call    dsel_bdos
                jp      dbf_out             ; pop bc / de / hl, ret
; mtoff_all -- $4029: MTOFF ($401F) in the slot of each of the four interfaces in DRVTBL ($FB21: two bytes each, the
; number of drives and the slot), as on every reference. Out: A = 0, HL = $FB29. Evidence: disk/docs/fixed/4029.md.
mtoff_all:
                ld      hl, $FB21
mta_lp:
                ld      a, (hl)
                inc     hl
                ld      d, (hl)
                inc     hl
                push    hl
                push    de
                pop     iy                  ; IYh = the slot
                ld      ix, $401F
                or      a
                call    nz, CALSLT
                pop     hl
                ld      a, l
                sub     $29
                jr      nz, mta_lp
                ret
; (BSAVE and BLOAD's H.PARD divert, disk/kernel-binio.asm.)

FAR_PART        defl    8
                include "far.asm"
FAR_PART        defl    0
                include "far.asm"
; ms_pard -- H.PARD, a name's device prefix. Contract: disk/docs/hooks/H.PARD.md. A drive prefix drops BASIC's
; return word, so its own device parse and H.NODE are skipped; out A = the drive (1, 2), E two less. Any other
; name returns plainly, A = its second character with the flags of a compare with ':'. A disk name in BSAVE or
; BLOAD also sends the statement back to bsv_go after the name (mpd_div).
ms_pard:
                ld      a,e
                cp      2
                jr      c,mpd_ret
                call    drv_pfx
                jr      nz,mpd_ret
                push    af
                call    mpd_div
                pop     af
                dec     e
                dec     e
                jp      ms_iy2
; BUFIN's line editor's helpers (conin_line_body, disk/kernel-dirsearch.asm).
; ed_erase1 -- the line's last character un-echoed and dropped, both bytes of a graphic one. Cy = 1: the line is empty.
; Keeps C, DE, HL.
ed_erase1:
                ld      a, b
                or      a
                scf
                ret     z
                push    hl
                call    ed_at
                dec     hl
                ld      a, (hl)
                cp      9                   ; a TAB: one place only (the originals go back to the column before it)
                jr      z, ee_char
                cp      32
                call    c, ee_wipe          ; a control key: the `^` has a place too
ee_char:
                dec     b
                jr      z, ee_one
                dec     hl
                ld      a, (hl)
                dec     a
                jr      nz, ee_one
                dec     b                   ; $01 before it: that one too
ee_one:
                pop     hl
ee_wipe:
                call    ed_msg
                db      8, " ", 8, "$"
                ret
; dos_env_off -- BASIC starts: $F368 / $F36B a RET, the address kept, as the CF-3300 leaves them (their bodies lie in RAM BASIC may
; take with CLEAR); install_dos_env makes them JPs for MSX-DOS. BASIC also writes over the part of the page-0 routines that calls
; page 1 and 2 with RAM in page 0: `ld a, (nn)` in place of that jump, so the BIOS makes these calls. clobbers A.
dos_env_off:
                ld      a, $C9
                ld      (WA_JMPTAB), a
                ld      (WA_JMPTAB + 3), a
                ld      a, $3A
                ld      (BR_P12_JP), a
                ret
; g_sel -- unit A in the mechanism, with the prompt when the other one was. The cells of the first disk ROM are
; exchanged for ours, interrupts off, and the caller returns through g_sel's second half, which undoes both. Every register kept, IY
; only at the end; the shadow set is clobbered, as CALSLT does. During the prompt IX and IY are the caller's: the prompt
; of MSX-DOS 2.20 needs them. Evidence: evidence/dos2k_second_hbf700p.out.
g_sel:
                push    iy                  ; behind the return address
                ex      af, af'
                call    di_get              ; P/V: interrupts were on
                push    af
                ex      af, af'
                push    af
                push    bc
                push    de
                push    hl
                push    af
                call    g_x
                pop     af
                ld      hl, G_DRV
                cp      (hl)
                ld      (hl), a
                jr      z, gsl_go
                call    drv_sw
                jr      nz, gsl_go          ; two drives: no prompt
                push    af
                call    g_x
                call    own_ent             ; C = the drives before ours
                pop     af
                add     a, c
                call    g_prm
                di
                call    g_x
gsl_go:
                ld      hl, 8 + 4           ; past the four registers, the flags and IY
                add     hl, sp
                call    hl_at
                push    hl
                pop     iy                  ; IY = the return address
                pop     hl
                pop     de
                pop     bc
                pop     af
                call    jp_iy               ; the caller, up to its RET
; and what g_sel did is undone
                ex      af, af'
                exx
                call    g_x
                pop     af
                jp      po, gbk_di
                ei
gbk_di:
                pop     iy
                pop     hl                  ; the return address, used already
                exx
                ex      af, af'
                ret
; ms_cvi -- H.CVI: ms_cv with C = 2 (disk/kernel-rdblk.asm).
ms_cvi:
                ld      c,2
                jp      ms_cv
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
; wzp_seed -- the end of every WRBLK with HL = 0 (wrblk_zero_path, disk/kernel.asm), grow, hold or shrink:
; the FCB's cluster cache +28/+29 := its first
; cluster, +30/+31 := 0, as the VG-8020 + NMS 1200 and the CF-3300 both leave it (measured). WRBLK_CURSEC := $FFFF, so
; wrblk_fcb_keep keeps its hands off +28..+31 (a grow's positioning set it). IX = the FCB. Clobbers A, HL.
wzp_seed:
                ld      hl, $FFFF
                ld      (WRBLK_CURSEC), hl
                call    fcb_first
wzp_c28:                                    ; (an FCB's cluster cache := HL / 0 -- fopen's too)
                call    set_c28
                xor     a
                ld      (ix+30), a
                ld      (ix+31), a
                ret
; bios_in -- the console bodies' way into the main BIOS (disk/runtime.asm, kernel-console.asm): interrupts off, the main ROM in
; page 0. Out: BC, DE kept; on the stack the caller's HL and over it the caller's $A8 (in H), which dirioin_done takes back.
; Clobbers AF, HL. The stack is two words deep while the BIOS runs.
bios_in:
                ex      (sp), hl            ; HL = the return address, the caller's HL in its place
                di
                in      a, ($A8)
                push    af
                push    hl
                push    de
                push    bc
                call    br_mainin_tmpl
                pop     bc
                pop     de
                ret
; dta_from_dos -- BDOS_DTA := DOS_DTAPTR.
dta_from_dos:
                ld      hl, (DOS_DTAPTR)
                jp      dta_next
; dsm_last -- DIR_LAST := the scan cursor's entry. Trashes A.
dsm_last:
                ld      a, (BDOS_SRCHIDX)
                ld      (DIR_LAST), a
                ret
; bin_len -- HL := HL - DE + 1, the length of DE..HL. A = the letter, `R`, `S` or 0. Out: Cy = the end is below
; the start, NZ = `S` (video memory), its bit 0.
bin_len:
                and     1
                sbc     hl,de               ; (Cy = 0 from the and)
                inc     hl
                bit     0,a
                ret
; ml_feb -- month_len's February (disk/driver.asm): A = its days in year C.
ml_feb:
                ld      a, c
                and     3
                ld      a, 28
                ret     nz
                inc     a                   ; a leap year
                ret
                ds      $75A5 - $, $00
                ret                     ; $75A5: a kernel entry with no body: returns at once


; wrblk_seek -- WRBLK's first positioning in a call, by clusters.
; The file has a first cluster (the caller checked). Target cluster index ci =
; sector / spc; the walk starts from FCB +28/+30 when that is at or before ci
; (else from the FCB's first cluster) and reads only FAT sectors. If the chain ends
; first, the iterator stops on the last real cluster marked exhausted, and the
; returned step count lets wrblk_read_or_extend_sector grow it from there.
;   in:  BC = the target sector-in-file, IX = the FCB, fat_open_at done
;   out: BC = wrblk_read_or_extend_sector steps still to take (>= 1);
;        FAT_CURCLUS/FAT_CLUSSEC set for the first of them; Z = at the target, NZ = the chain ended before it
wrblk_seek:
                ld      h, b
                ld      l, c
ws_hl:                                      ; (k47b2_at: HL = the sector, out DE = ci)
                call    spc_a
                dec     a
                and     l
                ld      (WRBLK_RECSEC), a   ; the sector-in-cluster (spc is a power of two)
                call    spc_div             ; HL = ci
                push    hl                  ; [ci]
                call    ci_cache
                jr      nc, ws_in           ; a real cached cluster -> walk from it
ws_first:
                pop     hl
                push    hl                  ; HL = ci steps from the first cluster
                ld      c, (ix+26)
                ld      b, (ix+27)
ws_in:
                ex      de, hl              ; DE = clusters to walk
                ld      h, b
                ld      l, c                ; HL = the cluster
ws_walk:
                ld      a, d
                or      e
                jr      z, ws_at
                push    hl                  ; [the cluster]
                push    de
                call    fnc_eoc             ; HL := its link; Cy: the end of the chain (clobbers A/BC/DE)
                pop     de
                jr      nc, ws_ok           ; < $0FF8: a real link
                pop     hl                  ; the chain ENDS after this cluster
                ld      (FAT_CURCLUS), hl
                call    spc_a
                ld      (FAT_CLUSSEC), a    ; exhausted: the next step extends
                dec     de                  ; steps = (DE-1) x spc + sector-in-cluster + 1
                ld      hl, 0
                ld      b, a
ws_mul:
                add     hl, de
                djnz    ws_mul
                ld      a, (WRBLK_RECSEC)
                inc     a
                ld      e, a
                ld      d, 0
                add     hl, de
                jr      ws_tail


ws_ok:
                pop     af                  ; drop the saved cluster
                dec     de
                jr      ws_walk
; fmake_fcb_fill -- FMAKE's FCB fields as the CF-3300 fills them: +20..21 the date 0821h, +24 40h, +25 the
; entry's index in the root directory. in: IX = the FCB, DIR_FREE from fmk_dir.
fmake_fcb_fill:
                call    fcb_mark_written    ; +20..23 the date and time
                ld      (ix+24), $40
                ld      a, (DIR_FREE)
                ld      (DIR_LAST), a       ; the new entry is where the search stopped (DLOC step 6)
; fcb_dirloc -- FOPEN's FCB +25 := the found entry's index (as the CF-3300): DIR_LAST, which fat_find's
; found exit has just set. IX = the FCB; trashes A.
fcb_dirloc:
                ld      a, (DIR_LAST)
                ld      (ix+25), a
                ret
ws_at:
                ld      (FAT_CURCLUS), hl
                ld      a, (WRBLK_RECSEC)
                ld      (FAT_CLUSSEC), a
                ld      hl, 1               ; one step: read the target sector
ws_tail:
                pop     de                  ; drop [ci]
                ld      b, h
                ld      c, l
                ret

; wrblk_fcb_keep -- after a WRBLK, the FCB carries what the CF-3300's does: +28/+30 the cluster last written and its
; index in the chain, the date and time (+16..19, the size, and +26, the first cluster, are set where they change).
;   in:  IX = the FCB; and, when the call positioned (WRBLK_CURSEC not $FFFF), FAT_CURCLUS / WRBLK_CURSEC
wrblk_fcb_keep:
                call    fcb_mark_written    ; +20..23 date/time, +24's 40h cleared
                ld      hl, (WRBLK_CURSEC)
                inc     hl
                ld      a, h
                or      l
                ret     z                   ; nothing positioned this call
wfk_cache:                                  ; rdrnd_ex enters here
                ld      hl, (FAT_CURCLUS)
                call    set_c28
                ld      hl, (WRBLK_CURSEC)
                call    spc_div
set_c30:
                ld      (ix+30), l
                ld      (ix+31), h
                ret
; dbt_clr: the data buffer's tag := nothing ($FFxx: no logical sector reaches it), unless a sector is held there
; (DBUF_HELD 1 or 2: a read into the buffer writes it first, dbuf_chk). The tag names the sector SECTOR_BUF holds for
; fat_read_file_sector (RDBLK, SEQREAD, LOAD's last sector): called by dskio at every transfer, and by bb_mark,
; which overwrites SECTOR_BUF with the text typed behind it. Trashes AF.
dbt_clr:
                ld      a, (DBUF_HELD)
                or      a
                ret     nz
                ld      a, $FF
                ld      (DBUF_TAG + 1), a
                ret
; gate -- NZ: another disk ROM came first, or took over (guest.asm): $F348, the first one's slot, is not ours. Every
; register and Cy kept.
gate:
                push    hl
                push    bc
                push    af
                call    k402d_body          ; A = our slot
                ld      hl, HOOK_SLOT
                sub     (hl)
                ld      c, a
                pop     hl
                ld      a, h
                rr      l                   ; Cy as it was
                inc     c
                dec     c
                pop     bc
                pop     hl
                ret
; hl_plus_dbuf -- HL += FAT_DBUF (= SECTOR_BUF), DE = FAT_DBUF; Cy as the add leaves it.
hl_plus_dbuf:
                ld      de,FAT_DBUF
                add     hl,de
                ret
; ff_none -- the end of fac_free (disk/kernel-chanrand.asm): there is no such cluster.
ff_none:
                inc     d                   ; NZ (a disk has not that many clusters)
                pop     de
                ret


; k47b2_seek -- RDBLK's positioning.
;   in:  IX = the FCB
;   out: Cy = 1 nothing to deliver (unreadable disk, or RR x RS past the end);
;        Cy = 0 positioned -- FAT_CURCLUS/FAT_CLUSSEC,
;        RDBLK_BUFPOS primed, FCB +28..31 := the cluster holding O and its index
; RS and wrblk_off24 come first, then the "never mounted" test, so SEQREAD (srd_pos) can enter at k47b2_at with
; its own WRBLK_REC; the BUFPOS prime / k47b2_mid read is RDBLK's and INPUT#'s alone, so k47b2_at returns
; after the +30 store.
k47b2_seek:
                call    wrblk_off24         ; WRBLK_REC = O, the 24-bit start BYTE offset
                ret     c
                call    k47b2_at
                ret     c                   ; unreadable, or past the end
                ; prime the byte source at O: a whole-sector start refills on the
                ; first byte; otherwise read the sector now and start inside it
                ld      hl, (WRBLK_REC)
                ld      a, h
                and     1
                ld      h, a                ; HL = O & 511
                or      l
                jr      nz, k47b2_mid
                ld      hl, 512             ; force a sector refill on the first byte
                jr      k47b2_pos           ; Cy = 0 (from the `or h` above)

k47b2_mid:
                push    hl
                call    fat_read_file_sector
                pop     hl
                ret     c
k47b2_pos:
                ld      (RDBLK_BUFPOS), hl
                ret                         ; Cy = 0 (fat_read_file_sector's)
; k47b2_at -- in WRBLK_REC = O; out as k47b2_seek, less the BUFPOS prime: Cy = 1
; unreadable, O > size or past the chain's end; Cy = 0 with FAT_CURCLUS / FAT_CLUSSEC and
; +28..31 set.
k47b2_at:
                call    mnt_if              ; "never mounted", or A's image invalidated
                ret     c                   ; unreadable disk -> EOF, nothing delivered
                call    fcb_left
                ret     c                   ; O > size: nothing to deliver
                ; HL := O >> 9 (the sector index in the file; O is 24-bit)
                ld      hl, (WRBLK_REC + 1)
                call    hl_shr1
                call    ws_hl               ; FAT_CURCLUS / FAT_CLUSSEC; DE = ci
                scf
                ret     nz                  ; the chain ends before it, whatever the size says
                ; A chain that links to 0 goes on in cluster 0, but only for the walk that finds it: a 0 that the FCB holds
                ; already means no cluster. Evidence: evidence/zerolink_probe.out.
                ld      hl, (FAT_CURCLUS)
                ld      a, (ix+28)
                or      (ix+29)
                or      h
                or      l
                cp      1
                ret     c                   ; 0 in both; else Cy = 0
                call    set_c28
                ex      de, hl
                jr      set_c30
; at_end -- Z: the statement ends at HL (blanks skipped), A = 0 or `:`. Keeps BC and DE.
at_end:
                call    skip_sp
                or      a
                ret     z
                cp      ':'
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
; srd_pos -- SEQREAD's first act (wrseq_rd, IX = the FCB). The CF-3300 reads the record the FCB names,
; EX * 128 + CR: after RDRND RR 6 (CR 6) it reads record 6 and leaves CR 7.
; Positioned per call from the FCB, as RDBLK: O = R x 128; O at or past the size is end of file with nothing
; changed (Cy = 1); otherwise k47b2_at positions (FAT_CURCLUS / CLUSSEC, +28 / +30 -- a walk from
; the FCB's own running cluster, FAT sectors only), and srd_load fetches the sector unless
; DBUF_TAG names it. Out: Cy = 1 nothing to deliver; Cy = 0 ready for bsr_have.
; Evidence: evidence/bdosfcb_run4.out.
srd_pos:
                call    fcb_rec             ; HL = R
srd_hl:                                     ; (rrnd_position: HL = RR)
                ld      a, h
                srl     a                   ; A = R >> 9, O's top byte
                call    hl_x128             ; HL = O & $FFFF (A kept)
                ; Cy = O < the size
; --- two of the RANDOM record engine's helpers (own code) ---

; rnd_cmp -- CF = A:HL (24 bits) < the row's size (+16..19, 32 bits). IX = the
; row; A and HL are kept, DE is not.
                push    hl
                call    msn_txt
                or      a
                sbc     hl, de
                ld      l, a
                ld      h, 0
                ld      e, (ix+18)
                ld      d, (ix+19)
                sbc     hl, de
                pop     hl
                ccf
                ret     c                   ; O >= size: end of file, the FCB untouched
                ld      (WRBLK_REC), hl
                ld      (WRBLK_REC + 2), a  ; WRBLK_REC = O
                ld      a, h
                and     1
                ld      h, a
                ld      (RDBLK_BUFPOS), hl  ; O & 511: the record's place in its sector
                call    k47b2_at
                ret     c                   ; unreadable disk
; srd_load -- SECTOR_BUF := the sector at (FAT_CURCLUS, FAT_CLUSSEC), unless DBUF_TAG already
; names it -- the tag is set only here, after a good read, and every DSKIO clears it
; (dbt_clr), so a hit means no transfer of any kind has happened since SEQREAD loaded
; this sector. Out: Cy = 1 no data cluster there, or the read failed; Cy = 0 loaded.
srd_load:
                call    frs_head            ; DE = the sector; Cy: no data cluster
                ret     c
                ld      hl, (DBUF_TAG)
                sbc     hl, de              ; (Cy = 0: clus_sec's)
                ret     z                   ; SECTOR_BUF holds it: no DSKIO
                push    de
                ld      hl, SECTOR_BUF
                call    read_sector_nh      ; (dskio clears the tag first)
                pop     de
                ret     c
srd_tag:                                    ; (also ffds's hold, basic/fat-prim-body.inc: flags kept)
                ld      (DBUF_TAG), de      ; SECTOR_BUF holds this sector
                ret
; far_io -- dskio_any's other half: AF on the stack. As dskio, any transfer drops the data buffer's tag.
far_io:
                call    dbt_clr
                call    med_c
                pop     af
; fio_regs -- DSKIO of the disk ROM the selected drive belongs to, its registers as they are. IX, IY kept. That ROM may use
; ($F34D) = FAT_MBUF for itself: the next use of the directory reads its sector again.
fio_regs:
                call    dtag_clr
                push    ix
                ld      ix, $4010
                call    far_call
                pop     ix
                ret
; --- hk_dskf: DSKF's body, run in the disk ROM ------------------------------
; Contract and errors: disk/docs/hooks/H.DSKF.md. The refusal boundary is `drive <= 2`, measured on the CF-3300 (oracle).
;
; The count is the kernel's GETALLOC (getalloc_body, fcf_count over the image the mount just loaded), so DSKF never
; leaves the slot.
; Evidence: evidence/kwt3_dskfchk.py@75c35e018.
hk_dskf:
                ; MS-BASIC's convention on any BASIC: the drive comes evaluated in DAC, a number of any type (measured on the VG-8020), the
                ; count goes back there, errors through ERROR.
                ; Evidence: evidence/AE_fbhook1.out.
                ei                          ; the hook arrives DI (CALSLT); the FAT walk below reads sectors
                call    dac_int
                ex      de, hl              ; the drive
                ; A byte first, then a drive: on the CF-3300 `DSKF(-1)` / `DSKF(256)` are 5 and `DSKF(9)` is 62 (measured).
                ; Evidence: evidence/t6enum_b3.out.
                call    hkd_drv             ; 5 not a byte, 62 no such drive; dsel_bdos prompts for B: (2)
                call    ram_ours
                ; The count is the kernel's GETALLOC, as the CF-3300's DSKF enters GETALLOC (evidence/AE_basdup.out):
                ; HL = the free clusters, 0 when the disk cannot be read: then the mount's error, as both
                ; references (69 on an unformatted disk; evidence/AE_zerodisk.out).
                call    dc_ok               ; only this mount's failure counts
                call    getalloc_body
                call    err_pend
                ld      (FAC + 2), hl       ; the answer: an integer in DAC+2
                ld      a, 2
dskf_fac:
                ld      (FACTYP), a         ; VALTYP 2 (ms_cv: A's type)
                jp      hk_fn_exit

; rd_blkc -- rd_blk, and an error as rd_chk treats it.
rd_blkc:
                call    rd_blk
; rd_chk -- a read that failed in RDBLK: the block closed, then its disk error. Flags and HL kept otherwise.
rd_chk:
                call    derr
                ret     z
msn_fail_x:
                jp      msn_fail
; dnb_line -- CON's next line into FAT_MBUF, as BUFIN reads it (conin_line_body: echo, BS, ^U, ^C), at most 125
; keys, then an LF stored after the CR (dnb echoes it when it is delivered): +1 = keys + 2. Out: E = 0,
; HL = WRBLK_REC, its low byte 0 (the index in the line).
dnb_line:
                call    dtag_clr            ; the line goes over FAT_MBUF
                ld      de, FAT_MBUF
                ld      a, 125
                ld      (de), a
                push    ix
                call    conin_line_body
                pop     ix
                ld      hl, FAT_MBUF + 1
                ld      a, (hl)
                add     a, 2
                ld      (hl), a
                ld      e, a
                ld      d, 0
                add     hl, de
                ld      (hl), 10            ; FAT_MBUF + 3 + keys: LF after the CR
                ld      hl, WRBLK_REC
                ld      (hl), d
                ld      e, d
                ret


; ms_timi -- H.TIMI: the drive motor's switch-off. DSKIO's end loads MOTOR_CNT and the motor's start clears it
; (fdc_prep); each interrupt counts it down (and DSKCHG's clock, DSKCHG_CNT, the cell above it), and the one that reaches 0 turns the motor off (mtoff), one write,
; as the CF-3300 does 2.0 s after its last command. Then what held H.TIMI before this ROM claimed it runs
; (DRVINT), with A, BC, DE and HL as the interrupt passed them.
; Evidence: evidence/AE_motorram.out.
ms_timi:
                ex      af, af'             ; the second set, as the interrupt has saved it and CALSLT uses it: a program
                exx                         ; may leave the interrupt little stack. Evidence: evidence/intstack_probe.out.
                ld      hl, MOTOR_CNT
                call    gate
                call    nz, g_adr           ; behind another disk ROM the counters are in our own RAM
                inc     hl                  ; DSKCHG_CNT
                ld      a, (hl)
                or      a
                jr      z, mt_motor
                dec     (hl)
mt_motor:
                dec     hl                  ; MOTOR_CNT
                ld      a, (hl)
                or      a
                jr      z, mt_chain         ; nothing counting
                dec     (hl)
                call    z, mtoff
mt_chain:
                call    own_ent             ; DE = DRVINT's entry: its slot, its address
                ld      a, (de)
                ld      iyh, a
                ex      de, hl
                call    str_at
                push    hl
                pop     ix
                exx
                ex      af, af'
                inc     iyh
                dec     iyh
                ret     z                   ; there was none
                jp      CALSLT
; bd_step7 -- (disk/init.asm) a disk in the drive that did not start MSX-DOS: its boot code returned from
; step 7 (a data disk's `RET NC` / `RET` stub), or it carries no boot signature. Both references then
; ask the date before BASIC (evidence/stepret_plain_cf.out, evidence/stepret_plain_nms.out), and the
; CF-3300 for an all-zero image too. boot_date skips a disk with an AUTOEXEC.BAS, as both references
; do, and returns with interrupts masked.
bd_step7:
                call    boot_date
                ei
                ret                     ; -> the BIOS boot scan -> BASIC
FAR_PART        defl    14
                include "far.asm"
fmt_t_abort:    db      13,10,"Aborted",0
; rnd_parse's float half.
rnp_flt:
                ld      a, (FAC)
                rla
                jp      c, rnp_ovf          ; negative
                ld      a, (FACTYP)
                cp      8
                call    nz, $3042           ; to a double
                jp      rnp_big             ; (disk/kernel-date.asm)
; blk_pub -- $F36E's address := P1_BLIT. Clobbers HL.
blk_pub:
                ld      hl, P1_BLIT
                ld      (WA_JMPTAB + 7), hl
                ret
                ds      $77B8 - $, $00
                ret                     ; $77B8: a kernel entry with no body: returns at once
; --- the RANDOM record engine's chain walk (own code) ---
; IX = the channel's row.

; rnd_parse -- the record number of PUT and GET, as the references take it. An integer is a word without a sign (-1 is
; 65535). A single or a double may not be negative; its multiple of 65536 and the rest are taken apart, and the rest
; becomes a whole number as an address does: 1.9 is 1, 1.9999999 is 2 (six digits), 32768.5 is 32769 and 65535.1 is 0.
; 0 is ms_dget's 5.
;   in   FRMEVL's result: DAC / VALTYP
;   out  DE:HL = the record 0 .. 2^32-1
;   raises 13 (a string), 6 out of the domain. Clobbers A, BC, the alternate set and ARG; IX kept.
; Evidence: probes/basic/answers/record_fraction.out.
rnd_parse:
                call    num_chk             ; a string: Type mismatch; CF = an integer
                jr      nc, rnp_flt
                ld      hl, (FAC+2)
                ld      de, 0
                ret
; stamp_now -- the moment a write is stamped with: DE := the FAT date word, HL := the time word (hour << 11 |
; minute << 5 | second / 2; 0 without a clock). Trashes AF, BC.
stamp_now:
                call    clk_hms             ; H = hour, L = minute, D = second; not gtime_body, which clears $F306
                ld      a, l
                add     a, a
                add     a, a
                ld      l, a                ; hour << 8 | minute << 2
                add     hl, hl
                add     hl, hl
                add     hl, hl
                srl     d
                ld      a, l
                or      d
                ld      l, a
                push    hl
                call    date_fat_word
                pop     hl
                ret
; ent_first -- HL = a directory entry -> HL = its first cluster (+26). Clobbers DE.
ent_first:
                ld      de, 26
                jp      dpb_at
; sw_put -- our SLTWRK page-1 entry := DE (A = our slot byte, F000SSPP). The decline at N > NMAX
; writes it too, as the CF-3300 does.
sw_put:
                call    sw_adr
; st_de -- (HL) := DE, HL += 1 (at D). sw_put's tail; other callers share it.
st_de:
                ld      (hl), e
                inc     hl
                ld      (hl), d
                ret
; bb_term -- TERM, function 0, through $F37D. A BASIC program ends silently, the rest of the calling line
; included, and its CLEAR is kept (measured on the CF-3300): BASIC's own READYR does that, on any BASIC. Under
; MSX-DOS (DISKVE's high byte set) nothing: A = 0.
; CLEAN-ROOM: the published BDOS function list and black-box readings of the screen.
; Evidence: evidence/AE_f37dterm1.out.
bb_term:
                ld      a, (DISKVE + 1)
                or      a
                jp      z, cc_basic
                xor     a
                ret                         ; MSX-DOS: nothing
; skip_sp -- HL past the blanks at it; A = the first other character (NAME's `AS`, COPY's
; `TO`, FILES).
skip_sp:
                ld      a,(hl)
                cp      ' '
                ret     nz
                inc     hl
                jr      skip_sp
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
; dout_slot0 -- HL = slot 0, 37 B below channel 1's FCB slot: the disk claim + 62 - 37, the
; claim being HIMEM as this ROM set it -- the reserved top (DRVTBL + 1) + the boot's offset, DISK_HIMEM's
; or, with one logical drive (DRVCNT 1: CTRL held at power-on), CTRL_HIMEM's. Clobbers A, DE.
dout_slot0:
                ld      hl, (DRVTBL + 1)
                ld      de, DISK_HIMEM - DOS_RESV_TOP + 62 - 37
                ld      a, (DRVCNT)
                dec     a
                jr      nz, dso_add
                ld      de, CTRL_HIMEM - CTRL_TOP + 62 - 37
dso_add:
                add     hl, de
                ret
                ds      $782B - $, $00
; --- contract bodies (stubs; filled in milestone 4; added as each veneer lands) ---
; k_47B2 -- faithful Random Block Read (tier2-m31-rdblk-randrecord-spec.md §3). The kernel's $27 RDBLK
; handler CALLs $47B2 for the boot-time COMMAND.COM self-load, the runtime typed-command TPA load and every
; running program's user-level $27 (arbitrary RR/RS/HL, e.g. BDOSX): one body serves all by contract, never
; by caller identity (§2). It positions to the FCB's random-record field (FCB+33..35), transfers up to HL
; records of the FCB's record size (FCB+14..15, 0 -> 128 default), zero-pads a final partial record, and
; reports the true delivered count. The boot callers pass RR=0/RS=1/huge-HL (§1-Q2), the same contract at
; those values (§3.2) -- no branching on caller shape.
;   in:  DE = FCB pointer (kernel work buffer); HL = requested record count
;   out: A = $00 all HL requested records delivered / $01 EOF-first (§1-Q3)
;        HL = BC = records actually delivered
;        FCB+33..35 (RR) := entry-RR + HL (write-back; unchanged when HL=0,
;        i.e. positioned at/past EOF already)
;        IY = the entry DE (kernel work pointer, §5.4/§8.50); IX = the drive-A
;        DPB (§8.50's boot contract, extended unconditionally, §2).
;        $F306 cleared (Tier-2 dispatcher-flag rule).
; Reuses the byte-granular rdblk_getbyte engine (disk/driver.asm) with its own record loop.
; CLEAN-ROOM: our own file layer streaming into the caller's own DTA; COMMAND.COM
; is data we copy, never disassembled. Contract from the public map.grauw.nl
; _RDBLK doc + black-box behavioural characterisation (§1).
; k_47B2 is fat.asm's `jp` at $47B2 itself. A pinned kernel entry with no body is a `ret` at its own address,
; as this one.
k_782B:         ret


; res_print_tmpl -- body for the resident $-string print routine, relocated to RES_PRINT ($F1C9) by
; install_res_print (§9.2/§9.3(ii)). The kernel CALLs $F1C9 with DE -> a '$'-terminated string. Emits each
; char via conout_body (the $5454 CONOUT path) before advancing. conout_body preserves BC/DE/HL/IX/IY, but E
; is overwritten with the char before the call, so DE (the string pointer) is saved/restored around it.
; Straight-line + one PC-relative jr, so a plain LDIR relocates it verbatim.
; CLEAN-ROOM: derives from the published func-9 STROUT contract ('$'-terminated
; string at DE) + our own conout_body; no stock bytes (docs/tier2-m15-spec.md §5/§9).
; The RAM part only puts the disk ROM in page 1 ($F368) and jumps to the loop, rp_rom (disk/driver.asm): MSX-DOS's
; disk-error handler, entered with every page RAM, prints through $F1C9 too, and the CF-3300's $F1C9 returns with
; the disk ROM in page 1 whichever page 1 it was entered with (black box: the secondary slot register at its entries
; and at the $F36B / $F368 it calls). Under BASIC $F368 is a RET. The RAM part stays within the 13 bytes the fixed
; area has always given it: a longer one broke a block-function run (xbblk4.asm, no reading) through bytes past
; $F1D5 that nothing here declares.
; Evidence: evidence/DSKERR_ownhandler.out.
;   in:  DE -> '$'-terminated string ; out: DE past the '$', A=$24, others as Z80 CP; page 1 on the disk ROM
; install_res_print -- copies res_print_tmpl to RES_PRINT ($F1C9). Reached by a `call` from build_resident
; (init.asm), as install_f365 is.
install_res_print:
                ; DRVINT ($FB21 drives on interface 1, $FB22 its slot): the CF-3300 holds 2 / $87 from the prompt
                ; on (black-box probe); with C-BIOS's 0 / 0 a program that finds the disk ROM through them would
                ; call DSKIO / DSKCHG / GETDPB direct, CALSLT slot 0. INIT has stored the count (install_basic_hooks); it stays for
                ; a restart, where DRVCNT ($F347) holds the drives of the whole machine.
                ; Evidence: evidence/dskent_drvtbl.out, evidence/dosbasic_name_probe.py.
                ld      a, (HOOK_SLOT)      ; our slot
                ld      ($FB22), a
                call    drv_count           ; and with a later disk ROM's drives, DRVCNT for the whole machine
                call    put_block
                dw      res_print_end - res_print_tmpl, RES_PRINT
res_print_tmpl:
                call    WA_JMPTAB       ; $F368: page 1 to the disk ROM
                jp      rp_rom
res_print_end:
                ret

; seldsk_drv_body -- the $50D5 kernel SELDSK-time entry (tier2-m17-spec.md). The relocated kernel CALLs
; $50D5 while processing BDOS SELDSK ($0E) to read the logical-drive count. Black-box contract (§2.1, readwatch
; causal pin): read $F347 into A, preserve BC/DE/HL/IX/IY. Reached directly from the fixed $50D5 veneer
; (jp seldsk_drv_body).
; CLEAN-ROOM: derives from the observed DATA-cell read contract (return [$F347]) + our own code; no
; stock/kernel bytes decoded.
;   in: -    ; out: A = ($F347) = drive count ; BC/DE/HL/IX/IY preserved

; curdrv_body -- the $50C4 kernel CURDRV-time entry (tier2-m18-spec.md). The relocated kernel CALLs $50C4
; while processing BDOS CURDRV ($19) to read the CURRENT-drive index. Black-box contract (§2.1, readwatch
; causal pin): read $F247 into A, preserve BC/DE/HL/IX/IY. Reached directly from the fixed $50C4 veneer
; (jp curdrv_body).
; CLEAN-ROOM: derives from the observed DATA-cell read contract (return [$F247]) + our own code; no
; stock/kernel bytes decoded.
;   in: -    ; out: A = ($F247) = current drive ; BC/DE/HL/IX/IY preserved

