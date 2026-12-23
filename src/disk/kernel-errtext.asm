; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
; Part of zerobas-disk, included by disk.asm in layout order (build with `pasmo -I disk`).
; The disk error texts, H.RUNC, the RANDOM chain walk and the kernel stub entries.
; CLEAN-ROOM: every constant, address and algorithm here traces to a public source
; or a black-box oracle probe; nothing is derived from disassembly. See zerobas's disk/PROVENANCE.md.
; ms_pard -- H.PARD, a name's device prefix. Contract: disk/docs/hooks/H.PARD.md. A drive prefix drops BASIC's
; return word, so its own device parse and H.NODE are skipped; out A = the drive (1, 2), E two less. Any other
; name returns plainly, A = its second character with the flags of a compare with ':'. A disk name in BSAVE or
; BLOAD also sends the statement back to bsv_go after the name (mpd_div).
ms_pard:
                ld      a,e
                cp      2
                jp      c,mpd_ret
                call    drv_pfx
                jp      nz,mpd_ret
                push    af
                call    mpd_div
                pop     af
                dec     e
                dec     e
                jp      ms_iy2

; --- hk_errp: the disk error texts 60..71, on any BASIC (oracle: evidence/AE_errtexts_vg.out) ---
; Contract and texts: disk/docs/hooks/H.ERRP.md. Here a printed code returns E = 1 and HL at two 0 bytes
; (BASIC skips E strings first). E must not be zeroed: after the hand-over MS-BASIC hangs on it.
; The prefix is chosen by range, the suffix is the (code - 60)-th 0-terminated string of dke_txt. CHPUT keeps
; every register.
; Evidence: disk/docs/hooks/H.ERRP.md.
hk_errp:
                ld      a, e
                sub     60
                cp      12
                ret     nc                  ; not 60..71: BASIC prints its own
                inc     a
                ld      b, a                ; 1..12
                ld      hl, dke_bad
                cp      5
                jr      c, hke_pre          ; 60..63 "Bad "
                ld      hl, dke_file
                cp      7
                jr      c, hke_pre          ; 64..65 "File "
                ld      hl, dke_disk
                and     3
                jr      z, hke_txt          ; 67 / 71: the text alone
hke_pre:
                call    hke_pr              ; the prefix (66 / 68..70: "Disk ")
hke_txt:
                ld      hl, dke_txt
                jr      hke_skip
hke_skp1:
                ld      a, (hl)
                inc     hl
                or      a
                jr      nz, hke_skp1
hke_skip:
                djnz    hke_skp1            ; past B - 1 strings: HL = the code's suffix
hke_last:
                call    hke_pr              ; the suffix; A = 0
                ld      hl, DISK_FCB_NAME   ; two 0 bytes: BASIC skips E strings from HL, then prints one
                ld      (hl), a             ; the name's first byte (every file statement sets it again)
                dec     hl
                ld      (hl), a             ; DISK_FCB_DRV := 0, the default drive
                ld      e, 1                ; E = 1 as on the reference: one empty string skipped, the next
                                            ; printed (E = 0 hangs BASIC after the hand-over)
                ; Evidence: evidence/AE_errphl.out, evidence/AE_errpe_ref.out, evidence/AE_openkill_ref.out.
                ret                         ; not $FB23 (MS-BASIC hangs on it)
dke_file:       db      "File ", 0
dke_disk:       db      "Disk ", 0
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
; stub's own RET at $FECF), so later H.RUNC calls find a plain RET and phase 2 never repeats. A BASENT restart
; reruns INIT, which claims the hook again.
; Before phase 2 it calls the main ROM's start-up-screen routine and makes the second HIMEM claim.
hrunc_h:
                ld      hl, $C9C9           ; $FECB..$FECE; $FECF is the stub's own RET:
                ld      (H_RUNC), hl        ; all five RET, as the CF-3300 and the
                ld      (H_RUNC + 2), hl    ; VG-8020 + HBD-F1 leave the hook
                ; --- host contract item 4: the start-up-screen routine whose address the host's main ROM keeps
                ; at $7D2F (disk/docs/overview/boot-and-init.md, "H.RUNC"): read the word with RDSLT from the main ROM's slot
                ; (EXPTBL) and CALSLT it there, as the HBD-F1 / NMS 1200 do. It sets up the machine's start-up screen
                ; (TEXT1 on the VG-8020, SCREEN 1 on the Japanese machines) before MSX-DOS starts. RDSLT keeps HL and IX.
                ; Evidence: evidence/AE_dosref_zbcalls.out.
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
                ld      hl, DOS_RESV_TOP - GETWRK_AREA
                call    layout_rebuild      ; the H.RUNC claim: MSX-DOS runs with $DF93 (- N)
                call    init_p2             ; MSX-DOS: no return. Otherwise BASIC is next --
                call    dout_slot0          ; CLAIM_D + the HIMEM offset (DRVCNT: CTRL at set_ramad) + 25
                ld      de, -(62 - 37)
                add     hl, de
                ; (falls into hrunc_tail; reached only by hook_tab's H_RUNC row, by label.)
; hrunc_tail -- hrunc_h's end. The last claim, then FCB #1's mode := 0 (closed: it held the RAM's $FF fill, and
; MS-BASIC's start-up would otherwise treat #1 and #0 as cassette files -- 5 s each, interrupts off, the motor
; on). Not in layout_rebuild: at INIT's claim FCB #1 lies on the boot-scan stack.
; Then, on any BASIC zerobas's main included, what both reference disk ROMs do (measured on the VG-8020 + NMS
; 1200, the CF-2000 + NMS 1200 and the NMS 8250's own): never returns; BASIC's stack from its top, the screen
; cleared, BASIC's version line through CALBAS ($7D31), ours under it, then BASIC runs BUF+10 ($4173).
; Evidence: evidence/AE_bootgap_vg.out.
hrunc_tail:
                ld      a, $C9              ; $F368 / $F36B: RET under BASIC, the address kept, as the
                ld      (WA_JMPTAB), a      ; CF-3300 leaves them (its bodies live in RAM BASIC may take
                ld      (WA_JMPTAB + 3), a  ; with CLEAR); install_dos_env makes them JPs for MSX-DOS
                call    lr_abs              ; the last claim; DE = FCB #1
                xor     a
                ld      (de), a             ; FCB #1's mode := 0 (closed)
                ld      a, (TXTTAB + 1)     ; 0: a main ROM without BASIC (C-BIOS), so nothing to start. It
                or      a                   ; goes on by itself: C-BIOS tells that there is no cartridge
                ret     z
                ; BUF+9 := 0, RUN"AUTOEXEC.BAS, 0 and the trampoline behind it (BASIC reads to the 0), for either
                ; host, as the references' hand-over; the quote zeroed (plain RUN) when there is no AUTOEXEC.BAS, and
                ; once after a running program's restart ('B','B' -- the only mark INIT leaves standing -- cleared
                ; here: the CF-3300 does not run it again then).
                ; Evidence: evidence/AE_autoexec_ref.out, evidence/basent_autoexec.out.
                ld      hl, ho_tpl
                ld      de, LINEBUF + 9
                ld      bc, ho_tpl_end - ho_tpl
                ldir
                call    basent_pending      ; Z: 'B','B'
                jr      nz, hrt_find
                xor     a
                ld      (BASENT_REQ + 1), a ; the mark, cleared
                jr      hrt_plain
hrt_find:
                call    auto_find           ; CF: no disk, a bad boot sector, or no AUTOEXEC.BAS; A = 0 when found
                ld      hl, DSK_STAMP + 1   ; the look-up's reads set 256 interrupts back (CF kept): the first
                dec     (hl)                ; DSKCHG after start-up reads the disk, as on the references
                jr      nc, hrt_line
                xor     a
hrt_plain:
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
                ld      sp, (STKTOP)        ; the H.RUNC frames abandoned
                ld      a, 12
                rst     $18                 ; OUTDO (published): the screen cleared
                ld      ix, HO_VERLINE
                call    CALBAS              ; BASIC's version line (+ "Bytes free" on MSX1), and back
                ld      hl, disk_crlf
                call    hke_pr              ; CR LF first, as the references
                call    disk_show_banner    ; ours, under it
                jp      LINEBUF + 9 + (ho_tramp - ho_tpl)
ho_tpl:         db      0, "RUN", '"', "AUTOEXEC.BAS", 0
ho_tramp:                                   ; runs in BUF (page 3): ENASLT takes page 1 from us
                ld      a, (EXPTBL)         ; the main ROM's slot
                ld      h, $40
                call    ENASLT
                ld      hl, LINEBUF + 9     ; the jump state both references leave:
                ld      de, $000C           ; HL = BUF+9, DE = $000C, BC = $00F3, A = 0, Z, NC
                ld      bc, $00F3
                xor     a
                jp      HO_RUNBUF
ho_tpl_end:
; hkd_ds -- `d,s` at HL (CHRGTR's state): the drive (0..2; 3.. Bad drive name, not a byte Illegal function call),
; selected, then `,`, then the sector. out DE = the sector, HL past it, A = (HL).
hkd_ds:
                call    hkd_num             ; DE = the drive
                call    hkd_drv
                push    hl
                call    dsel_bdos           ; DSKI$ / DSKO$ go straight through DSKIO, past fat_mount
                pop     hl
                ld      a, (hl)
                cp      ','
                jr      nz, hkd_syn
                call    hkd_chr             ; past `,`
                call    hkd_num             ; DE = the sector
                ld      a, (hl)
                ret
; hkd_drv -- E = the drive (D = 0) into DK_FCB_DRV; else Illegal function call (not a byte) or Bad drive name
; (one the machine does not have), as on the CF-3300 for DSKF, DSKI$ and DSKO$. Out A = the drive.
hkd_drv:
                ld      a, d
                or      a
                ld      a, 5                ; (flags kept) not a byte: Illegal function call
                jr      nz, hkd_raise
                ld      a, (DRVCNT)
                cp      e                   ; (2 is B:, the swap prompt; 1 drive with CTRL held at power-on)
                ld      a, 62               ; Bad drive name
                jr      c, hkd_raise
                ld      a, e
                ld      (DK_FCB_DRV), a
                ret
hkd_chk:                                    ; after the sector I/O: CF = failed
                ld      a, (DISKOP_ERR)     ; the mapped code (70 offline, 69 I/O, ...)
                ret     nc
                db      $01                 ; `ld bc,nn` over hkd_syn's `ld a,2` (BC is dead here)
hkd_syn:
                ld      a, 2                ; Syntax error
hkd_raise:
                jp      hk_err_exit
; dskio_ext: the $4010 DSKIO entry (disk/init.asm). A WRITE through it (Cy = 1) comes from outside the engine
; (a disk tool's PHYDIO) and may hit the FAT span, so it invalidates the image first, without looking at which
; sectors the caller writes. A read leaves it. Registers as dskio takes them.
; Evidence: evidence/AE_dc_padwatch.out.
dskio_ext:
                push    af                  ; Cy = the direction
                ld      a, c                ; a media byte below $F8 is refused: A 12, Cy 1, B as asked
                cp      $F8                 ; as the CF-3300, with a disk or without
                                            ; (evidence/AE_media_sweep.out)
                jp      c, dxe_bad          ; zerobas's own C 0 calls go to dskio
                pop     af
                push    af
                call    c, img_inval        ; a write: the image first
                                            ; the last sector must fit 16 bits, then dskio
; dxe_wrap -- dskio_ext's tail: a transfer whose last sector DE + B - 1 (B 0: 256) does not fit 16 bits is
; refused before any sector: A 2 (not ready), Cy, B as asked, as the reference (disk/docs/bios/DSKIO.md, Errors).
; Evidence: evidence/XDSK6_run1.out.
dxe_wrap:
                push    hl
                ld      a, b
                dec     a
                ld      l, a
                ld      h, 0                ; HL = B - 1
                add     hl, de              ; Cy: the last sector is past $FFFF
                pop     hl
                jp      c, dxw_bad
                pop     af
                jp      dxe_go
; ms_getp -- H.GETP. Contract: disk/docs/hooks/H.GETP.md.
ms_getp:
                dec     hl
                dec     hl
                dec     hl
                dec     hl
                ld      a,(hl)
                and     a                   ; Z = not open, CF clear: the flags the reference leaves
                ld      iy,4
                jp      ch_drop
; ms_mki -- H.MKI. Contract: disk/docs/hooks/H.MKI.md. BASIC hands the argument unconverted (DAC / VALTYP):
; a float is truncated toward zero from its BCD digits here.
ms_mki:
                ld      a,(FACTYP)
                cp      2
                ld      hl,(FAC+2)
                jr      z,hkmi_store        ; an integer: DAC+2
                call    fac_mag             ; HL = |x| truncated, CF = past 65535
                jr      c,hkmi_ovf
                ld      a,(FAC)
                rla                         ; CF = the sign
                jr      c,hkmi_neg
                bit     7,h                 ; positive: at most 32767
                jr      z,hkmi_store
hkmi_ovf:
                ld      a,6                 ; Overflow
                jr      hkd_raise
hkmi_neg:
                xor     a                   ; HL = -HL
                sub     l
                ld      l,a
                sbc     a,a
                sub     h
                ld      h,a                 ; (A = H)
                ; |x| 1..32768 negates to $FFFF..$8000 (bit 15 set), 0 stays 0, 32769..65535 to $7FFF..$0001
                bit     7,h
                jr      nz,hkmi_store
                or      l
                jr      nz,hkmi_ovf
hkmi_store:
                ld      (FAC+2),hl          ; low byte first: MKI$'s packed form, at DAC+2 as an integer
                ld      c,2
                jp      ms_mkstr
; fmt_err: the motor off, A / F kept (FORMAT's error exit).
fmt_err:
                push    af
                call    mtoff
                pop     af
                ret
; --- the MSX-DOS devices in FCB calls: CON, AUX, NUL, LST, PRN ---
; The CF-3300 (the oracle, read as a black box) opens a device name in FOPEN / FMAKE whatever the extension and drive (CON.TXT, B:CON): A 0, FCB
; +20..21 the date, +24 $F8 + the device (CON $FF, AUX $FE, NUL $FD, LST $FC, PRN $FB), +25 the carried
; directory index (DIR_LAST: where the last search stopped, evidence/DLOC_run.out), the rest of
; +14..31 zero, no disk access and no file made. A write to a device FCB answers A 0 and HL the count; CON
; prints the DTA up to a ^Z, the other devices take the data here. FCLOSE answers 0 (close_read: +24's $C0).
; Evidence: evidence/DEVNX_run1.out, evidence/DEVNX2_run1.out.
; dev_name -- Z iff the FCB at DE names a device; then C + $FA is its +24 code and HL its row's end in dev_tab.
; DE kept; trashes A, B, HL.
dev_name:
                push    de
                ld      hl, 4
                add     hl, de
                ld      a, (hl)
                cp      ' '
                jr      nz, dn_out          ; a 4th name letter: not a device
                ld      hl, dev_tab
                ld      c, 5
dn_lp:
                pop     de
                push    de
                inc     de                  ; DE = the name
                ld      b, 3
                call    nmc_lp
                jr      z, dn_out
                inc     hl
                djnz    $-1                 ; HL = the next row
                dec     c
                jr      nz, dn_lp
                inc     c                   ; NZ: no device
dn_out:
                pop     de
                ret
dev_tab:        db      "CONAUXNULLSTPRN"   ; C = 5 .. 1
; dev_open -- FOPEN / FMAKE's first act: IX := DE, the FCB. A device name is answered here, for the body's
; caller: the FCB filled as above, A 0, HL 0. Anything else goes on to fcb_drv (the drive select).
dev_open:
                push    de
                pop     ix
                call    dev_name
                jp      nz, fcb_drv
                pop     hl                  ; the body's return: answered here
                ld      a, c
                add     a, $FA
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
                call    fcb_rec
                inc     hl                  ; R + 1
                call    fcb_setrec          ; CR / EX := R
                jr      dws_set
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
                ld      a, (ix+24)
                inc     a
                and     $3F                 ; CON 0 ($FF, or $BF after its read's ^Z), PRN $3C, LST $3D
                ld      (P1_DEST + 1), a    ; the device, for dw_char (the bounce word is idle here)
                cp      $3E                 ; C: CON, PRN or LST; AUX and NUL print nothing
                call    c, dw_con
                pop     hl
dw_done:
                jp      clr_f306            ; A 0, $F306 0
; dw_chk -- IX := DE. A file: on to fcb_drv, back to the body. A device: the body's return is dropped and
; the entry's own step runs next, its caller's caller waiting.
dw_chk:
                push    de
                pop     ix
                bit     7, (ix+24)
                pop     hl                  ; the entry's step
                jp      z, fcb_drv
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
                jr      z, k56_sp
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
k56_sp:
                ld      bc, 0
                scf                         ; Z from the compare, Cy
                ret
; fcb_ix / fcb_drv -- an FCB function follows the FCB's own drive, BASIC's open files (dop_fill) as MSX-DOS's: the CF-3300 asks
; "Insert diskette for drive B:" for `DIR B:MSX*.*`, then for `DIR A:..` (measured). The DOS
; kernel's FCB copy (DE $DA40) arrives with drive byte $80 + the named drive ($80 the default, $81 A:,
; $82 B:); DK_FCB_DRV (mnt_keep's input to dsel_bdos) is otherwise written by BASIC's parser. Each
; BDOS FCB body calls one of these at its head, before anything can mount: FOPEN, FCLOSE, FMAKE, FDEL,
; FREN, FSIZE, SFIRST, RDSEQ / WRSEQ, RDRND / WRRND, RDBLK / WRBLK, WRZER and SNEXT (its DE is the search
; FCB the DOS kernel kept from SFIRST, so an FCB call on the other drive in between does not move the
; search; the CF-3300 asks for the search's drive again, measured). Not SETRND (no disk access). A
; drive past B: is stored as it is and dsel_bdos's DOS arm leaves the selection alone.
; A file open on A: is written there after a use of B: (the swap prompt asks for it), as on both references.
; GETALLOC (no FCB) takes its drive from E (getalloc_body).
;   in  DE = the FCB. out (fcb_ix) IX = DE. Clobbers AF only.
; Evidence: evidence/AE_xd_snext_scr.out, evidence/drvb_probe.py, evidence/phydrv.out.
fcb_ix:
                push    de
                pop     ix
fcb_drv:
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
; NAME's old file not found (hkn_a, disk/kernel-filecmd.asm).
hkn_nf:
                xor     a                   ; 0 = old file not found -> ERR 53
                jp      hkn_done
; (BSAVE and BLOAD's H.PARD divert, disk/kernel-binio.asm.)
; mpd_div -- A = the drive. When BASIC's slot 3 is the word BSAVE's or BLOAD's name parse returns to (the call,
; not the statement: a THEN clause or a nested call is told apart as on the reference), it := BSV_STUB, a CALLF
; to bsv_go. Called from ms_pard with one word pushed (so the handler's entry SP is 8 above this routine's
; after its two pushes). HL, DE kept.
; Evidence: evidence/AE_pardret_ref.out, evidence/AE_pardcaller_ref.out.
mpd_div:
                push    hl
                push    de
                ld      (BSV_DRV),a
                call    cf_frame
                add     a,8+6+1             ; the handler's entry SP, the inter-slot frame, slots 0..2, high byte
                ld      l,a
                ld      h,0
                add     hl,sp
                ld      a,(hl)
                cp      HO_BSAVE_RET >> 8   ; BLOAD's word has the same high byte
                jr      nz,mdv_out
                dec     hl
                ld      a,(hl)
                sub     HO_BLOAD_RET & $FF  ; BLOAD: 0
                jr      z,mdv_ok
                cp      (HO_BSAVE_RET - HO_BLOAD_RET) & $FF
                jr      nz,mdv_out          ; BSAVE: $CC, bit 7 set and bits 0, 1 (,R ,S) clear
mdv_ok:
                ld      (BSV_FL),a
                ld      de,BSV_STUB
                ld      (hl),e
                inc     hl
                ld      (hl),d
                ex      de,hl
                ld      de,bsv_go
                call    install_hook        ; RST 30h / this ROM's slot / bsv_go / RET
mdv_out:
                pop     de
                pop     hl
                ret
; cf_frame -- A := the bytes CALLF leaves on the stack under a hook's handler: 3 words, 7 when this ROM's slot is
; expanded. Only A and F change.
cf_frame:
                ld      a,(HOOK_SLOT)
                rla                         ; Cy = expanded
                sbc     a,a
                and     8
                add     a,6
                ret
                ds      $75A5 - $, $00
                ret                     ; $75A5: a kernel entry with no body: returns at once

; fcb_mark_written -- what a WRITE does to the FCB at IX: +20..21 := the date (0821h on a CF-3300 as it
; starts), +22..23 := the time (0 without a clock), and +24's 40h cleared. Trashes A, BC, DE, HL
fcb_mark_written:
                call    stamp_now
                ld      (ix+20), e
                ld      (ix+21), d
                ld      (ix+22), l
                ld      (ix+23), h
                res     6, (ix+24)
                ret

; fmake_fcb_fill -- FMAKE's FCB fields as the CF-3300 fills them: +20..21 the date 0821h, +24 40h, +25 the
; entry's index in the root directory. in: IX = the FCB, FWR_DIRSEC/FWR_DIROFF from
; fat_dir_create.
fmake_fcb_fill:
                call    fcb_mark_written    ; +20..23 the date and time
                ld      (ix+24), $40
                call    dir_index_fwr
                ld      (DIR_LAST), a       ; the new entry is where the search stopped (DLOC step 6)
; fcb_dirloc -- FOPEN's FCB +25 := the found entry's index (as the CF-3300): DIR_LAST, which fat_find's
; found exit has just set (dl_here). IX = the FCB; trashes A.
fcb_dirloc:
                ld      a, (DIR_LAST)
                ld      (ix+25), a
                ret

; dir_index_fwr -- dir_index of the entry an open-for-write file located
; (FWR_DIRSEC / FWR_DIROFF).
dir_index_fwr:
                ld      de, (FWR_DIRSEC)
                ld      hl, (FWR_DIROFF)
; dir_index -- A := a root-directory entry's index: (sector - first root
; sector) x 16 + offset / 32. in: DE = its sector, HL = its byte offset (< 512).
dir_index:
                add     hl, hl
                add     hl, hl
                add     hl, hl              ; H = offset / 32
                ex      de, hl              ; HL = the sector, D = offset / 32
                ld      bc, (FAT_FIRSTROOT)
                ld      a, l
                sub     c                   ; A = the sector's index in the root (HL is dead after)
                add     a, a
                add     a, a
                add     a, a
                add     a, a
                add     a, d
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

; wrblk_seek -- WRBLK's first positioning in a call, by clusters.
; The file has a first cluster (the caller checked). Target cluster index ci =
; sector / spc; the walk starts from FCB +28/+30 when that is at or before ci
; (else from FAT_FIRSTCLUS) and reads only FAT sectors. If the chain ends
; first, the iterator stops on the last real cluster marked exhausted, and the
; returned step count lets wrblk_read_or_extend_sector grow it from there.
;   in:  BC = the target sector-in-file, IX = the FCB, fat_open done
;   out: BC = wrblk_read_or_extend_sector steps still to take (>= 1);
;        FAT_CURCLUS/FAT_CLUSSEC set for the first of them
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
                inc     sp
                inc     sp                  ; drop the saved cluster
                dec     de
                jr      ws_walk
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

; wrblk_fcb_keep -- after a WRBLK, the FCB carries what the CF-3300's does: +16..19 the size, +26 the first
; cluster, +28/+30 the cluster last written and its index in the chain.
;   in:  IX = the FCB; BDOS_WRBYTES = the new size; FAT_FIRSTCLUS; and, when the
;        call positioned (WRBLK_CURVALID), FAT_CURCLUS / WRBLK_CURSEC
wrblk_fcb_keep:
                call    fcb_size_keep       ; +16..19
                call    set_first
                call    fcb_mark_written    ; +20..23 date/time, +24's 40h cleared
                ld      a, (WRBLK_CURVALID)
                or      a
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
set_c28:
                ld      (ix+28), l
                ld      (ix+29), h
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

; ci_cache -- HL = ci, a cluster index; IX = the FCB, whose +28..29 hold the last
; cluster accessed and +30..31 its index. Out Cy = 0: walk HL = ci - that index steps
; from BC = that cluster; Cy = 1: walk from the first cluster (the cache is past ci,
; or holds no real cluster). DE = the cached index; A clobbered.
ci_cache:
                ld      e, (ix+30)
                ld      d, (ix+31)
                or      a
                sbc     hl, de              ; HL = ci - the cached index
                ld      c, (ix+28)
                ld      b, (ix+29)          ; BC = the cached cluster
                ret     c                   ; past ci
                ld      a, b
                or      a
                ret     nz                  ; Cy = 0: a real cluster
                ld      a, c
                cp      2                   ; Cy = 1: 0 or 1, no cluster
                ret

; k47b2_seek -- RDBLK's positioning.
;   in:  IX = the FCB, RDBLK_RECSIZE resolved
;   out: Cy = 1 nothing to deliver (unreadable disk, or RR x RS past the end);
;        Cy = 0 positioned -- BDOS_BYTESLEFT, FAT_CURCLUS/FAT_CLUSSEC,
;        RDBLK_BUFPOS primed, FCB +28..31 := the cluster holding O and its index
; RS and wrblk_off24 come first, then the "never mounted" test, so SEQREAD (srd_pos) can enter at k47b2_at with
; its own WRBLK_REC; the BUFPOS prime / k47b2_mid read is RDBLK's and INPUT#'s alone, so k47b2_at returns
; after the +30 store.
k47b2_seek:
                ld      hl, (RDBLK_RECSIZE)
                ld      (WRBLK_RS), hl
                call    wrblk_off24         ; WRBLK_REC = O, the 24-bit start BYTE offset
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
; unreadable or O > size; Cy = 0 with BDOS_BYTESLEFT, FAT_CURCLUS / FAT_CLUSSEC and
; +28..31 set.
k47b2_at:
                call    mnt_if              ; "never mounted", or A's image invalidated
                ret     c                   ; unreadable disk -> EOF, nothing delivered
                ; BDOS_BYTESLEFT := size (FCB+16..19) - O; past the end -> EOF
                ld      a, (ix+16)
                ld      hl, WRBLK_REC
                sub     (hl)
                ld      (BDOS_BYTESLEFT), a
                ld      a, (ix+17)
                inc     hl
                sbc     a, (hl)
                ld      (BDOS_BYTESLEFT + 1), a
                ld      a, (ix+18)
                inc     hl
                sbc     a, (hl)
                ld      (BDOS_BYTESLEFT + 2), a
                ld      a, (ix+19)
                sbc     a, 0
                ld      (BDOS_BYTESLEFT + 3), a
                ret     c                   ; O > size: nothing to deliver
                ; HL := O >> 9 (the sector index in the file; O is 24-bit)
                ld      hl, (WRBLK_REC + 1)
                call    hl_shr1
                call    ws_hl               ; FAT_CURCLUS / FAT_CLUSSEC; DE = ci
                ld      hl, (FAT_CURCLUS)
                call    set_c28
                ex      de, hl
                jp      set_c30
; --- two of the RANDOM record engine's helpers (own code) ---

; rnd_cmp -- CF = A:HL (24 bits) < the row's size (+16..19, 32 bits). IX = the
; row; A and HL are kept, DE is not.
rnd_cmp:
                push    hl
                ld      e, (ix+16)
                ld      d, (ix+17)
                or      a
                sbc     hl, de
                ld      l, a
                ld      h, 0
                ld      e, (ix+18)
                ld      d, (ix+19)
                sbc     hl, de
                pop     hl
                ret

; srd_pos -- SEQREAD's first act (wrseq_rd, IX = the FCB). The CF-3300 reads the record the FCB names,
; EX * 128 + CR: after RDRND RR 6 (CR 6) it reads record 6 and leaves CR 7. Also seeds BDOS_DTA.
; Positioned per call from the FCB, as RDBLK: O = R x 128; O at or past the size is end of file with nothing
; changed (Cy = 1); otherwise k47b2_at positions (BYTESLEFT, FAT_CURCLUS / CLUSSEC, +28 / +30 -- a walk from
; the FCB's own running cluster, FAT sectors only), RECIDX := R & 3, and srd_load fetches the sector unless
; DBUF_TAG names it. Out: Cy = 1 nothing to deliver; Cy = 0 ready for bsr_have.
; Evidence: evidence/bdosfcb_run4.out.
srd_pos:
                call    dta_from_dos
                call    fcb_rec             ; HL = R
srd_hl:                                     ; (rrnd_position: HL = RR)
                ld      a, l
                and     RECPERSEC - 1       ; R & 3
                ld      (BDOS_RECIDX), a
                ld      a, h
                srl     a                   ; A = R >> 9, O's top byte
                call    hl_x128             ; HL = O & $FFFF (A kept)
                call    rnd_cmp             ; Cy = O < the size
                ccf
                ret     c                   ; O >= size: end of file, the FCB untouched
                ld      (WRBLK_REC), hl
                ld      (WRBLK_REC + 2), a  ; WRBLK_REC = O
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
; mulacc_cmp -- WRBLK_MULACC vs FAT_FILESIZE, 32-bit unsigned, MSB first: Z = equal,
; Cy = MULACC below. Shared by wrblk_zero_path and wrblk_size_max. Clobbers A, HL, DE, B (16-bit `dec` and
; `djnz` keep the last `cp`'s flags); both callers load DE / BC before they use them.
mulacc_cmp:
                ld      de, WRBLK_MULACC + 3
                ld      hl, FAT_FILESIZE + 3
                ld      b, 4
mc_lp:
                ld      a, (de)
                cp      (hl)
                ret     nz
                dec     de
                dec     hl
                djnz    mc_lp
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
; hl_cmp_de -- HL - DE for the flags (Cy = HL below).
hl_cmp_de:                                  ; also zb_host_cmp's tail
                or      a
                sbc     hl, de
                ret
; ms_node -- H.NODE: the default drive, 0. Contract: disk/docs/hooks/H.NODE.md.
ms_node:
                xor     a
                ret
; WRBLK's exits (disk/kernel-wrblk.asm): an I/O error answers A = 2; every exit returns HL = the requested count.
wrblk_ioerr:
wrblk_ioerr2:
                ld      a, 2                ; generic FDC I/O error (fdc_read_data convention)
wrblk_fin_req:
                ld      hl, (WRBLK_REQ)     ; (= 0 on the zero path)
wrblk_finish:                              ; shared tail: dispatcher-flag rule, A / HL preserved
                jp      rrnd_finish         ; clr_f306 touches only A / F / $F306, so HL needs no push / pop
; dnb_line -- CON's next line into FAT_MBUF, as BUFIN reads it (conin_line_body: echo, BS, ^U, ^C), at most 125
; keys, then an LF stored after the CR (dnb echoes it when it is delivered): +1 = keys + 2. Out: E = 0,
; HL = BDOS_BYTESLEFT + 3 := $80.
dnb_line:
                call    dtag_clr            ; the line goes over FAT_MBUF
                ld      de, FAT_MBUF
                ld      a, 125
                ld      (de), a
                call    conin_line_body
                ld      hl, FAT_MBUF + 1
                ld      a, (hl)
                add     a, 2
                ld      (hl), a
                ld      e, a
                ld      d, 0
                add     hl, de
                ld      (hl), 10            ; FAT_MBUF + 3 + keys: LF after the CR
                ld      hl, BDOS_BYTESLEFT + 3
                ld      (hl), $80
                ld      e, d
                ret
; ms_cvi -- H.CVI: ms_cv with C = 2 (disk/kernel-rdblk.asm).
ms_cvi:
                ld      c,2
                jp      ms_cv
; choice — CHOICE, the format menu. Contract: disk/docs/bios/CHOICE.md. The text is choice_txt
; (kernel-date.asm), the CF-3300's as a program is handed it (oracle): 82 bytes, CR LF first,
; ",double track" with no space, CR LF CR LF last.
choice:
                ld      hl, choice_txt
                ret


; ms_timi -- H.TIMI: the drive motor's switch-off. DSKIO's end loads MOTOR_CNT and the motor's start clears it
; (fdc_prep); each interrupt counts it down, and the one that reaches 0 turns the motor off (mtoff), one write,
; as the CF-3300 does 2.0 s after its last command. Then whatever held H.TIMI before this ROM claimed it runs
; (TIMI_SAVE), with A and every register as the interrupt passed them.
; Evidence: evidence/AE_motorram.out.
ms_timi:
                push    af
                push    hl
                ld      hl, MOTOR_CNT
                ld      a, (hl)
                or      a
                jr      z, mt_chain         ; nothing counting
                dec     (hl)
                call    z, mtoff
mt_chain:
                pop     hl
                pop     af
                jp      TIMI_SAVE
; clk_rd1 -- A := the clock chip's register C (four bits), C - 1. B kept.
clk_rd1:
                ld      a, c
                dec     c
                out     (CLK_REG), a
                in      a, (CLK_DATA)
                and     $0F
                ret
                ds      $77B8 - $, $00
                ret                     ; $77B8: a kernel entry with no body: returns at once
; --- the RANDOM record engine's chain walk (own code) ---
; IX = the channel's row.

; cr_dir -- close_read's write of a written file's entry: its size and first cluster, from the FCB. The
; CF-3300 writes the entry at FCLOSE only. Reached only for a file the SEQUENTIAL writer did not write
; (bdos_close sends that one to its own path): WRBLK keeps +16 / +26 current (wrblk_fcb_keep), WRRND +16
; (wrrnd_extend), FOPEN / FMAKE +26. in DE = the FCB; out CF = an I/O error, else HL = the FCB + 25.
cr_dir:
                push    de
                pop     ix                  ; IX = the FCB (wrblk_fcbstate's contract)
                call    wrblk_fcbstate      ; FAT_FIRSTCLUS / FAT_FILESIZE / the entry
                ret     c
                call    cr_copy1            ; -> BDOS_WRFIRST / BDOS_WRBYTES, then
                ret     c                   ; then close_read patches and writes
                push    ix
                pop     hl
                ld      de, 25
                add     hl, de              ; HL = the FCB + 25
                ret
bb_version:
                ld      hl, $0022           ; MSX-DOS 1 answers version 2.2
                ld      b, h
                ld      a, l
                ret
; fcb_rs -- DE := the record size of the FCB at IX (+14..15), 0 taken as 128 (MSX-DOS block I/O); A clobbered.
; WRBLK's, RDBLK's and a device WRBLK's.
fcb_rs:
                ld      e, (ix+14)
                ld      d, (ix+15)
                ld      a, d
                or      e
                ret     nz
                ld      e, RECSIZE
                ret
; rs_mbuf -- logical sector DE into FAT_MBUF, the metadata buffer (directory sectors, the mount's
; sector 1). The read is skipped when FAT_MBUF holds that sector already (DIR_TAG) and the mount is
; kept (IMG_ST bit 0): a full mount, a swap, FORMAT, DSKO$ and the $4010 writes clear the bit, and the
; full mount reads sector 1 through here before img_load sets it again, so a tag from another disk
; never survives. Both references skip the same reads.
; Out: Cy = 0, A = 0 held or read; Cy = 1 the read failed (A = the DSKIO code), no tag.
; Evidence: evidence/AE_dirtag.out, evidence/AE_closedir.out.
rs_mbuf:
                ld      a, (IMG_ST)
                rrca
                jr      nc, rsm_rd          ; no kept mount: read
                ld      hl, (DIR_TAG)
                or      a
                sbc     hl, de
                jr      nz, rsm_rd
                xor     a                   ; held: A = 0, Cy = 0, as a read's success
                ret
rsm_rd:
                ld      (DIR_TAG), de
                ld      hl, FAT_MBUF
                call    read_sector
                ret     nc
; dtag_clr -- FAT_MBUF holds no disk sector any more (DIR_TAG := $FFxx). Keeps every register and flag.
dtag_clr:
                push    hl
                ld      hl, DIR_TAG + 1
                ld      (hl), $FF
                pop     hl
                ret
; dw_char -- one byte of a device write (dw_con, disk/kernel.asm): E to the screen when the device in
; P1_DEST + 1 is CON (0), else to the printer. BC, DE, HL kept by both.
dw_char:
                ld      a, (P1_DEST + 1)
                or      a
                jp      z, conout_body
                jp      lstout_body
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
                jp      nc, dp_out
                ld      c, 0
                call    dp_err
                jp      dp_out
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
; Reuses the byte-granular rdblk_getbyte/fat_open engine (disk/driver.asm) with its own record loop.
; CLEAN-ROOM: our own file layer streaming into the caller's own DTA; COMMAND.COM
; is data we copy, never disassembled. Contract from the public map.grauw.nl
; _RDBLK doc + black-box behavioural characterisation (§1).
; k_47B2 is fat.asm's `jp` at $47B2 itself. A pinned kernel entry with no body is a `ret` at its own address,
; as this one.
k_782B:         ret

; fcb_next -- the FCB's record + 1: CR / EX := R + 1, HL = it.
fcb_next:
                call    fcb_rec
                inc     hl
                jp      fcb_setrec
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
; block (xb_ram) call them, and under MSX-DOS $F368 / $F36B jump to them (build_wa_table): the relocated kernel CALLs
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
                pop     hl
                pop     de
                pop     bc
                pop     af
                ret
p1_blit_end:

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
res_print_tmpl:
                call    WA_JMPTAB       ; $F368: page 1 to the disk ROM
                jp      rp_rom
res_print_end:

; install_res_print -- copies res_print_tmpl to RES_PRINT ($F1C9). Reached by a `call` from build_resident
; (init.asm), as install_f365 is.
install_res_print:
                ; DRVINT ($FB21 drives on interface 1, $FB22 its slot): the CF-3300 holds 2 / $87 from the prompt
                ; on (black-box probe); with C-BIOS's 0 / 0 a program that finds the disk ROM through them would
                ; call DSKIO / DSKCHG / GETDPB direct, CALSLT slot 0. DRVCNT ($F347) and DRVTBL+0 ($F348) lie in
                ; that order already: one word (init's callers set both first).
                ; Evidence: evidence/dskent_drvtbl.out.
                ld      hl, (DRVCNT)        ; L = the drive count, H = DRVTBL+0 = our slot
                ld      ($FB21), hl
                ld      hl, res_print_tmpl
                ld      de, RES_PRINT
                ld      bc, res_print_end - res_print_tmpl
                ldir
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

