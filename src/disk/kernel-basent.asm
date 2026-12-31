; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
; Part of zerobas-disk, included by disk.asm in layout order (build with `pasmo -I disk`).
; BASENT, ASCII LOAD, CALL FORMAT, CALL SYSTEM, init_gate and the RANDOM record writer.
; CLEAN-ROOM: every constant, address and algorithm here traces to a public source
; or a black-box oracle probe; nothing is derived from disassembly. See zerobas's disk/PROVENANCE.md.

; ===== BASENT, "start BASIC" from MSX-DOS ======================================
; COMMAND.COM's BASIC command reaches the disk ROM's $4022 (traced on the CF-3300 as a
; black box). The CF-3300 then shows a fresh BASIC: the full banner, `Disk BASIC version 1.0`, `Ok`.
; Ours goes back into the second half of its own start, what H.RUNC does at power-on: the memory is laid out again, and BASIC
; begins through its fixed entries, with any BASIC. No INIT runs again and every hook stays, as on the references. A
; mark says that the date is kept and MSX-DOS not booted again.


; dnb -- CON's next typed byte for the transfer loop (dev_seek), a new line read when the held one is used up.
; IX = the FCB, kept. Out: A = the byte, Cy = 0.
dnb:
                ld      hl, WRBLK_REC
                ld      e, (hl)             ; E = the index in the line
                ld      a, (FAT_MBUF + 1)
                cp      e
                call    z, dnb_line         ; used up: the next line (E = 0, HL = WRBLK_REC)
                inc     (hl)
                ld      d, 0
                ld      hl, FAT_MBUF + 2
                add     hl, de
                ld      a, (hl)
                cp      $1A
                jp      z, dnb_z            ; ^Z (disk/kernel-chanrand.asm)
                cp      $0A
                ld      e, a
                call    z, conout_body      ; the line's LF is echoed as it is delivered: a read that
                                            ; stops at the CR leaves the cursor on the line, as the CF-3300
dnb_ok:
                or      a                   ; Cy = 0
                ret
; name_set -- SRCH_NAME := the 11 bytes at HL as the directory has them: 229 marks a deleted entry there, so a name that begins
; with it is stored with 5, as on the originals. Clobbers AF, BC, DE, HL. name_e5s: the same for the name in SRCH_NAME.
; name_e5 -- (HL) = A: 229 becomes 5 and 5 becomes 229; another byte stays. Keeps BC, DE, HL.
; Evidence: evidence/fcbname229.out.
name_set:
                ld      de, SRCH_NAME
                call    ldir_11
name_e5s:
                ld      hl, SRCH_NAME
                ld      a, $E5
name_e5:
                cp      (hl)
                ret     nz
                xor     $E0
                ld      (hl), a
                ret
; ldir_11 -- LDIR of 11 bytes.
ldir_11:
                ld      bc,11
                ldir
                ret
; dsel_img -- the drive this operation named, selected (the swap prompt when it is the other one, MSX-DOS too);
; Cy = the FAT image is loaded and valid (IMG_ST bit 0).
dsel_img:
                ld      a, (DK_FCB_DRV)
                call    dsel_bdos
                call    img_base
                ld      a, (de)
                cp      $F8                 ; not a media ID: a program had this memory (ram_ours), so the image is
                ld      a, (IMG_ST)         ; no FAT any more and is not written either
                jr      nc, dsi_out
                call    img_none
dsi_out:
                rrca
                ret
rdrnd_body:
                call    fcb_ix              ; IX = kernel FCB-copy pointer, its drive
                call    rrnd_position       ; CR / EX first: past the end of the file too (A = 1)
                jp      c, rrnd_eof
                call    bsr_have            ; A = $00 record delivered
                jp      wrrnd_ok            ; CR, EX and the cluster fields, as WRRND / WRZER

; (The record writes' failure, disk/kernel-chanout.asm.)
; ft_blk -- HL = file A's block, from BASIC's FILTAB list (dbk_have, ms_blk, hkk_open_check). Clobbers A, DE.
ft_blk:
                add     a, a
                ld      e, a
                ld      d, 0
                ld      hl, (FILTAB)
                add     hl, de
                jr      hl_at
; fmt_rle -- C runs (count, byte; a count of 0 is 256) from HL to DE.
fmt_rle:
                ld      b, (hl)
                inc     hl
                ld      a, (hl)
                inc     hl
fr_put:
                ld      (de), a
                inc     de
                djnz    fr_put
                dec     c
                jr      nz, fmt_rle
                ret
                ds      $5E10 - $, $00
; $5E10 is an entry point mb.dsk's boot code calls; on the VG-8020 + NMS 1200 it starts BASIC and
; AUTOEXEC.BAS runs without a date question. It falls into basent_body, the boot-loader restart,
; which asks the date only when the disk has no AUTOEXEC.BAS.
mb_5e10:
; basent_body -- $4022.
; When MSX-DOS never started (the mark is not DOS_SIG -- a boot code that could not open
; MSXDOS.SYS jumps here from inside dos_go, whose mark is DOS_TRY), the restart asks the
; date first, as both references do; MSX-DOS's own `BASIC` (DOS_SIG) does not ask.
; A BASIC program calling $4022 after the boot (the mark is neither DOS_SIG nor DOS_TRY) gets a fresh
; BASIC and nothing else: no date question, and AUTOEXEC.BAS does not run again, as on the CF-3300
; (MemMan's installer does this on a machine with no mapper).
; The mark's first byte becomes 'B', a restart is pending; the second one stays 'S' (from MSX-DOS) or 'T' (from a boot
; loader), and is 'B' from a program.
; Evidence: evidence/basent_autoexec.out, evidence/bootdate_run.out.
basent_body:
                di
                call    dbuf_drop           ; the text goes over the held sector
                call    dbt_clr             ; and over the sector the tag names (RDBLK's and SEQREAD's cache)
                ld      hl, BASENT_REQ
                ld      a, (hl)
                ld      (hl), 'B'
                inc     hl
                cp      low DOS_SIG         ; 'D': DOS_SIG and DOS_TRY share it
                jr      z, bb_mark
                ld      (hl), 'B'           ; from a running program
bb_mark:
                ; What was typed behind MSX-DOS's BASIC, for hrunc_tail: a length byte and the text, and a 0 here.
                ld      hl, $0080
                ld      de, SECTOR_BUF
                ld      c, (hl)
                ld      b, 0
                inc     bc                  ; not `inc c`: from a boot loader $0080 can be anything, $FF too
                ldir
                ex      de, hl
                ld      (hl), b
bb_leave:
                ld      sp, $F2EC           ; the caller's stack may lie where BASIC comes
                call    br_mainin_tmpl      ; page 0: the BIOS
                call    cart_basic          ; a cartridge with a BASIC program: the machine starts again and runs it; the mark keeps
                jp      nz, 0               ; MSX-DOS away
                ld      l, b
                ld      h, b
                ld      (DISKVE), hl        ; no disk-error handler of MSX-DOS's
                ld      (BREAKV), hl
                ld      hl, (TXTTAB)        ; an empty program: hrunc_tail writes its two zeros
                inc     hl
                inc     hl
                ld      (VARTAB), hl
                ld      (STREND), hl        ; the number of free bytes on the screen counts from here
                call    dos_claim
                ld      sp, (STKTOP)
                ei
                jp      hr_again            ; H.RUNC's part once more: no INIT runs, and every hook stays
; dw_dev -- A := the device of the FCB IX: CON 0 (its +24 $FF, or $BF after its read's ^Z), PRN $3C, LST $3D; Z = CON.
dw_dev:
                ld      a, (ix+24)
                inc     a
                and     $3F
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
; fmk_full -- fmk_dir found no slot: Cy = 1, and 67 (Too many files) pending unless reading the directory failed.
fmk_full:
                call    din_err
                ret     nz
                ld      a,67
                ld      (DISKOP_ERR),a
                ret
; bld_vram -- BLOAD ,S and BSAVE ,S: HL bytes between VRAM at DE and the file. As the CF-3300 (evidence/
; AE_loadregs.out: BLOAD ,S is one RDBLK of the whole length into the free RAM, then the copy; evidence/
; AE_savespeed.out: its BSAVE ,S writes 4 KB in 5 sector commands), each pass moves as much as ram_room holds: one
; RDBLK then LDIRVM, or LDIRMV then one WRBLK; with under 256 B free, through the record's 256 B. SAVEND is the
; buffer and SAVENT the bytes of the pass, as on six reference machines (evidence/diskbasic_bin_ref.out).
bld_vram:
bv_lp:
                ld      a,h
                or      l
                jp      z,bin_end
                push    hl                  ; [the bytes left]
                push    de                  ; [the VRAM address]
                call    buf_room            ; HL = the room, DE = the buffer
                ld      (SAVEND),de
                pop     de
                pop     bc
                push    bc
                push    de
                or      a
                sbc     hl,bc
                add     hl,bc               ; CF: the room is under the bytes left
                jr      c,bv_n
                ld      h,b
                ld      l,c                 ; HL = the bytes left, all of them
bv_n:
                ld      (SAVENT),hl
                call    bin_wr
                ld      hl,(SAVENT)
                ld      de,(SAVEND)
                jp      nz,bv_wr            ; BSAVE
                call    rd_blkc              ; HL = the bytes read
                ld      a,h
                or      l
                jp      z,bv_done           ; the file ended
                ld      b,h
                ld      c,l
                pop     de                  ; the VRAM address
                push    de
                ld      hl,(SAVEND)
                push    bc
                call    $005C               ; LDIRVM: BC bytes HL -> VRAM DE
bv_adv:
                pop     bc
                pop     hl
                add     hl,bc               ; the next VRAM address
                ex      (sp),hl
                or      a
                sbc     hl,bc               ; the bytes left
                pop     de
                jr      bv_lp
; --- CALL SYSTEM / _SYSTEM (sys_stmt) -- back to MSX-DOS (oracle: CF-3300) ---
; Measured on the CF-3300 as a black box:
;   * booted from a data disk: Illegal function call (5);
;   * booted into MSX-DOS, then BASIC: back at A> -- a WARM return (no banner, no
;     date prompt, no AUTOEXEC.BAT; the screen and its mode kept), every open file
;     CLOSED first, MSXDOS.SYS and COMMAND.COM read from the disk again (with
;     MSXDOS.SYS deleted the disk's own boot code says Boot error; without
;     COMMAND.COM, MSXDOS.SYS asks for the DOS disk);
;   (BASIC owns the file blocks, so they are closed through MS-BASIC's close-all, $6C1C)
;   * a disk in the drive that does not boot: Syntax error; `SYSTEM("DIR")` or any
;     tail: Syntax error; a program line behaves as a typed one.
; So this runs INIT's own hand-off (init.asm boot_disk_go: steps 4-7) from BASIC,
; with MSX-DOS's cold/warm seed $F340 set non-zero (WARM) and without
; INIT's screen clear (dos_clear_screen). Without the seed DOS starts cold here -- banner and
; date prompt. On the CF-3300 $F340 reads 243 after both kinds of boot, so the
; cell is DOS's warm flag, not a "booted DOS" mark.
; BASIC's stack ($F380 down) is already in the area INIT's boot stack uses,
; clear of everything the boot loads, so it stays.
; "Booted into MSX-DOS" is the work-area cell $F346, as on the CF-3300: set_ramad
; clears it, MSXDOS.SYS's $50A9 call sets it to 255, and a program may POKE it.
;   in   HL = the text after the name (sys_stmt, from stmt_hdl)
;   out  never returns: MSX-DOS, or an error raised in main (DISKOP_ERR)
; Evidence: evidence/callsystem_gate_noseed.out, evidence/callsystem_run.out.
hsy_end:
                call    call_end
                call    ram_ours
                ; The CF-3300 goes by the work-area cell $F346 -- 0 after a data-disk boot, 255
                ; once MSX-DOS ran; POKE 1 then CALL SYSTEM boots DOS, POKE 0 after a
                ; DOS boot is Illegal function call.
                ; Evidence: disk/docs/fixed/50A9.md.
                ld      a,(DOS_F346)
                or      a
                ld      a,5                 ; MSX-DOS never booted: Illegal function call
                jr      z,hsy_err
                ld      ix,$6C1C            ; MS-BASIC's close-all: the open files written and closed
                call    CALBAS              ; (evidence/AE_clsall.out)
                di                          ; the DOS boot below runs masked
                ; The function-key row goes before the disk is tried: at A> the CF-3300 has CRTCNT 24 /
                ; CNSDFG 0, and after a refused disk BASIC is back without it. The 5 above keeps it, as
                ; there. CRTCNT first: C-BIOS keeps 23 while the row shows, and ERAFNK blanks row CRTCNT.
                ; Evidence: evidence/callsystem_cells.out, evidence/AE_callsystem_erafnk.out.
                ld      a,24
                ld      ($F3B1),a           ; CRTCNT: the console gets all 24 rows
                call    $00CC               ; ERAFNK: CNSDFG 0, the row blanked
                ld      a, 1
                call    dsel_keep           ; drive A
                call    boot_rd             ; its sector 0 to $C000, as INIT does
                jr      c,hsy_syn
                jr      nz,hsy_syn
                ; The boot sector it just read is entered once, with Cy = 1, on BASIC's stack, as on the references
                ; (evidence/bootsp_ref.out).
                ld      a,1
                ld      ($F340),a           ; MSX-DOS's cold/warm seed: WARM
                call    dos_go
                call    boot_back
                ei
                jr      hsy_syn
; fcb_left -- what the file of the FCB at IX has from the position WRBLK_REC on: Cy = 1 the position is past its end; else
; HL = the low word, Z = there is no more than that. Clobbers A, DE.
fcb_left:
                ld      de, (WRBLK_REC)
                ld      l, (ix+16)
                ld      h, (ix+17)
                or      a
                sbc     hl, de
                ld      a, (WRBLK_REC + 2)
                ld      e, a
                ld      a, (ix+18)
                sbc     a, e
                ld      d, a
                ld      a, (ix+19)
                sbc     a, 0
                ret     c
                or      d
                ret
; call_end -- CALL FORMAT's and CALL SYSTEM's name must end the statement: anything else at HL is a Syntax error. Changes A, HL.
call_end:
                ld      a,(hl)
                inc     hl
                cp      ' '
                jr      z,call_end
                or      a
                ret     z
                cp      ':'
                ret     z
hsy_syn:
                ld      a,2                 ; Syntax error
hsy_err:
                jp      hk_err_exit         ; ERROR ($406F): MS-BASIC's entry, which zerobas serves too
; --- init_gate: SHIFT held at power-on keeps the disk ROM out (oracle: CF-3300) ---
; On the CF-3300 SHIFT held from power-on leaves Disk BASIC out entirely: HIMEM
; stays $F380, FRE(0) +5385 B, DSKF is Illegal function call. The ROM header's INIT
; word points here: SHIFT (keyboard row 6 bit 0, low when held -- SNSMAT $0141, MSX2 TH)
; held -> touch nothing (no hooks, no work area, no DOS boot) and leave DISKSLOT_OK
; ($FB21, DRVTBL's drive count) 0: a diskless machine (main's scan writes nothing there).
; Else the normal INIT, with A = this ROM's slot byte, which init reads. The slot comes from C, where every
; BIOS boot scan measured leaves it, and zerobas BASIC's own scan too (basic/island-font.asm). A and IYH are not
; the slot on every BIOS: Microsoft's MSX2 BIOS leaves A = $3F (Canon V-25, Panasonic FS-A1, Philips NMS 8220),
; the CF-3300's IYH = $03 for slot 3-1 (evidence/AE_initslot.out).
init_gate:
                ld      a, c                ; the slot
                push    af
                ld      a, 6
                call    $0141               ; SNSMAT: A = row 6, a 0 bit = held
                rrca                        ; SHIFT -> Cy
                jr      c, ig_init          ; not held: the normal INIT
                call    $00C0               ; BEEP: the key has been seen, as on the references
ig_out:
                pop     af
                xor     a
                ld      (DISKSLOT_OK), a    ; 0: no disk ROM
                ret


ig_init:
                ld      a, (DEVICE)         ; 1 .. $7F: another disk ROM, a DOS 2 kernel, came first
                or      a
                jp      m, fdc_iod_x        ; $80 up: it wants no others
                jp      nz, g_init
                ; A cartridge scanned before us that claimed N bytes leaves HIMEM = $F380 - N. Measured on
                ; both references as a black box: they install anyway, keep every cell of $F1C9-$F37F at its
                ; address (written over the claim) and move every number they publish -- HIMEM at each claim
                ; step, FRE, the $4030 value (and with it MSX-DOS's $0006), DRVTBL+1 / +3 -- down by exactly N.
                ; So do we, for N <= NMAX (the CF-3300's 473): our first own cell below $F1C9 is DRV_NUM
                ; ($F1C8), which N = 440 reaches. Above NMAX decline as SHIFT held
                ; does (see ig_dpb).
                ; CLEAN-ROOM: HIMEM ($FC4A, MSX2 TH work area) and the references' published cells,
                ; read as a black box; own code. HL / DE are free: init reads A only.
                ; Evidence: evidence/AE_claim473_1.out, evidence/AE_wasize.md.
                ld      hl, (HIMEM)
                ld      de, CLAIM_NMAX - $F380
                add     hl, de              ; HL = NMAX - N; Cy: N <= NMAX
                jr      nc, ig_out          ; a claim we do not follow: decline
                ld      de, GETWRK_AREA - CLAIM_NMAX
                add     hl, de
                ld      (CLAIM_D), hl       ; GETWRK_AREA - N (disk/equates.inc)
                call    ig_dpb              ; DPBLIST := the drive-A DPB's address; HL kept
                xor     a
                ld      (VERIFY_F), a       ; VERIFY starts OFF, as on the VG-8020 + NMS 1200 (the CF-3300 starts with it on)
                jp      sltwrk_pub          ; publish SLTWRK, then init



; ms_nofo -- H.NOFO, OPEN's mode known (on the stack), A = the file number (kept), HL = the text after `AS n`.
; A sequential mode and a device that is no drive return BC = $0100. Random (4) takes `LEN = n` (1..256, 256 without it): DE = the length,
; BC = 1, HL past it; it waits in REC_NEW for ms_nulo. Out of 1..256: Illegal function call.
; Contract: disk/docs/hooks/H.NOFO.md.
ms_nofo:
                push    af                  ; [A = the file number, kept]
                ex      de,hl
                ld      l,2+2+2             ; the word above BASIC's own: the mode, then the device
                call    cf_at
                and     4                   ; random?
                inc     hl
                ld      a,(hl)
                ex      de,hl
                ld      bc,$0100
                jr      z,mnf_ret
                cp      9                   ; not a drive: `LEN=` stays, and BASIC finds a Syntax error
                jr      nc,mnf_ret
                ld      de,256
                call    skip_sp
                inc     a                   ; $FF: LEN's two-byte token
                jr      nz,mnf_set
                inc     hl
                ld      a,(hl)
                cp      $92
                jr      nz,hsy_syn          ; Syntax error
                inc     hl
                call    skip_sp
                cp      $EF                 ; `=`
                jr      nz,hsy_syn
                inc     hl
                ld      ix,$4756            ; BASIC's 0..32767: DE = it
                call    hkd_calbas
                dec     de                  ; 1..256 -> 0..255
                ld      a,d
                inc     de
                or      a
                ld      a,5                 ; Illegal function call
                jr      nz,hsy_err          ; (hsy_err: jp hk_err_exit)
mnf_set:
                ld      (REC_NEW),de
                ld      bc,1
mnf_ret:
                pop     af
                ret



; swr_r -- SEQWRITE's record: HL = R, the FCB's EX * 128 + CR (fcb_rec), Cy: it is past the file's end, size >> 7. The size's
; byte 3 is ignored (a 720 KB disk). In: IX = the FCB. Clobbers A, DE.
swr_r:
                call    fcb_rec             ; HL = R
                push    hl
                ld      l, (ix+17)
                ld      h, (ix+18)
                ld      a, (ix+16)
                rla
                adc     hl, hl              ; HL = size >> 7
                pop     de
                or      a
                sbc     hl, de
                ex      de, hl
                ret
; dev_seek -- RDBLK's positioning (k47b2_body): a file goes to k47b2_seek. CON reads typed lines: the
; transfer loop's byte source is dnb (+24 $FF), its position WRBLK_REC the index in the
; line held in FAT_MBUF (+1 its length, 0: none yet); no run of buffered bytes (RDBLK_BUFPOS 512).
; Another device, or CON after its ^Z (+24 $BF), is at its end: Cy.
;   in: IX = the FCB. out: Cy = nothing to deliver
dev_seek:
                ld      a, (ix+24)
                inc     a
                jr      z, dsk_con          ; CON ($FF)
                jp      p, k47b2_seek       ; a file ($40, $00)
                scf
                ret
; mulacc_cmp -- WRBLK_MULACC vs the FCB's size (+16), 32-bit unsigned, MSB first: Z = equal,
; Cy = MULACC below. Shared by wrblk_zero_path and wrblk_size_max. Clobbers A, HL, DE, B (16-bit `dec` and
; `djnz` keep the last `cp`'s flags); both callers load DE / BC before they use them.
mulacc_cmp:
                ld      de, WRBLK_MULACC + 3
                push    ix
                pop     hl
                ld      bc, 19
                add     hl, bc              ; the FCB's size, its high byte
                ld      b, 4
mc_lp:
                ld      a, (de)
                cp      (hl)
                ret     nz
                dec     de
                dec     hl
                djnz    mc_lp
                ret
dsk_con:
                call    dtag_clr            ; CON's line lives in FAT_MBUF
                ld      (FAT_MBUF + 1), a   ; no line held
                ld      hl, 512
                ld      (RDBLK_BUFPOS), hl
                ld      h, a
                ld      l, a
                ld      (WRBLK_REC), hl
                or      a                   ; Cy = 0
                ret
                ds      $5FE5 - $, $00
                ret                     ; $5FE5: a kernel entry with no body: returns at once
; --- the RANDOM record writer (own code) ---
; IX = the channel's FCB row throughout.

; ed_put -- the character A into the line and on the screen (cinl_echo: a control key as ^X); Cy = 1: a graphic character,
; $01 before it. Out: Cy = 1: no room for all of it, nothing done. Keeps C, DE, HL; B the new length.
ed_put:
                push    de
                ld      e, a
                push    af
                ld      a, b
                adc     a, 0                ; (a line has 255 characters at most)
                cp      c
                jr      nc, ep_full
                pop     af
                jr      nc, ep_one
                ld      d, e
                ld      e, $01
                call    ep_byte
                ld      e, d
ep_one:
                call    ep_byte
                or      a
                pop     de
                ret
ga_fail:
                call     clr_f306   ; as the success path (A = 0 already forces free_bytes = 0)
                ld      d, a                     ; DE = HL = 0 from clr_f306's A = 0
                ld      e, a
                ld      h, a
                ld      l, a
ga_bc:
                ld      bc, $0200                ; BC := bytes/sector
                or      a                        ; Cy = 0 (A = 0 on the failure path)
                ret
; clk_rd1 -- A := the clock chip's register C (four bits), C - 1. B kept.
clk_rd1:
                ld      a, c
                dec     c
                out     (CLK_REG), a
                in      a, (CLK_DATA)
                and     $0F
                ret
; fdx_del -- fdel_body's one deleted entry: HL = the entry in FAT_MBUF (its index in DIR_LAST). $E5, the sector
; written at once, then the entry's chain freed in the FAT image (fat_free_chain). HL kept. Cy: the write or the
; free failed.
fdx_del:
                ld      (hl), $E5           ; CP/M delete marker (Microsoft FAT spec sec 3)
                push    hl
                call    ent_first
                push    hl                  ; its chain
                ld      a, (DIR_LAST)
                call    root_pos            ; DE = the entry's sector
                call    fws_mbuf            ; the directory first
                pop     hl
                call    nc, fat_free_chain  ; then the chain, in the image
                pop     hl
                ret
ep_full:
                pop     af
                pop     de
                scf
                ret
ep_byte:                                    ; the byte E
                push    hl
                call    ed_at
                ld      (hl), e
                pop     hl
                inc     b
; cinl_echo -- conin_line_body's echo of a STORED key (E): a control key shows as caret + letter (^E, ^S),
; under MSX-DOS and under Disk BASIC alike as on the CF-3300; TAB and printable keys as they are.
cinl_echo:
                ld      a, e
                cp      $20
                jr      nc, ce_out          ; to the `jp` below
                cp      $09
                jr      z, ce_out
                dec     a                   ; $01, the first byte of a graphic character, as it is
                jr      z, ce_out
                push    de
                ld      e, '^'
                call    conout_body
                pop     de
                ld      a, e
                add     a, $40
                ld      e, a
ce_out:
                jp      conout_body
; abs_drv -- RDABS / WRABS: the drive L selected, with the swap prompt when the other diskette is in, as the references.
; A drive the machine does not have ends the call with code 12 (own choice: a CF-3300 hangs). A WRABS may write the FAT
; behind the engine's back, so the image is dropped. AF (the direction), BC, DE kept; clobbers HL.
; Evidence: evidence/fardrive_ref.out.
abs_drv:
                push    af
                ld      a, (DRVCNT)
                dec     a
                cp      l
                jr      c, abd_bad
                ld      a, l
                inc     a
                call    dsel_keep
                pop     af
; inval_wr -- Cy, a write: the FAT image may not be the disk's any more. Keeps all.
inval_wr:
                push    af
                call    c, img_inval
                pop     af
                ret
; db_fail -- the first run of 128 failed: A the code, Cy, B = its sectors left + the second run's 128.
db_fail:
                ld      h, a
                pop     de
                pop     de                  ; the saved BC / AF dropped
                ld      a, b
                add     a, 128
                ld      b, a
                ld      a, h
                scf
                ret
abd_bad:
                pop     af
                pop     af                  ; the return address
                ld      a, 12
abs_err:
                pop     bc
                pop     de                  ; the sector, handed back
                ld      b, a                ; preserve dskio's error code
                call     clr_f306   ; dispatcher-flag rule
                ld      a, b                ; restore error code
                jp      dc_fail             ; Cy; BASIC's error for it pending (bde_ret raises it)
FAR_PART        defl    13
                include "far.asm"
FAR_PART        defl    15
                include "far.asm"
                ds      $607B - $, $00
                ret                     ; $607B: BDOS callback (spec §5.2)

; ===== position-free bodies, outside the FDC register window $7F80-$7FBF =======
; (tier2-remediation-spec.md Phase B) The National WD2793 FDC registers ($7FB8-$7FBF) are memory-mapped
; and mirrored x8 across the window, so ROM bytes there read back as register values; code or tables
; there silently break create/write persistence. These bodies are reached only by label, so their
; address is irrelevant.

; fdc_entloop_body / fdc_useslot_body -- create's directory-slot scan + claim, reached only by fat.asm's
; `fdc_entloop`/`fdc_useslot` veneers. Neither falls through (each ends in an absolute jp).
; p0_env_tab — the page-0 RST/CALLF/INT vector template, read by lay_page0_env
; THROUGH the ROM page (`ld hl, p0_env_tab`; pageenv.asm), so it must lie outside the FDC window.
; The slot entries point at the page-3 bridges (BR_*), $0038 at the high-RAM handler.
; (cell, handler) pairs; terminated by a 0 cell. No two JP triples overlap.
p0_env_tab:
                dw      $000C, BR_RDSLT ; RST 8  RDSLT  -- page-3 bridges to the
                dw      $0014, BR_WRSLT ; RST 10 WRSLT     main BIOS's own entries
                dw      $001C, BR_CALS  ; RST 18 CALSLT    (br_cals_tmpl, runtime.asm)
                dw      $0024, BR_ENASLT ; ENASLT
                dw      $0030, BR_CALLF ; RST 30 CALLF
                ; (no $0005 entry: the CF-3300's page 0 has none at the boot code's entry;
                ;  $F37D's door is a CALLF through the $0030 entry below)
                dw      $0038, INT_H_HIRAM ; maskable-int vector -> high-RAM handler
                                           ; (not page-1 int_h: page 1 is reclaimed by the TPA)
                ; Page 0 is zero (install_dos_env's fill) before these vectors go in, as on the CF-3300 at the
                ; boot code's entry ($0000-$003F: vectors at $000C/$0014/$001C/$0024/$0030/$0038 only, every
                ; other byte 0; read black-box). The CF-3300's `jp 0` NOP-slides through the zeros, and
                ; CALCULUS reads $0006 as its TPA top (0 there; "Not enough TPA-memory" otherwise).
                ; CLEAN-ROOM: page-0 RAM read as RAM on the CF-3300; own code.
                ; Evidence: evidence/AE_bootp0_page0.out.
                dw      WA_JMPTAB, WA_SEG_ROM   ; the $F368 table's two MSX-DOS entries
                dw      WA_JMPTAB + 3, WA_SEG_RAM
                dw      0               ; end of table
