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
; with it is stored with 5, as on the originals; and in capitals. Cy: no name (cpy_up11). Clobbers AF, BC, DE, HL.
; name_fcb: the same for the FCB at DE; a name that begins with a blank is none either. Evidence: evidence/fcbodd_probe.out.
; name_e5 -- (HL) = A: 229 becomes 5 and 5 becomes 229; another byte stays. Keeps BC, DE, HL.
; Evidence: evidence/fcbname229.out.
name_fcb:
                ex      de, hl
                inc     hl
                ld      a, (hl)
                cp      ' ' + 1
                ret     c
name_set:
                ld      de, SRCH_NAME
                call    cpy_up11
                ret     c
                ld      hl, SRCH_NAME
                ld      a, $E5
name_e5:
                xor     (hl)                ; (Cy = 0)
                ret     nz
                ld      a, (hl)
                xor     $E0
                ld      (hl), a
                ret
; rsm_rd -- rs_mbuf's read; the tag (A, and the drive) is set after it: a later disk ROM's transfer clears it (fio_regs).
rsm_rd:
                push    af
                ld      hl, FAT_MBUF
                call    read_sector
                pop     hl
                jr      c, dtag_clr
                ld      l, h
                ld      a, (DSK_CURDRV)
                ld      h, a
                ld      (DIR_TAG), hl
                xor     a
                ret
; dtag_clr -- FAT_MBUF holds no disk sector any more (DIR_TAG := $FF). Keeps every register and flag.
dtag_clr:
                push    hl
                ld      hl, DIR_TAG
                ld      (hl), $FF
                pop     hl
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
                call    dbuf_lose           ; the text goes over the held sector, and over the one the tag names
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
; dbuf_drop -- forget the held sector unwritten (BASENT's text overwrites FAT_DBUF; the
; unclosed file's last sector is lost there, as ruled). HL kept.
; dbuf_out -- the held sector written, and forgotten when that fails too: the disk may be another one from here on.
dbuf_out:
                call    dbuf_flush
                ret     nc
dbuf_drop:
                xor     a
                ld      (DBUF_HELD), a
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
; without INIT's screen clear (dos_clear_screen). MSX-DOS starts warm because $F340 is not 0: BASIC's start
; sets it (hrunc_tail). A boot sector that has BASIC run CALL SYSTEM before that gets a cold start, with the
; banner and the date prompt (evidence/bootcall_probe.out).
; BASIC's stack ($F380 down) is already in the area INIT's boot stack uses,
; clear of everything the boot loads, so it stays.
; "Booted into MSX-DOS" is the work-area cell $F346, as on the CF-3300: set_ramad
; clears it, MSXDOS.SYS's $50A9 call sets it to 255, and a program may POKE it.
;   in   HL = the text after the name (sys_stmt, from stmt_hdl)
;   out  never returns: MSX-DOS, or an error raised in main (DISKOP_ERR)
; Evidence: evidence/callsystem_gate_noseed.out, evidence/callsystem_run.out.
ss_yes:
                pop     hl                  ; the text after the name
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
                call    dos_go
                call    boot_back
                ei
                jr      hsy_syn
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
; held -> DEVICE = $FF, by which the disk ROMs after this one stay out too, and nothing else: no hooks, no work area, no DOS
; boot, and not DRVTBL ($FB21), which the BIOS has cleared. Behind another disk ROM the key is not looked at: that one has
; decided (evidence/shiftstart_probe.out).
; Else the normal INIT, with A = this ROM's slot byte, which init reads. The slot comes from C, where every
; BIOS boot scan measured leaves it, and zerobas BASIC's own scan too (basic/island-font.asm). A and IYH are not
; the slot on every BIOS: Microsoft's MSX2 BIOS leaves A = $3F (Canon V-25, Panasonic FS-A1, Philips NMS 8220),
; the CF-3300's IYH = $03 for slot 3-1 (evidence/AE_initslot.out).
init_gate:
                ld      a, c                ; the slot
                push    af
                ld      hl, DEVICE
                ld      a, (hl)             ; 1 .. $7F: another disk ROM, a DOS 2 kernel, came first
                or      a
                jp      m, fdc_iod_x        ; $80 up: it wants no others
                jp      nz, g_init
                ld      a, 6
                call    $0141               ; SNSMAT: A = row 6, a 0 bit = held; keeps HL
                rrca                        ; SHIFT -> Cy
                jr      c, ig_init          ; not held: the normal INIT
                dec     (hl)                ; 0 -> $FF
                call    $00C0               ; BEEP: the key has been seen, as on the references
ig_out:
                pop     af
                ret


ig_init:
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
                ; DPBLIST ($F355) := the drive-A DPB: $F195 as the CF-3300 at N = 0; one byte lower only at N = 473,
                ; where $F1A7 (its last byte) is the claim's. The CF-3300 moves its DPB by N (measured); ours stays put
                ; and $F355 says where it is.
                ;   in: HL = GETWRK_AREA - N.   out: HL kept; A, DE clobbered
                ; A claim past NMAX declines as SHIFT held does (init_gate's ig_out), as the CF-3300 ends up at 474: at its
                ; BASIC prompt HIMEM is the cartridge's $F380 - N, SLTWRK empty, no drive (measured). Its
                ; HIMEM = SLTWRK = $F1BF - N at 25 s is a transient on the way there, not the end state.
                ; CLEAN-ROOM: HIMEM, SLTWRK, $F355, DRVINF -- published cells read as RAM on the CF-3300; own code.
                ; Evidence: evidence/AE_claim473_guard1.out, evidence/AE_claim_dpb.out.
                push    hl
                ld      de, -(GETWRK_AREA - CLAIM_NMAX)
                add     hl, de              ; 0 iff N = NMAX
                ld      a, h
                or      l
                ld      hl, DRVA_DPB
                jr      nz, igd_put
                dec     hl
igd_put:
                ld      (DPBLIST), hl
                ; Each DPB's +19..20 names its drive's FAT buffer, and the list's next word is drive B's DPB, 21 bytes
                ; on: all written here once, disk or not, as the CF-3300's INIT does (evidence/DPBFATPTR_cf.out).
                ld      de, 19
                add     hl, de
                ld      (hl), low FAT_IMG
                inc     hl
                ld      (hl), high FAT_IMG
                inc     hl
                ld      (DPBLIST + 2), hl
                add     hl, de
                ld      (hl), low FAT_IMG_B
                inc     hl
                ld      (hl), high FAT_IMG_B
                pop     hl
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
                jp      nz,hsy_syn          ; Syntax error
                inc     hl
                call    skip_sp
                cp      $EF                 ; `=`
                jp      nz,hsy_syn
                inc     hl
                ld      ix,$4756            ; BASIC's 0..32767: DE = it
                call    hkd_calbas
                dec     de                  ; 1..256 -> 0..255
                ld      a,d
                inc     de
                or      a
                ld      a,5                 ; Illegal function call
                jp      nz,hsy_err          ; (hsy_err: jp hk_err_exit)
mnf_set:
                ld      (REC_NEW),de
                ld      bc,1
mnf_ret:
                pop     af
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
; bin_len -- HL := HL - DE + 1, the length of DE..HL. A = the letter, `R`, `S` or 0. Out: Cy = the end is below
; the start, NZ = `S` (video memory), its bit 0.
bin_len:
                and     1
                sbc     hl,de               ; (Cy = 0 from the and)
                inc     hl
                bit     0,a
                ret
wpe_fresh:
                call    fcb_first
                call    fat_open_at         ; iterator -> the first cluster, clussec 0
                ; A file that already has a cluster seeks by clusters from the FCB's running cluster (wrblk_seek, no data reads),
                ; as the CF-3300; an empty one keeps the head walk, which allocates its first cluster.
                ld      a, l                ; (HL = the first cluster still: fat_open_at)
                and     $FE
                or      h
                jp      z, wpe_head         ; cluster 0 / 1: empty
wpe_seek:
                call    wrblk_seek          ; BC = the wrblk_read_or_extend_sector steps left
                jp      wpe_walk
; dsk_aged -- DSKCHG's rule: Cy = 1 when the last sector command (fdc_prep) is 60 timer interrupts old or more, Cy = 0
; within them: DSKCHG_CNT counted down to 0 (ms_timi). The CF-3300 answers B 1 at 56 and reads at 64 (black-box probes
; on the CF-3300). (The VG-8020's NMS 1200 reads at 56 already: 49 .. 56; one count cannot be both, and the disk ROM
; follows the CF-3300.) Clobbers A.
; Evidence: probes/bios/spec/xdent9.asm, evidence/XDENT9_cf3300.out, evidence/doscells.out.
dsk_aged:
                ld      a, (DSKCHG_CNT)
                sub     1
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
                jp      nc, ep_full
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
; clk_rd1 -- A := the clock chip's register C (four bits), C - 1. B kept.
clk_rd1:
                ld      a, c
                dec     c
                out     (CLK_REG), a
                in      a, (CLK_DATA)
                and     $0F
                ret
; fdx_hit -- fdel_body's walk, from its first match on.
fdx_hit:
                ld      (hl), $E5           ; CP/M delete marker (Microsoft FAT spec sec 3)
                call    ent_first
                call    fat_free_chain
fdx_next:
                ld      hl, DIR_LAST
                inc     (hl)
                ld      a, (hl)
                and     15
                jr      z, fdx_put          ; the sector's end
                ld      a, (hl)
                call    fr_index
                ld      a, (hl)
                or      a
                jr      z, fdx_put          ; the directory's
                cp      $E5
                jr      z, fdx_next
                push    hl
                call    nc_ptr
                pop     hl
                jr      z, fdx_hit
                jr      fdx_next
fdx_put:
                call    img_st
                ld      a, (hl)
                res     7, (hl)
                push    hl
                push    af
                ld      a, (DIR_LAST)
                dec     a
                call    fws_ent
                pop     bc
                pop     hl
                jp      c, fdx_err
                ld      (hl), b
fdx_find:
                ld      hl, (DIR_LAST)
                call    ff_index            ; the next match, in another sector
                jr      nc, fdx_hit
                jp      fdx_end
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
                pop     de
                pop     de
                pop     de                  ; the saved HL / BC / AF dropped
                rl      b
                ccf
                rr      b                   ; B + 128; Cy kept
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
