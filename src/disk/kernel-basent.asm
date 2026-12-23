; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
; Part of zerobas-disk, included by disk.asm in layout order (build with `pasmo -I disk`).
; BASENT, ASCII LOAD, CALL FORMAT, CALL SYSTEM, init_gate and the RANDOM record writer.
; CLEAN-ROOM: every constant, address and algorithm here traces to a public source
; or a black-box oracle probe; nothing is derived from disassembly. See zerobas's disk/PROVENANCE.md.

; ===== BASENT, "start BASIC" from MSX-DOS ======================================
; COMMAND.COM's BASIC command reaches the disk ROM's $4022 (traced on the CF-3300 as a
; black box). The CF-3300 then shows a fresh BASIC: the full banner, `Disk BASIC version 1.0`, `Ok`.
; Ours restarts BASIC the way the BIOS starts it: the main ROM's cartridge INIT (the
; `AB` header's $4002 word), with the state the BIOS hands it (measured at a normal
; boot: SP $F2EC, pages 0/1 the main ROM, DI), hooks refilled with RET as at power-on,
; and a request flag so the disk INIT it reruns keeps the DOS date and does not boot DOS again.

; basent_pending -- Z when a BASENT restart is pending (BASENT_REQ = 'B','A' from
; MSX-DOS, or 'B','D' from a boot loader's fallback). Both keep the date and skip the
; DOS boot; skipping stops a boot loader that falls back to $4022 from looping.
; Out: HL = the mark (H tells the two apart). Trashes A.
; Evidence: evidence/d06e_trace.out, evidence/initstate.out.
basent_pending:
                ld      hl, (BASENT_REQ)
                ld      a, l
                cp      'B'
                ret     nz
                ld      a, h
                cp      'A'
                ret     z
                cp      'B'                 ; from a running program
                ret     z
                cp      'D'
                ret

; wrblk_huge -- a WRBLK / WRZER / WRRND whose start RR x RS is 1 MB or more (RR's top byte set and
; RS >= 16) lies past any MSX disk: disk full (A = 1), as the CF-3300 answers. wrblk_off24's 24-bit
; product would wrap there, and the zero-record WRBLK would apply the meaningless size.
; Called from wrblk_rs_ok with DE = RS; leaves on the FULL path by dropping its own return.
wrblk_huge:
                ld      (WRBLK_RS), de
                ld      a, (ix+35)
                or      a
                ret     z
                ld      a, d
                or      a
                jr      nz, wh_full
                ld      a, e
                cp      16
                ret     c
wh_full:
                pop     hl
wrblk_full:                                 ; A 1, HL 0: the CF-3300's answer to a WRBLK / WRRND that
                ld      a, 1                ; does not fit (nothing written: wrblk_fits checks first);
                ld      hl, 0               ; it answered HL = the request
                ld      (ix+24), h          ; +24 := 0, the CF-3300's FCB after a refusal; IX = the FCB
                jp      wrblk_finish        ; copy on every way in (wrblk_body's)
rdrnd_ex:
                call    rr_rec
                ; +28..31 = the record's cluster and its index in the chain (record 199 of a
                ; 200-record file -> $198 / $18 on the CF-3300): rrnd_position left FAT_CURCLUS on the
                ; record's cluster; the index comes from the record's sector in the file (RR >> 2: four
                ; 128-byte records a sector), through wrblk_fcb_keep's cluster-cache tail.
                call    hl_shr1
                call    hl_shr1
                ld      (WRBLK_CURSEC), hl
                jp      wfk_cache
; rr_rec -- CR / EX := the random record (+33..34), +14 := 0: what RDRND, WRRND and WRZER leave in the FCB.
; IX = the FCB; out HL = the random record (r0 / r1).
rr_rec:
                ld      (ix+14), 0
                call    get_rr
                jp      fcb_setrec
; --- dos_clear_screen: blank the SCREEN-1 name table and home the cursor -----
; (tier2-oi3-spec.md §2) Stock's DOS boot handoff clears the leftover BASIC power-on banner before the DOS
; sign-on with a direct name-table fill of spaces (characterised black-box: 0 CHPUT form-feeds, no mode
; switch) and homes the cursor (stock's CSRY/CSRX = $01/$01 at COMMAND.COM $0100), so A> lands at ROW09 as
; on stock.
;   (i) FILVRM ($0056): A=byte, BC=length, HL=VRAM addr -> VRAM[$1800..$1AFF] := $20 (768 = 32*24 SCREEN-1
;       name-table cells; base $1800 as on both machines). Page 0 is still the main BIOS here: INIT calls this
;       before dos_go maps RAM in.
;   (ii) cursor-home: CSRY ($F3DC) := 1, CSRX ($F3DD) := 1 (documented work-area sysvars).
; CLEAN-ROOM: FILVRM $0056 + the $1800/768 SCREEN-1 name-table geometry + CSRY/CSRX
; $F3DC/$F3DD are all documented MSX BIOS ABI / work-area sysvars (cited, not decoded).
dos_clear_screen:
                ld      a, $20              ; A = space
                ld      bc, $0300           ; BC = 768 = 32*24 name-table cells
                ld      hl, $1800           ; HL = SCREEN-1 name-table base
                call    $0056               ; FILVRM: VRAM[$1800..$1AFF] := $20
                ld      hl, $0101           ; one word store
                ld      ($F3DC), hl         ; CSRY := 1, CSRX := 1 (home row/col, 1-based)
                ret
; dsk_aged -- DSKCHG's rule: Cy = 1 when the last sector command (DSK_STAMP, fdc_prep) is 60
; timer interrupts old or more, Cy = 0 within them. The CF-3300 answers B 1 at 56 and reads at 64
; (black-box probes on the CF-3300), so 60 is inside its 57 .. 64. (The VG-8020's NMS 1200 reads at 56
; already: 49 .. 56; one count cannot be both, and the disk ROM follows the CF-3300.) A 16-bit
; difference: it wraps after 65536 interrupts, where the window recurs. Keeps HL, DE; trashes F.
; Evidence: probes/bios/spec/xdent9.asm, evidence/XDENT9_cf3300.out.
dsk_aged:
                push    hl
                push    de
                ld      hl, (JIFFY)
                ld      de, (DSK_STAMP)
                or      a
                sbc     hl, de              ; HL = jiffies since the last sector command
                ld      de, -60
                add     hl, de              ; Cy = 1: 60 interrupts or more
                pop     de
                pop     hl
                ret
; dirrem_z -- Z iff FAT_DIRREM = 0.
dirrem_z:
                ld      hl,(FAT_DIRREM)
                ld      a,h
                or      l
                ret
wf_count:
                call    fcf_count           ; DE = the free clusters, counted up to BC (kept), in the FAT image as
                ex      de, hl              ; FOPEN / FMAKE left it: no mount, as the CF-3300 (no FAT read at a
                or      a                   ; growing WRBLK, evidence/AE_blkseccache_grow.out); a disk taken out
                sbc     hl, bc              ; fails at the first sector read instead. CF iff free < needed
                ret

; bf_end -- bd_field's end of a date field (disk/fat.asm): CF when it held no digit.
bf_end:
                ld      a, b
                cp      1                   ; CF: no digit
                ret

; toupper_cmp -- flags of upper(A) against upper((HL)). Names keep the typed case, and
; `COPY "a.txt" TO "A.TXT"` is a self-copy: compared byte-wise it would delete the source and copy
; from its freed chain.
toupper_cmp:
                call    toupper
                ld      c,a
                ld      a,(hl)
                call    toupper
                cp      c
                ret
; (The record writes' failure, disk/kernel-chanout.asm.)
; dwr_fail -- a record write failed. A file of FCB #0 (SAVE, BSAVE) on a full disk keeps what is already on
; it, and what its record still holds is written first: the CF-3300 stamps SAVE ,A's file with the records that
; fit, SAVE's with its marker alone, BSAVE's with its header and a Ctrl-Z. Any other failure raises with the
; chain kept: the file is still open.
; Evidence: evidence/savefull_run.out, evidence/AE_diskfullstamp.out.
dwr_fail:
                ld      a,(DISKOP_ERR)
                cp      66
                scf                         ; (hkd_chk raises when CF = 1)
                jp      nz,hkd_chk
                call    dout_slot0
                push    ix
                pop     de
                or      a
                sbc     hl,de
                jr      nz,dwf_66           ; FCB #0 only, not a numbered file
                call    dout_pos
                ld      a,(hl)
                ld      (hl),0              ; emptied first: a write that fails again lands here with nothing
                or      a
                ld      l,a
                ld      h,0
                call    nz,dout_write       ; what the record holds: BSAVE's Ctrl-Z (wr_head)
                push    ix
                pop     de
                call    bdos_close          ; (its DSKIO clears the code)
dwf_66:
                ld      a,66
                jp      hk_err_exit
; wr_head -- SAVE's marker, BSAVE's marker and header: the record's bytes out in one WRBLK, the record emptied
; for the block write that follows. IX = the row. Clobbers A, DE, HL.
wr_head:
                call    dout_part
                call    dout_pos
                ld      (hl),0
                ret
                ds      $5E10 - $, $00
; $5E10 is an entry point mb.dsk's boot code calls; on the VG-8020 + NMS 1200 it starts BASIC and
; AUTOEXEC.BAS runs without a date question. It falls into basent_body, the boot-loader restart,
; which asks the date only when the disk has no AUTOEXEC.BAS.
mb_5e10:
; basent_body -- $4022. Runs in page 1 (this ROM), so the switch away from it
; happens in a copy of basent_tramp placed in page-3 RAM (SECTOR_BUF: scratch).
; When MSX-DOS never started (the mark is not DOS_SIG -- a boot code that could not open
; MSXDOS.SYS jumps here from inside dos_go, whose mark is DOS_TRY), the restart asks the
; date first, as both references do; MSX-DOS's own `BASIC` (DOS_SIG) does not ask.
; A BASIC program calling $4022 after the boot (the mark is neither DOS_SIG nor DOS_TRY) gets a fresh
; BASIC and nothing else: no date question, and AUTOEXEC.BAS does not run again, as on the CF-3300
; (MemMan's installer does this on a machine with no mapper).
; 'B','B' asks for that plain restart; hk_auto clears it.
; Evidence: evidence/basent_autoexec.out, evidence/bootdate_run.out.
basent_body:
                di
                ld      hl, (BASENT_REQ)
                ld      a, l
                ld      l, 'B'
                cp      low DOS_SIG         ; 'D': DOS_SIG and DOS_TRY share it
                ld      a, h
                jr      nz, bb_b            ; 'B','B': from a running program
                cp      high DOS_SIG
                ld      h, 'A'
                jr      z, bb_mark          ; 'B','A': from MSX-DOS
                cp      high DOS_TRY
                ld      h, 'D'
                jr      z, bb_mark          ; 'B','D': from a boot loader
bb_b:
                ld      h, 'B'
bb_mark:
                call    dbuf_drop           ; the trampoline goes over the held sector
                call    dbt_clr             ; and over the sector the tag names (RDBLK's and SEQREAD's cache)
                ld      (BASENT_REQ), hl
                ld      a, h                ; (kept across the copy)
                ld      hl, basent_tramp
                ld      de, SECTOR_BUF
                ld      bc, basent_tramp_end - basent_tramp
                ldir
                ; Under another BASIC the main ROM's $4002 is not a cartridge INIT, so the restart is the host's
                ; own reset: its BIOS reruns every cartridge INIT, ours too, which finds the mark (kept across the
                ; reset) and comes back with the date kept and no DOS boot.
                call    zb_host_cmp         ; (A kept)
                jr      z, bb_zb
                ld      hl, SECTOR_BUF + (bt_boot - basent_tramp)
                ld      (hl), $C7           ; rst 0 over the copy's `ld hl,($4002)`
bb_zb:
                cp      'B'                 ; from a running program the hooks stay
                jp      z, SECTOR_BUF + (bt_keep - basent_tramp) ; (the CF-3300 keeps four planted
                jp      SECTOR_BUF          ; ones across $4022)
; basent_tramp -- position-independent: no absolute jumps or calls inside it.
; Evidence: evidence/basent_hooks.out.
basent_tramp:
                ld      hl, $FD9A           ; every hook back to RET, as at power-on:
                ld      de, $FD9B           ; DOS's must not survive into BASIC; the
                ld      bc, $FFC9 - $FD9A   ; ROM INITs main reruns put theirs back
                ld      (hl), $C9
                ldir
                ; and the two $F368 entries DOS pointed at its page-1 bodies (install_dos_env) are BASIC's
                ; RAM again. A USR routine calling $F368 or $F368+3 after A>BASIC: on the CF-3300 the slots
                ; come back as they went in, before a DOS session and after one.
                ; Evidence: evidence/f368use_run.out.
                ld      a, (hl)             ; $C9: the ldir ended with HL = $FFC9, a cell it just filled with $C9
                ld      (WA_JMPTAB), a
                ld      (WA_JMPTAB + 3), a
bt_keep:
                ; and HIMEM back to $F380, as at power-on. The INITs main reruns claim from it again, and
                ; init_gate's guard declines a HIMEM that is not $F380: MSX-DOS's $DF93 (or Disk BASIC's, from a
                ; program) left here reads as "a cartridge claimed before us", and A>BASIC came up with no disk.
                ; It is $F380, not $F380 - N, with a foreign claim: main reruns every cartridge INIT, the
                ; foreign one too, which claims again from what it is handed, so $F380 hands it the power-on
                ; state and init_gate measures the same N (the CF-3300 reruns no INIT and keeps $DE77 - N: the
                ; same HIMEM). $F380 - N would make a claimer that subtracts from HIMEM take 2N.
                ; Evidence: evidence/AE_room_dosbasic.out, evidence/AE_schemeD.md.
                ld      hl, $F380
                ld      (HIMEM), hl
                ld      sp, $F2EC           ; the SP the BIOS enters INIT with
                in      a, ($A8)
                and     $F0                 ; pages 0/1 -> primary slot 0, the BIOS
                out     ($A8), a            ; slot; pages 2/3 stay the RAM they are
bt_boot:
                ld      hl, ($4002)         ; the main ROM's cartridge INIT
                jp      (hl)
basent_tramp_end:
; bld_vram -- BLOAD ,S and BSAVE ,S: HL bytes between VRAM at DE and the file. As the CF-3300 (evidence/
; AE_loadregs.out: BLOAD ,S is one RDBLK of the whole length into the free RAM, then the copy; evidence/
; AE_savespeed.out: its BSAVE ,S writes 4 KB in 5 sector commands), each pass moves as much as ram_room holds: one
; RDBLK then LDIRVM, or LDIRMV then one WRBLK; with under 256 B free, through the record's 256 B. SAVEND, spent
; after the header, keeps the VRAM address.
bld_vram:
                ld      (SAVEND),de
bv_lp:
                ld      a,h
                or      l
                jr      z,bld_end
                push    hl                  ; [the bytes left]
                call    ram_room            ; HL = the room, DE = the buffer
                inc     h
                dec     h
                jr      nz,bv_buf           ; 256 B or more
                call    rnd_rec
                ex      de,hl               ; DE = the record
                ld      hl,256
bv_buf:
                pop     bc
                push    bc
                push    de                  ; [left] [buffer]
                or      a
                sbc     hl,bc
                add     hl,bc               ; CF: the room is under the bytes left
                jr      c,bv_n
                ld      h,b
                ld      l,c                 ; HL = the bytes left, all of them
bv_n:
                ld      a,(BSV_FL)
                rla
                jr      c,bv_wr             ; BSAVE
                call    rd_blk              ; HL = the bytes read
                call    rd_chk
                ld      b,h
                ld      c,l
                pop     hl                  ; HL = the buffer
                ld      a,b
                or      c
                jr      z,bv_done           ; the file ended
                ld      de,(SAVEND)
                push    bc
                call    $005C               ; LDIRVM: BC bytes HL -> VRAM DE
                pop     bc
bv_adv:
                ld      hl,(SAVEND)
                add     hl,bc
                ld      (SAVEND),hl
                pop     hl
                or      a
                sbc     hl,bc               ; the bytes left
                jr      bv_lp
bv_wr:
                ld      b,h
                ld      c,l
                push    bc                  ; [left] [buffer] [count]
                ld      hl,(SAVEND)
                call    $0059               ; LDIRMV: BC bytes VRAM HL -> DE
                pop     hl
                pop     de
                push    hl                  ; [left] [count]
                call    wr_blk              ; raises on a failed write
                pop     bc
                jr      bv_adv
bv_done:
                pop     hl
bld_end:
                jp      bin_end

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
;   out  never returns: MSX-DOS, or an error raised in main (DISKOP_ERR, disk_error)
; Evidence: evidence/callsystem_gate_noseed.out, evidence/callsystem_run.out.
hsy_end:
                ld      a,(hl)              ; the name must END the statement
                inc     hl
                cp      ' '
                jr      z,hsy_end
                or      a
                jr      z,hsy_ok
                cp      ':'
                jr      nz,hsy_syn
hsy_ok:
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
                call    boot_rd             ; drive A's sector 0 to $C000, as INIT does
                jr      c,hsy_syn
                jr      nz,hsy_syn
hsy_boot:
                or      a                   ; Cy = 0: the step-5 call
                ; CALL SYSTEM calls the boot sector it just read: code from the disk, in no image;
                ; the boot protocol hands it Cy, and DE / HL as on the CF-3300
                ; z80flow: targets external reads=DE,HL,F
                call    BOOT_ENTRY
                ld      a,1
                ld      ($F340),a           ; MSX-DOS's cold/warm seed: WARM
                call    dos_go
                ei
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
ig_out:
                pop     af
                xor     a
                ld      (DISKSLOT_OK), a    ; 0: no disk ROM
                ret
ig_init:
                ; A cartridge scanned before us that claimed N bytes leaves HIMEM = $F380 - N. Measured on
                ; both references as a black box: they install anyway, keep every cell of $F1C9-$F37F at its
                ; address (written over the claim) and move every number they publish -- HIMEM at each claim
                ; step, FRE, the $4030 value (and with it MSX-DOS's $0006), DRVTBL+1 / +3 -- down by exactly N.
                ; So do we, for N <= NMAX (the CF-3300's 473): our first own cell below $F1C9 is HOOK_SLOT
                ; ($F1C8), which N = 440 reaches. Above NMAX (or a HIMEM over $F380) decline as SHIFT held
                ; does (see ig_dpb). Cy is SET here (the jr c above), so the sbc gives HIMEM - $F381 = -N-1,
                ; and adding NMAX+1 carries iff 0 <= N <= NMAX.
                ; CLEAN-ROOM: HIMEM ($FC4A, MSX2 TH work area) and the references' published cells,
                ; read as a black box; own code. HL / DE are free: init reads A only.
                ; Evidence: evidence/AE_claim473_1.out, evidence/AE_wasize.md.
                ld      hl, (HIMEM)
                ld      de, $F380
                sbc     hl, de              ; HL = -N-1
                ld      de, CLAIM_NMAX + 1
                add     hl, de              ; HL = NMAX - N; Cy: 0 <= N <= NMAX
                jr      nc, ig_out          ; a claim we do not follow (N > NMAX, or N < 0): decline
                ld      de, GETWRK_AREA - CLAIM_NMAX
                add     hl, de
                ld      (CLAIM_D), hl       ; GETWRK_AREA - N (disk/equates.inc)
                call    ig_dpb              ; DPBLIST := the drive-A DPB's address; HL kept
                xor     a
                ld      (VERIFY_F), a       ; VERIFY starts OFF (an own cell, nothing else clears it)
                jp      sltwrk_pub          ; publish SLTWRK, then init



; swr_r -- SEQWRITE's record, HL = min(R, size >> 7), R = the FCB's
; EX * 128 + CR (fcb_rec). A record inside the file or at its end goes where the CF-3300
; puts it. One past the end -- a gap, as +32 $FF on an empty
; file, or +12 $FF -- still goes at the end: the CF-3300 fills such a gap with
; clusters, or answers 1 for extent 255 (disk/docs/bdos/WRSEQ.md, Differences), and
; this body extends a chain by one cluster only. The size's byte
; 3 is ignored (a 720 KB disk). In: IX = the FCB, FAT_FILESIZE its size. Clobbers A, DE.
; Evidence: evidence/AE_s4wrmode.out.
swr_r:
                ld      hl, (FAT_FILESIZE + 1)
                ld      a, (FAT_FILESIZE)
                rla
                adc     hl, hl              ; HL = size >> 7
                ex      de, hl
                call    fcb_rec             ; HL = R
                or      a
                sbc     hl, de
                add     hl, de              ; CF: R is before the end
                ret     c
                ex      de, hl              ; past it (or at it): the end
                ret
; ms_nofo -- H.NOFO, OPEN's mode known: C = the mode, A = the file number (kept), HL = the text after `AS n`.
; A sequential mode returns BC = $0100. Random (4) takes `LEN = n` (FRMQNT; 1..256, 256 without it): DE = the length,
; BC = 1, HL past it; ms_nulo keeps it for the file. Out of 1..256: Illegal function call.
; Contract: disk/docs/hooks/H.NOFO.md.
ms_nofo:
                push    af                  ; [A = the file number, kept]
                ld      a,c
                cp      4
                ld      bc,$0100
                jr      nz,mnf_ret
                ld      de,256
                call    skip_sp
                cp      $FF                 ; LEN's two-byte token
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
                ld      ix,$542F            ; FRMQNT: DE = the value
                call    CALBAS
                dec     de                  ; 1..256 -> 0..255
                ld      a,d
                inc     de
                or      a
                ld      a,5                 ; Illegal function call
                jr      nz,hsy_err          ; (hsy_err: jp hk_err_exit)
mnf_set:
                ld      (GP_RECLEN),de
                ld      bc,1
mnf_ret:
                pop     af
                ret



; fdc_seek -- seek to track D, wait. Entered only by `call`.
fdc_seek:
                ; No seek when the head is already on track D: with verify, each seek's ID read
                ; lets the wanted sector pass (about a rotation lost per sector): a 32 KB COPY issued
                ; 380 seeks for 380 sector commands, the CF-3300 5, and took 86.5 s to its 21.8. A stale Track
                ; register costs one failed attempt, which restores and seeks again (fdc_again).
                ; CLEAN-ROOM: WD2793 datasheet; own code.
                ; Evidence: evidence/AE_copyslow_fdc32.out.
                ld      a, (FDC_TRACK)
                cp      d
                ret     z               ; on track: nothing to do
                ld      a, d            ; track number via the Data register
                ld      (FDC_DATA), a
                ld      a, CMD_SEEK
                jp      fdc_cmd         ; fdc_restore's store
; fcb_size_keep -- FCB (IX) +16..19 := BDOS_WRBYTES, the file's size so far. Clobbers BC, DE, HL, F.
fcb_size_keep:
                ld      de, BDOS_WRBYTES
                jp      fcb16_de
; dev_seek -- RDBLK's positioning (k47b2_body): a file goes to k47b2_seek. CON reads typed lines: the
; transfer loop's byte source becomes dnb (k47b2_nextbyte), through BDOS_BYTESLEFT +3 = $80 + the index in the
; line held in FAT_MBUF (+1 its length, 0: none yet); no whole-sector run (RDBLK_BUFPOS 512, BYTESLEFT +2 0).
; Another device, or CON after its ^Z (+24 $BF), is at its end: Cy.
;   in: IX = the FCB. out: Cy = nothing to deliver
dev_seek:
                ld      a, (ix+24)
                inc     a
                jr      z, dsk_con          ; CON ($FF)
                jp      p, k47b2_seek       ; a file ($40, $00)
                scf
                ret
dsk_con:
                call    dtag_clr            ; CON's line lives in FAT_MBUF
                ld      (FAT_MBUF + 1), a   ; no line held
                ld      hl, 512
                ld      (RDBLK_BUFPOS), hl
                ld      h, a
                ld      l, a
                ld      (BDOS_BYTESLEFT), hl
                ld      h, $80
                ld      (BDOS_BYTESLEFT + 2), hl
                or      a                   ; Cy = 0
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
                ds      $5FE5 - $, $00
                ret                     ; $5FE5: a kernel entry with no body: returns at once
; --- the RANDOM record writer (own code) ---
; IX = the channel's FCB row throughout.

; f83_end -- A = (HL); Z at the closing `"` or a NUL.
f83_end:
                ld      a, (hl)
                cp      '"'
                ret     z
                or      a
                ret
; iw_fail -- the image writer's failure exit (img_wr): the copy's frame and the read-back flag
; dropped; A and Cy = 1 are the failed transfer's.
iw_fail:
                pop     hl
                pop     hl
                pop     hl
wz_out:                                     ; wrrnd's zero-fill exit shares it: `pop hl / ret`
                pop     hl
                ret
; ldir_11 -- LDIR of 11 bytes.
ldir_11:
                ld      bc,11
                ldir
                ret
; udb_sng -- DAC := the single at DAC: MS-BASIC's $46FF through CALBAS (ms_udbl, disk/kernel-rdblk.asm).
udb_sng:
                ld      ix,$46FF
                jp      hkd_calbas
; BUFIN's template editor's helpers (conin_line_body, disk/runtime.asm).
; ed_erase1 -- the line's last character un-echoed and dropped. Cy = 1: the line is empty. Keeps DE, HL.
ed_erase1:
                ld      a, b
                or      a
                scf
                ret     z
                dec     b
                call    ed_msg
                db      8, " ", 8, 0
                ret
; ed_find -- reads the target key; A = its distance from the current template character (1..), 0 when it is not
; in the rest of the template. Keeps BC, DE, HL.
ed_find:
                call    innoe_hold
                push    bc
                push    hl
                ld      c, a
                ld      b, 0
ef_lp:          inc     b
                ld      a, b
                cp      e
                jr      nc, ef_none         ; past the template's end
                inc     hl
                ld      a, (hl)
                cp      c
                jr      nz, ef_lp
                ld      a, b
                db      $06                 ; ld b, n: skips the `xor a` (B is popped)
ef_none:        xor     a
                pop     hl
                pop     bc
                ret
; ed_put -- A into the line at ED_LINE + B and echoed (cinl_echo: a control key as ^X). Cy = 1: the line is full,
; nothing done. Keeps BC (B + 1), DE, HL.
ed_put:
                push    hl
                push    de
                ld      e, a
                ld      a, b
                cp      c
                scf
                jr      z, ep_out
                add     a, low ED_LINE
                ld      l, a
                adc     a, high ED_LINE
                sub     l
                ld      h, a
                ld      (hl), e
                inc     b
                call    cinl_echo           ; E = the character (a control key changes E; BC, HL kept)
                or      a
ep_out:         pop     de
                pop     hl
                ret
; ed_msg -- prints the 0-terminated string after the call (fmt_pr) and returns past it. Keeps BC, DE, HL; Cy = 0.
ed_msg:
                ex      (sp), hl
                push    de
                call    fmt_pr
                pop     de
                inc     hl
                ex      (sp), hl
                ret
; nm_cmp -- Z iff PROCNM holds the 0-terminated 6-letter name at DE (7 bytes compared).
nm_cmp:
                ld      hl,PROCNM
                ld      b,7
nmc_lp:
                ld      a,(de)
                cp      (hl)
                ret     nz
                inc     hl
                inc     de
                djnz    nmc_lp
                ret
; cr_chkdir -- FCLOSE writes a file's entry only if the entry at the FCB's root index (+25)
; still carries the FCB's name. On the CF-3300, FCLOSE of a never-opened FCB answers $FF and
; writes nothing unless the entry at index 0 (a fresh FCB's +25) has that name; then 0, and
; the FCB's fields go there. Writing entry +25 whatever its name would zero another file's
; cluster and size. in DE = the FCB; out CF = no such entry (or an I/O error), close_read's
; $FF; else cr_dir's.
; Evidence: evidence/bdosunop_run3.out.
cr_chkdir:
                push    de
                ld      hl, 25
                add     hl, de
                ld      a, (hl)             ; the root index
                call    root_pos            ; DE = its sector, HL = its offset
                push    hl
                call    rs_mbuf             ; the directory into FAT_MBUF: the data buffer keeps
                pop     hl                  ; what WRSEQ left there (fat_dir_patch reads this sector again)
                pop     de
                ret     c
                push    de
                ld      bc, FAT_MBUF
                add     hl, bc              ; HL -> the entry
                ld      b, 11
ccd_lp:
                inc     de                  ; the FCB's name, +1..11, in any case: Disk BASIC's FCB keeps the
                ld      a, (de)             ; typed case, and the CF-3300's CLOSE of `out.txt` writes its entry
                call    toupper
                cp      (hl)
                inc     hl
                scf
                jr      nz, ccd_out         ; another name: not this file's entry
                djnz    ccd_lp
                or      a
ccd_out:
                pop     de
                ret     c
                jp      cr_dir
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
                dw      $001C, BR_CALSLT ; RST 18 CALSLT    (br1_tmpl, pageenv.asm)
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
