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
; Evidence: scratchpad/d06e_trace.out, scratchpad/initstate.out.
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
                ld      a, (ix+33)
                rla                         ; Cy = r0 bit 7
                ld      a, (ix+34)
                rla                         ; A = (r1 << 1) | (r0 >> 7)
                ld      (ix+12), a
                ld      (ix+14), 0
                ; +28..31 = the record's cluster and its index in the chain (record 199 of a
                ; 200-record file -> $198 / $18 on the CF-3300): rrnd_position left FAT_CURCLUS on the
                ; record's cluster; the index comes from the record's sector in the file (RR >> 2: four
                ; 128-byte records a sector), through wrblk_fcb_keep's cluster-cache tail.
                call    get_rr
                call    hl_shr1
                call    hl_shr1
                ld      (WRBLK_CURSEC), hl
                jp      wfk_cache
; --- dos_clear_screen: blank the SCREEN-1 name table and home the cursor -----
; (tier2-oi3-spec.md §2) Stock's DOS boot handoff clears the leftover BASIC power-on banner before the DOS
; sign-on with a direct name-table fill of spaces (characterised black-box: 0 CHPUT form-feeds, no mode
; switch) and homes the cursor (stock's CSRY/CSRX = $01/$01 at COMMAND.COM $0100), so A> lands at ROW09 as
; on stock.
;   (i) FILVRM ($0056): A=byte, BC=length, HL=VRAM addr -> VRAM[$1800..$1AFF] := $20 (768 = 32*24 SCREEN-1
;       name-table cells; base $1800 as on both machines). Called via the main-ROM inter-slot path
;       (pg0_mainrom_in/out) as conout_body calls CHPUT: page 0 is RAM here, so the main BIOS ROM is
;       paged back in from EXPTBL[0].
;   (ii) cursor-home: CSRY ($F3DC) := 1, CSRX ($F3DD) := 1 (documented work-area sysvars).
; Stays DI: the caller (init.asm) holds DI across the page-0-RAM handoff until MSXDOS.SYS is entered; page 0
; is restored without `ei`, as $0038 is not yet the BIOS handler.
; Preserves IX = $F195 (DRVA_DPB, required into MSXDOS.SYS, §8.31): FILVRM does not contractually
; preserve IX, so push/pop guards it.
; CLEAN-ROOM: FILVRM $0056 + the $1800/768 SCREEN-1 name-table geometry + CSRY/CSRX
; $F3DC/$F3DD are all documented MSX BIOS ABI / work-area sysvars (cited, not decoded).
dos_clear_screen:
                push    ix                  ; IX=$F195 (DRVA_DPB) must survive into MSXDOS.SYS
                call    br_mainin_tmpl      ; main BIOS ROM -> page 0 (portable, EXPTBL[0])
                ld      a, $20              ; A = space
                ld      bc, $0300           ; BC = 768 = 32*24 name-table cells
                ld      hl, $1800           ; HL = SCREEN-1 name-table base
                call    $0056               ; FILVRM: VRAM[$1800..$1AFF] := $20
                call    pg0_mainrom_out     ; restore page 0 = RAM; no ei
                pop     ix
                ld      hl, $0101           ; one word store: the sole caller, dos_handoff, reloads HL and A next
                ld      ($F3DC), hl         ; CSRY := 1, CSRX := 1 (home row/col, 1-based)
                ret
; dsk_aged -- DSKCHG's rule: Cy = 1 when the last sector command (DSK_STAMP, fdc_prep) is 60
; timer interrupts old or more, Cy = 0 within them. The CF-3300 answers B 1 at 56 and reads at 64
; (black-box probes on the CF-3300), so 60 is inside its 57 .. 64. (The VG-8020's NMS 1200 reads at 56
; already: 49 .. 56; one count cannot be both, and the disk ROM follows the CF-3300.) A 16-bit
; difference: it wraps after 65536 interrupts, where the window recurs. Keeps HL, DE; trashes F.
; Evidence: probes/bios/spec/xdent9.asm, scratchpad/XDENT9_cf3300.out.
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
                ld      d, b
                ld      e, c
                call    fat_count_upto      ; DE = the free clusters, counted up to BC (kept)
                ex      de, hl
                or      a
                sbc     hl, bc              ; CF iff free < needed (the count stops AT the need)
                ret

                ds      $5E10 - $, $00
; $5E10 is an entry point mb.dsk's boot code calls; on the VG-8020 + NMS 1200 it starts BASIC and
; AUTOEXEC.BAS runs without a date question. It falls into basent_body, the boot-loader restart,
; which asks the date only when the disk has no AUTOEXEC.BAS.
mb_5e10:
; basent_body -- $4022. Runs in page 1 (this ROM), so the switch away from it
; happens in a copy of basent_tramp placed in page-3 RAM (SECTOR_BUF: scratch).
; When MSX-DOS never started (the mark is not DOS_SIG -- a boot code that could not open
; MSXDOS.SYS jumps here from inside dos_handoff, whose mark is DOS_TRY), the restart asks the
; date first, as both references do; MSX-DOS's own `BASIC` (DOS_SIG) does not ask.
; A BASIC program calling $4022 after the boot (the mark is neither DOS_SIG nor DOS_TRY) gets a fresh
; BASIC and nothing else: no date question, and AUTOEXEC.BAS does not run again, as on the CF-3300
; (MemMan's installer does this on a machine with no mapper).
; 'B','B' asks for that plain restart; hk_auto clears it.
; Evidence: scratchpad/basent_autoexec.out, scratchpad/bootdate_run.out.
basent_body:
                di
                ld      hl, (BASENT_REQ)
                ld      a, l
                ld      l, 'B'
                cp      low DOS_SIG         ; 'D': DOS_SIG and DOS_TRY share it
                ld      a, h
                ld      h, 'B'              ; 'B','B': from a running program
                jr      nz, bb_mark
                cp      high DOS_SIG
                ld      h, 'A'
                jr      z, bb_mark          ; 'B','A': from MSX-DOS
                cp      high DOS_TRY
                ld      h, 'D'
                jr      z, bb_mark          ; 'B','D': from a boot loader
                ld      h, 'B'
bb_mark:
                call    dbuf_drop           ; the trampoline goes over the held sector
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
; Evidence: scratchpad/basent_hooks.out.
basent_tramp:
                ld      hl, $FD9A           ; every hook back to RET, as at power-on:
                ld      de, $FD9B           ; DOS's must not survive into BASIC; the
                ld      bc, $FFC9 - $FD9A   ; ROM INITs main reruns put theirs back
                ld      (hl), $C9
                ldir
                ; and the two $F368 entries DOS pointed at its page-1 bodies (install_dos_env) are BASIC's
                ; RAM again. A USR routine calling $F368 or $F368+3 after A>BASIC: on the CF-3300 the slots
                ; come back as they went in, before a DOS session and after one.
                ; Evidence: scratchpad/f368use_run.out.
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
                ; Evidence: scratchpad/AE_room_dosbasic.out, scratchpad/AE_schemeD.md.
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
; stmt_hdl -- the ROM header's STATEMENT handler ($4004): a BASIC's CALL, the CF-3300's way. PROCNM = the name,
; 0-terminated, HL = the text after it; out CF = 0 done (HL kept), CF = 1 not ours.
; FORMAT here; any other name goes to sys_stmt (CALL SYSTEM).
stmt_hdl:
                push    hl
                ld      de,fmt_word
                call    nm_cmp
                jp      nz,sys_stmt         ; (which answers CF = 1 for any other name)
                ld      hl,innoe_body       ; keys through our own CHGET body
                call    fmt_basic
                pop     hl
                or      a                   ; done, even if the format failed
                ret
; fmt_basic -- the dialogue from BASIC (HL = the key routine): the work area is the
; free RAM from the arrays' end (STREND) to the STACK, less 256 B for the dialogue's
; own calls. Not FRETOP: the stack lies between the arrays and the strings, so
; FRETOP - 64 would reach over the live stack on a full machine.
fmt_basic:
                push    hl
                ld      hl,-256
                add     hl,sp
                ld      de,(STREND)
                sbc     hl,de               ; the room (CF: none); the add's CF (always set:
                                            ; SP > 256) takes one byte more -- harmless
                jr      nc,fbs_room
                ld      hl,0                ; none: DSKFMT answers 14
fbs_room:
                ld      b,h
                ld      c,l
                pop     hl
                jp      fmt_dlg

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
; dos_handoff's screen clear. Without the seed DOS starts cold here -- banner and
; date prompt. On the CF-3300 $F340 reads 243 after both kinds of boot, so the
; cell is DOS's warm flag, not a "booted DOS" mark.
; BASIC's stack ($F380 down) is already in the area INIT's boot stack uses,
; clear of everything the boot loads, so it stays.
; "Booted into MSX-DOS" is the work-area cell $F346, as on the CF-3300: set_ramad
; clears it, MSXDOS.SYS's $50A9 call sets it to 255, and a program may POKE it.
;   in   HL = the text after the name (sys_stmt, from stmt_hdl)
;   out  never returns: MSX-DOS, or an error raised in main (DISKOP_ERR, disk_error)
; Evidence: scratchpad/callsystem_gate_noseed.out, scratchpad/callsystem_run.out.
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
                call    CALBAS              ; (scratchpad/AE_clsall.out)
                di                          ; the DOS boot below runs masked
                ; The function-key row goes before the disk is tried: at A> the CF-3300 has CRTCNT 24 /
                ; CNSDFG 0, and after a refused disk BASIC is back without it. The 5 above keeps it, as
                ; there. CRTCNT first: C-BIOS keeps 23 while the row shows, and ERAFNK blanks row CRTCNT.
                ; Evidence: scratchpad/callsystem_cells.out, scratchpad/AE_callsystem_erafnk.out.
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
                di
                call    page0_ram_in
                call    lay_page0_env
                ld      ix,(DPBLIST)        ; the DPB's address as published ($F195, or $F194 at N = 473)
                ld      a,1
                ld      ($F340),a           ; MSX-DOS's cold/warm seed: WARM
                call    dos_handoff_keep    ; a DOS disk does not come back
                call    page0_ram_out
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
; Else the normal INIT, with A (this ROM's slot byte, which init reads) intact.
init_gate:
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
                ; Evidence: scratchpad/AE_claim473_1.out, scratchpad/AE_wasize.md.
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
; Evidence: scratchpad/AE_s4wrmode.out.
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
                jp      nz,hkd_syn          ; Syntax error
                inc     hl
                call    skip_sp
                cp      $EF                 ; `=`
                jp      nz,hkd_syn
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



; bld_go -- BLOAD (disk/kernel-binio.asm): the header, then the bytes into RAM or VRAM; the text pushed.
bld_go:
                ld      a,1
                call    bin_open            ; the first byte, the marker, read ahead
                call    bld_mark
                call    bget_w              ; the start
                push    de
                call    bget_w
                ld      (SAVEND),de
                call    bget_w
                ld      (SAVENT),de
                pop     hl
bld_lp:
                push    hl
                call    fat_io_getbyte
                pop     hl
                jp      c,bin_end           ; the file ends early
                ld      b,a
                ld      a,(BSV_FL)
                and     2
                ld      a,b
                jr      z,bld_ram
                call    $004D               ; WRTVRM: ,S loads VRAM
                db      $FE                 ; cp n: skips the RAM store
bld_ram:
                ld      (hl),a
                ld      de,(SAVEND)
                or      a
                sbc     hl,de
                add     hl,de
                inc     hl
                jr      nz,bld_lp
                jp      bin_end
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
; fdc_seek -- seek to track D, wait. Entered only by `call`.
fdc_seek:
                ; No seek when the head is already on track D: with verify, each seek's ID read
                ; lets the wanted sector pass (about a rotation lost per sector): a 32 KB COPY issued
                ; 380 seeks for 380 sector commands, the CF-3300 5, and took 86.5 s to its 21.8. A stale Track
                ; register costs one failed attempt, which restores and seeks again (fdc_again).
                ; CLEAN-ROOM: WD2793 datasheet; own code.
                ; Evidence: scratchpad/AE_copyslow_fdc32.out.
                ld      a, (FDC_TRACK)
                cp      d
                ret     z               ; on track: nothing to do
                ld      a, d            ; track number via the Data register
                ld      (FDC_DATA), a
                ld      a, CMD_SEEK
                jp      fdc_cmd         ; fdc_restore's store
                ds      $5FE5 - $, $00
                ret                     ; $5FE5: a kernel entry with no body: returns at once
; --- the RANDOM record writer (own code) ---
; IX = the channel's FCB row throughout.

; fat_rand_put -- write the record (block+9 [0..reclen)) as record GP_RECNO: a
; read-modify-write of each sector it touches, the chain extended as needed, the
; size grown to recno * reclen. No directory write: the CF-3300
; leaves the entry alone until CLOSE (hk_chclose stamps it, once).
; A record that crosses a sector boundary is written in two passes.
;   in:  GP_RECNO, GP_FLAGS = 1 (ms_dget), IX = the row
;   out: CF = 0 written; CF = 1 disk full / I/O (the code pending in DISKOP_ERR)
; Evidence: tests/test_rand_straddle.py.
fat_rand_put:
                call    frnd_calc           ; GP_SEC, GP_WITHIN, GP_RECLEN, the cursor
                jp      c, fac_full         ; past any disk: Disk full, nothing touched
frp_pass:
                call    frnd_locate         ; GP_PHYS, the chain extended
                ret     c
                ; did the file already have this sector? GP_SEC * 512 < size, asked of
                ; the row's size directly: it does not move until the record is
                ; written (frnd_update_size), so it is still the OLD size here.
                ld      hl, (GP_SEC)
                ld      a, h
                ld      h, l
                ld      l, 0
                sla     h
                rla                         ; A:HL = GP_SEC << 9
                call    rnd_cmp
                jr      c, frp_readold      ; yes: read it first
                call    rh_flush            ; a held sector out first --
                ret     c                   ; fill_sec is about to overwrite FAT_MBUF
                ld      hl, FAT_MBUF
                call    fill_sec            ; past the old end: start from spaces
                jr      frp_overlay
frp_readold:
                call    rnd_rd
                ret     c
frp_overlay:
                call    frnd_pass_len       ; BC = what fits in this sector
                ex      de, hl              ; DE = FAT_MBUF + within
                ld      hl, (GP_SRC)        ; the record, advanced per pass
                ldir
                ld      (GP_SRC), hl
                ; the sector is HELD in FAT_MBUF, not written -- as the CF-3300, which writes a data
                ; sector once per 512 B the records fill and at CLOSE (docs/spec-diskwcache.md).
                ; read_sector writes it before any other read, and serves a re-read
                ; of it (the next PUT / GET in the same sector) from the buffer.
                ; Evidence: scratchpad/fdcput_cf.out.
                ld      hl, (GP_PHYS)
                ld      (RND_HSEC), hl
                call    rnd_step
                jr      nz, frp_pass        ; the record's second sector
                ; falls into frnd_update_size

; frnd_update_size -- size := max(size, recno * reclen), 32 bits, in the row
; (+16..19), where H.LOF reads it: a RANDOM PUT moves LOF live, before the directory knows.
; CF = 0.
frnd_update_size:
                call    frnd_off            ; A:HL = k * reclen (CF = 0: it was
                ld      de, (GP_RECLEN)     ; checked before the write)
                add     hl, de
                adc     a, 0                ; A:HL = (k + 1) * reclen
                call    rnd_cmp
                ccf                         ; (CF must come back 0: ms_dget reads
                ret     nc                  ;  CF = 1 as a failed write) -- the file
                                            ;  already reaches past it
                ld      (ix+16), l
                ld      (ix+17), h
                ld      (ix+18), a
                xor     a                   ; CF = 0, A = 0
                ld      (ix+19), a          ; the zero from A
                ret

; rnd_rd -- FAT_MBUF := sector GP_PHYS. CF = the read failed.
rnd_rd:
                ld      de, (GP_PHYS)
                jp      rs_mbuf

; rnd_step -- the next pass of a straddling record: Z = the record is done; else
; GP_WITHIN := 0, GP_SEC += 1, NZ. CF = 0 either way.
rnd_step:
                ld      hl, (GP_LEFT)
                ld      a, h
                or      l
                ret     z
                ld      hl, 0
                ld      (GP_WITHIN), hl
                ld      hl, (GP_SEC)
                inc     hl
                ld      (GP_SEC), hl        ; (inc hl leaves the flags: NZ)
                ret

; fill_sec -- 512 bytes at HL := spaces. fill_sp -- BC+1 bytes at HL := spaces.
; CF = 0. Clobbers BC, DE, HL.
fill_sec:
                ld      bc, 511
fill_sp:
                ld      (hl), ' '
                ld      d, h
                ld      e, l
                inc     de
                ldir
                or      a
                ret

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
                dw      0               ; end of table
