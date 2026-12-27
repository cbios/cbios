; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
; Part of zerobas-disk, included by disk.asm in layout order (build with `pasmo -I disk`).
; lr_abs, the shared FAT engine bodies and tokenised SAVE / LOAD.
; CLEAN-ROOM: every constant, address and algorithm here traces to a public source
; or a black-box oracle probe; nothing is derived from disassembly. See zerobas's disk/PROVENANCE.md.

; --- lr_abs: HIMEM := HL, and MS-BASIC's layout under it ---
; Cells: MSX2 TH work-area map. Own code; the values are measured (oracle: evidence/AE_diskhost2_ref.out;
; disk/docs/overview/boot-and-init.md, "INIT"). The file area sits on top: FCB #1 at HIMEM - 265, FCB #0 at
; HIMEM - $212, the pointer table FILTAB = FCB #0 - 4 holding the two, NULBUF = FCB #0 + 9; then
; MEMSIZ = FILTAB - 2, STKTOP = MEMSIZ - 200, SAVSTK = STKTOP - 2. FRETOP is left alone (BASIC's next
; CLEAR sets it); MAXFILES is 1. The main ROM recomputes the same cells at its next clear_vars, so this
; only moves a foreign MS-BASIC host's layout.
; in:  HL = HIMEM. Each claim step passes its constant + CLAIM_D - GETWRK_AREA, so it lands N below the constant, as both
;      references do (evidence/AE_wasize.md).
; out: DE = FCB #1. FCB #0's mode byte is 0: MS-BASIC's start-up closes a non-0 one
;      (evidence/AE_bootgap_vg.out). Clobbers F, BC, DE, HL; A is kept.
; CLEAN-ROOM: HIMEM and the MS-BASIC layout cells (MSX2 TH work area), measured as a black box.
; Evidence: disk/docs/overview/basic-hooks.md.
lr_abs:
                ld      (HIMEM), hl
                ld      bc, 9               ; (B = 0: FCB #0's mode below)
                ld      de, -265
                add     hl, de              ; FCB #1
                push    hl
                add     hl, de              ; FCB #0 (HIMEM - $212)
                ld      (hl), b             ; mode := 0 (closed): the RAM's $FF fill reads as an open file
                push    hl
                add     hl, bc
                ld      (NULBUF), hl        ; FCB #0 + 9
                ld      de, -13
                add     hl, de              ; FCB #0 - 4
                ld      (FILTAB), hl
                pop     de                  ; the table: FCB #0, FCB #1
                call    st_de_inc
                pop     de
                call    st_de               ; HL = FILTAB + 3; DE = FCB #1, kept to the end (hrunc_h's tail)
                ld      bc, -5
                add     hl, bc
                ld      (MEMSIZ), hl        ; FILTAB - 2
                ld      c, low -200         ; (B = $FF)
                add     hl, bc
                ld      (STKTOP), hl
                dec     hl
                dec     hl
                ld      (SAVSTK), hl
                ret

; --- sltwrk_pub: our SLTWRK entry, then INIT ---
; CLEAN-ROOM: SLTWRK ($FD09, MSX2 TH work area: 2 B per primary x secondary slot x page) and the value
; the references keep in their own page-1 entry, read as RAM cells only (evidence/AE_wasize_ref.out,
; AE_wasize_claimN.out): the CF-3300 $F1BF - N, written at its INIT (already there at its first H.RUNC).
; In: HL = CLAIM_D (GETWRK_AREA - N), the INIT's AF on the stack (A = our slot byte, F000SSPP).
sltwrk_pub:
                ld      de, SLTWRK_BASE - GETWRK_AREA
                add     hl, de
                ex      de, hl              ; DE = SLTWRK_BASE - N
                pop     af
                push    af
                call    sw_put
                pop     af
; INIT: A = this ROM's slot byte, which init_gate (disk/kernel-basent.asm) takes from C, where every
; BIOS boot scan measured and zerobas BASIC's own (basic/island-font.asm) leave it. It is read as the FIRST
; thing INIT does, before anything clobbers it.
;
; Sources: SYSTEM $F37D — MSX2 TH, work area; C-BIOS systemvars.asm. HPHYD $FFA7,
; CALLF/RST 30h idiom — docs/archive/disk/expansion-protocol.md (CF-3300 black-box trace)
; + MSX2 TH §2. The INIT slot (C) — measured on the V-25, FS-A1, NMS 8220,
; VG-8020, CF-3300 and C-BIOS (evidence/AE_initslot.out).
init:
                ; --- capture this ROM's slot byte (A on INIT entry; see header) ---
                ; Do this FIRST, before anything clobbers A.
                ld      (HOOK_SLOT), a      ; HOOK_SLOT = our slot byte (e.g. $87 = 3-1)
                ; DISKVE and BREAKV := 0 before the first disk read (set_ramad's GETDPB): no disk-error handler
                ; under BASIC, bdos_dskio's key. The CF-3300's INIT zeroes the four cells, and its BIOS leaves $FF
                ; in all RAM, so a set high byte would send that read's error to a handler at $FFFF.
                ; Evidence: evidence/CFNODISK_run.out.
                call    init_dev            ; the drives, DEVICE and an empty table (disk/far.asm); HL = 0
                ld      (DISKVE), hl
                ld      (BREAKV), hl

                ; --- install the hooks this ROM claims -------------------------
                ; Each is the standard 5-byte CALLF stub `F7 <slot> <lo> <hi> C9`
                ; (RST 30h ; slot ; addr-lo ; addr-hi ; RET -- MSX2 TH §2), written
                ; by the shared `install_hook` helper through the table-driven loop
                ; `install_basic_hooks` (disk/kernel.asm), which also makes the HIMEM
                ; claim. Every hook is a 3-byte table row there, none is inline
                ; here: inline installs overran the pad before the $41EF pin, and
                ; pasmo then emits an empty image (tools/pad_rom.py refuses it). The table holds HPHYD
                ; (so a foreign MSX-BASIC / MSX-DOS host reaches our DSKIO), the
                ; BASIC-extension hooks, and H.RUNC (init_p2).
                ;
                ; INIT is phase 1 only -- the slot byte, the HIMEM claim and the hooks
                ; -- and everything below `init_p2` runs from H.RUNC ($FECB), as a stock
                ; disk ROM does it (disk/docs/overview/boot-and-init.md: the INIT runs on
                ; the host's boot-scan stack below the RAM it claims, with MS-BASIC's
                ; layout in place; the stock ROMs claim H.RUNC in INIT and boot MSX-DOS
                ; from inside the cold start's H.RUNC call). zerobas's
                ; main ROM calls H.RUNC once after its scan (basic/interp.asm), so
                ; the order on the DISK machine is the one it had: phase 2 before the
                ; banner, the DOS boot before BASIC.
; The raw-sector buffer cell (DSKBUF_PTR) points at FWBUF, not FSECTOR_BUF (main's file-data sector): otherwise, with a file
; open, DSKI$ would read a raw sector over the channel's staged data and DSKO$ would write the channel's data over whatever
; sector it is given (DSKO$ 0,0 wrote the open file's records over sector 0). This is the reference's own geometry: the
; CF-3300 answers the same cell with $EB95, its directory/raw sector buffer, disjoint from its file-data buffer at $ED95
; (evidence/refbuf_*.out); FWBUF is our directory/metadata buffer. Nothing pins the value: every probe and gate row
; reaches the buffer through `PEEK(&HF351)+256*PEEK(&HF352)`, the MSX idiom. The buffer stays volatile across a later disk
; operation (a re-stage may re-read the FAT through FWBUF), as the reference's raw buffer is across directory work.
install_basic_hooks:
                ; The claim is in two steps, as the stock disk ROMs make it, and each step rebuilds MS-BASIC's layout under the new HIMEM
                ; (lr_abs). Measured black box (evidence/diskhost2_ref.py -> AE_diskhost2_ref.out): the CF-3300's INIT
                ; lowers HIMEM $F380 -> $F195 (the VG-8020 + HBD-F1's $F196) and its H.RUNC handler to $DF93 (/ $DF94), and both rewrite
                ; MEMSIZ / STKTOP / SAVSTK / FILTAB + its table / NULBUF by MS-BASIC's rule at each step. This INIT step reserves our
                ; cells from INIT_HIMEM up (DRVA_DPB $F195 is the lowest); hrunc_h makes the second, to the CF-3300's $DE77 (CTRL held:
                ; $E48D), which keeps the engine table rows 1..FCH_CEIL reserved (asserted there). Every HIMEM is passed as an offset from
                ; GETWRK_AREA; CLAIM_D (= GETWRK_AREA - N) is added.
                ; set_ramad (the drive count, DRVINT $FB21, DSKIO's seating, the RAMAD / DRVTBL cells) runs here in phase 1 too: C-BIOS
                ; calls H.STKE before H.RUNC, and a cartridge whose INIT points H.STKE at its own code found DRVINT 0 / 0 (no disk) where
                ; the CF-3300's disk ROM under the same C-BIOS has 2 / $87 (evidence/stkedrv_before.out). init_p2 still calls it on
                ; the first H.RUNC.
                call    set_ramad
                ld      a, (DRVCNT)         ; for a later disk ROM's INIT, as on the references: 0 says that one drive
                dec     a                   ; has one letter (CTRL held). init_p2's set_ramad selects A: again
                ld      (DSK_CURDRV), a
                ld      hl, INIT_HIMEM - GETWRK_AREA
                ld      de, (CLAIM_D)
                add     hl, de
                call    lr_stk              ; the boot's stack goes down with HIMEM, as the references move it
                ld      hl, FWBUF           ; publish the DSKI$/DSKO$ buffer at the
                ld      (DSKBUF_PTR), hl    ; cell the MSX idiom PEEKs (disk/docs/hooks/H.DSKI.md)
                ; H.TIMI as found: ms_timi ends by running it. A rerun of this INIT (BASENT from a running program keeps
                ; the hooks, then main reruns every cartridge INIT) finds its own claim there, and DRVINT still holds
                ; the earlier one: copying ms_timi over it would make ms_timi chain to itself (MemMan's installer, which
                ; calls $4022 on a machine with no mapper, then never got past its first interrupt).
                ; Evidence: evidence/TIMIRERUN_run.out.
                ld      hl, (H_TIMI + 2)
                ld      de, ms_timi
                or      a
                sbc     hl, de
                call    nz, timi_keep
                ld      bc, 5
                ld      hl, posd_bytes      ; H.POSD's bytes, then the hook table behind them
                ld      de, H_POSD
                ldir                        ; HL = hook_tab
ibh_lp:
                ld      a, (hl)             ; the hook cell's index ((cell - HOOK_LO) / 5)
                inc     a
                ret     z                   ; $FF terminates the table
                inc     hl
                ld      e, (hl)             ; ...and ITS OWN handler: the table is
                inc     hl                  ; pairs, because MKS$/MKD$ answer with a
                ld      d, (hl)             ; real body while the rest only report
                inc     hl                  ; presence
                push    hl
                ld      l, a
                ld      h, 0
                ld      b, h
                ld      c, l
                add     hl, hl
                add     hl, hl
                add     hl, bc              ; x 5: the MSX hooks are 5 B apart
                ld      bc, HOOK_LO - 5     ; (A was the index + 1)
                add     hl, bc              ; HL = the hook cell
                di                          ; H.TIMI is one of them: an interrupt that found its stub half
                call    install_hook        ; written would call an address made of the old bytes
                ei
                pop     hl
                jr      ibh_lp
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
; drv_find -- DRV_NUM := 2 when the controller has a second drive, else 1: a drive that is there says so when its head
; comes to track 0. Drive A is selected then, both tracks are 0, and the letter the one drive stands for is A.
; The references look for it with a restore; without a second drive that takes 2 s, the 84 steps here 0.6 s.
; Clobbers AF, B, HL.
drv_find:
                ld      a, CTRL_DRIVE_B
                ld      (FDC_CTRL), a
                ld      b, 84
df_step:
                ld      a, CMD_STEP_OUT
                call    fdc_cmd             ; A = the status
                and     ST_TRACK0
                jr      nz, df_found
                djnz    df_step
df_found:
                rrca
                rrca
                inc     a
                ld      (DRV_NUM), a
                ld      hl, 0
                ld      (DRV_SEL), hl
                ld      (DRV_SEL + 2), hl
                jp      mtoff
; drv_sw -- drive A (0 or 1) gets the controller when there are two: its track to the track register, the other one's
; kept. Out: Z with one drive, A as it was. Clobbers AF, DE, HL.
drv_sw:
                ld      hl, DRV_NUM
                bit     1, (hl)
                ret     z
                ld      (DRV_SEL), a
                ld      de, FDC_TRACK
                xor     1                   ; the other drive's cell
                add     a, DRV_TRACK & $FF
                ld      l, a
                ld      a, (de)
                ld      (hl), a
                ld      a, l
                xor     DRV_TRACK_AB        ; this one's
                ld      l, a
                ld      a, (hl)
                ld      (de), a
                inc     l                   ; NZ
                ret
; sw_put -- our SLTWRK page-1 entry := DE (A = our slot byte, F000SSPP). The decline at N > NMAX
; writes it too, as the CF-3300 does.
sw_put:
                call    sw_adr
                jr      st_de
; sw_adr -- HL = SLTWRK's word for page 1 of slot A. Clobbers AF.
sw_adr:
                ld      l, a
                and     $03
                rrca
                rrca
                rrca                        ; PP * 32
                ld      h, a
                ld      a, l
                and     $0C
                add     a, a                ; SS * 8
                or      h
                add     a, low (SLTWRK + 2) ; + page 1's word
                ld      l, a
                ld      h, high SLTWRK
                ret
; st_de -- (HL) := DE, HL += 1 (at D). sw_put's tail; other callers share it.
st_de:
                ld      (hl), e
                inc     hl
                ld      (hl), d
                ret

; The FAT12 engine, assembled here and nowhere else. disk/fat.asm keeps only the BDOS-specific
; half and the trampolines, which resolve to these labels by name.
                ; Include paths are repo-root relative, not "../basic/...": tools/asmsrc.py
                ; resolves any path containing "/" from the repo root, so a "../" path would silently drop
                ; the body from the disk closure.
                include "basic/fat-prim-body.inc"
                ; --- the chain freer: ff_free, ffr_first, fat_free_chain -------
                ; (disk/docs/overview/fat-engine.md) Its callees (fat_find, fat_next_cluster, fwfe_zero) are in
                ; the block above.
                include "basic/fat-delete-body.inc"

; ms_binl -- H.BINL: LOAD of a tokenised file, after ms_nulo opened it (its row's FCB, record size 1; +7 = $80
; sent BASIC here). The program goes to TXTTAB and VARTAB := its end, then the statement ends through a direct-mode
; line (hd_line): `:CLEAR` for LOAD (FILNAM+0 = 0), `:RUN` for LOAD ,R (FILNAM+0 = $FF). Why not the
; reference's return for `,R`: disk/docs/hooks/H.BINL.md, Differences.
; As the CF-3300's Disk BASIC reads it: past the $FF marker, ONE RDBLK of the rest straight into TXTTAB
; (evidence/AE_loadregs.out); RDBLK reads its whole sectors in place, several to a DSKIO call. A file that does
; not end below STKTOP is Out of memory and nothing is read; a failed read is its disk error.
ms_binl:
                ei                          ; the hook arrives DI; the load runs unmasked
                call    dc_ok               ; only this load's failure is pending
                call    ms_rowp              ; IX = the file's FCB
                ld      a,(ix+18)
                or      (ix+19)
                jp      nz,hdl_oom          ; 64 KB or more
                ld      c,(ix+16)
                ld      b,(ix+17)
                dec     bc                  ; BC = the program: the file less its marker
                ld      hl,(TXTTAB)
                add     hl,bc
                jp      c,hdl_oom
                ld      de,(STKTOP)
                sbc     hl,de               ; (CF = 0: the add's)
                jp      nc,hdl_oom          ; at or past STKTOP: out of memory, nothing read
                ld      a,1
                call    rr_set              ; past the marker
                ld      h,b
                ld      l,c
                ld      de,(TXTTAB)
                push    de
                ld      a,h
                or      l
                call    nz,rd_blk           ; HL = the bytes read (0 for the marker alone)
                call    rd_chk
                pop     de
                add     hl,de
                ex      de,hl               ; DE = the program's end
; ms_binl's tail: VARTAB := the program's end (DE), the lines relinked, then the statement's end.
                ld      (VARTAB),de         ; the program's end
                ld      de,(TXTTAB)         ; MS-BASIC's relink ($4253, through CALBAS) from TXTTAB, as the NMS
                ld      ix,$4253            ; 1200's LOAD: a file saved with other line links (another TXTTAB)
                call    hkd_calbas          ; lists right (evidence/AE_diskmsent_r5.out)
                ld      a,(FILNAM)          ; BASIC's run flag: $FF for LOAD ,R
                inc     a
                ld      b,$8A               ; LOAD ,R: RUN
                jr      z,hd_line
                ld      b,$92               ; LOAD: CLEAR
; hd_line -- the file closed, then BASIC runs `:RUN` or `:CLEAR` (token B) as a direct-mode line. Both clear
; the variables and close the files as the reference's LOAD does; RUN then runs the program. (The
; reference's LOAD ,R keeps other open files open, which RUN does not.)
hd_line:
                call    ms_close            ; A = 0, HL = 0
                dec     hl                  ; $FFFF: direct mode
                ld      (CURLIN),hl
                ld      h,b
                ld      l,':'
                ld      (BUF),hl
                ld      l,a
                ld      h,a
                ld      (BUF+2),a           ; the statement's end
                ld      (BUF+3),hl          ; and a zero link: no line follows
                ld      hl,BUF
                jp      fb_stmt_end
; rd_blk -- RDBLK of HL bytes (the row's record size is 1) from the row's FCB into DE. Out HL = the bytes read;
; IX kept (RDBLK leaves it on the DPB).
rd_blk:
                ld      (DOS_DTAPTR),de
                push    ix
                pop     de
                push    ix
                call    k47b2_body
                pop     ix
                ret
; rd_chk -- a read that failed in RDBLK: the block closed, then its disk error. Flags and HL kept otherwise.
rd_chk:
                call    derr
                ret     z
msn_fail_x:
                jp      msn_fail
; bsv_len -- BSAVE's arguments: DE = the start, HL = the length; bin_len: HL := HL - DE + 1. Out: Cy = the end is
; below the start, NZ = ,S (video memory).
bsv_len:
                ld      de,(BSV_ARG)
                ld      hl,(BSV_ARG+2)
bin_len:
                ld      a,(BSV_FL)
                and     2
                sbc     hl,de               ; (Cy = 0 from the and)
                inc     hl
                bit     1,a
                ret
; rr_set -- the row's random record := A: the byte the next RDBLK reads first.
rr_set:
                ld      (ix+33),a
                xor     a
                ld      (ix+34),a
                ld      (ix+35),a
                ld      (ix+36),a
                ret
; ram_room -- the free RAM from the arrays' end (STREND) to the STACK, less 256 B for the caller's own calls: HL = its
; size (0: none), DE = STREND. Not FRETOP: the stack lies between the arrays and the strings, so FRETOP - 64 would
; reach over the live stack on a full machine. FORMAT's work area and BLOAD ,S's buffer.
ram_room:
                ld      hl,-256
                add     hl,sp
                ld      de,(STREND)
                sbc     hl,de               ; the add's CF (always set: SP > 256) takes one byte more -- harmless
                ret     nc
                ld      hl,0
                ret
; bld_go -- BLOAD (disk/kernel-binio.asm): the header, then the bytes into RAM or VRAM; the text pushed. As the
; CF-3300's Disk BASIC reads it (evidence/AE_loadregs.out): the 7-byte header, then ONE RDBLK of the whole length
; straight to the start address; RDBLK reads its whole sectors in place. The header comes from the record the open
; read ahead (the file's first 256 bytes). A first byte other than $FE closes the file and is Bad file mode (61),
; as on the reference (evidence/AE_binio_ref.out). ,S goes to VRAM 256 bytes at a time through the record.
bld_go:
                ld      a,1
                call    bin_open            ; IX = the row: the first 256 bytes in its record, the first held
                call    din_held
                ld      a,(hl)
                cp      $FE
                ld      a,61
                jr      nz,msn_fail_x         ; the block closed, then the error
                call    rnd_rec
                inc     hl                  ; HL = the header's start word
                call    bget_w              ; the start
                push    de
                call    bget_w
                ld      (SAVEND),de
                call    bget_w
                ld      (SAVENT),de
                ld      a,7
                call    rr_set              ; the body: from byte 7
                ld      hl,(SAVEND)
                pop     de
                call    bin_len             ; HL = the length, DE = the start
                jp      nz,bld_vram
                call    rd_blk
                call    rd_chk
                jp      bin_end






