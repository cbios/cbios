; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
; Part of zerobas-disk, included by disk.asm in layout order (build with `pasmo -I disk`).
; layout_rebuild, the shared FAT engine bodies and tokenised SAVE / LOAD.
; CLEAN-ROOM: every constant, address and algorithm here traces to a public source
; or a black-box oracle probe; nothing is derived from disassembly. See zerobas's disk/PROVENANCE.md.

; --- layout_rebuild: HIMEM := HL, and MS-BASIC's layout under it ---
; Cells: MSX2 TH work-area map. Own code; the values are measured (oracle: scratchpad/AE_diskhost2_ref.out;
; disk/docs/overview/boot-and-init.md, "INIT"). The file area sits on top: FCB #1 at HIMEM - 265, FCB #0 at
; HIMEM - $212, the pointer table FILTAB = FCB #0 - 4 holding the two, NULBUF = FCB #0 + 9; then
; MEMSIZ = FILTAB - 2, STKTOP = MEMSIZ - 200, SAVSTK = STKTOP - 2. FRETOP is left alone (BASIC's next
; CLEAR sets it); MAXFILES is 1. The main ROM recomputes the same cells at its next clear_vars, so this
; only moves a foreign MS-BASIC host's layout.
; in:  HL = HIMEM - GETWRK_AREA. The HIMEM stored is HL + CLAIM_D (= GETWRK_AREA - N), so every claim
;      step lands N below the constant, as both references do (scratchpad/AE_wasize.md).
; out: DE = FCB #1. FCB #0's mode byte is 0: MS-BASIC's start-up closes a non-0 one
;      (scratchpad/AE_bootgap_vg.out). Clobbers F, BC, DE, HL; A is kept.
; CLEAN-ROOM: HIMEM and the MS-BASIC layout cells (MSX2 TH work area), measured as a black box.
; Evidence: disk/docs/overview/basic-hooks.md.
layout_rebuild:
                ld      de, (CLAIM_D)
                add     hl, de              ; the HIMEM of this claim step, N below the constant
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
                ld      bc, -200
                add     hl, bc
                ld      (STKTOP), hl
                dec     hl
                dec     hl
                ld      (SAVSTK), hl
                ret

; --- sltwrk_pub: our SLTWRK entry, then INIT ---
; CLEAN-ROOM: SLTWRK ($FD09, MSX2 TH work area: 2 B per primary x secondary slot x page) and the value
; the references keep in their own page-1 entry, read as RAM cells only (scratchpad/AE_wasize_ref.out,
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
; INIT: it does `ld a,(SCAN_SLOT)` immediately before loading IY/IX and calling
; CALSLT, and CALSLT passes AF through to the target — black-box confirmed: at
; our INIT entry A = $87 (slot 3-1) on every C-BIOS_MSX1_*_BASIC_DISK machine.
; So we read the slot byte from A as the FIRST thing INIT does, before anything
; clobbers it. COUPLING: this depends on the caller delivering the slot in A,
; which both the standard BIOS scan and basic/initext.asm do (the latter is our
; own code; the dependence is documented here and in disk/PROVENANCE.md §INIT).
;
; Sources: SYSTEM $F37D — MSX2 TH, work area; C-BIOS systemvars.asm. HPHYD $FFA7,
; CALLF/RST 30h idiom — docs/archive/disk/expansion-protocol.md (CF-3300 black-box trace)
; + MSX2 TH §2. Slot-in-A INIT convention — MSX2 TH + CF-3300/own-scan oracle.
init:
                ; --- capture this ROM's slot byte (A on INIT entry; see header) ---
                ; Do this FIRST, before anything clobbers A.
                ld      (HOOK_SLOT), a      ; HOOK_SLOT = our slot byte (e.g. $87 = 3-1)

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
; (scratchpad/refbuf_*.out); FWBUF is our directory/metadata buffer. Nothing pins the value: every probe and gate row
; reaches the buffer through `PEEK(&HF351)+256*PEEK(&HF352)`, the MSX idiom. The buffer stays volatile across a later disk
; operation (a re-stage may re-read the FAT through FWBUF), as the reference's raw buffer is across directory work.
install_basic_hooks:
                ; The claim is in two steps, as the stock disk ROMs make it, and each step rebuilds MS-BASIC's layout under the new HIMEM
                ; (layout_rebuild). Measured black box (scratchpad/diskhost2_ref.py -> AE_diskhost2_ref.out): the CF-3300's INIT
                ; lowers HIMEM $F380 -> $F195 (the VG-8020 + HBD-F1's $F196) and its H.RUNC handler to $DF93 (/ $DF94), and both rewrite
                ; MEMSIZ / STKTOP / SAVSTK / FILTAB + its table / NULBUF by MS-BASIC's rule at each step. This INIT step reserves our
                ; cells from INIT_HIMEM up (DRVA_DPB $F195 is the lowest); hrunc_h makes the second, to the CF-3300's $DE77 (CTRL held:
                ; $E48D), which keeps the engine table rows 1..FCH_CEIL reserved (asserted there). Every HIMEM is passed as an offset from
                ; GETWRK_AREA; layout_rebuild adds CLAIM_D (= GETWRK_AREA - N).
                ; set_ramad (the drive count, DRVINT $FB21, DSKIO's seating, the RAMAD / DRVTBL cells) runs here in phase 1 too: C-BIOS
                ; calls H.STKE before H.RUNC, and a cartridge whose INIT points H.STKE at its own code found DRVINT 0 / 0 (no disk) where
                ; the CF-3300's disk ROM under the same C-BIOS has 2 / $87 (scratchpad/stkedrv_before.out). init_p2 still calls it on
                ; the first H.RUNC.
                call    set_ramad
                ld      hl, INIT_HIMEM - GETWRK_AREA
                call    layout_rebuild
                ld      hl, FWBUF           ; publish the DSKI$/DSKO$ buffer at the
                ld      (DSKBUF_PTR), hl    ; cell the MSX idiom PEEKs (disk/docs/hooks/H.DSKI.md)
                xor     a                   ; no disk-error handler under BASIC:
                ld      (DISKVE + 1), a     ; bdos_dskio's key
                ld      hl, H_TIMI          ; H.TIMI as found: ms_timi ends by running it
                ld      de, TIMI_SAVE
                ld      bc, 5
                ldir
                ld      c, 5                ; (B = 0 after the ldir)
                ld      hl, posd_bytes      ; H.POSD's bytes, then the hook table behind them
                ld      de, H_POSD
                ldir                        ; HL = hook_tab
ibh_lp:
                ld      a, (hl)             ; the hook cell's index ((cell - HOOK_LO) / 5)
                inc     a
                ret     z                   ; $FF terminates the table
                dec     a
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
                ld      bc, HOOK_LO
                add     hl, bc              ; HL = the hook cell
                call    install_hook
                pop     hl
                jr      ibh_lp
; ms_timi -- H.TIMI: the drive motor's switch-off. DSKIO's end loads MOTOR_CNT and the motor's start clears it
; (fdc_prep); each interrupt counts it down, and the one that reaches 0 turns the motor off (mtoff), one write,
; as the CF-3300 does 2.0 s after its last command. Then whatever held H.TIMI before this ROM claimed it runs
; (TIMI_SAVE), with A and every register as the interrupt passed them.
; Evidence: scratchpad/AE_motorram.out.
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
; sw_put -- our SLTWRK page-1 entry := DE (A = our slot byte, F000SSPP). The decline at N > NMAX
; writes it too, as the CF-3300 does.
sw_put:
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
; st_de -- (HL) := DE, HL += 1 (at D). sw_put's tail; other callers share it.
st_de:
                ld      (hl), e
                inc     hl
                ld      (hl), d
                ret

; The FAT12 engine, assembled here and nowhere else. disk/fat.asm keeps only the BDOS-specific
; half and the trampolines, which resolve to these labels by name.
                ; Include paths are repo-root relative, not "../basic/...": tools/check_tenant_closure.py
                ; resolves any path containing "/" from the repo root, so a "../" path would silently drop
                ; the body from the disk closure.
                include "basic/fat-prim-body.inc"
                ; --- fat_delete, for the KILL loop below ----------------
                ; (disk/docs/overview/fat-engine.md) Its callees (fat_mount, fat_find, fat_next_cluster, fat_write_fat_entry,
                ; read_sector, fatprim_write_sector) are all in the block above.
                include "basic/fat-delete-body.inc"

                ; --- the FAT STREAM layer, the primitives' caller ----
                ; (disk/docs/overview/fat-engine.md) The tokenised LOAD loop calls fat_io_getbyte once per
                ; byte, and an inter-slot crossing per byte costs 1.72x the whole load, so the stream layer
                ; is assembled here too. It names FAT_DBUF, the buffer this ROM fills, never FSECTOR_BUF
                ; (disk/docs/overview/fat-engine.md). Its 6 bytes of cursor state are FREAD_OFF/FREAD_LEFT, aliased onto the RDBLK
                ; scratch in init.asm (disk/docs/overview/ram-sharing.md).
                include "basic/fatio-body.inc"

; ms_bins -- H.BINS, SAVE tokenised. Contract: disk/docs/hooks/H.BINS.md. The file is $FF, then the text from
; TXTTAB up to VARTAB (its $0000 end link included). HL kept.
ms_bins:
                ei
                push    hl
                ld      hl,(PTRFIL)
                call    ms_row
                ld      a,$FF               ; the tokenised file's marker
                ld      hl,(TXTTAB)
msb_lp:
                push    hl
                call    dout_put
                pop     hl
                ld      de,(VARTAB)
                or      a
                sbc     hl,de
                add     hl,de
                ld      a,(hl)
                inc     hl
                jr      c,msb_lp
                call    msc_fin
                call    ms_close
                pop     hl
                jp      ms_iy2              ; BASIC's return word: past its own code for a device it lacks

; ms_binl -- H.BINL: LOAD of a tokenised file, after ms_nulo opened it (DISK_FCB_NAME; +7 = $80 sent BASIC
; here). The program goes to TXTTAB and VARTAB := its end, then the statement ends through a direct-mode
; line (hd_line): `:CLEAR` for LOAD (FILNAM+0 = 0), `:RUN` for LOAD ,R (FILNAM+0 = $FF). Why not the
; reference's return for `,R`: disk/docs/hooks/H.BINL.md, Differences.
; The bytes come through the FAT stream (fat_io_find from the start, then the marker), as the sectors
; land in place in hdl_direct: the loop that keeps the load at the CF-3300's speed.
ms_binl:
                ei                          ; the hook arrives DI; the load runs unmasked between sectors
                call    dc_ok               ; only this load's failure is pending
                call    fat_io_find         ; the file ms_nulo found: only a read can fail here
                jp      c, hkd_chk
                call    fat_io_getbyte      ; the $FF marker
                ld      de, (TXTTAB)
                jp      c, hd_end           ; nothing after it: an empty program
; hdl_direct -- the program in place, as the CF-3300 loads it: its read commands land each FULL sector
; straight at its final address, one command per sector, and only the first sector (the marker's) and
; the last partial one pass through a buffer (scratchpad/fdccmd_cf1107.out). Reading every sector into
; FAT_DBUF instead misses a revolution 11 times in 28 sector gaps (scratchpad/fdccmd_direct.out).
; Entered with the marker read: FAT_DBUF holds the first sector, FREAD_OFF = 1, FREAD_LEFT = the bytes
; after the marker. A file that does not end below STKTOP is Out of memory and nothing is read. A read
; that fails ends the program at that sector.
                ld      hl,(FREAD_LEFT+2)
                ld      a,h
                or      l
                jp      nz,hdl_oom          ; 64 KB or more
                ld      bc,(FREAD_LEFT)
                ld      hl,(TXTTAB)
                add     hl,bc               ; the file's end in memory
                jp      c,hdl_oom
                ld      de,(STKTOP)
                sbc     hl,de
                jp      nc,hdl_oom          ; at or past STKTOP: out of memory, nothing read
                ; the first sector's rest: min(511, LEFT) from the buffer
                ld      hl,(FREAD_LEFT)
                ld      bc,511
                or      a
                sbc     hl,bc
                jr      nc,hd_rest
                add     hl,bc
                ld      b,h
                ld      c,l                 ; BC = LEFT, all of it
                ld      hl,0
hd_rest:        ld      (FREAD_LEFT),hl
                ld      hl,FAT_DBUF+1
                ld      de,(TXTTAB)         ; DE = the destination, throughout
                ld      a,b
                or      c
                jp      z,hd_end            ; the marker alone: an empty program
                ldir
; One DSKIO a sector, on purpose. One multi-sector DSKIO per run of consecutive
; clusters measured slower (14 KB: 3.45 s against 3.07 s one call a sector,
; scratchpad/loadclock_keyskip.out / loadclock_ab_persec.out): the driver's own
; per-sector path is no shorter than this call's, so a run only moves the FAT walk.
; The CF-3300's LOAD DSKIO count is not visible (BC holds $7FBC there); its "B
; counts down from $1B" is its SAVE.
; The misses came from the ~3 ms keyboard-scan interrupt, fixed in C-BIOS.
hd_full:        ld      hl,(FREAD_LEFT)     ; every full sector: in place
                ld      a,h
                sub     2
                jp      c,hd_last
                ld      h,a
                ld      (FREAD_LEFT),hl
                push    de
                ex      de,hl
                call    frs_to
                pop     de
                jp      c,hd_end
                inc     d
                inc     d
                jr      hd_full






