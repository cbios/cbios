; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; zerobas-disk — disk.asm
; ===========================================================================
; A clean-room MSX1 disk-interface ROM. Standalone 16 KB ROM that lives in an
; internal expansion slot (slot 3-1, page 1, $4000-$7FFF) on a built-in-disk
; MSX1. See README.md and disk/PROVENANCE.md.
;
; CLEAN-ROOM DISCIPLINE: every constant, address, and algorithm here traces to
; an allowed source (MSX2 Technical Handbook, the FDC datasheet, Microsoft FAT
; spec, ECMA-107, openMSX/C-BIOS sources, or this project's own black-box
; oracle observations). Nothing is derived from any disk-ROM or MSX-BASIC
; disassembly. See disk/PROVENANCE.md.
;
; FDC NOTE: the CF-3300's actual FDC is the Fujitsu MB8877A; it is WD179x-family
; compatible, so the WD2793 datasheet is a faithful compatible-family reference
; for the identical command/status register interface (oracle-validated
; byte-identical to the real CF-3300). openMSX models this FDC as a WD2793.
; "WD2793" below refers to that compatible interface, not a different chip.
;
; Runtime model: this is an "AB" disk-interface ROM. At boot the BIOS finds the
; header at $4000 and calls INIT, which (1) installs the standard HPHYD ($FFA7)
; -> DSKIO ($4010) inter-slot hook so a real MSX-BASIC / MSX-DOS host can drive
; us via PHYDIO (the Phase-1.5 PROVIDER surface), and (2) publishes the BDOS
; entry point via the SYSTEM ($F37D) sysvar (and seeds the default DTA), then
; returns. (Since D-DISKROMHOST INIT only claims HIMEM and the hooks -- (1), and
; H.RUNC; (2), the rest of the set-up and the DOS boot run from the host's first
; H.RUNC call, as on a stock disk ROM -- disk/init.asm.) zerobas-BASIC itself reaches the file layer
; through that SYSTEM-vector BDOS entry across slots with CALSLT (the internal
; path) — NOT through the H.* / HPHYD chain; HPHYD exists for FOREIGN hosts. The
; disk subsystem reaches the physical driver through the six fixed-offset entry
; points at $4010..$401F.
;
; STATUS: INIT installs the HPHYD->DSKIO hook (provider direction) and publishes
; the BDOS entry + DTA default (internal direction). The FDC driver is
; implemented (WD2793, National memory-mapped register map, polled sector read
; AND polled sector write — physical write primitive). The FAT12 read layer is
; implemented (BPB parse, cluster-
; chain walk, root-directory 8.3 search, sequential file-sector read) as
; internal helpers. The BDOS/FCB layer is implemented (bdos_entry dispatches
; Open $0F / Sequential Read $14 / Close $10 on top of the FAT12 helpers); it is
; reached through the SYSTEM vector and is the bridge zerobas's BLOAD path
; calls. GETDPB ($4016) is REAL: it builds a Drive Parameter Block from the
; on-disk BPB for a foreign host (provider direction), field-for-field confirmed
; against a black-box CF-3300 GETDPB trace (see getdpb / disk/PROVENANCE.md §DPB).
; End-to-end disk I/O is implemented and the read + BDOS paths are differentially
; oracle-confirmed (probes/disk/disk_probe_dskio.py / disk_probe_bdos.py).
; ===========================================================================

; ===========================================================================
; Source split into logical parts (§8.71). Assembled with `pasmo -I disk`; each
; part is included verbatim below IN LAYOUT ORDER -- the build is position-
; dependent (ds-anchored canonical kernel addresses + the 16 KB page pad), so the
; include order reproduces the exact byte sequence. Do not reorder.
; ===========================================================================
DISK_BUILD      equ     1   ; D-FATENG Option 2: the shared FAT body
                            ; binds its sector primitives to our LOCAL
                            ; dskio in this ROM.
                include "equates.inc"
                ; The main ROM's addresses this ROM calls into (D-DISKABI).
                ; GENERATED per build from build/basic-reloc.sym, so a low-region
                ; shift cannot leave us calling stale addresses; `make
                ; diskrom-abi-check` is the standing assert.
                include "basic-resident-abi.inc"
                ; D-BUFMERGE: ONE shared buffer pair (Joost, 2026-09-24). The two
                ; maps are separate assembly units, so the equality is asserted
                ; here, where both names are in scope; the cell block moved out of
                ; the buffers must also stay clear of them. D-FATFLOOR put the
                ; buffers at the diskless floor and the cells ABOVE them, so the
                ; old `MBUF_PTR + 2 > SECTOR_BUF` (cells below) became the wrong
                ; test: the block runs FAT_SECPERCLUS (its lowest cell) .. MBUF_PTR.
    IF SECTOR_BUF - FSECTOR_BUF
                db      DISK_SECTOR_BUF_IS_NOT_MAIN_FSECTOR_BUF
    ENDIF
    IF WBUF - FWBUF
                db      DISK_WBUF_IS_NOT_MAIN_FWBUF
    ENDIF
    IF FAT_SECPERCLUS < WBUF + 512
                db      DISK_CELL_BLOCK_OVERRAN_INTO_THE_SHARED_BUFFER
    ENDIF
    ; D-COPYSLOW step 2 B4 / B6 (2026-12-01): the CF-3300's two buffers, in its order -- WBUF the directory / FAT
    ; sector at $EB95, SECTOR_BUF the file data right above it at $ED95 -- clear of the drive-A FAT image span step
    ; 3 needs ($E595-$EB94), and below P1_BLIT ($EFFE; the B5 cells sit in between, $EF95-$EFEB).
    IF WBUF - $EB95
                db      DISK_WBUF_IS_NOT_THE_CF_DIRECTORY_BUFFER
    ENDIF
    IF WBUF + 512 - SECTOR_BUF
                db      DISK_SECTOR_BUF_MUST_FOLLOW_WBUF
    ENDIF
                ; step 2b (2026-10-13): the cell block lives on the diskless FLOOR,
                ; under main's TXTMAX_NODISK -- program RAM on a diskless machine,
                ; where no disk ROM runs -- and so under EVERY basic-core cell. It
                ; overlapped the persistent DRAW cells until then (D-DSCALEDISK).
    IF RND_HSEC + 2 > TXTMAX_NODISK                 ; (FAT_DEFER / FAT_ALLOCHINT until D-COPYSLOW step 3 S3 / S5)
                db      DISK_CELL_BLOCK_ABOVE_THE_DISKLESS_CEILING
    ENDIF
    ; D-COPYSLOW step 3 S1 (2026-12-01): the FAT image ends where WBUF begins (3 sectors, the CF-3300's span), and
    ; the cells that left it -- RND_HSEC .. FAT_ALLOCHINT -- sit between the B5 cells and P1_BLIT (asserted below
    ; the includes, where P1_BLIT is known). (FAT_FCACHE's assert went with the cell.)
    IF FAT_IMG + 3 * 512 - WBUF
                db      DISK_FAT_IMAGE_IS_NOT_THREE_SECTORS_BELOW_WBUF
    ENDIF
                include "init.asm"
                include "pageenv.asm"
                include "driver.asm"
                include "fat.asm"
                include "kernel.asm"
                include "runtime.asm"
                ; D-IFFREAD2 (2026-11-14): the two RAM templates that grew by a second
                ; `ld a,i` -- here, below every label they use (D-PASMO053).
    IF SECTOR_BUF + 512 > P1_BLIT                       ; D-COPYSLOW step 2 B6: the data buffer ends below the blit
                db      DISK_SECTOR_BUF_RUNS_INTO_P1_BLIT
    ENDIF
    IF (RND_HSEC < FILES_ENTIDX + 1) or (RND_HSEC + 2 > P1_BLIT)  ; D-COPYSLOW step 3 S1: $EFEC..$EFFD
                db      DISK_FAT_CELLS_OUTSIDE_EFEC_EFFD
    ENDIF
    IF P1_BLIT + (p1_blit_end - p1_blit_tmpl) > FLD_END ; $EFFE..$F018: FLD_END is at $F019
                db      DISK_P1_BLIT_OVERRUNS_ITS_RAM_RUN
    ENDIF
    ; (FAT_B1 - FAT_B0 = 1, fnc_combine's: gone with both cells, D-COPYSLOW step 3 S1.)
    IF (BDOS_WRCLUS - RDBLK_RECSIZE) or (BDOS_WRBYTES + 4 - BDOS_DIRSEC)  ; S6e: the writer block over RDBLK's
                db      DISK_WRITER_BLOCK_MUST_OVERLAY_THE_RDBLK_BLOCK
    ENDIF
    IF (BDOS_DIRSEC - RDBLK_DONE) or (BDOS_DIROFF - RDBLK_DST)   ; S6e: never RECSIZE / CNT / BUFPOS (din_fill)
                db      DISK_DIRSEC_DIROFF_MUST_ALIAS_DONE_DST_ONLY
    ENDIF
    IF (RDBLK_DST + 2 - WRBLK_REQ) or (FREAD_LEFT - WRBLK_NEXTCLUS - 2) or (FREAD_OFF + 2 - FAT_PARITY)
                db      DISK_S6E_CELLS_OVERRUN_THEIR_NEIGHBOURS
    ENDIF
    IF WRBLK_RECSEC - WRBLK_REC - 3                     ; COPY_STAMP (= WRBLK_REC) is copy4-written: 4 B
                db      DISK_WRBLK_RECSEC_MUST_BE_REC_PLUS_3
    ENDIF
    IF BR6_RAM + (br6_end - br6_tmpl) > DOS_RESV_TOP    ; the page-3 bridges' reservation
                db      DISK_SLOT_BRIDGES_OVERRUN_DOS_RESV_TOP
    ENDIF
