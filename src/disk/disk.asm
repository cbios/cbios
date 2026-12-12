; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; zerobas-disk — disk.asm
; ===========================================================================
; A clean-room MSX1 disk-interface ROM: one 16 KB image assembled at
; $4000-$7FFF (page 1) and padded to a full page. It is built for an MSX1 with a
; built-in disk interface (the target machines carry it in an internal
; expansion slot); INIT learns its slot from the BIOS scan, not from a
; constant. See README.md and zerobas's disk/PROVENANCE.md.
;
; CLEAN-ROOM DISCIPLINE: every constant, address, and algorithm here traces to
; an allowed source (MSX2 Technical Handbook, the FDC datasheet, Microsoft FAT
; spec, ECMA-107, openMSX/C-BIOS sources, or this project's own black-box
; oracle observations). Nothing is derived from any disk-ROM or MSX-BASIC
; disassembly. See zerobas's disk/PROVENANCE.md.
;
; FDC NOTE: the CF-3300's actual FDC is the Fujitsu MB8877A; it is WD179x-family
; compatible, so the WD2793 datasheet is a faithful compatible-family reference
; for the identical command/status register interface (oracle-validated
; byte-identical to the real CF-3300). openMSX models this FDC as a WD2793.
; "WD2793" below refers to that compatible interface, not a different chip.
;
; Runtime model: an "AB" ROM that serves two kinds of caller.
;
;   Provider face. A host MSX-BASIC or MSX-DOS finds the standard disk-ROM
;   entries: six jumps at $4010..$401F (DSKIO, DSKCHG, GETDPB, CHOICE, DSKFMT,
;   MTOFF), BASENT at $4022, FORMAT at $4025, and the kernel entries MSX-DOS
;   calls at $402D and $4030. The ROM also installs the standard HPHYD hook
;   (HPHYD -> DSKIO) so a foreign host can drive the sector engine, and it
;   supplies the MSX-DOS-1 kernel entry addresses a booted MSXDOS.SYS expects.
;
;   Host face. zerobas-BASIC reaches the file layer through the BDOS entry
;   behind the SYSTEM vector ($F37D), called across slots with CALSLT -- not
;   through the H.* / HPHYD chain. This ROM also claims the BASIC-extension
;   hooks (install_basic_hooks, disk/kernel.asm) so the disk statements and
;   functions (FILES, KILL, NAME, COPY, FIELD, LSET/RSET, DSKF, DSKI$/DSKO$,
;   MKI$/CVI and friends, file channels, CALL FORMAT, CALL SYSTEM, the disk
;   error texts) run from here.
;
; INIT is init_gate (disk/kernel.asm): SHIFT held at power-on keeps the ROM out.
; Otherwise INIT is the first of two phases: it records the slot byte the scan
; passes in A, lowers HIMEM, claims the hooks (including H.RUNC) and returns.
; The second phase, init_p2 (disk/init.asm), runs from the host's first H.RUNC
; call: it publishes the BDOS entry at SYSTEM, seeds the DTA, fills the RAM-slot
; and drive tables, and runs the DOS-boot bridge.
;
; Contents, by layer: the WD2793 FDC driver (National memory-mapped registers,
; polled sector read and write); the FAT12 layer (geometry from the media
; byte / BPB, cluster chains, root-directory search and update, allocation,
; write-back through a RAM image of the FAT); the BDOS/FCB layer (dispatch
; table bdos_tab: open, close, create, delete, rename, sequential, random and
; block I/O, directory search, date and console functions); the BASIC hook
; bodies; and the page-0 environment, RAM templates and bridges the MSX-DOS
; boot path needs. GETDPB ($4016) is REAL: it builds a Drive Parameter Block from the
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
                ; Both ROMs share one buffer pair. The two maps are separate assembly
                ; units, so the equality is asserted here, where both names are in
                ; scope. The cell block sits above the buffers, from FAT_SECPERCLUS
                ; (its lowest cell) up, and must stay clear of them.
    IF SECTOR_BUF - FSECTOR_BUF
                db      DISK_SECTOR_BUF_IS_NOT_MAIN_FSECTOR_BUF
    ENDIF
    IF WBUF - FWBUF
                db      DISK_WBUF_IS_NOT_MAIN_FWBUF
    ENDIF
    IF FAT_SECPERCLUS < WBUF + 512
                db      DISK_CELL_BLOCK_OVERRAN_INTO_THE_SHARED_BUFFER
    ENDIF
    ; The CF-3300's two buffers, in its order: WBUF the directory / FAT sector at $EB95, SECTOR_BUF the file
    ; data right above it at $ED95. Both sit clear of drive A's FAT image (FAT_IMG, $E595-$EB94) and below
    ; P1_BLIT ($EFFE; other cells sit in between, $EF95-$EFEB).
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
    ; The kernel, in ROM address order: a routine sits where its bytes fit around the pinned entries, so
    ; one topic can span several files. Where each topic lives:
    ;   MSX-DOS kernel entries at fixed addresses   kernel, kernel-console, kernel-date, kernel-errtext
    ;   BDOS functions                              kernel, kernel-console, kernel-wrblk, kernel-rdblk,
    ;                                               kernel-dirsearch
    ;   date and time                               kernel-date, kernel-chanrand, kernel-dskfmt
    ;   BASIC disk hooks and the hook table         kernel-console, kernel-date, kernel-rdblk, kernel-hooks,
    ;                                               kernel-filecmd, kernel-basent, kernel-errtext
    ;   OUTPUT / INPUT channels                     kernel-chanout
    ;   RANDOM channels and the record engine       kernel-chanrand, kernel-basent, kernel-date,
    ;                                               kernel-filecmd, kernel-errtext
    ;   start-up (INIT, H.RUNC, BASENT)             kernel-basent, kernel-hooks, kernel-errtext
    ;   formatting (DSKFMT, CALL FORMAT)            kernel-dskfmt, kernel-basent
    ;   shared FAT engine bodies (basic/*.inc)      kernel-hooks
                include "kernel.asm"
                include "kernel-console.asm"
                include "kernel-date.asm"
                include "kernel-chanout.asm"
                include "kernel-chanrand.asm"
                include "kernel-basent.asm"
                include "kernel-wrblk.asm"
                include "kernel-rdblk.asm"
                include "kernel-hooks.asm"
                include "kernel-filecmd.asm"
                include "kernel-dskfmt.asm"
                include "kernel-errtext.asm"
                include "kernel-binio.asm"
                include "kernel-dirsearch.asm"
                include "runtime.asm"
                ; D-IFFREAD2 (2026-11-14): the two RAM templates that grew by a second
                ; `ld a,i` -- here, below every label they use (D-PASMO053).
    IF (P1_BLIT < RES_PRINT + 13) or (P1_BLIT + (p1_blit_end - p1_blit_tmpl) > $F22C)  ; $F1D6-$F22B, nothing else's
                db      DISK_P1_BLIT_OUTSIDE_ITS_FIXED_AREA_RUN
    ENDIF
    IF XFER + (xb_end - xb_blk) > $F155                 ; the transfer block within its declared $F0C5..$F154
                db      DISK_XFER_BLOCK_PAST_F154
    ENDIF
    ; RND_HSEC is read by every read_sector, under MSX-DOS too: the block copied over it made the next read write
    ; FAT_MBUF to a garbage sector.
    IF RND_HSEC + 2 > XFER && RND_HSEC < XFER + (xb_end - xb_blk)
                db      DISK_XFER_BLOCK_OVER_RND_HSEC
    ENDIF
    IF (DBUF_DIRTY < $F1AA + 19) or (DBUF_DIRTY + 2 > MOTOR_CNT)  ; past drive B's DPB, below the motor count
                db      DISK_DBUF_DIRTY_OUTSIDE_F1BD_F1BE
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
