; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; fatio-body.inc -- the sequential FAT12 READ layer (fat_io_open + fat_io_getbyte).
; ===========================================================================
; Included by disk.rom only (disk/kernel.asm: LOAD, MERGE and BLOAD's hk_dpbload),
; where fat_mount/fat_find/fat_open/fat_read_file_sector bind to its own FAT
; engine. The sub-ROM BLOAD tenant (sub/bload.asm, docs/archive/spec-traps-t3-key.md
; §7.6; its binding was sub/fatprim.asm) no longer includes it, and
; basic/fat.asm does not either.
;
; CLEAN-ROOM: extracted verbatim from our own basic/fat.asm. FAT12 provenance is
; unchanged (basic/PROVENANCE.md §disk DSKIO host engine).
; ===========================================================================

; fat_io_find -- open the file named in DISK_FCB_NAME for sequential READ, for a
; caller that has already mounted and wants the find's carry by itself. Cy out
; means precisely "the volume mounted and the 8.3 name is NOT in the directory";
; the tail below cannot set it (it ends `or a`). That is how disk.rom's
; hk_dpload / hk_aopen / hk_dpbload (disk/kernel.asm) tell NOT FOUND from a
; mount/I-O fault. Primes the read iterator, seeds the bytes-remaining counter
; from the true file size, and marks the sector buffer empty so the first
; fat_io_getbyte refills it. No tools/deadcode-allow.txt entry covers it.
fat_io_find:
                call    ff_name
                ret     c
                call    fat_open
                ; FREAD_LEFT = FAT_FILESIZE (4-byte LE).
                ld      hl, FAT_FILESIZE
                ld      de, FREAD_LEFT
    IF DISK_BUILD
                call    copy4               ; (disk/runtime.asm)
    ELSE
                ld      bc, 4
                ldir
    ENDIF
                ; sector buffer exhausted: OFF = 512, so the first getbyte refills.
                ld      hl, 512
                ld      (FREAD_OFF), hl
                or      a                   ; Cy = 0 success
                ret

; fat_io_getbyte -- return the next file byte in A; Cy set on EOF.
; State: FREAD_OFF = next byte index within FAT_DBUF (0..512); FREAD_LEFT =
; bytes of the file still undelivered (bounds the true EOF). Refills FAT_DBUF
; from the cluster chain when the in-RAM sector is exhausted.
; The buffer must be named `FAT_DBUF`, never `FSECTOR_BUF`: FAT_DBUF is the
; per-ROM binding of the buffer `fat_read_file_sector` fills, while FSECTOR_BUF
; is main's name, imported through `disk/basic-resident-abi.inc`. The two are one
; address today, but a body spelling main's name would read a buffer nobody filled
; the moment they differ (docs/disk/disk-code-home.md §4).
;
; CALSLT (inside fat_read_file_sector's DSKIO) clobbers every register, so all
; loop state lives in RAM and is reloaded here each call.
fat_io_getbyte:
                ; EOF once every file byte has been delivered (FREAD_LEFT == 0).
                ld      hl, (FREAD_LEFT)
                ld      a, h
                or      l
                ld      hl, (FREAD_LEFT + 2)
                or      h
                or      l
                jr      z, fig_eof
                ; refill the sector buffer if exhausted (OFF >= 512: its high byte 2 or more).
                ld      a, (FREAD_OFF + 1)
                cp      2
                jr      c, fig_have         ; OFF < 512 -> bytes left in FAT_DBUF
                call    fat_read_file_sector
                jr      c, fig_eof          ; chain ended early -> EOF (size bounded)
                ld      hl, 0
                ld      (FREAD_OFF), hl     ; back to byte 0 of the fresh sector
fig_have:
                ; A = FAT_DBUF[OFF]; advance OFF and decrement LEFT.
                ld      hl, (FREAD_OFF)
    IF DISK_BUILD
                inc     hl
                ld      (FREAD_OFF), hl
                dec     hl
                call    hl_plus_dbuf        ; (disk/pageenv.asm)
                ld      b, (hl)             ; B = the byte (survives the bookkeeping)
    ELSE
                ld      de, FAT_DBUF        ; per-ROM; see the header
                add     hl, de
                ld      a, (hl)
                ld      b, a                ; B = the byte (survives the bookkeeping)
                ld      hl, (FREAD_OFF)
                inc     hl
                ld      (FREAD_OFF), hl
    ENDIF
                ; FREAD_LEFT -= 1 (4-byte LE decrement).
    IF DISK_BUILD
                ; as two words: the high word borrows only when the low one was 0.
                ld      hl, (FREAD_LEFT)
                ld      a, h
                or      l
                dec     hl
                ld      (FREAD_LEFT), hl
                jr      nz, fig_left
                ld      hl, (FREAD_LEFT + 2)
                dec     hl
                ld      (FREAD_LEFT + 2), hl
fig_left:
    ELSE
                ld      hl, FREAD_LEFT
                ld      a, (hl)
                sub     1
                ld      (hl), a
                inc     hl
                ld      a, (hl)
                sbc     a, 0
                ld      (hl), a
                inc     hl
                ld      a, (hl)
                sbc     a, 0
                ld      (hl), a
                inc     hl
                ld      a, (hl)
                sbc     a, 0
                ld      (hl), a
    ENDIF
                ld      a, b                ; A = the byte
                or      a                   ; Cy = 0 (A may be anything; OR clears Cy)
                ret
fig_eof:
                scf
                ret
