; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; fat-delete-body.inc — freeing a file's cluster chain: ff_free (FMAKE over an
; existing file), ffr_first (FDEL, after its directory write) and fat_free_chain
; (a failed CLOSE, WRBLK's shrink). A delete itself is the kernel's FDEL
; (disk/kernel-dirsearch.asm).
;
; Kept apart from basic/fat-prim-body.inc; disk/kernel-hooks.asm includes this
; file after it and uses its fat_find, fat_next_cluster and fwfe_zero.
;
; Clean-room: our own code, extracted verbatim from basic/fat.asm (see that
; file's header for the full FAT12/DSKIO provenance / oracle citations).

; ff_free -- find the 8.3 name at HL (fat_find: FAT_FIRSTCLUS, FWR_DIRSEC / FWR_DIROFF) and free its cluster chain;
; FMAKE's over an existing file (disk/driver.asm). ffr_first frees the chain fat_find found (FDEL, after
; its directory write). Cy = 1: not found, or an I/O error. Falls into fat_free_chain.
ff_free:
                call    fat_find
                ret     c
ffr_first:                                  ; (fdel_body's entry: the chain at FAT_FIRSTCLUS)
                ld      hl, (FAT_FIRSTCLUS)

; fat_free_chain -- write 0 to every FAT entry of the chain from HL (in the image:
; written back by the caller's img_flush since the frees dirty the image), stopping at a
; non-data cluster. Cy = 1 on an I/O error (drive B's write-through). disk.rom
; also releases an OUTPUT channel's chain with it when its CLOSE fails, as the
; CF-3300 never commits it.
fat_free_chain:
fdl_free:
                ; stop on a non-data cluster (clus < 2, or >= $FF8 end-of-chain).
    IF DISK_BUILD
                push    hl
                call    hl_isdata           ; Cy: not 2 .. $0FF7 (disk/kernel.asm; clobbers DE)
                pop     hl
                jr      c, fdl_done
    ELSE
                ld      a, l
                and     $FE
                or      h
                jr      z, fdl_done         ; cluster 0/1 -> nothing more to free
                ld      a, h
                cp      $0F
                jr      c, fdl_isdata       ; high < $0F -> data (clus < $F00)
                ld      a, l
                cp      $F8
                jr      nc, fdl_done        ; clus >= $FF8 -> end-of-chain, stop
fdl_isdata:
    ENDIF
                push    hl                  ; save the current cluster
                call    fat_next_cluster    ; HL = next cluster (uses FSECTOR_BUF)
                ex      (sp), hl            ; [next]; HL = current cluster
                call    fwfe_zero ; FAT[current] = 0 in every FAT copy  ; free marker
                pop     hl                  ; HL = next cluster
                ret     c                   ; I/O error, CF = 1 (stack balanced)
                jr      fdl_free
fdl_done:
                or      a                   ; Cy = 0: the chain is free
                ret
