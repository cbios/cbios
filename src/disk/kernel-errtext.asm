; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
; Part of zerobas-disk, included by disk.asm in layout order (build with `pasmo -I disk`).
; The disk error texts, H.RUNC, the RANDOM chain walk and the kernel stub entries.
; CLEAN-ROOM: every constant, address and algorithm here traces to a public source
; or a black-box oracle probe; nothing is derived from disassembly. See zerobas's disk/PROVENANCE.md.
; ms_pard -- H.PARD, a name's device prefix. Contract: disk/docs/hooks/H.PARD.md. A drive prefix drops BASIC's
; return word, so its own device parse and H.NODE are skipped; out A = the drive (1, 2), E two less. Any other
; name returns plainly, A = its second character with the flags of a compare with ':'. A disk name in BSAVE or
; BLOAD also sends the statement back to bsv_go after the name (mpd_div).
ms_pard:
                ld      a,e
                cp      2
                jp      c,mpd_ret
                inc     hl
                ld      a,(hl)
                dec     hl
                cp      ':'
                jp      nz,mpd_ret
                ld      a,(hl)
                and     $DF                 ; upper case
                sub     'A'
                cp      2
                jp      nc,mpd_no           ; not A: or B:
                inc     a
                push    af
                call    mpd_div
                pop     af
                inc     hl
                inc     hl
                dec     e
                dec     e
                jp      ms_iy2

; --- hk_errp: the disk error texts 60..71, on any BASIC (oracle: scratchpad/AE_errtexts_vg.out) ---
; Contract and texts: disk/docs/hooks/H.ERRP.md. Here a printed code returns E = 1 and HL at two 0 bytes
; (BASIC skips E strings first). E must not be zeroed: after the hand-over MS-BASIC hangs on it.
; The prefix is chosen by range, the suffix is the (code - 60)-th 0-terminated string of dke_txt. CHPUT keeps
; every register.
; Evidence: disk/docs/hooks/H.ERRP.md.
hk_errp:
                ld      a, e
                sub     60
                cp      12
                ret     nc                  ; not 60..71: BASIC prints its own
                inc     a
                ld      b, a                ; 1..12
                ld      hl, dke_bad
                cp      5
                jr      c, hke_pre          ; 60..63 "Bad "
                ld      hl, dke_file
                cp      7
                jr      c, hke_pre          ; 64..65 "File "
                ld      hl, dke_disk
                and     3
                jr      z, hke_txt          ; 67 / 71: the text alone
hke_pre:
                call    hke_pr              ; the prefix (66 / 68..70: "Disk ")
hke_txt:
                ld      hl, dke_txt
                jr      hke_skip
hke_skp1:
                ld      a, (hl)
                inc     hl
                or      a
                jr      nz, hke_skp1
hke_skip:
                djnz    hke_skp1            ; past B - 1 strings: HL = the code's suffix
hke_last:
                call    hke_pr              ; the suffix; A = 0
                ld      hl, DISK_FCB_NAME   ; two 0 bytes: BASIC skips E strings from HL, then prints one
                ld      (hl), a             ; the name's first byte (every file statement sets it again)
                dec     hl
                ld      (hl), a             ; DISK_FCB_DRV := 0, the default drive
                ld      e, 1                ; E = 1 as on the reference: one empty string skipped, the next
                                            ; printed (E = 0 hangs BASIC after the hand-over)
                ; Evidence: scratchpad/AE_errphl.out, scratchpad/AE_errpe_ref.out, scratchpad/AE_openkill_ref.out.
                ret                         ; not $FB23 (MS-BASIC hangs on it)
dke_bad:        db      "Bad ", 0
dke_file:       db      "File ", 0
dke_disk:       db      "Disk ", 0
dke_txt:        db      "FAT", 0            ; 60 (the CF-3300's texts, 60..66 / 68..70)
                db      "file mode", 0      ; 61
                db      "drive name", 0     ; 62
                db      "sector number", 0  ; 63
                db      "still open", 0     ; 64
                db      "already exists", 0 ; 65
                db      "full", 0           ; 66
                db      "Too many files", 0 ; 67 (the NMS 1200's text)
                db      "write protected", 0    ; 68
                db      "I/O error", 0      ; 69
                db      "offline", 0        ; 70
                db      "Rename across disk", 0 ; 71 (the NMS 1200's text)
; hrunc_h: the H.RUNC ($FECB) handler INIT claims (hook_tab's H_RUNC row): this ROM's phase 2 and the DOS
; boot, once. The hook goes back to five RETs first (its RST 30h has run already, and the CALLF returns to the
; stub's own RET at $FECF), so later H.RUNC calls find a plain RET and phase 2 never repeats. A BASENT restart
; reruns INIT, which claims the hook again.
; Before phase 2 it calls the main ROM's start-up-screen routine and makes the second HIMEM claim.
hrunc_h:
                ld      hl, $C9C9           ; $FECB..$FECE; $FECF is the stub's own RET:
                ld      (H_RUNC), hl        ; all five RET, as the CF-3300 and the
                ld      (H_RUNC + 2), hl    ; VG-8020 + HBD-F1 leave the hook
                ; --- host contract item 4: the start-up-screen routine whose address the host's main ROM keeps
                ; at $7D2F (disk/docs/overview/boot-and-init.md, "H.RUNC"): read the word with RDSLT from the main ROM's slot
                ; (EXPTBL) and CALSLT it there, as the HBD-F1 / NMS 1200 do. It sets up the machine's start-up screen
                ; (TEXT1 on the VG-8020, SCREEN 1 on the Japanese machines) before MSX-DOS starts. RDSLT keeps HL and IX.
                ; Evidence: scratchpad/AE_dosref_zbcalls.out.
                ld      hl, STARTUP_WORD + 1
                call    hr_rdmain           ; A = the high byte
                ld      ixh, a
                dec     hl
                call    hr_rdmain           ; A = the low byte
                ld      ixl, a
                call    calbak              ; CALSLT in the main ROM's slot (disk/driver.asm)
                ; --- the claims, in the CF-3300's moments (disk/docs/overview/boot-and-init.md, oracle):
                ; H.RUNC claims to DOS_RESV_TOP ($DF93), the HIMEM MSX-DOS runs with; only Disk BASIC's start takes the
                ; last piece, to $DE77 (CTRL held at power-on: the one-drive $E48D). Disk BASIC starts when init_p2
                ; returns; MSX-DOS never returns from it, so the DOS path keeps $DF93. CTRL is read here, before init_p2,
                ; while the key is still down (not after a date prompt); its HIMEM waits on the stack.
                ld      a, 6
                call    $0141               ; SNSMAT row 6, bit 1 low = CTRL held
                and     $02
                ld      hl, DISK_HIMEM - GETWRK_AREA    ; offsets: layout_rebuild adds CLAIM_D
                jr      nz, hrh_him
                ld      hl, CTRL_HIMEM - GETWRK_AREA
hrh_him:
    IF DISK_HIMEM + 62 + 6*37 > $DF93
                db      SIX_FCB_SLOTS_PAST_DOS_RESV_TOP     ; the slots must end at DOS_RESV_TOP, as the CF's
    ENDIF
    IF CTRL_HIMEM + 62 + 5*37 > FAT_IMG                     ; CTRL's slots 1-5 must lie below the image
                db      CTRL_SLOTS_1_5_OVERLAP_THE_FAT_IMAGE
    ENDIF
                push    hl                  ; Disk BASIC's HIMEM, for when init_p2 returns
                ld      hl, DOS_RESV_TOP - GETWRK_AREA
                call    layout_rebuild      ; the H.RUNC claim: MSX-DOS runs with $DF93 (- N)
                call    init_p2             ; MSX-DOS: no return. Otherwise BASIC is next --
                pop     hl
                ; (falls into hrunc_tail; reached only by hook_tab's H_RUNC row, by label.)
; hrunc_tail -- hrunc_h's end. The last claim, then FCB #1's mode := 0 (closed: it held the RAM's $FF fill, and
; MS-BASIC's start-up would otherwise treat #1 and #0 as cassette files -- 5 s each, interrupts off, the motor
; on). Not in layout_rebuild: at INIT's claim FCB #1 lies on the boot-scan stack.
; Then, on any BASIC zerobas's main included, what both reference disk ROMs do (measured on the VG-8020 + NMS
; 1200, the CF-2000 + NMS 1200 and the NMS 8250's own): never returns; BASIC's stack from its top, the screen
; cleared, BASIC's version line through CALBAS ($7D31), ours under it, then BASIC runs BUF+10 ($4173).
; Evidence: scratchpad/AE_bootgap_vg.out.
hrunc_tail:
                call    layout_rebuild      ; the last claim; DE = FCB #1
                xor     a
                ld      (de), a             ; FCB #1's mode := 0 (closed)
                ; BUF+9 := 0, RUN"AUTOEXEC.BAS, 0 and the trampoline behind it (BASIC reads to the 0), for either
                ; host, as the references' hand-over; the quote zeroed (plain RUN) when there is no AUTOEXEC.BAS, and
                ; once after a running program's restart ('B','B' -- the only mark INIT leaves standing -- cleared
                ; here: the CF-3300 does not run it again then).
                ; Evidence: scratchpad/AE_autoexec_ref.out, scratchpad/basent_autoexec.out.
                ld      hl, ho_tpl
                ld      de, LINEBUF + 9
                ld      bc, ho_tpl_end - ho_tpl
                ldir
                call    basent_pending      ; Z: 'B','B'
                jr      nz, hrt_find
                xor     a
                ld      (BASENT_REQ + 1), a ; the mark, cleared
                jr      hrt_plain
hrt_find:
                call    auto_find           ; CF: no disk, a bad boot sector, or no AUTOEXEC.BAS; A = 0 when found
                ld      hl, DSK_STAMP + 1   ; the look-up's reads set 256 interrupts back (CF kept): the first
                dec     (hl)                ; DSKCHG after start-up reads the disk, as on the references
                jr      nc, hrt_line
                xor     a
hrt_plain:
                ld      (LINEBUF + 9 + 4), a ; the quote: plain RUN
hrt_line:
                ld      hl, (TXTTAB)        ; the program area: both disk ROMs read the boot sector to $C000 -- on a
                dec     hl                  ; 16 KB machine (the CF-2000) TXTTAB-1 and the end link; the NMS 1200
                ld      (hl), a             ; writes 0, 0, 0 back here, else RUN reads
                inc     hl                  ; the boot sector as a program: "Syntax error"
                ld      (hl), a
                inc     hl
                ld      (hl), a
                dec     a                   ; A = $FF (the xor's 0)
                ld      (CNSDFG), a         ; the function-key row on, as the references
                ld      l, a
                ld      h, a
                ld      (CURLIN), hl        ; $FFFF: direct mode -- else an error reads "in 0"
                ld      sp, (STKTOP)        ; the H.RUNC frames abandoned
                ld      a, 12
                rst     $18                 ; OUTDO (published): the screen cleared
                ld      ix, HO_VERLINE
                call    CALBAS              ; BASIC's version line (+ "Bytes free" on MSX1), and back
                ld      hl, disk_crlf
                call    hke_pr              ; CR LF first, as the references
                call    disk_show_banner    ; ours, under it
                jp      LINEBUF + 9 + (ho_tramp - ho_tpl)
ho_tpl:         db      0, "RUN", '"', "AUTOEXEC.BAS", 0
ho_tramp:                                   ; runs in BUF (page 3): ENASLT takes page 1 from us
                ld      a, (EXPTBL)         ; the main ROM's slot
                ld      h, $40
                call    ENASLT
                ld      hl, LINEBUF + 9     ; the jump state both references leave:
                ld      de, $000C           ; HL = BUF+9, DE = $000C, BC = $00F3, A = 0, Z, NC
                ld      bc, $00F3
                xor     a
                jp      HO_RUNBUF
ho_tpl_end:
; hkd_ds -- `d,s` at HL (CHRGTR's state): the drive (0..2; 3.. Bad drive name, not a byte Illegal function call),
; selected, then `,`, then the sector. out DE = the sector, HL past it, A = (HL).
hkd_ds:
                call    hkd_num             ; DE = the drive
                call    hkd_drv
                push    hl
                call    drv_select          ; DSKI$ / DSKO$ go straight through DSKIO, past fat_mount
                pop     hl
                ld      a, (hl)
                cp      ','
                jr      nz, hkd_syn
                call    hkd_chr             ; past `,`
                call    hkd_num             ; DE = the sector
                ld      a, (hl)
                ret
; hkd_drv -- E = the drive (D = 0) into DK_FCB_DRV; else Illegal function call (not a byte) or Bad drive name
; (3 and up), as on the CF-3300 for DSKF, DSKI$ and DSKO$. Out A = the drive.
hkd_drv:
                ld      a, d
                or      a
                ld      a, 5                ; (flags kept) not a byte: Illegal function call
                jr      nz, hkd_raise
                ld      a, e
                cp      3                   ; 2 is B:, the swap prompt
                ld      a, 62               ; Bad drive name
                jr      nc, hkd_raise
                ld      a, e
                ld      (DK_FCB_DRV), a
                ret
hkd_chk:                                    ; after the sector I/O: CF = failed
                ld      a, (DISKOP_ERR)     ; the mapped code (70 offline, 69 I/O, ...)
                ret     nc
                db      $01                 ; `ld bc,nn` over hkd_syn's `ld a,2` (BC is dead here)
hkd_syn:
                ld      a, 2                ; Syntax error
hkd_raise:
                jp      hk_err_exit
; dskio_ext: the $4010 DSKIO entry (disk/init.asm). A WRITE through it (Cy = 1) comes from outside the engine
; (a disk tool's PHYDIO) and may hit the FAT span, so it invalidates the image first, without looking at which
; sectors the caller writes. A read leaves it. Registers as dskio takes them.
; Evidence: scratchpad/AE_dc_padwatch.out.
dskio_ext:
                push    af                  ; Cy = the direction
                ld      a, c                ; a media byte below $F8 is refused: A 12, Cy 1, B as asked
                cp      $F8                 ; as the CF-3300, with a disk or without
                                            ; (scratchpad/AE_media_sweep.out)
                jp      c, dxe_bad          ; zerobas's own C 0 calls go to dskio
                pop     af
                push    af
                call    c, img_inval        ; a write: the image first
                pop     af
                                            ; the last sector must fit 16 bits, then dskio
; dxe_wrap -- dskio_ext's tail: a transfer whose last sector DE + B - 1 (B 0: 256) does not fit 16 bits is
; refused before any sector: A 2 (not ready), Cy, B as asked, as the reference (disk/docs/bios/DSKIO.md, Errors).
; Evidence: scratchpad/XDSK6_run1.out.
dxe_wrap:
                push    af
                push    hl
                ld      a, b
                dec     a
                ld      l, a
                ld      h, 0                ; HL = B - 1
                add     hl, de              ; Cy: the last sector is past $FFFF
                pop     hl
                jp      c, dxw_bad
                pop     af
                jp      dskio
; ms_getp -- H.GETP. Contract: disk/docs/hooks/H.GETP.md.
ms_getp:
                dec     hl
                dec     hl
                dec     hl
                dec     hl
                ld      a,(hl)
                and     a                   ; Z = not open, CF clear: the flags the reference leaves
                ld      iy,4
                jp      ch_drop
; ms_mki -- H.MKI. Contract: disk/docs/hooks/H.MKI.md. BASIC hands the argument unconverted (DAC / VALTYP):
; a float is truncated toward zero from its BCD digits here.
ms_mki:
                ld      a,(FACTYP)
                cp      2
                ld      hl,(FAC+2)
                jr      z,hkmi_store        ; an integer: DAC+2
                call    fac_mag             ; HL = |x| truncated, CF = past 65535
                jr      c,hkmi_ovf
                ld      a,(FAC)
                rla                         ; CF = the sign
                jr      c,hkmi_neg
                bit     7,h                 ; positive: at most 32767
                jr      z,hkmi_store
hkmi_ovf:
                ld      a,6                 ; Overflow
                jr      hkd_raise
hkmi_neg:
                xor     a                   ; HL = -HL
                sub     l
                ld      l,a
                sbc     a,a
                sub     h
                ld      h,a                 ; (A = H)
                ; |x| 1..32768 negates to $FFFF..$8000 (bit 15 set), 0 stays 0, 32769..65535 to $7FFF..$0001
                bit     7,h
                jr      nz,hkmi_store
                or      l
                jr      nz,hkmi_ovf
hkmi_store:
                ld      (FAC+2),hl          ; low byte first: MKI$'s packed form, at DAC+2 as an integer
                ld      c,2
                jp      ms_mkstr
; fmt_err: the motor off, A / F kept (FORMAT's error exit).
fmt_err:
                push    af
                call    mtoff
                pop     af
                ret
; bios_in (disk/runtime.asm's console code calls it; here for room) -- the console bodies' way into the main BIOS: BC, DE and HL saved on the stack under the
; caller's return address (dirioin_done and cec_done take them back: pop bc / de / hl), interrupts off,
; the main ROM paged into page 0. Clobbers A..L. The stack is as deep as the inline push / push /
; push / call it replaces: four words while br_mainin_tmpl runs.
bios_in:
                ex      (sp), hl            ; HL = the return address, the caller's HL in its place
                push    de
                push    bc
                push    hl                  ; br_mainin_tmpl returns to the caller
                di
                jp      br_mainin_tmpl
; fcb_size_keep -- FCB (IX) +16..19 := BDOS_WRBYTES, the file's size so far. Clobbers HL.
fcb_size_keep:
                ld      hl, (BDOS_WRBYTES)
                ld      (ix+16), l
                ld      (ix+17), h
                ld      hl, (BDOS_WRBYTES + 2)
                ld      (ix+18), l
                ld      (ix+19), h
                ret
                ds      $75A5 - $, $00
                ret                     ; $75A5: a kernel entry with no body: returns at once

; fcb_mark_written -- what a WRITE does to the FCB, as the CF-3300: +20..21 := the date 0821h, +22..23 := time 0,
; and +24's 40h cleared. in: HL = the FCB; out HL = +24; trashes BC, DE
fcb_mark_written:
                push    hl
                call    date_fat_word       ; DE = the DOS date
                pop     hl
                ld      bc, 20
                add     hl, bc
                ld      (hl), e
                inc     hl
                ld      (hl), d             ; +20..21 date
                inc     hl
                xor     a                   ; A = 0; no caller reads A / flags out
                ld      (hl), a
                inc     hl
                ld      (hl), a             ; +22..23 time
                inc     hl
                res     6, (hl)             ; +24
                ret

; fmake_fcb_fill -- FMAKE's FCB fields as the CF-3300 fills them: +20..21 the date 0821h, +24 40h, +25 the
; entry's index in the root directory; time +22..23 stays 0. in: HL = the FCB, FWR_DIRSEC/FWR_DIROFF from
; fat_dir_create.
; The date comes from fcb_mark_written, which also writes +22..23 := 0 (they hold 0 already) and returns
; HL = +24.
fmake_fcb_fill:
                call    fcb_mark_written    ; +20..21 the DOS date, +22..23 0; HL = +24
                ld      (hl), $40           ; +24
                inc     hl
                push    hl
                call    dir_index_fwr
                pop     hl
                ld      (hl), a             ; +25
                ret

; fcb_dirloc -- FOPEN's FCB +25 := the found entry's index (as the CF-3300). Register-only:
; FWR_DIRSEC/DIROFF are an open-for-write file's, and must survive an FOPEN.
;   in: HL = the entry fat_find matched (in SECTOR_BUF), FAT_DIRSEC, IX = the
;   FCB; out: HL kept; trashes A, BC, DE
fcb_dirloc:
                push    hl
                ld      de, FAT_MBUF        ; fat_find's directory buffer
                or      a
                sbc     hl, de              ; HL = the entry's byte offset
                ld      de, (FAT_DIRSEC)
                call    dir_index
                ld      (ix+25), a
                pop     hl
                ret

; dir_index_fwr -- dir_index of the entry an open-for-write file located
; (FWR_DIRSEC / FWR_DIROFF).
dir_index_fwr:
                ld      de, (FWR_DIRSEC)
                ld      hl, (FWR_DIROFF)
; dir_index -- A := a root-directory entry's index: (sector - first root
; sector) x 16 + offset / 32. in: DE = its sector, HL = its byte offset (< 512).
dir_index:
                add     hl, hl
                add     hl, hl
                add     hl, hl              ; H = offset / 32
                ex      de, hl              ; HL = the sector, D = offset / 32
                ld      bc, (FAT_FIRSTROOT)
                or      a
                sbc     hl, bc              ; L = the sector's index in the root
                ld      a, l
                add     a, a
                add     a, a
                add     a, a
                add     a, a
                add     a, d
                ret

; fcb_clear_tail -- FMAKE's FCB +14..31 := 0, the record size too (as both references; FILES.md R-BF-MAKE2).
; WRBLK positions from +28/+30 (wrblk_seek), so an FCB reused for a new file would otherwise walk the old
; file's clusters.
;   in: HL = the FCB; out: HL kept; trashes A, B, DE
fcb_clear_tail:
                push    hl
                ld      de, 14
                add     hl, de
                ld      b, 18
fct_lp:
                ld      (hl), 0
                inc     hl
                djnz    fct_lp
                pop     hl
                ret

; wrblk_seek -- WRBLK's first positioning in a call, by clusters.
; The file has a first cluster (the caller checked). Target cluster index ci =
; sector / spc; the walk starts from FCB +28/+30 when that is at or before ci
; (else from FAT_FIRSTCLUS) and reads only FAT sectors. If the chain ends
; first, the iterator stops on the last real cluster marked exhausted, and the
; returned step count lets wrblk_read_or_extend_sector grow it from there.
;   in:  BC = the target sector-in-file, IX = the FCB, fat_open done
;   out: BC = wrblk_read_or_extend_sector steps still to take (>= 1);
;        FAT_CURCLUS/FAT_CLUSSEC set for the first of them
wrblk_seek:
                ld      h, b
                ld      l, c
                ld      a, (FAT_SECPERCLUS)
                dec     a
                and     l
                ld      (WRBLK_RECSEC), a   ; the sector-in-cluster (spc is a power of two)
                call    spc_div             ; HL = ci
                push    hl                  ; [ci]
                call    ci_cache
                jr      nc, ws_in           ; a real cached cluster -> walk from it
ws_first:
                pop     hl
                push    hl                  ; HL = ci steps from the first cluster
                ld      bc, (FAT_FIRSTCLUS)
ws_in:
                ex      de, hl              ; DE = clusters to walk
                ld      h, b
                ld      l, c                ; HL = the cluster
ws_walk:
                ld      a, d
                or      e
                jr      z, ws_at
                push    hl                  ; [the cluster]
                push    de
                call    fat_next_cluster    ; HL := its link (clobbers A/BC/DE)
                pop     de
                ld      a, l                ; CF iff HL >= $0FF8 (the end of the chain)
                add     a, 8
                ld      a, h
                adc     a, $F0
                jr      nc, ws_ok           ; < $0FF8: a real link
                pop     hl                  ; the chain ENDS after this cluster
                ld      (FAT_CURCLUS), hl
                ld      a, (FAT_SECPERCLUS)
                ld      (FAT_CLUSSEC), a    ; exhausted: the next step extends
                dec     de                  ; steps = (DE-1) x spc + sector-in-cluster + 1
                ld      hl, 0
                ld      b, a
ws_mul:
                add     hl, de
                djnz    ws_mul
                ld      a, (WRBLK_RECSEC)
                inc     a
                ld      e, a
                ld      d, 0
                add     hl, de
                jr      ws_tail
ws_ok:
                inc     sp
                inc     sp                  ; drop the saved cluster
                dec     de
                jr      ws_walk
ws_at:
                ld      (FAT_CURCLUS), hl
                ld      a, (WRBLK_RECSEC)
                ld      (FAT_CLUSSEC), a
                ld      hl, 1               ; one step: read the target sector
ws_tail:
                pop     de                  ; drop [ci]
                ld      b, h
                ld      c, l
                ret

; wrblk_fcb_keep -- after a WRBLK, the FCB carries what the CF-3300's does: +16..19 the size, +26 the first
; cluster, +28/+30 the cluster last written and its index in the chain.
;   in:  IX = the FCB; BDOS_WRBYTES = the new size; FAT_FIRSTCLUS; and, when the
;        call positioned (WRBLK_CURVALID), FAT_CURCLUS / WRBLK_CURSEC
wrblk_fcb_keep:
                call    fcb_size_keep       ; +16..19
                call    set_first
                push    ix
                pop     hl
                call    fcb_mark_written    ; +20..23 date/time, +24's 40h cleared
                ld      a, (WRBLK_CURVALID)
                or      a
                ret     z                   ; nothing positioned this call
wfk_cache:                                  ; rdrnd_ex enters here
                ld      hl, (FAT_CURCLUS)
                call    set_c28
                ld      hl, (WRBLK_CURSEC)
                call    spc_div
set_c30:
                ld      (ix+30), l
                ld      (ix+31), h
                ret
set_c28:
                ld      (ix+28), l
                ld      (ix+29), h
                ret

; spc_div -- HL = a sector's index in the file -> HL = its cluster's index in the
; chain (FAT_SECPERCLUS is a power of two). Out A = 0, Cy = 1.
spc_div:
                ld      a, (FAT_SECPERCLUS)
spd_lp:
                srl     a
                ret     c
                call    hl_shr1
                jr      spd_lp

; ci_cache -- HL = ci, a cluster index; IX = the FCB, whose +28..29 hold the last
; cluster accessed and +30..31 its index. Out Cy = 0: walk HL = ci - that index steps
; from BC = that cluster; Cy = 1: walk from the first cluster (the cache is past ci,
; or holds no real cluster). DE = the cached index; A clobbered.
ci_cache:
                ld      e, (ix+30)
                ld      d, (ix+31)
                or      a
                sbc     hl, de              ; HL = ci - the cached index
                ld      c, (ix+28)
                ld      b, (ix+29)          ; BC = the cached cluster
                ret     c                   ; past ci
                ld      a, b
                or      a
                ret     nz                  ; Cy = 0: a real cluster
                ld      a, c
                cp      2                   ; Cy = 1: 0 or 1, no cluster
                ret

; k47b2_seek -- RDBLK's positioning.
;   in:  IX = the FCB, RDBLK_RECSIZE resolved
;   out: Cy = 1 nothing to deliver (unreadable disk, or RR x RS past the end);
;        Cy = 0 positioned -- BDOS_BYTESLEFT, FAT_CURCLUS/FAT_CLUSSEC,
;        RDBLK_BUFPOS primed, FCB +28..31 := the cluster holding O and its index
; RS and wrblk_off24 come first, then the "never mounted" test, so SEQREAD (srd_pos) can enter at k47b2_at with
; its own WRBLK_REC; the BUFPOS prime / k47b2_mid read is RDBLK's and INPUT#'s alone, so k47b2_at returns
; after the +30 store.
k47b2_seek:
                ld      hl, (RDBLK_RECSIZE)
                ld      (WRBLK_RS), hl
                call    wrblk_off24         ; WRBLK_REC = O, the 24-bit start BYTE offset
                call    k47b2_at
                ret     c                   ; unreadable, or past the end
                ; prime the byte source at O: a whole-sector start refills on the
                ; first byte; otherwise read the sector now and start inside it
                ld      hl, (WRBLK_REC)
                ld      a, h
                and     1
                ld      h, a                ; HL = O & 511
                or      l
                jr      nz, k47b2_mid
                ld      hl, 512             ; force a sector refill on the first byte
                jr      k47b2_pos           ; Cy = 0 (from the `or h` above)
k47b2_mid:
                push    hl
                call    fat_read_file_sector
                pop     hl
                ret     c
k47b2_pos:
                ld      (RDBLK_BUFPOS), hl
                ret                         ; Cy = 0 (fat_read_file_sector's)
; k47b2_at -- in WRBLK_REC = O; out as k47b2_seek, less the BUFPOS prime: Cy = 1
; unreadable or O > size; Cy = 0 with BDOS_BYTESLEFT, FAT_CURCLUS / FAT_CLUSSEC and
; +28..31 set.
k47b2_at:
                call    mnt_if              ; "never mounted", or A's image invalidated
                ret     c                   ; unreadable disk -> EOF, nothing delivered
                ; BDOS_BYTESLEFT := size (FCB+16..19) - O; past the end -> EOF
                ld      a, (ix+16)
                ld      hl, WRBLK_REC
                sub     (hl)
                ld      (BDOS_BYTESLEFT), a
                ld      a, (ix+17)
                inc     hl
                sbc     a, (hl)
                ld      (BDOS_BYTESLEFT + 1), a
                ld      a, (ix+18)
                inc     hl
                sbc     a, (hl)
                ld      (BDOS_BYTESLEFT + 2), a
                ld      a, (ix+19)
                sbc     a, 0
                ld      (BDOS_BYTESLEFT + 3), a
                ret     c                   ; O > size: nothing to deliver
                ; HL := O >> 9 (the sector index in the file; O is 24-bit)
                ld      hl, (WRBLK_REC + 1)
                call    hl_shr1
                ; FAT_CLUSSEC := sector-in-cluster, HL := ci (spc is a power of two)
                ld      a, (FAT_SECPERCLUS)
                dec     a
                and     l
                ld      (FAT_CLUSSEC), a
                call    spc_div             ; HL = ci
                ld      (RDBLK_CNT), hl     ; ci, parked in RDBLK_CNT, which is free here
                call    ci_cache            ; the FCB's running cluster, at or before ci?
                jr      nc, k47b2_walk_in   ; a real cached cluster -> walk from it
k47b2_from_first:
                ld      hl, (RDBLK_CNT)      ; walk ci steps from the first cluster
                ld      c, (ix+26)
                ld      b, (ix+27)
k47b2_walk_in:
                ex      de, hl              ; DE = steps to walk
                ld      h, b
                ld      l, c                ; HL = the cluster
k47b2_walk:
                ld      a, d
                or      e
                jr      z, k47b2_walked
                push    de
                call    fat_next_cluster    ; HL := the next link (clobbers A/BC/DE)
                pop     de
                dec     de
                jr      k47b2_walk
k47b2_walked:
                call    set_c28
                ld      (FAT_CURCLUS), hl
                ld      hl, (RDBLK_CNT)
                jp      set_c30
; --- two of the RANDOM record engine's helpers (own code) ---

; rnd_cmp -- CF = A:HL (24 bits) < the row's size (+16..19, 32 bits). IX = the
; row; A and HL are kept, DE is not.
rnd_cmp:
                push    hl
                ld      e, (ix+16)
                ld      d, (ix+17)
                or      a
                sbc     hl, de
                ld      l, a
                ld      h, 0
                ld      e, (ix+18)
                ld      d, (ix+19)
                sbc     hl, de
                pop     hl
                ret

; frg_eofchk (fat_rand_get's tail): frnd_locate's carry is both "past the chain" and a chain-walk read that
; failed. A failed DSKIO leaves its code in DISKOP_ERR and every successful one clears it, so a pending code
; is the failure.
frg_eofchk:
                ld      a, (DISKOP_ERR)
                or      a
                scf
                ret     nz                  ; a read failure
                                            ; a clean end: the record is spaces, CF = 0 (FCH_RECMAX of it,
                                            ; as hk_frnd's own fill: a 512 B fill would run into the next block)
; fill_rec -- the record (rnd_rec, FCH_RECMAX bytes) := spaces, CF = 0 (fill_sp).
; IX = the row. Clobbers BC, DE, HL. GET's clean end only: the reference never clears the record.
fill_rec:
                call    rnd_rec
                ld      bc, FCH_RECMAX-1
                jp      fill_sp
; srd_pos -- SEQREAD's first act (wrseq_rd, IX = the FCB). The CF-3300 reads the record the FCB names,
; EX * 128 + CR: after RDRND RR 6 (CR 6) it reads record 6 and leaves CR 7. Also seeds BDOS_DTA.
; Positioned per call from the FCB, as RDBLK: O = R x 128; O at or past the size is end of file with nothing
; changed (Cy = 1); otherwise k47b2_at positions (BYTESLEFT, FAT_CURCLUS / CLUSSEC, +28 / +30 -- a walk from
; the FCB's own running cluster, FAT sectors only), RECIDX := R & 3, and srd_load fetches the sector unless
; DBUF_TAG names it. Out: Cy = 1 nothing to deliver; Cy = 0 ready for bsr_have.
; Evidence: scratchpad/bdosfcb_run4.out.
srd_pos:
                call    dta_from_dos
                call    fcb_rec             ; HL = R
                ld      a, h
                srl     a                   ; A = R >> 9, O's top byte
                call    hl_x128             ; HL = O & $FFFF (A kept)
                call    rnd_cmp             ; Cy = O < the size
                ccf
                ret     c                   ; O >= size: end of file, the FCB untouched
                ld      (WRBLK_REC), hl
                ld      (WRBLK_REC + 2), a  ; WRBLK_REC = O
                call    k47b2_at
                ret     c                   ; unreadable disk
                ld      a, (ix+32)
                and     RECPERSEC - 1       ; R & 3 = CR & 3
                ld      (BDOS_RECIDX), a
; srd_load -- SECTOR_BUF := the sector at (FAT_CURCLUS, FAT_CLUSSEC), unless DBUF_TAG already
; names it -- the tag is set only here, after a good read, and every DSKIO clears it
; (dbt_clr), so a hit means no transfer of any kind has happened since SEQREAD loaded
; this sector. Out: Cy = 1 no data cluster there, or the read failed; Cy = 0 loaded.
srd_load:
                call    frs_head            ; DE = the sector; Cy: no data cluster
                ret     c
                ld      hl, (DBUF_TAG)
                sbc     hl, de              ; (Cy = 0: clus_sec's)
                ret     z                   ; SECTOR_BUF holds it: no DSKIO
                push    de
                ld      hl, SECTOR_BUF
                call    read_sector_nh      ; (dskio clears the tag first)
                pop     de
                ret     c
srd_tag:                                    ; (also ffds's hold, basic/fat-prim-body.inc: flags kept)
                ld      (DBUF_TAG), de      ; SECTOR_BUF holds this sector
                ret
; mulacc_cmp -- WRBLK_MULACC vs FAT_FILESIZE, 32-bit unsigned, MSB first: Z = equal,
; Cy = MULACC below. Shared by wrblk_zero_path and wrblk_size_max. Clobbers A, HL, DE, B (16-bit `dec` and
; `djnz` keep the last `cp`'s flags); both callers load DE / BC before they use them.
mulacc_cmp:
                ld      de, WRBLK_MULACC + 3
                ld      hl, FAT_FILESIZE + 3
                ld      b, 4
mc_lp:
                ld      a, (de)
                cp      (hl)
                ret     nz
                dec     de
                dec     hl
                djnz    mc_lp
                ret
; hl_cmp_eoc / hl_cmp_de -- HL - DE for the flags (Cy = HL below); hl_cmp_eoc compares with $0FF8, the first
; end-of-chain value.
hl_cmp_eoc:
                ld      de, $0FF8
hl_cmp_de:                                  ; also zb_host_cmp's tail
                or      a
                sbc     hl, de
                ret
mpd_no:                                     ; one character and `:` but not A: / B: (Q:, 1:, C:): Bad drive
                ld      a,62                ; name, as the CF-3300 and the NMS 1200 answer (scratchpad/AE_namescout.out)
                jp      hk_err_exit
; ms_node -- H.NODE: the default drive, 0. Contract: disk/docs/hooks/H.NODE.md.
ms_node:
                xor     a
                ret
                ds      $77B8 - $, $00
                ret                     ; $77B8: a kernel entry with no body: returns at once
; --- the RANDOM record engine's chain walk (own code) ---
; IX = the channel's row.

; frnd_locate -- GP_PHYS := the absolute sector of file sector GP_SEC, walking the
; chain from the row's first cluster -- and, if GP_FLAGS is 1 (PUT), extending it.
; CF = 1: past the end (GET) or disk full / I/O (the code pending).
; GP_SEC is divided by sectors-per-cluster in 16 bits: a low-byte divide walks a record at or past 128 KB into
; the file (GP_SEC >= 256 on 512 B sectors) to the wrong cluster.
frnd_locate:
                ld      hl, (GP_SEC)
                ld      a, (FAT_SECPERCLUS)
                ld      c, a
                ld      b, 0
                ld      de, -1              ; DE = the cluster's index in the chain
frl_div:
                inc     de
                or      a
                sbc     hl, bc
                jr      nc, frl_div
                add     hl, bc              ; HL = the sector within that cluster
                ld      a, l
                ld      (GP_SECINCL), a
                ld      (GP_CLIDX), de
                call    frl_cache           ; Z = start from the row's last
                jr      z, frl_have         ; cluster (HL), GP_CLIDX the steps left
                ld      l, (ix+DOUT_FIRST)
                ld      h, (ix+DOUT_FIRST+1)
                ld      a, h
                or      l
                jr      nz, frl_have
                call    frl_alloc           ; an empty file: its first cluster
                ret     c
                call    set_hl_first
frl_have:
                ld      (GP_CLUS), hl
                ld      hl, (GP_CLIDX)
                ld      a, h
                or      l
                jp      z, frl_done
                dec     hl
                ld      (GP_CLIDX), hl      ; one step fewer to walk
                ld      hl, (GP_CLUS)
                call    fat_next_cluster    ; HL = the next cluster, from the image (no read to fail)
                ld      a, l
                add     a, 8
                ld      a, h
                adc     a, $F0              ; CF iff HL >= $0FF8: the end of the chain
                jr      nc, frl_have        ; a real cluster
                ; the chain ends: extend it by GP_CLIDX + 1 clusters. Every mark and link dirties the RAM
                ; image only and the FAT goes out at the channel's CLOSE (img_flush), as the CF-3300 issues no
                ; FDC command before CLOSE. No chain read after the first new cluster: a fresh cluster's
                ; successor is the end of the chain.
                ; Evidence: scratchpad/recslow_fdc.out.
                ld      a, (GP_FLAGS)
                or      a
                scf
                ret     z                   ; GET: past the end
                jp      frl_ext             ; PUT: frl_ext (disk/kernel.asm)
; cr_dir -- close_read's write of a written file's entry: its size and first cluster, from the FCB. The
; CF-3300 writes the entry at FCLOSE only. Reached only for a file the SEQUENTIAL writer did not write
; (bdos_close sends that one to its own path): WRBLK keeps +16 / +26 current (wrblk_fcb_keep), WRRND +16
; (wrrnd_extend), FOPEN / FMAKE +26. in DE = the FCB; out CF = an I/O error, else HL = the FCB + 25.
cr_dir:
                push    de
                pop     ix                  ; IX = the FCB (wrblk_fcbstate's contract)
                call    wrblk_fcbstate      ; FAT_FIRSTCLUS / FAT_FILESIZE / the entry
                ret     c
                call    cr_copy1            ; -> BDOS_WRFIRST / BDOS_WRBYTES, then
                ret     c                   ; fat_dir_update
                push    ix
                pop     hl
                ld      de, 25
                add     hl, de              ; HL = the FCB + 25
                ret
bb_version:
                ld      hl, $0022           ; MSX-DOS 1 answers version 2.2
                ld      b, h
                ld      a, l
                ret
                ds      $782B - $, $00
; --- contract bodies (stubs; filled in milestone 4; added as each veneer lands) ---
; k_47B2 -- faithful Random Block Read (tier2-m31-rdblk-randrecord-spec.md §3). The kernel's $27 RDBLK
; handler CALLs $47B2 for the boot-time COMMAND.COM self-load, the runtime typed-command TPA load and every
; running program's user-level $27 (arbitrary RR/RS/HL, e.g. BDOSX): one body serves all by contract, never
; by caller identity (§2). It positions to the FCB's random-record field (FCB+33..35), transfers up to HL
; records of the FCB's record size (FCB+14..15, 0 -> 128 default), zero-pads a final partial record, and
; reports the true delivered count. The boot callers pass RR=0/RS=1/huge-HL (§1-Q2), the same contract at
; those values (§3.2) -- no branching on caller shape.
;   in:  DE = FCB pointer (kernel work buffer); HL = requested record count
;   out: A = $00 all HL requested records delivered / $01 EOF-first (§1-Q3)
;        HL = BC = records actually delivered
;        FCB+33..35 (RR) := entry-RR + HL (write-back; unchanged when HL=0,
;        i.e. positioned at/past EOF already)
;        IY = the entry DE (kernel work pointer, §5.4/§8.50); IX = the drive-A
;        DPB (§8.50's boot contract, extended unconditionally, §2).
;        $F306 cleared (Tier-2 dispatcher-flag rule).
; Reuses the byte-granular rdblk_getbyte/fat_open engine (disk/driver.asm) with its own record loop.
; CLEAN-ROOM: our own file layer streaming into the caller's own DTA; COMMAND.COM
; is data we copy, never disassembled. Contract from the public map.grauw.nl
; _RDBLK doc + black-box behavioural characterisation (§1).
; k_47B2 is fat.asm's `jp` at $47B2 itself. A pinned kernel entry with no body is a `ret` at its own address,
; as this one.
k_782B:         ret

; p1_blit_tmpl -- the resident page-1 mover, LDIR'd to P1_BLIT by install_p1blit. Code in this ROM calls it to
; copy to or from a page-1 address of the RAM, which this ROM covers: page 1 goes to the RAM (RAMAD1) with ENASLT,
; the LDIR runs, and page 1 comes back to this ROM (HOOK_SLOT) with ENASLT. Both references move their bytes this
; way: a resident mover in the fixed area, page 1 switched with ENASLT a few times per BDOS call, never per byte.
; ENASLT is $0024: the BIOS's under BASIC, BR_ENASLT's page-3 switch under MSX-DOS. It leaves interrupts off, so
; the copy runs masked (a hook that switched page 1 mid-copy would lose the rest), and the caller's interrupt
; state comes back after.
; IFF is read twice: on an NMOS Z80 (and openMSX) an interrupt accepted during `ld a,i` reads P/V 0 though
; interrupts were on; only a false 0 is possible, so PE from either read is the truth. The pushed F carries it
; and the caller's carry (`ld a,i` leaves Cy alone), and comes back on the way out.
; CLEAN-ROOM: ENASLT and RAMAD1 are MSX2 TH ch.2 / work area; the references as black boxes (slot writes and
; BIOS-entry arrivals only); own code.
;   in:  HL = source, DE = destination, BC = the length
;   out: HL / DE past the copy, BC = 0, F as it came in; A not kept
; Evidence: scratchpad/AE_pagecase_slotw2.out, scratchpad/AE_pagecase_bytes.out.
p1_blit_tmpl:
                ld      a, i                ; P/V = IFF2: were interrupts on?
                jp      pe, P1_BLIT + (pb_iff - p1_blit_tmpl) ; the RAM copy (absolute)
                ld      a, i                ; a false 0 is possible: ask again
pb_iff:         push    af
                push    hl
                push    de
                push    bc
                ld      a, (RAMAD0 + 1)
                ld      h, $40
                call    $0024               ; ENASLT: page 1 := the RAM
                pop     bc
                pop     de
                pop     hl
                ldir
                push    hl
                push    de
                push    bc
                ld      a, (HOOK_SLOT)
                ld      h, $40
                call    $0024               ; ENASLT: page 1 := this ROM
                pop     bc
                pop     de
                pop     hl
                pop     af
                ret     po                  ; they were off: leave them off
                ei
                ret
p1_blit_end:

; wa_seg_*_tmpl -- bodies for the $F368/$F36B work-area segment-switch hooks (§8.58), LDIR'd to WA_SEG by
; build_resident and wired into the $F368 table by build_wa_table. The relocated kernel CALLs $F368 to map
; the disk ROM into page 1 and $F36B to map RAM into page 1. On this expanded slot 3, subslot 1 = disk ROM,
; subslot 0 = RAM; the page-1 subslot is bits [3:2] of the slot-3 secondary register, $04 = subslot 1,
; $00 = subslot 0.
;
; Contract (measured on the stock ROM as a black box, §8.58): register-transparent; the only persistent
; effect is SLTTBL[3] ($FCC8) and the live secondary register ($FFFF) set to $04 (rom) / $00 (ram). Only the
; page-1 bits (mask $F3) change, so the other pages' subslots are preserved; the current value comes from the
; SLTTBL mirror (write form; $FFFF reads back complemented), then the mirror and the live register are
; updated, under DI. No EI: the kernel calls these with interrupts already off. Bodies run from page-3 RAM,
; so the page-1 flip never unmaps them.
;
; Own expanded-slot switch (MSX2 TH §2.4 secondary-slot + SLTTBL); the stock bytes are never read.
; Straight-line + one PC-relative jr, so a plain LDIR relocates it verbatim.
;   in:  -            ; out: page-1 subslot of slot 3 set; all registers preserved
wa_seg_rom_tmpl:                            ; $F368 body: map disk ROM into page 1
                push    af
                push    bc                  ; B is our scratch -> preserve
wsr_ld:         ld      a, $04              ; page-1 bits = our subslot (install_dos_env patches it from HOOK_SLOT)
                jr      wa_seg_set_tmpl     ; PC-relative
wa_seg_ram_tmpl:                            ; $F36B body: map RAM into page 1
                push    af
                push    bc
wsm_ld:         ld      a, $00              ; page-1 bits = the RAM's subslot (patched: ram_p1bits)
wa_seg_set_tmpl:
                di
                ld      b, a                ; B = desired page-1 subslot bits
                ld      a, (SLTTBL3)        ; current slot-3 subslot (write-form mirror)
                and     $F3                 ; clear page-1 bits, keep pages 0/2/3
                or      b                   ; merge new page-1 bits
                ld      (SLTTBL3), a         ; update RAM mirror first
                ld      ($FFFF), a          ; ...then the live secondary-slot register
                pop     bc
                pop     af
                ret
wa_seg_end_tmpl:

; f365_iord_tmpl -- body for the fixed disk-work-area slot-read stub at $F365. Reads the PPI primary-slot-select
; register (port $A8) and returns; the disk-ROM work area's own per-char output loop CALLs this fixed address
; (observed black-box: reader PC = $F365 itself, an executed 2-instruction stub; docs/tier2-m15-spec.md §7.2).
; Installed at the FIXED address $F365 (the kernel calls it by that absolute address, like WA_JMPTAB) by
; install_f365.
; CLEAN-ROOM: IN A,(n) reading port $A8 is the documented i8255 PPI primary-slot-
; select register (MSX2 TH ch.2 / i8255 PPI datasheet, docs/allowed-sources.md class
; A) -- our own encoding of a public 2-instruction sequence, not read from the ROM.
;   in: - ; out: A = primary-slot register; other registers preserved
f365_iord_tmpl:
                in      a, ($A8)
                ret
f365_iord_end:
    IF f365_iord_end - f365_iord_tmpl != 3
                db      LDIR3_NEEDS_A_3_BYTE_F365_TEMPLATE  ; k47b2_body calls ldir3 for 3 bytes
    ENDIF


; install_resident -- copy the wa_seg_* templates to WA_SEG, in page-3 RAM outside main's FSECTOR_BUF
; ($E5C0..$E7BF): main re-reads that buffer after a disk-ROM crossing.
; Evidence: tools/pad_rom.py.
install_resident:
                ; (P1_BLIT is installed by install_p1blit)
                ld      hl, wa_seg_rom_tmpl
                ld      de, WA_SEG
                ld      bc, wa_seg_end_tmpl - wa_seg_rom_tmpl
                ldir
                ret

; res_print_tmpl -- body for the resident $-string print routine, relocated to RES_PRINT ($F1C9) by
; install_res_print (§9.2/§9.3(ii)). The kernel CALLs $F1C9 with DE -> a '$'-terminated string. Emits each
; char via conout_body (the $5454 CONOUT path) before advancing. conout_body preserves BC/DE/HL/IX/IY, but E
; is overwritten with the char before the call, so DE (the string pointer) is saved/restored around it.
; Straight-line + one PC-relative jr, so a plain LDIR relocates it verbatim.
; CLEAN-ROOM: derives from the published func-9 STROUT contract ('$'-terminated
; string at DE) + our own conout_body; no stock bytes (docs/tier2-m15-spec.md §5/§9).
;   in:  DE -> '$'-terminated string ; out: DE past the '$', A=$24, others as Z80 CP
res_print_tmpl:
                ld      a, (de)         ; A = next string byte
                inc     de
                cp      '$'             ; $24 = MS-DOS string terminator
                ret     z               ; done -> return to the kernel
                push    de              ; save the string pointer (E about to change)
                ld      e, a            ; conout_body's ABI: char in E
                call    conout_body     ; emit via $5454 CONOUT path -> CHPUT
                pop     de              ; restore the string pointer
                jr      res_print_tmpl  ; (relocatable: PC-relative loop)
res_print_end:

; install_res_print -- copies res_print_tmpl to RES_PRINT ($F1C9). Reached by a `call` from build_resident
; (init.asm), as install_f365 is.
install_res_print:
                ; DRVINT ($FB21 drives on interface 1, $FB22 its slot): the CF-3300 holds 2 / $87 from the prompt
                ; on (black-box probe); with C-BIOS's 0 / 0 a program that finds the disk ROM through them would
                ; call DSKIO / DSKCHG / GETDPB direct, CALSLT slot 0. DRVCNT ($F347) and DRVTBL+0 ($F348) lie in
                ; that order already: one word (init's callers set both first).
                ; Evidence: scratchpad/dskent_drvtbl.out.
                ld      hl, (DRVCNT)        ; L = the drive count, H = DRVTBL+0 = our slot
                ld      ($FB21), hl
                ld      hl, res_print_tmpl
                ld      de, RES_PRINT
                ld      bc, res_print_end - res_print_tmpl
                ldir
                ret

; seldsk_drv_body -- the $50D5 kernel SELDSK-time entry (tier2-m17-spec.md). The relocated kernel CALLs
; $50D5 while processing BDOS SELDSK ($0E) to read the logical-drive count. Black-box contract (§2.1, readwatch
; causal pin): read $F347 into A, preserve BC/DE/HL/IX/IY. Reached directly from the fixed $50D5 veneer
; (jp seldsk_drv_body).
; CLEAN-ROOM: derives from the observed DATA-cell read contract (return [$F347]) + our own code; no
; stock/kernel bytes decoded.
;   in: -    ; out: A = ($F347) = drive count ; BC/DE/HL/IX/IY preserved

; curdrv_body -- the $50C4 kernel CURDRV-time entry (tier2-m18-spec.md). The relocated kernel CALLs $50C4
; while processing BDOS CURDRV ($19) to read the CURRENT-drive index. Black-box contract (§2.1, readwatch
; causal pin): read $F247 into A, preserve BC/DE/HL/IX/IY. Reached directly from the fixed $50C4 veneer
; (jp curdrv_body).
; CLEAN-ROOM: derives from the observed DATA-cell read contract (return [$F247]) + our own code; no
; stock/kernel bytes decoded.
;   in: -    ; out: A = ($F247) = current drive ; BC/DE/HL/IX/IY preserved

