; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
; Part of zerobas-disk, included by disk.asm in layout order (build with `pasmo -I disk`).
; DSKFMT, BUFIN's control keys and the slot handling under MSX-DOS.
; CLEAN-ROOM: every constant, address and algorithm here traces to a public source
; or a black-box oracle probe; nothing is derived from disassembly. See zerobas's disk/PROVENANCE.md.

; ===== DSKFMT ($401C): the CF-3300's four formats =====
; dskfmt_body -- in A = the choice (1..4, CHOICE's menu), D = the drive (one drive here),
; HL / BC = a work area and its size; out Cy = 0, A = B = 0, or Cy = 1 with A = 12 (bad
; parameter), 14 (work area too small) or a DSKIO code. Every track of every side gets a
; WD2793 Write Track (IBM System 34 double density: 9 sectors of 512 B, data $40 as the
; CF-3300 fills it, measured, not the usual $E5), built once in the work area with each ID
; field set per track; then the system area (boot sector, both FATs, empty root) is zeroed
; in the work area and written by one DSKIO call.
; CLEAN-ROOM: the WD2793 data sheet's Write Track bytes, the MSX2 TH DSKFMT contract, the
; measured BPBs; no reference ROM byte, and the reference's own boot code is not copied.
FMT_BUF         equ     8                   ; work area: +0 the choice (0..3), +1..7 its row
FMT_SYS         equ     14 * 512            ; the largest system area (1 + 2 x 3 + 7)
FMT_NEED        equ     FMT_BUF + FMT_SYS   ; exceeds the track image's 6782 B
dskfmt_body:
                dec     a
                cp      4
                ld      e, a
                ld      a, 12
                ccf
                ret     c                   ; not a choice: bad parameter
                push    hl
                ld      hl, -FMT_NEED
                add     hl, bc              ; Cy: BC >= FMT_NEED
                pop     ix                  ; IX = the work area
                ld      a, 14
                ccf
                ret     c                   ; not enough memory
                ld      (ix+0), e
                call    img_inval           ; a new disk's FAT from here on (A, F only)
                ld      a, e
                add     a, a
                add     a, a
                add     a, a
                sub     e                   ; x 7
                ld      e, a
                ld      d, 0
                ld      hl, fmt_geo
                add     hl, de
                push    ix
                pop     de
                inc     de
                ld      bc, 7
                ldir                        ; +1..7 := the choice's row
                call    fmt_buf
                ex      de, hl              ; DE = the image
                ld      hl, fmt_head
                ld      c, 5
                call    fmt_rle             ; the index gap
                ld      b, 9
fb_sec:
                push    bc
                ld      hl, fmt_sec
                ld      c, 14
                call    fmt_rle             ; a sector
                pop     bc
                djnz    fb_sec
                ld      hl, fmt_tail
                ld      c, 3
                call    fmt_rle             ; fill to the index and past it
                ld      d, b                ; B = 0: track 0
ft_trk:
                ld      e, 0
ft_side:
                call    fmt_track
                jp      c, fmt_err
                ld      a, (ix+0)
                and     1                   ; two sides: choices 2 and 4
                inc     a
                inc     e
                cp      e
                jr      nz, ft_side
                inc     d
                ld      a, 40
                bit     1, (ix+0)           ; 80 tracks: choices 3 and 4
                jr      z, ft_40
                add     a, a
ft_40:
                cp      d
                jr      nz, ft_trk
                ; the system area: zeroed, the boot sector, both FATs' first bytes
                call    fmt_buf
                push    hl
                ld      d, h
                ld      e, l
                inc     de
                ld      (hl), b             ; B = 0
                ld      bc, FMT_SYS - 1
                ldir
                pop     de
                push    de                  ; DE = the sector (fmt_buf's HL = IX + FMT_BUF)
                ld      hl, fmt_boot
                ld      bc, FMT_BOOTLEN
                ldir                        ; sector 0: the template
                pop     hl
                ld      a, (ix+0)
                add     a, '1'
                ld      (ix+FMT_BUF+8), a   ; "MSX_0N", N = the choice (fmt_boot + 8)
                push    ix
                pop     de
                inc     de                  ; DE = the row
                ld      bc, fmt_off
fs_bpb:
                push    hl
                ld      a, (bc)
                add     a, l
                ld      l, a
                adc     a, h
                sub     l
                ld      h, a                ; HL = the sector + the field's offset
                ld      a, (de)
                ld      (hl), a
                pop     hl
                inc     de
                inc     bc
                ld      a, c
                cp      low (fmt_off + 7)   ; the low byte only: fmt_off must not straddle a page
                jr      nz, fs_bpb
                inc     h
                inc     h                   ; sector 1: FAT 1
                ld      b, 2
fs_fat:
                ld      a, (ix+5)
                ld      (hl), a             ; the media ID
                inc     hl
                ld      (hl), $FF
                inc     hl
                ld      (hl), $FF
                dec     hl
                dec     hl
                ld      a, (ix+6)
                add     a, a
                add     a, h
                ld      h, a                ; + the FAT's size: FAT 2
                djnz    fs_fat
                call    fmt_buf
                ld      b, FMT_SYS / 512    ; 14 sectors on every choice, as the CF-3300 zeroes logical 0..13
                                            ; (the largest system area) even where data starts at 9 or 12
                                            ; (measured, all four choices)
                                            ; Evidence: scratchpad/fmtfill_ref.out.
                ld      c, (ix+5)           ; the media ID: DSKIO seats the sectors by it
                xor     a
                ld      d, a
                ld      e, a                ; DE = 0
                scf
                jp      dskio               ; A = B = 0, Cy = 0 once written
; fmt_track -- Write Track, track D / side E, from the image with each ID field set
; first. Out Cy = 1, A = a DSKIO code (0 write protected, 2 not ready, 10 a fault).
fmt_track:
                push    de
                call    fdc_prep            ; DI, drive A, side E, motor, settle
                call    fdc_seek            ; to track D
                call    fdc_wp_chkrdy
                jr      c, ftk_done
                call    fmt_buf
                push    hl                  ; the image again for Write Track
                ld      bc, 146 + 16
                add     hl, bc              ; sector 1's ID field
                ld      bc, 652 - 2
                ld      a, 1
ftk_id:
                ld      (hl), d             ; C: the track
                inc     hl
                ld      (hl), e             ; H: the side
                inc     hl
                ld      (hl), a             ; R: the sector (N = 2, in the table)
                add     hl, bc
                inc     a
                cp      10
                jr      nz, ftk_id
                pop     hl                  ; the image
                ld      a, $F0              ; WD2793 Write Track
                ld      (FDC_STATUS), a
ftk_busy:
                ld      a, (FDC_STATUS)
                bit     6, a                ; WP: a protected disk refuses Write Track at once and
                jr      nz, ftk_loop        ; BUSY never shows; ftk_loop answers it (A 0, Cy 1)
                rrca
                jr      nc, ftk_busy        ; until BUSY
ftk_loop:
                ld      a, (FDC_STATUS)
                bit     1, a
                jr      nz, ftk_byte        ; DRQ: the next byte
                rrca
                jr      c, ftk_loop         ; still BUSY
                and     (ST_WP | ST_LOST) >> 1
                jr      z, ftk_done         ; Cy = 0
                and     ST_LOST >> 1
                jr      z, ftk_wp           ; write protected: A = 0
                ld      a, 10               ; write fault
ftk_wp:
                scf
ftk_done:
                pop     de
                jp      fdc_io_done
ftk_byte:
                ld      a, (hl)
                ld      (FDC_DATA), a
                inc     hl
                jr      ftk_loop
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
; each choice's BPB fields, in fmt_off's order: sectors / cluster, root entries,
; total sectors, the media ID, sectors / FAT, sides (the CF-3300's, measured)
fmt_geo:
                db      1, 64, $68, $01, $FC, 2, 1
                db      2, 112, $D0, $02, $FD, 2, 2
                db      2, 112, $D0, $02, $F8, 2, 1
                db      2, 112, $A0, $05, $F9, 3, 2
; the track: the index gap (80 x $4E), sync, the index mark ($F6 writes C2, then
; $FC), gap 1 -- the WD2793 data sheet's Write Track bytes
fmt_head:
                db      80, $4E, 12, $00, 3, $F6, 1, $FC, 50, $4E
; hk_format_gate -- H_FORM's row (hook_tab). H_FORM is CALL FORMAT under zerobas BASIC and the
; BIOS's FORMAT ($0147). Under zerobas BASIC (its marker, ZB_HOST): hk_format, keys through main.
; Any other host gets the dialogue with keys through our own CHGET body and the work area from
; $8000: the CF-3300's BIOS FORMAT, measured from an MSX-DOS program, ran the same dialogue
; and wrote its track buffer at $8000-$98FF, returning A = 0, Cy = 0. Page 2 is RAM on every
; host that runs a program.
; CLEAN-ROOM: our own marker cell (MSX2 TH ch.5 sec.7 SLTWRK), C-BIOS's published source, and RAM write addresses only.
hk_format_gate:
                ld      d,$80
                db      $01
; fmt_dos -- $4025, MSX-DOS's FORMAT: keys through our own CHGET body (page 0 is RAM there);
; the work area is the TPA from $0100 (COMMAND.COM lives at its top).
fmt_dos:
                ld      d,$01
                ld      hl,innoe_body
                ld      bc,$1E00
                ld      e,c
; fmt_dlg -- the dialogue, from either: HL = the key routine, DE / BC = the work area.
; Keys as the CF-3300: a drive key (echoed), a choice 1..4 (echoed; other keys ignored --
; unmeasured), any key to start (not echoed). The wording differs: "and strike a key when
; ready" is the ROM's own swap prompt, the CF-3300 says "Strike a key when ready".
; Out: Cy / A as DSKFMT.
fmt_dlg:
                ld      (FDC_DEST),hl       ; (free until DSKFMT runs)
                push    de
                push    bc
                ld      hl,fmt_t_drive
                call    fmt_pr
                call    fmt_key
                call    fmt_echo            ; the drive: one drive here, any key is A
                ld      hl,choice_txt - 2   ; CR LF, then the menu (whose own CR LF makes the blank line)
                call    fmt_pr
                ld      hl,fmt_t_q
                call    fmt_pr
fd_choice:
                call    fmt_key
                cp      '1'
                jr      c,fd_choice
                cp      '5'
                jr      nc,fd_choice
                push    af
                call    fmt_echo
                ld      hl,dsl_text_2 + 1   ; CR LF, "and strike a key when ready"
                call    fmt_pr
                call    fmt_key_nl          ; not echoed; then CR LF (the text stops at "ready")
                pop     af
                sub     '0'                 ; A = the choice
                pop     bc
                pop     hl
                ld      d,0                 ; drive A
                call    dskfmt_body
                ret     c
                ld      hl,fmt_t_done
; fmt_pr -- print the 0-terminated string at HL (conout_emit_e: the BIOS paged in by
; itself, so from BASIC and from MSX-DOS alike). Out: CF = 0.
fmt_pr:
                ld      a,(hl)
                or      a
                ret     z
                ld      e,a
                call    conout_emit_e       ; keeps HL itself
                inc     hl
                jr      fmt_pr
fmt_t_drive:    db      "Drive name? (A,B) ",0
fmt_t_q:        db      "? ",0
fmt_t_done:     db      "Format complete",13,10,0
; cr_chkdir -- FCLOSE writes a file's entry only if the entry at the FCB's root index (+25)
; still carries the FCB's name. On the CF-3300, FCLOSE of a never-opened FCB answers $FF and
; writes nothing unless the entry at index 0 (a fresh FCB's +25) has that name; then 0, and
; the FCB's fields go there. Writing entry +25 whatever its name would zero another file's
; cluster and size. in DE = the FCB; out CF = no such entry (or an I/O error), close_read's
; $FF; else cr_dir's.
; Evidence: scratchpad/bdosunop_run3.out.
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
                inc     de                  ; the FCB's name, +1..11
                ld      a, (de)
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
    IF (BDOS_WRBYTES + 4 - BDOS_WRCLUS - 11) or (BDOS_WRFIRST - BDOS_WRCLUS - 2) or (BDOS_WRSECIDX - BDOS_WRCLUS - 4) or (BDOS_WRBUFLEN - BDOS_WRCLUS - 5)
                db      WR_RESET_NEEDS_WRCLUS_TO_WRBYTES_CONTIGUOUS
    ENDIF
; --- BUFIN's control keys under MSX-DOS, as the CF-3300 ------------------
; Measured on the CF-3300, one key between `AB` and `CD`: Ctrl-C echoes ^C and the program is
; abandoned (a warm boot here: see cc_break); Ctrl-P / Ctrl-N set / clear the printer echo
; ($F23B 1 / 0) and are not stored; Ctrl-U and ESC erase the line; Ctrl-R is dropped; Ctrl-X
; is dropped with the key after it (`ABD`; ^X^X CD -> `ABCD`); Ctrl-E, Ctrl-S (and the rest)
; are stored and echo as ^E.
; CLEAN-ROOM: the published BUFIN contract (map.grauw.nl, MSX2 TH §BDOS: DE = the buffer, +0 max,
; +1 count) and black-box readings -- typed keys in; the buffer, the screen and the printer out,
; plus the work-area cell $F23B. No stock routine read or decoded.
; cinl_ctl -- in: A = a key below $20, not CR / BS (conin_line_body jumps here). Out: back into
; conin_line_body -- cinl_store (A = the key) or cinl_getchar -- or to the Ctrl-C handler.
; DISKVE's high byte tells MSX-DOS from BASIC, as bdos_dskio's (0 under BASIC).
; Evidence: disk/docs/bdos/BUFIN.md.
cinl_ctl:
                ld      c, a
                cp      $03
                jr      nz, cc_dos
                ld      a, (DISKVE + 1)
                or      a
                ld      a, c
                jp      z, cc_basic
                jp      cc_break
                ; Under Disk BASIC the CF-3300's $F37D BUFIN takes the same keys; ^C leaves the
                ; program to BASIC's prompt (`Ok`, no `^C` echo) through READYR, the main ROM's
                ; published warm start at $409B: cc_basic. cc_break's warm boot ($0000) is MSX-DOS's.
                ; Evidence: scratchpad/f37dbufin_probe.py.
cc_dos:
                cp      $10
                jr      z, cc_prn
                cp      $0E
                jr      z, cc_prn
                cp      $18
                jp      z, cc_skip
                cp      $15
                jr      z, cc_erase
                cp      $1B
                jr      z, cc_erase
                cp      $12
                jp      nz, cinl_store      ; ^E, ^S, ...: stored (cinl_echo shows ^E)
cc_get:         jp      cinl_getchar        ; ^R: nothing
cc_prn:         sub     $0E                 ; ^N 0, ^P 2 (no borrow: CF = 0)
                rra                         ; ^N 0, ^P 1 -- the CF-3300's values
                ld      (PRN_ECHO), a
                jr      cc_get
cc_erase:       ld      hl, CONIN_COUNT     ; ^U / ESC: un-echo and drop every stored key
                ld      a, (hl)
                or      a
                jr      z, cc_get
                dec     (hl)
                ld      hl, cinl_bs
                call    fmt_pr
                jr      cc_erase
; dskio_verify -- with VERIFY on (VERIFY_F), read the sector just written back and hand its
; result to the write, as the CF-3300 does (9 READs to 9 WRITEs measured; the count is what
; matters, not the order). The data lands in this ROM's own page, so the stores are dropped.
; Unmeasured: the CF-3300's answer when the read-back fails (here: that read's error).
; CLEAN-ROOM: the published VERIFY function, the FDC's command register watched; no stock routine read.
; in: HL = the buffer + 512 (fdc_write_phys's). out: Cy / A = the read's result; HL kept.
dskio_verify:
                ld      a, (VERIFY_F)
                or      a
                ret     z               ; off: Cy = 0
                push    hl
                ld      hl, (FDC_DEST)
                push    hl
                ld      hl, $4000           ; into this ROM: the bytes are dropped
                ld      (FDC_DEST), hl
                ld      iy, FDC_STATUS      ; from this ROM, whatever the write used
                ld      hl, (FDC_LSEC)
                call    lsec_chs        ; C / D / E for this sector again
                call    fdc_read_phys
                pop     hl
                ld      (FDC_DEST), hl
                pop     hl
                ret

; --- the subslots are the host's, not "RAM 0, disk ROM 1" ---------------------
; On C-BIOS MSX2 the RAM is subslot 2 (3-0 is the sub ROM); on MSX2+ the disk ROM sits in 3-3
; (3-1 is the music ROM). These patch the installed RAM copies of the page-1 switches with the
; host's bits.
; CLEAN-ROOM: MSX2 Technical Handbook secondary-slot register ($FFFF, read inverted) and slot byte F000SSPP.

; conout_dirio_out -- BDOS $06 DIRIO with E <> $FF: the char straight to CHPUT. On the CF-3300 it
; neither moves the logical column nor expands TAB (`XYZ` leaves it 0, from 2 it stays 2, a TAB
; at 36 stays 36). Reached from disk/runtime.asm's conout_body. Entry as conout_not_dispatch:
; caller's HL then AF on the stack.
conout_dirio_out:
                pop     hl
                ld      a, ($F237)
                push    af
                call    conout_emit_e       ; CHPUT (its column step undone below)
                pop     af
                ld      ($F237), a
                pop     af
                ld      a, e
                ret
; swr_have -- BDOS_WRBUFLEN := HL := the file's bytes in sector n (WRBLK_CURSEC, swr_pos's):
; 512 before the size's sector, size AND 511 in it, 0 past it. bdos_seqwrite_body reads the
; sector first when it is not 0 (the record may land among file bytes: SEQWRITE writes at the
; FCB's record). Clobbers A, DE.
swr_have:
                ld      hl, (FAT_FILESIZE + 1)
                call    hl_shr1             ; HL = size >> 9
                ld      de, (WRBLK_CURSEC)  ; DE = n
                or      a
                sbc     hl, de
                ld      hl, 0
                jr      c, sh_set           ; n past the size's sector: 0
                ld      h, 2
                jr      nz, sh_set          ; before it: 512
                ld      hl, (FAT_FILESIZE)
                ld      a, h
                and     1
                ld      h, a                ; in it: size AND 511
sh_set:
                ld      (BDOS_WRBUFLEN), hl
                ret
; mnt_keep -- fat_mount's first act, the CF-3300's "unchanged" mount. The drive select comes
; first (DK_FCB_DRV -> dsel_bdos: the swap prompt, which invalidates the image). Then, when
; IMG_ST bit 0 says the image is loaded and valid (every change of DSK_CURDRV after INIT is a
; swap prompt that flushes and clears it first; drive B's too) and the last sector command is
; under 2 s old (dsk_aged, DSKCHG's own rule), no read: the geometry cells come from the
; current drive's DPB (dpb_geo) and Cy = 0. The CF-3300's mount within the window reads
; nothing; past it, the media sector, then the whole image. Otherwise the image is invalidated
; (IMG_ST bit 0 := 0) and Cy = 1: fat_mount's full mount, which sets bit 0 again only when it
; succeeds. A skipped mount issues no sector command, so DSK_STAMP -- and the window -- does
; not move.
; The invalidation clears bit 0 only: a dirty image (bit 7) survives into the full mount, which
; reads the media sector and the geometry and then keeps the image (img_load). The CF-3300's
; DSKF 10 s after PRINT# read the media sector only, and its CLOSE then wrote the image it had
; kept; a reload over the dirty image would lose the allocations.
;   out  Cy = 0 kept (cells refilled; A trashed), Cy = 1 mount in full. Trashes AF, BC, DE, HL.
mnt_keep:
                ld      a, (DK_FCB_DRV)     ; the drive this operation named
                call    dsel_bdos           ; -> the swap prompt when it is the other one (MSX-DOS too)
                ld      a, (IMG_ST)
                rrca                        ; Cy = bit 0: the image loaded and valid
                jr      nc, mk_full
                call    dsk_aged
                jr      nc, dpb_geo         ; within the window (dsk_aged: 60 interrupts): kept
mk_full:
                ld      hl, IMG_ST          ; bit 0 only: a dirty image (bit 7) is
                res     0, (hl)             ; kept across the full mount (the CF-3300 reads the media
                scf                         ; sector and keeps it); img_load skips its read then
                ret
; dpb_geo -- the 7 geometry cells from the current drive's DPB (dpb_fill's encoding, which a full
; mount wrote from the same cells): SPC = +6 + 1, FATSTART +8, NUMFATS +10, FIRSTDATA +12,
; TOTCLUS = +14 + 1, SECPERFAT +16 (a byte: img_load refuses more than 3), FIRSTROOT +17. The
; cells are per-call and INIT's stack runs above them, so they are refilled, not trusted.
; Out: Cy = 0. Trashes AF, BC, DE, HL.
dpb_geo:
                call    dpb_ptr             ; HL = DPB +0 (DSK_CURDRV's: A's or B's)
                ld      de, 6
                add     hl, de              ; +6 cluster mask
                ld      a, (hl)
                inc     a
                ld      de, FAT_SECPERCLUS
                ld      (de), a
                inc     de                  ; DE = FAT_FATSTART
                inc     hl
                inc     hl                  ; +8
                call    ldi2                ; FATSTART; HL = +10
                ld      a, (hl)             ; NUMFATS, stored after FIRSTDATA: DE ends on it
                inc     hl
                inc     hl                  ; +12
                ld      de, FAT_FIRSTDATA
                call    ldi2                ; FIRSTDATA; HL = +14
                ld      (de), a             ; FAT_NUMFATS
    IF FAT_NUMFATS - FAT_FIRSTDATA - 2
                db      DPB_GEO_NUMFATS_MUST_FOLLOW_FIRSTDATA
    ENDIF
                ld      e, (hl)
                inc     hl
                ld      d, (hl)
                inc     hl                  ; +16
                inc     de                  ; clusters + 1 -> + 2
                ld      (FAT_TOTCLUS), de
                ld      e, (hl)
                ld      d, 0
                ld      (FAT_SECPERFAT), de
                inc     hl                  ; +17
                ld      de, FAT_FIRSTROOT
; ldi2 -- two LDIs (Cy kept).
ldi2:
                ldi
                ldi                         ; FIRSTROOT
                ret                         ; Cy = 0: the `add hl, de` above (a page-3 DPB does not wrap);
                                            ; no `inc` / `ld` / `ldi` after it touches Cy
; img_flush -- the FAT write-back, as the CF-3300. When the image is dirty (IMG_ST bit 7): for
; each FAT copy k < NUMFATS, its SECPERFAT sectors written from the image to FATSTART +
; k * SECPERFAT, then read back -- read only, nothing compared or kept: the FDC's CRC / RNF is
; the check -- then bit 7 cleared. The CF-3300 issues `W2 W3 W4 R2 R3 R4 W5 W6 W7 R5 R6 R7`
; after the directory sector (scratchpad/AE_fatdest.out, a 720 KB COPY). Clean: nothing at all, A / F only.
; The read-back lands in SECTOR_BUF (read_sector_nh: no PUT-cache check), not FAT_MBUF: at every
; call site FAT_MBUF may still be live -- the directory sector close_read / hkc_fin patch again
; after fat_dir_update, a PUT's held data sector (RND_HSEC, written at CLOSE or the next read),
; the DSKI$ / DSKO$ buffer (DSKBUF_PTR) -- while SECTOR_BUF holds nothing across these points
; (a write's data is on disk already, and every transfer clears SEQREAD's tag, dbt_clr). A
; failure -- the write or the read-back -- returns Cy = 1 with A / DISKOP_ERR the code
; (dc_result; under MSX-DOS bdos_dskio has run DISKVE's handler first), bit 7 still set: the
; next img_flush writes it all again. Drive A only: B writes through (fat_write_fat_entry's fwe_b).
;   out: Cy = 0 clean / written, Cy = 1 failed. Trashes AF, BC, DE, HL.
img_flush:
                call    dbuf_flush          ; the held WRSEQ sector first (DSKRST and the drive
                ld      a, (IMG_ST)         ; swap reach here; the read-back below goes into SECTOR_BUF)
                add     a, a                ; Cy = bit 7, dirty
                ret     nc                  ; clean: nothing to write (Cy = 0)
                ld      a, (FAT_SECPERFAT)
                ld      b, a                ; B = sectors per copy (1..3: img_load's refusal)
                ld      hl, FAT_IMG         ; the whole image
                ld      de, 0               ; from the FAT's first sector
                scf                         ; read each copy back
                call    img_wr
                ret     c                   ; still dirty, the code pending
                ld      hl, IMG_ST
                res     7, (hl)             ; clean
                ret                         ; Cy = 0 (img_wr's `or a`)
; img_wr -- B image sectors from HL to FAT sector DE (0-based within a copy) of every FAT
; copy, one sector command each (fatprim_write_sector), and, when Cy = 1 on entry, each copy's sectors read back
; at once after it into SECTOR_BUF (read_sector_nh), discarded. Used by img_flush (the whole image, read back) and
; drive B's write-through (fwe_b: an entry's one or two sectors, no read-back).
;   out: Cy = 0 done; Cy = 1 a transfer failed (A = the code, dc_result). Trashes AF, BC, DE, HL.
img_wr:
                push    af                  ; [Cy = read back]
                push    hl
                ld      hl, (FAT_FATSTART)
                add     hl, de
                ex      de, hl              ; DE = copy 0's first sector
                pop     hl
                ld      a, (FAT_NUMFATS)
                ld      c, a                ; C = copies to write
iw_copy:
                push    bc
                push    de
                push    hl                  ; [read back] [BC] [DE] [HL]: this copy's start
iw_w:
                push    bc
                push    de
                push    hl
                call    fatprim_write_sector    ; HL -> sector DE
                pop     hl
                pop     de
                pop     bc
                jp      c, iw_fail
                inc     h
                inc     h                   ; the next image sector
                inc     de
                djnz    iw_w
                pop     hl
                pop     de
                pop     bc
                pop     af
                push    af
                jr      nc, iw_next         ; no read-back (drive B's write-through)
                push    bc
                push    de
                push    hl
iw_r:
                push    bc
                push    de
                ld      hl, SECTOR_BUF
                call    read_sector_nh      ; read only: nothing compared, nothing kept
                pop     de
                pop     bc
                jp      c, iw_fail
                inc     de
                djnz    iw_r
                pop     hl
                pop     de
                pop     bc
iw_next:
                push    hl
                ld      hl, (FAT_SECPERFAT)
                add     hl, de
                ex      de, hl              ; DE = the same sector of the next copy
                pop     hl
                dec     c
                jr      nz, iw_copy
                pop     af
                or      a                   ; Cy = 0
                ret
; mnt_if -- the mount test wrblk_fcbstate and k47b2_at both make: mount only when the geometry
; has never been read (FAT_SECPERCLUS = 0; RDBLK's own rule), or when the drive is A and its image
; is not valid -- so a swap, FORMAT, WRABS, DSKO$, an outside write or a failed transfer between
; two RDBLK / WRBLK calls costs a mount (which then loads in full) instead of a write-back from a
; FAT image that is not the disk's. Drive B keeps the old rule (no image of its own). Within the
; window fat_mount's own skip (mnt_keep) still reads nothing. Past 2 s with a valid image the old
; rule holds too: no mount (the CF's media check there is not modelled).
;   out  Cy = 1 the mount failed (fat_mount's); Cy = 0 mounted or kept. Trashes what fat_mount does.
mnt_if:
                ld      a, (FAT_SECPERCLUS)
                or      a
                jr      z, mi_mount         ; never mounted (A = 0, Z, Cy = 0: as at the end)
                ld      a, (DSK_CURDRV)
                or      a
                ret     nz                  ; B: the old rule (Cy = 0)
                ld      a, (IMG_ST)
                and     1
                ret     nz                  ; A's image valid: kept (Cy = 0)
mi_mount:
                jp      fat_mount
; dbuf_chk / dbuf_flush / wrseq_flush -- a BDOS WRSEQ's sector is held in FAT_DBUF ($ED95) --
; DBUF_DIRTY names it -- and written when a write leaves it, at FCLOSE, DSKRST (img_flush), WRRND
; (wr_sbuf), a WRBLK of that whole sector (wh_pre drops it), or when a read needs FAT_DBUF for
; another sector. WRBLK holds its part-written sectors the same way. As the CF-3300
; (scratchpad/AE_wpfile_*.out): one data buffer for all files; directory work and RDABS leave it.
; dbuf_chk -- read_sector_nh's first act. In DE = the sector, HL = the destination (kept). A read into FAT_DBUF
; (high byte $ED: no other destination has it -- LOAD's in-place reads end below $E595, FAT_MBUF is $EB95) of
; the held sector is served from the buffer (read_sector_nh returns at once, A = 0, Cy = 0); of another sector,
; the held one is written first.
dbuf_chk:
                ld      a, h
                cp      high FAT_DBUF
                ret     nz
                push    hl
                ld      hl, (DBUF_DIRTY)
                ld      a, h
                or      l
                jr      z, dck_go           ; nothing held
                sbc     hl, de              ; (Cy = 0)
                jr      nz, dck_flush       ; another sector
                pop     hl
                pop     af                  ; read_sector_nh's return: the buffer holds it already
                xor     a                   ; A = 0, Cy = 0: DSKIO's success
                ret
dck_flush:
                pop     hl                  ; dbuf_flush keeps HL / DE: the same exit
; dbuf_flush -- write the held sector, if any (DBUF_DIRTY := 0 first; a failed write is dropped -- the call that
; needed the buffer goes on, as after Ignore). Keeps DE, HL; clobbers AF, BC.
dbuf_flush:
                push    hl
                push    de
                push    bc                  ; WRBLK's loop keeps its chunk in BC across it
                ld      de, (DBUF_DIRTY)
                ld      a, d
                or      e
                jr      z, dbf_out
                call    dbuf_drop           ; DBUF_DIRTY := 0 (HL kept; reloaded below)
                ld      hl, FAT_DBUF
                call    write_sector
dbf_out:
                pop     bc
                pop     de
dck_go:
                pop     hl
                ret
; bdd_nr -- Z when an Ignore must go round again -- the code in C is not ready on a READ
; (2: the write bit clear) and the read's destination (bdos_dskio's saved HL, SP + 8 here) is
; FAT_MBUF ($EB95): the directory and mount sectors, the CF-3300's own directory buffer. On an
; emptied drive the CF-3300 re-asks SFIRST / FOPEN for ever, while RDABS (into the DTA; also past
; the last cylinder, code 2 too) and RDSEQ (into $ED95) take the Ignore. A = $FF ("ignored") either way.
; Evidence: scratchpad/AE_edr_scen2.out.
bdd_nr:
                ld      a, c
                cp      2
                jr      nz, bnr_out
                ld      hl, 9
                add     hl, sp
                ld      a, (hl)             ; the saved HL's high byte
                cp      high FAT_MBUF
bnr_out:
                ld      a, $FF
                ret
; fcb_fatst: FAT_FIRSTCLUS := FCB +26..27, FAT_FILESIZE := FCB +16..19 (IX = the FCB).
; Out: HL = the size's high word; A, BC, DE untouched.
fcb_fatst:
                ld      l, (ix+26)
                ld      h, (ix+27)
                ld      (FAT_FIRSTCLUS), hl
                ld      l, (ix+16)
                ld      h, (ix+17)
                ld      (FAT_FILESIZE), hl
                ld      l, (ix+18)
                ld      h, (ix+19)
                ld      (FAT_FILESIZE+2), hl
                ret
; wrblk_size_max -- BDOS_WRBYTES(32) := max(FAT_FILESIZE, WRBLK_MULACC): a 32-bit unsigned
; compare (MSB byte first); copies the winner into BDOS_WRBYTES.
wrblk_size_max:
                call    mulacc_cmp
                ld      hl, WRBLK_MULACC
                jr      nc, to_wrbytes      ; MULACC >= FILESIZE: the new size
                ld      hl, FAT_FILESIZE    ; MULACC < FILESIZE: the old size wins
; to_wrbytes -- BDOS_WRBYTES := the 4 bytes at HL; copy4 -- (DE) := the 4 bytes at HL.
; Clobber BC; HL / DE end past the copy.
to_wrbytes:
                ld      de, BDOS_WRBYTES
copy4:
                ld      bc, 4
                ldir
                ret
; dskio_bump: FDC_DEST := HL; FDC_LSEC += 1; FDC_CNT -= 1, the per-sector advance for both
; directions. Both read arms must store the destination: the page-1 arm's FDC_DEST is
; SECTOR_BUF until this puts the real one back.
dskio_bump:
                ld      (FDC_DEST), hl
                ld      hl, (FDC_LSEC)
                inc     hl
                ld      (FDC_LSEC), hl
                ld      hl, FDC_CNT
                dec     (hl)
                ret
