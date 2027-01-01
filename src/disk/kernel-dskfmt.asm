; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
; Part of zerobas-disk, included by disk.asm in layout order (build with `pasmo -I disk`).
; DSKFMT, BUFIN's control keys and the slot handling under MSX-DOS.
; CLEAN-ROOM: every constant, address and algorithm here traces to a public source
; or a black-box oracle probe; nothing is derived from disassembly. See zerobas's disk/PROVENANCE.md.

; ===== DSKFMT ($401C): the CF-3300's four formats =====
; dskfmt_body -- in A = the choice (1..4, CHOICE's menu), D = the drive: 0 A:, 1 B: (one drive: the swap prompt),
; HL / BC = a work area and its size; out Cy = 0, A = B = 0, or Cy = 1 with A = 12 (bad
; parameter), 14 (work area too small) or a DSKIO code. Every track of every side gets a
; WD2793 Write Track (IBM System 34 double density: 9 sectors of 512 B, data $40 as the
; CF-3300 fills it, measured, not the usual $E5), built once in the work area with each ID
; field set per track; then the system area (boot sector, both FATs, empty root) is zeroed
; in the work area and written by one DSKIO call.
; CLEAN-ROOM: the WD2793 data sheet's Write Track bytes, the MSX2 TH DSKFMT contract, the
; measured BPBs; no reference ROM byte, and the reference's own boot code is not copied.
FMT_BUF         equ     8                   ; work area: +0 the choice (0..3), +7 DF_IFF
FMT_SYS         equ     14 * 512            ; the largest system area (1 + 2 x 3 + 7)
FMT_NEED        equ     FMT_BUF + FMT_SYS   ; exceeds the track image's 6782 B
; fmt_track -- Write Track, track D / side E, from the image with each ID field set
; first. Out Cy = 1, A = a DSKIO code (0 write protected, 2 not ready, 10 a fault).
fmt_track:
                push    de
                call    fdc_prep            ; DI, drive A, side E, motor, settle
                call    fdc_seekrdy         ; to track D; not ready: Cy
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
                jp      nz, ftk_byte        ; DRQ: the next byte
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
                ld      h, (ix+DF_IFF)
                jp      fdc_io_done
; the track: the index gap (80 x $4E), sync, the index mark ($F6 writes C2, then
; $FC), gap 1 -- the WD2793 data sheet's Write Track bytes
fmt_head:
                db      80, $4E, 12, $00, 3, $F6, 1, $FC, 50, $4E
; fmt_trks -- the drive D, and every track written. Cy, A: DSKIO's code. As the second disk ROM the kernel's cells are
; back when it returns (g_sel, kernel-errtext.asm).
fmt_trks:
                ld      a, d
                call    gate
                call    nz, g_sel
                jr      nz, df_img
                push    af
                call    drv_sel             ; the drive: refused, or the swap prompt
                pop     af
                call    img_inval           ; a new disk's FAT from here on (A, F only)
df_img:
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
                xor     a
                ld      (ix+DF_IFF), a      ; 0 until fdc_di_save finds interrupts on
                ld      e, a                ; side 0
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
                or      a
                ret
; hk_format_gate -- H_FORM's row (hook_tab). H_FORM is CALL FORMAT under zerobas BASIC and the
; BIOS's FORMAT ($0147). The dialogue, with the work area from
; $8000: the CF-3300's BIOS FORMAT, measured from an MSX-DOS program, ran the same dialogue
; and wrote its track buffer at $8000-$98FF, returning A = 0, Cy = 0. Page 2 is RAM on every
; host that runs a program.
; CLEAN-ROOM: typed commands, the screen, and RAM write addresses only.
hk_format_gate:
                ld      hl,$8000
                ld      bc,$1E00
; fmt_dlg -- the dialogue. $4025, MSX-DOS's FORMAT, enters here too: in HL / BC = the work area and its size.
; Keys as both references (evidence/AE_fmtkeys.out, MSX-DOS and CALL FORMAT alike): the drive key is echoed, and
; one that is no drive's (either case) asks again on a new line; a choice 1..9 is echoed (other keys ignored); the
; key to start is not echoed. Each through key_fresh. The swap prompt comes before
; the format when the drive holds the other diskette, A: as well as B:. Ctrl-C at any of the three: CR LF and "Aborted".
; The wording differs: "and strike a key when ready" is the ROM's own swap
; prompt, the CF-3300 says "Strike a key when ready" (Joost's ruling, 2026-11-10).
; Out: A = 0, Cy = 0, always: an error of DSKFMT's is told on the screen (fmt_etxt), as on the references.
fmt_dlg:
                push    hl
                push    bc
fd_drive:
                ld      a,(DRVCNT)          ; the drives of the whole machine, a letter each
                ld      b,a
                dec     a
                jr      z,fd_drv            ; one letter (CTRL held at power-on): no question, as the CF-3300
                ld      hl,fmt_t_drive
                call    fmt_pr
                ld      d,'A'
                jr      fd_letter
; wr1_at -- one record of 128 bytes at record HL by wrblk_body, which takes its record from +33..34 and its size from +14..15, 0 for
; 128: all four are put back. Out: A = WRBLK's answer, Z: 0. IX = the FCB copy.
wr1_at:
                ld      c, (ix+14)
                ld      b, (ix+15)
                push    bc
                ex      de, hl
                call    get_rr
                push    hl
                ex      de, hl
                call    set_rr
                xor     a
                ld      (ix+14), a
                ld      (ix+15), a
                push    ix
                pop     de
                ld      hl, 1
                call    wrblk_body          ; A = 0 ok / 1 disk full / 2 I/O
                pop     hl
                call    set_rr
                pop     hl
                call    set_ex
                or      a
                ret
fd_comma:
                ld      e,','
                call    conout_emit_e
fd_letter:
                ld      e,d
                call    conout_emit_e
                inc     d
                djnz    fd_comma
                ld      hl,fmt_t_paren
                call    fmt_ask
                jp      z,fd_ab0            ; Ctrl-C
                push    af
                call    fmt_echo
                pop     af
                and     $DF                 ; either case
                sub     'A'
                ld      hl,DRVCNT
                cp      (hl)
                jr      c,fd_drv            ; A = 0 (A:) and up
                call    dsb_nl
                jr      fd_drive            ; any other key: asked again
fd_drv:
                push    af                  ; [the drive]
                call    far_choice          ; CR LF, then the menu (ours starts with its own CR LF, the blank line)
                jr      nc,fd_one           ; one format: nothing to choose
                ld      hl,fmt_t_q
                call    fmt_pr
; The choice: any digit 1..9 is taken and echoed, as the CF-3300 does, and any other key is ignored. A digit past
; the menu still waits for the key; then dskfmt_body answers bad parameter (12) and nothing is formatted.
; Evidence: evidence/AE_fmtbad.out (MSX-DOS), evidence/AE_fmtbadbas.out (CALL FORMAT).
fd_choice:
                call    fmt_key
                jp      z,fd_ab1
                cp      '1'
                jr      c,fd_choice
                cp      '9'+1
                jr      nc,fd_choice
fd_one:
                push    af                  ; [the choice]
                call    c,fmt_echo
                ld      hl,dsl_text_2 + 1   ; CR LF, "and strike a key when ready"
                call    fmt_ask             ; not echoed
                jp      z,fd_ab2
                pop     bc                  ; B = the choice
                pop     af                  ; A = the drive
                push    bc
                inc     a
                call    dsel_bdos           ; A: or B:, the swap prompt when the drive holds the other, as both references
                call    dsb_nl
                pop     af
                sub     '0'                 ; A = the choice
                pop     bc
                pop     hl
                ld      e,a
                call    img_inval
                ld      ix,$401C            ; DSKFMT of the disk ROM the drive belongs to
                call    far_call
                ld      hl,fmt_t_done
                call    c,fmt_etxt
                call    fmt_pr
                ld      hl,dsl_text_nl
; fmt_pr -- print the 0-terminated string at HL (conout_emit_e: the BIOS paged in by
; itself, so from BASIC and from MSX-DOS alike). Out: A = 0, CF = 0.
fmt_pr:
                ld      a,(hl)
                or      a
                ret     z
                ld      e,a
                call    conout_emit_e       ; keeps HL itself
                inc     hl
                jr      fmt_pr
hoc_hit:
                pop     de
                pop     bc
                scf
                ret
fmt_t_drive:    db      "Drive name? (",0
fmt_t_done:     db      "Format complete",0
fmt_t_parm:     db      "Bad parameter",0
fmt_t_mem:      db      "No enough memory",0    ; (the references' own words)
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
; dpb_w -- DE := the word at offset E of the selected drive's DPB: the disk's layout, which a mount fills in there (dpb_mnt).
; BC and HL are kept. Out: Cy = 0. Trashes A.
dpb_w:
                push    hl
                push    de
                call    dpb_ptr
                pop     de
                ld      d, 0
                add     hl, de
                ld      e, (hl)
                inc     hl
                ld      d, (hl)
                pop     hl
                ret
; img_both -- img_flush, and then the other drive's FAT when that one waits too (cur_set; with more than two drives it never does).
; The selected drive is that one afterwards. Trashes what img_flush does.
img_both:
                ld      hl, (DBUF_DRV)      ; H = DBUF_HELD: a held sector's drive first, so that one question for its disk will do
                dec     h
                ld      a, l
                call    z, dsel_a
                call    img_flush
                ld      a, (DRVCNT)
                dec     a
                ret     z                   ; one drive: IMG_STB's place is the program's
                ld      a, (IMG_ST)
                ld      hl, IMG_STB
                or      (hl)
                ld      a, (DSK_CURDRV)
                ret     p
                xor     1
                call    dsel_a
                jr      img_fl2
; img_flush -- the FAT write-back, as the CF-3300. When the current drive's image is dirty (img_st): for
; each FAT copy k < NUMFATS, its SECPERFAT sectors written from the image to FATSTART +
; k * SECPERFAT, then bit 7 cleared. Read back only with VERIFY on, and then by DSKIO itself, each copy after it
; (`W2 W3 W4 R2 R3 R4 W5 W6 W7 R5 R6 R7`), as on both references (evidence/AE_fatdest.out, a 720 KB COPY;
; evidence/AE_verifydefault.out). Clean: nothing at all, A / F only.
; A failure -- the write or VERIFY's read-back -- returns Cy = 1 with A / DISKOP_ERR the code
; (dc_result; under MSX-DOS bdos_dskio has run DISKVE's handler first). Bit 7 is cleared BEFORE the
; write, as the CF-3300: once its FAT write has been tried, whatever the answer, nothing is pending --
; after an Abort its $50A9 writes nothing (evidence/AE_wpabort_after.out, AE_wpover.out). The failed
; transfer has cleared bit 0 too, so the next mount reads the disk's FAT, as the CF-3300 does.
;   out: Cy = 0 clean / written, Cy = 1 failed. Trashes AF, BC, DE, HL.
img_flush:
                call    dbuf_out            ; the held WRSEQ sector first (DSKRST reaches here)
img_fl2:                                    ; a drive change leaves that one where it is (cur_set)
                call    img_st              ; Cy = bit 7, dirty
                res     7, (hl)             ; clean before the write
                ret     nc                  ; clean: nothing to write (Cy = 0)
                inc     hl                  ; HL = the image, kept by dpb_w
                ld      e, DPB_FATSIZ
                call    dpb_w
                ld      b, e                ; B = sectors per copy (1..3)
                ld      e, DPB_FATCNT
                call    dpb_w
                ld      c, e                ; C = copies to write
                ld      e, DPB_FIRFAT
                call    dpb_w               ; DE = copy 0's first sector
                ; One DSKIO call for a copy: single sectors come too late for the next one on the track and cost a turn of
                ; the disk each.
iw_copy:
                push    bc
                push    de
                push    hl
                scf                         ; write; C is no media ID: the one in the drive's DPB
                call    dskio_calslt        ; B sectors from HL to sector DE
                pop     hl
                pop     de
                pop     bc
                ret     c
                ld      a, e
                add     a, b                ; DE = the same sector of the next copy (both copies lie in the first 256 sectors)
                ld      e, a
                dec     c
                jr      nz, iw_copy
                ret                         ; Cy = 0, the `add`'s
; mnt_if -- the mount test of FCLOSE, SEQWRITE, WRBLK and k47b2_at. Drive A: mount when its image is not valid
; (IMG_ST bit 0) -- so a swap, FORMAT, WRABS, DSKO$, an outside write or a failed transfer between two RDBLK /
; WRBLK calls costs a mount (which then loads in full) instead of a write-back from a FAT image that is not the
; disk's; a failed mount clears the bit too. Drive B: mount only after a failed mount (DIR_LAST = $FF): the
; CF-3300 reads no FAT for an RDBLK on B after a swap away and back (evidence/RDBLKB_cf.out). Within the window
; fat_mount's own skip (mnt_keep) still reads nothing. Past 2 s with a valid image: no mount (the CF's media
; check there is not modelled).
;   out  Cy = 1 the mount failed (fat_mount's); Cy = 0 mounted or kept. Trashes what fat_mount does.
mnt_if:
                ld      a, (DSK_CURDRV)
                or      a
                ld      a, (DIR_LAST)
                jr      nz, mi_b            ; B: kept unless the last mount failed
                ld      a, (IMG_ST)
                and     1
                dec     a                   ; A: $FF when its image is not valid
mi_b:
                inc     a
                ret     nz                  ; kept (Cy = 0)
                jp      fat_mount
; dbuf_chk / dbuf_flush / wrseq_flush -- a BDOS WRSEQ's sector is held in FAT_DBUF ($ED95) --
; DBUF_HELD / DBUF_TAG name it -- and written when a write leaves it, at FCLOSE, DSKRST (img_flush), a WRBLK
; of that whole sector (wh_pre drops it), or when a read needs FAT_DBUF for another sector. WRBLK holds
; its part-written sectors and WRRND its record's sector the same way. As the CF-3300
; (evidence/AE_wpfile_*.out): one data buffer for all files; directory work and RDABS leave it.
; dbuf_chk -- read_sector_nh's first act. In DE = the sector, HL = the destination (kept). A read into FAT_DBUF
; (high byte $ED: no other destination has it -- LOAD's in-place reads end below $E595, FAT_MBUF is $EB95) of
; the held sector is served from the buffer (read_sector_nh returns at once, A = 0, Cy = 0); of another sector,
; the held one is written first.
dbuf_chk:
                ld      a, h
                cp      high FAT_DBUF
                ret     nz
                push    hl
                ld      a, (DBUF_HELD)
                or      a
                jr      z, dck_go           ; nothing held
                ld      hl, (DBUF_TAG)
                sbc     hl, de
                jp      nz, dck_wr          ; another sector: written first
                pop     hl
                pop     af                  ; read_sector_nh's return: the buffer holds it already
                xor     a                   ; A = 0, Cy = 0: DSKIO's success
                ret
; dbuf_flush -- write the held sector, if any, to its own drive, and come back to this one. Cy = it failed: DBUF_HELD is 2 then, the buffer still holds the sector but nothing is owed, so a
; program that tries again (RESUME) finds its earlier records there, as on the references. Otherwise DBUF_HELD := 0. Keeps DE, HL; clobbers AF, BC.
; Evidence: evidence/diskout_probe.out.
dbuf_flush:
                push    hl
                push    de
                push    bc                  ; WRBLK's loop keeps its chunk in BC across it
                ld      hl, DBUF_HELD
                or      a                   ; Cy = 0
                dec     (hl)
                jr      nz, dbf_none
                ld      (hl), 2             ; before the write, which may not come back (DISKVE)
                ld      a, (DSK_CURDRV)
                push    af
                dec     hl                  ; (DBUF_DRV)
                ld      a, (hl)             ; its own drive, and the swap prompt when that one's diskette is not in
                call    dsel_a
                ld      de, (DBUF_TAG)
                res     7, d                ; (img_drop's mark)
                ld      hl, FAT_DBUF
                call    write_sector
                pop     bc
                push    af
                ld      a, b
                call    dsel_a              ; and back
                pop     af
dbf_none:
                call    nc, dbuf_drop
dbf_out:
                pop     bc
                pop     de
dck_go:
                pop     hl
                ret
; --- hk_errp: the disk error texts 60..71, on any BASIC (oracle: evidence/AE_errtexts_vg.out) ---
; Contract and texts: disk/docs/hooks/H.ERRP.md. The text goes into the end of BASIC's line buffer, where the
; originals have it, and BASIC prints it: E = 1, HL at the 0 in front of it (BASIC skips E strings first).
; The prefix is chosen by range, the suffix is the (code - 60)-th 0-terminated string of dke_txt.
; Evidence: disk/docs/hooks/H.ERRP.md.
hk_errp:
                ld      a, e
                sub     60
                cp      12
                ret     nc                  ; not 60..71: BASIC prints its own
                inc     a
                ld      b, a                ; 1..12
                ld      de, BUF + $A6
                xor     a
                ld      (de), a
                inc     de
                ld      a, b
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
                call    hke_cp              ; the prefix (66 / 68..70: "Disk ")
hke_txt:
                ld      hl, dke_txt
                jr      hke_skip
; boot_call0 -- step 5: enters the boot sector's code at $C01E with Cy = 0 ("custom boot"); boot_callc with the
; caller's Cy. Under the DOS_TRY mark, so a boot loader that falls back to $4022 asks the date as the references do.
; It is jumped to: its return goes to our caller, as the stack's place asks (init.asm), which calls boot_back when no
; system was loaded: the mark cleared, the BIOS back in page 0.
; Evidence: evidence/diskcorpus_rerun2.out.
boot_call0:
                xor     a               ; A = 0, Cy = 0 -> step-5 "custom boot" call
boot_callc:
                ld      hl, DOS_TRY
                ld      (BASENT_REQ), hl
                ld      de, $F368       ; DE / HL as the CF-3300 hands them
                ld      hl, $F323       ; to the boot code at both steps
                jp      BOOT_ENTRY
hke_skp1:
                ld      a, (hl)
                inc     hl
                or      a
                jr      nz, hke_skp1
hke_skip:
                djnz    hke_skp1            ; past B - 1 strings: HL = the code's suffix
hke_last:
                call    hke_cp              ; the suffix; A = 0
                ld      (de), a
                ld      hl, BUF + $A6
                ld      e, 1                ; E = 0 hangs MS-BASIC
                ; Evidence: evidence/AE_errphl.out, evidence/AE_errpe_ref.out, evidence/AE_openkill_ref.out.
                ret
