; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
; Part of zerobas-disk, included by disk.asm in layout order (build with `pasmo -I disk`).
; KILL, NAME, COPY, FILES and the AUTOEXEC.BAS probe.
; CLEAN-ROOM: every constant, address and algorithm here traces to a public source
; or a black-box oracle probe; nothing is derived from disassembly. See zerobas's disk/PROVENANCE.md.


hkn_noas:
                ; With no `AS` the CF-3300 looks the old name up first: missing is 53, present is 2.
; hk_srcfind is that lookup, shared with COPY's no-TO path.
; Evidence: evidence/noasto_run.out.
                ld      hl,DISK_FCB_NAME
                call    hk_srcfind
                jr      c,hkn_done          ; A = 2 (I/O) or 0 (missing -> 53)
                jp      hsy_syn             ; no `AS` -> Syntax error

; --- hk_copy: COPY's body, both halves, in the disk ROM (MSX2 TH hook; disk/docs/hooks/H.COPY.md) ---
;
;   in   TEMP2 = the statement cursor, just past the COPY token
;   out  A = the disposition, decoded by hkn_done; CF = 1 (claimed)
;
; Dispositions are KILL's 0/1/2 plus 3 = ERR 5. A missing `TO` folds into 3: the CF-3300
; parses the one-argument form and refuses it with ERR 5, not ERR 2 (evidence/AE_copynoto.out).
;
; Two names, one place to parse them: the source stays at DISK_FCB_NAME and the destination ends up at COPY_DST,
; as on the references (evidence/diskbasic_cells_ref.out).
hk_copy:
                call    hk_patarg           ; the source; HL past it
                call    hkn_closed          ; an open source is 64, before `TO` and the destination are read
                push    hl                  ; hkn_done's slot (the cursor after the destination goes in)
                call    skip_sp             ; skip blanks before `TO`
hkc_to:
                cp      TO_TOKEN
                jr      nz,hkc_noto         ; no `TO`: ERR 5 at the statement's end, else ERR 2
                inc     hl
                ld      de,COPY_DST
                call    nm_swap             ; the source out of the way
                call    hk_patarg           ; destination name -> DISK_FCB_NAME (may raise); HL past it
                ex      (sp),hl             ; the slot := the cursor
                ld      de,COPY_DST
                call    nm_swap             ; the source back, the destination at COPY_DST
                ; An open destination is 64 as well. No disk is read for this, so a machine with one drive does
; not ask for a diskette first (evidence/copydrive_probe.py).
                ld      de,COPY_DST+1
                call    hoc_name
                jr      c,hkn_open
                pop     hl
                call    at_end              ; anything more: nothing is copied, as KILL
                jp      nz, stmt_ret
                push    hl
                call    hkc_body            ; A = 0/1/2/3
                jr      hkc_done
hkc_noto:
                ; With no `TO` and the statement ended (`:`, the line's end, a `'` comment) the CF-3300 refuses
                ; with 5, but only if the source exists: a missing one is 53. Anything else after the source is
                ; Syntax error, the source not looked up (the CF-3300 and the NMS 1200,
                ; evidence/AE_copynoto.out).
                call    hkd_end
                ld      hl,DISK_FCB_NAME
                call    hk_srcfind          ; shared with NAME's no-AS
                jr      c,hkc_done          ; A = 2 (I/O) or 0 (missing -> 53)
hkc_ref:
                ld      a,3                 ; refused -> ERR 5
hkc_done:
                ; hkc_body returns its disposition in A rather than storing it (see hkn_done).
                                            ; 0 / 1 / 2 / 3
hkn_done:
                ; The end of KILL, NAME and COPY. A = 1 done: the statement's end (stmt_ret);
                ; 0 -> 53 File not found; 2 -> the code pending in DISKOP_ERR; 3 -> 5 Illegal
                ; function call, raised through ERROR. The text cursor is the slot on the stack.
                pop     hl
                dec     a
                jp      z, stmt_ret         ; 1
                cp      3 - 1
                ld      a, 5                ; 3: Illegal function call
                jr      z, hnd_raise
                call    derr                ; a disk error pending, also of the search that did not find the name
                jr      nz, hnd_raise
                ld      a, 53               ; File not found
hnd_raise:
; hk_err_exit: an error from a hook handler under any BASIC, A = the code: E := it, then CALBAS into
; ERROR ($406F, MS-BASIC's published entry), measured. ERROR resets the stack, so the frames above are let go.
; evidence/AE_fbkill_err.out, AE_fbkill_err_zb.out.
hk_err_exit:
                ld      e, a
                ld      ix, $406F
                jp      $0159               ; CALBAS
af_name:        db      "AUTOEXECBAS"



; --- hk_files: FILES and LFILES, in the disk ROM (MSX2 TH hook; disk/docs/hooks/H.FILE.md) ---
;
; MS-BASIC's statement hook on any BASIC: HL = the text past the token; A = 1 for LFILES, else CHRGTR's byte.
;
;   in   HL = the statement cursor, just past the FILES/LFILES token
;
; BASIC's LFILES puts PRTFLG at 1 before the hook, as LPRINT does; the names go through OUTDO, which reads it, on every BASIC.
;
;   out  A = 0 nothing matched / 1 ok / 2 mount or DSKIO error, decoded by hkn_done
hk_files:
                ; Evidence: evidence/AE_fbfiles_entry.out, evidence/diskbasic_bin_ref.out.
                ei                          ; the hook arrives DI (CALSLT)
                call    ms_node             ; A = 0
                ld      (DISK_FCB_NAME-1),a ; the default drive (A:)
                call    skip_sp             ; skip blanks before the filespec
                or      a
                jr      z,hkf_all           ; end of statement -> whole directory
                cp      COLON
                jr      z,hkf_all           ; `FILES:...` -> ditto
                call    hk_patarg           ; HL = the text past the pattern
                jr      hkf_run
ga_fail:
                call     clr_f306   ; as the success path (A = 0 already forces free_bytes = 0)
                ld      d, a                     ; DE = HL = 0 from clr_f306's A = 0
                ld      e, a
                ld      h, a
                ld      l, a
ga_bc:
                ld      bc, $0200                ; BC := bytes/sector
                or      a                        ; Cy = 0 (A = 0 on the failure path)
                ret

hkf_all:
                call    fcb_all
                call    fb_keep
hkf_run:
                push    hl                  ; hkn_done's slot: the cursor

; --- the directory search and the 8.3 emit (disk/docs/hooks/H.FILE.md) ---
;
; Interrupts: the hook is entered with them off and nothing here turns them on; read_sector is
; a plain local `call dskio`.
; Clean-room: own code; the FILES / LFILES measurements on the CF-3300 (oracle): disk/docs/hooks/H.FILE.md,
; Evidence.
; Evidence: evidence/filesei_probe.py@75c35e018.
                ; The search is the kernel's SFIRST / SNEXT, as the CF-3300's FILES (evidence/AE_basdup.out): the
                ; volume label, hidden and system files are not found, and a device name is (FILES "CON" lists
                ; CON on both references; evidence/AE_filesdev.out). The search FCB is the parse's name block
                ; (its drive byte is not read under BASIC); the DTA it fills (33 B) is FND_FCB, as there, and
                ; the DTA pointer is put back after.
                call    dc_ok               ; a failed read leaves its code; the end of the root none
                call    dta_push                   ; [DTA]
                                            ; where the found entry lands
                ld      de,DISK_FCB_NAME-1
                call    sfirst_body
                or      a
                push    af                  ; [0 = found]
                jr      nz,hfb_end
                ; The screen's listing starts on a fresh row: after `PRINT "AB";` the CF-3300 puts the first name
                ; under AB, not beside it. The printer's gets that new line too, whatever its own head says.
                ; Evidence: probes/disk/disk_probe_filesnl.py, probes/basic/answers/lfilesrow.
                ld      a,(TTYPOS)
                or      a
                call    nz,df_crlf          ; mid-row -> a new line first
hfb_lp:
                ld      hl,FND_FCB+1        ; the found name
                call    df_emit
                ld      de,DISK_FCB_NAME-1
                call    snext_body
                or      a
                jr      z,hfb_lp
hfb_end:
                xor     a
                ld      (PRTFLG),a          ; the screen again
                call    derr
                pop     bc                  ; B = 0: at least one name
                pop     hl
                ld      (DOS_DTAPTR),hl     ; the DTA as it was
                ld      a,2                 ; hkn_done raises the pending disk code
                jp      nz,hkc_done
                xor     a                   ; File not found
                cp      b
                jp      nz,hkc_done
                pop     hl
; The end: stmt_ret by way of BASIC's $4AFF (H.FINP), as FILES ends on the references.
                call    bin_fin
                jp      stmt_ret
; df_emit -- print one directory entry's 8.3 name field. HL -> the 32-byte
; directory entry (name at +0..10). Clobbers regs; the entry index lives in RAM
; so the caller re-derives the pointer.
; Behind it on the screen: a blank, or a new line when there is no place for another name and its blank, or nothing in a
; row that is exactly full. On the printer a blank and a new line.
; Evidence: evidence/hooksweep.out, probes/disk/disk_probe_filesnl.py.
df_emit:
                ld      b,8                 ; 8 name chars, raw off the disk
de_name:
                ld      a,(hl)
                rst     $18                 ; keeps HL / DE / BC
                inc     hl
                djnz    de_name
                ld      a,(hl)              ; '.' between name and extension, or a blank when the extension begins with one:
                cp      ' '                 ; `Q` is listed without a dot, the field stays 12 columns wide
                ; Evidence: evidence/filesnoext_run.out, probes/basic/answers/listdot.out.
                jr      z,de_dot
                ld      a,'.'
de_dot:
                rst     $18
                ld      b,3                 ; 3 extension chars
de_ext:
                ld      a,(hl)
                rst     $18
                inc     hl
                djnz    de_ext
                ; NZ: the listing goes to the printer.
                ld      a,(PRTFLG)
                or      a
                jr      nz,de_prt
                ld      a,(TTYPOS)
                or      a
                ret     z
                ld      b,a
                ld      a,(LINLEN)
                sub     b                   ; columns left on this line
                cp      13                  ; need 12 (field) + 1 (its space)
                jr      c,df_crlf
                ld      a,' '
                rst     $18
                ret
de_prt:
                ld      a,' '
                rst     $18
                ; fall through

; df_crlf -- end the current line on the active sink.
df_crlf:
                ld      ix,$7328            ; BASIC's new line (H.CRDO), to the screen, or the printer by PRTFLG
                jp      hkd_calbas
; --- install_hook: write one 5-byte CALLF stub into a hook slot ---
; (MSX2 TH §2) The stub is `RST 30H ; slot byte ; addr-lo ; addr-hi ; RET`, as in all 35 hook
; slots of the CF-3300 (oracle; disk/docs/overview/basic-hooks.md).
; in:  HL = hook address (a RAM cell in $FD9A..$FFE7); DE = target address in THIS ROM; hook_a: A = the slot byte
; out: HL advanced past the stub. A = the slot byte (ibh_lp reloads it).
install_hook:
                ld      a, (HOOK_SLOT)      ; this ROM's slot byte
hook_a:
                ld      (hl), $F7           ; +0: RST 30h (CALLF)
                inc     hl
                ld      (hl), a             ; +1: the slot
                inc     hl
                call    st_de_inc           ; +2 / +3: the target
                ld      (hl), $C9           ; +4: RET
                ret

; wrseq_wr_writeback -- the FCB (IX) after a WRITTEN sequential record (wrseq_body calls this
; only on A=$00; spec-diskbasic-option-closure.md item 5). Fully register-transparent:
; preserves AF/BC/DE/HL so wrseq_body returns bdos_seqwrite's exact registers (the kernel
; mirrors H := B, L := A). Everything comes from this FCB and this call alone, not from a
; counter shared by all FCBs and both directions:
;   +32 CR / +12 EX   := R + 1, R = this FCB's own EX * 128 + CR (fcb_next)
;   +20..23, +24      := fcb_mark_written (BDOSX8)
;   +16..19           the size, set by swr_grow when the record ended past it
;   +26/27            set by bsw_first on the first record
;   +28/29, +30/31    := FAT_CURCLUS, the cluster just written, and ITS index in the chain:
;                        WRBLK_CURSEC = n, the sector swr_pos placed the record in, through
;                        wfk_cache (spc_div(n)), so a later RDBLK / WRBLK walks from the
;                        right base through ci_cache.
wrseq_wr_writeback:
                push    af
                push    bc
                push    de
                push    hl
                call    fcb_next            ; CR / EX := R + 1
                call    fcb_mark_written    ; +20..23 date/time, +24's 40h cleared (BDOSX8)
                call    wfk_cache           ; +28/29 := it, +30/31 := spc_div(WRBLK_CURSEC)
                jp      pop_all             ; (disk/driver.asm)
; clk_get -- H, L, D := the clock chip's three numbers at register C and below: year - 1980, month, day from
; CLK_YEAR; hour, minute, second from CLK_HOUR. 0, 0, 0 without a chip. The clock stands still meanwhile, as on the
; references, so no digit moves between two reads. Out: A = 0; trashes BC. clk_hms: the hour, the minute and the second.
clk_hms:                                    ; the time
                ld      c, CLK_HOUR
clk_get:
                ld      hl, 0
                ld      d, l
                ld      a, (CLK_FOUND)
                or      a
                ret     z
                xor     a
                call    clk_mode
                call    clk_rd2
                ld      h, a
                call    clk_rd2
                ld      l, a
                call    clk_rd2
                ld      d, a
clk_run:                                    ; the clock runs again, its time in view; A = 0
                ld      a, 8
clk_go:
                call    clk_mode
                xor     a
                ret
; clk_find -- CLK_FOUND := $FF when the clock chip answers, 0 when not: a register of its free RAM (block 2) keeps
; what is written to it. The register gets its own value back.
; CLEAN-ROOM: the chip's published register map (MSX2 Technical Handbook, clock-IC) and the flag cell's value on five
; disk ROMs, read as RAM.
clk_find:
                ld      a, $0A
                call    clk_go              ; block 2
                out     (CLK_REG), a
                in      a, (CLK_DATA)
                ld      b, a
                cpl
                out     (CLK_DATA), a
                in      a, (CLK_DATA)
                xor     b
                and     $0F                 ; $0F: all four bits turned over
                ld      c, a
                ld      a, b
                out     (CLK_DATA), a
                ld      a, c
                add     a, $F1
                sbc     a, a
                ld      (CLK_FOUND), a
                jr      clk_run
; bsv_chk -- BSAVE's range check, before the file is made: an end below the start, or a RAM save that starts
; below $8000 (a ,S save of VRAM may start anywhere), is Illegal function call, as the CF-3300 and the NMS 1200
; answer (evidence/AE_namescout.out). Returns when the range is good.
bsv_chk:
                ld      a,c
                call    bin_len
                jr      c,bsc_x             ; end < start
                jr      nz,bsc_x            ; ,S (Cy = 0)
                ld      a,d
                cp      $80
bsc_x:
                ret     nc
                jp      fc_if_cy            ; Illegal function call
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
                call    fmt_trks
                ret     c
                ; the system area: zeroed, the boot sector, both FATs' first bytes
                call    fmt_buf
                push    hl
                ld      a, b                ; B = 0
                ld      bc, FMT_SYS - 1
                call    fill
                pop     de
                push    de                  ; DE = the sector (fmt_buf's HL = IX + FMT_BUF)
                ld      hl, fmt_boot
                ld      bc, FMT_BOOTLEN
                ldir                        ; sector 0: the template
                pop     hl
                ld      a, (ix+0)
                ld      c, a
                add     a, '1'
                ld      (ix+FMT_BUF+8), a   ; "MSX_0N", N = the choice (fmt_boot + 8)
                ld      a, c
                and     1
                inc     a
                ld      (ix+FMT_BUF+26), a  ; heads: 1, 2, 1, 2
                ld      a, c
                sub     2
                jr      nc, fs_med
                add     a, 6                ; the media's index: 4 $FC, 5 $FD, 0 $F8, 1 $F9
fs_med:
                push    hl
                ld      de, 11
                add     hl, de
                ; the BPB fields of format A, 0 to 7, at HL (the boot sector's +11 .. +23). Trashes AF, BC, DE, HL.
                call    fmd_ent
                call    fmd_02c             ; +11 $0200 bytes per sector, +13 sectors per cluster
                ld      (hl), 1
                inc     hl                  ; +14 reserved sectors, 1
                call    fmd_02c             ; +15 0 (its high byte), +16 FATs 2, +17 root entries
                ld      (hl), 0
                inc     hl                  ; +18 root entries' high byte
                call    fmd_copy
                call    fmd_copy            ; +19 total sectors
                ld      a, c
                add     a, $F8
                ld      (hl), a             ; +21 the media ID
                inc     hl
                call    fmd_copy            ; +22 sectors per FAT
                ld      (hl), 0             ; +23
                pop     hl
                inc     h
                inc     h                   ; sector 1: FAT 1
                ld      b, 2
fs_fat:
                ld      a, (ix+FMT_BUF+21)
                ld      (hl), a             ; the media ID
                inc     hl
                ld      (hl), $FF
                inc     hl
                ld      (hl), $FF
                dec     hl
                dec     hl
                ld      a, (ix+FMT_BUF+22)
                add     a, a
                add     a, h
                ld      h, a                ; + the FAT's size: FAT 2
                djnz    fs_fat
                call    fmt_buf
                ld      b, FMT_SYS / 512    ; 14 sectors on every choice, as the CF-3300 zeroes logical 0..13
                                            ; (the largest system area) even where data starts at 9 or 12
                                            ; (measured, all four choices)
                                            ; Evidence: evidence/fmtfill_ref.out.
                ld      c, (ix+FMT_BUF+21)  ; the media ID: DSKIO seats the sectors by it
                xor     a
                ld      d, a
                ld      e, a                ; DE = 0
                scf
                jp      dskio               ; A = B = 0, Cy = 0 once written


; seldsk_set: BDOS $0E SELDSK: E = the drive (0 A:, 1 B:) -> A = the logical-drive count (DRVCNT, $F347). The drive is stored in
; $F247 (CURDRV_CELL) as on the CF-3300 (measured), so CURDRV answers it. An E past the count leaves $F247
; alone (not measured on the reference). Every register but A / F kept.
; Evidence: evidence/XB_stock.out.
seldsk_set:
                ld      a, (DRVCNT)
                cp      e
                ret     c
                ret     z               ; E >= the count: not a drive
                push    af
                ld      a, e
                ld      (CURDRV_CELL), a
                pop     af
                ret
; Evidence: probes/disk/dskchg.asm, probes/disk/rndfcb.asm, evidence/bisect_A_inpquote.out,
;   evidence/diskngram.py@75c35e018, evidence/dskchg_stock2.out, evidence/rndfcb_stock.out.

