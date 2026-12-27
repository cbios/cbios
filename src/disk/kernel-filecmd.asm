; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
; Part of zerobas-disk, included by disk.asm in layout order (build with `pasmo -I disk`).
; KILL, NAME, COPY, FILES and the AUTOEXEC.BAS probe.
; CLEAN-ROOM: every constant, address and algorithm here traces to a public source
; or a black-box oracle probe; nothing is derived from disassembly. See zerobas's disk/PROVENANCE.md.

; --- hk_kill: KILL's body, run in the disk ROM (disk/docs/hooks/H.KILL.md) ---
; Main's ex_kill hands the cursor over and decodes the status; the body is here.
;
;   in   TEMP2 = the statement cursor, just past the KILL token
;   out  A = the disposition, decoded by hkn_done; TEMP2 = the resume cursor;
;        CF = 1 (claimed), which is what chan_gate tests
;
; No `ei`: measured on a real disk, KILL advances TIME the same with and without one; the verb
; takes ~33 ms and BASIC enables interrupts itself.
; Evidence: evidence/xslot_kill_ei.py.
hk_kill:
                ; MS-BASIC's statement hook on any BASIC: HL = the text past KILL. fb_fname parses the
                ; name (may raise 13 / 56 / 62); hkn_done ends the statement.
                call    fb_fname            ; DISK_FCB_NAME; HL = the text past the name
                call    hkd_end             ; anything more: nothing is deleted
                push    hl                  ; hkn_done's slot: the cursor
                ; The delete is the kernel's FDEL, as the CF-3300's KILL (evidence/AE_basdup.out). The mount
                ; first keeps a disk-offline KILL answering `Disk offline`: FDEL answers a failed mount as no match.
                call    fat_mount
                jp      c,hkn_io            ; mount / DSKIO error: main raises it
                ; An open file is refused before anything is deleted: 64 `File still open`, for a file open for
; output or input, live or saved channel, and through a wildcard (CF-3300). Returned as DISKOP_ERR + status 2.
                call    hkk_open_check      ; CF=1: an open file matches the pattern
                jr      c,hkn_open          ; File still open: NAME's arm
                ld      de,DISK_FCB_NAME-1  ; the drive byte, then the name: all FDEL reads
                call    fdel_body           ; every match: A = 0 deleted, $FF none, 2 an I/O error
                inc     a                   ; -> 1 / 0 / 3
                jr      hkn_fcb

; --- hk_name: NAME's body, run in the disk ROM (MSX2 TH hook; disk/docs/hooks/H.NAME.md) ---
;
;   in   TEMP2 = the statement cursor, just past the NAME token
;   out  A = the disposition, decoded by hkn_done; CF = 1 (claimed)
;
; NAME's outcomes are KILL's three (0 not found, 1 done, 2 mount / I-O), decoded by hkn_done;
; the missing `AS` is Syntax error.
;
; `AS` is read straight from the program text (RAM, always mapped), so no call-back.
hk_name:
                call    fb_fname            ; the old name; HL past it
                push    hl                  ; hkn_done's slot (the new name's start goes in at AS)
                call    skip_as             ; `AS`, blanks before it skipped
                jr      nz,hkn_noas
                ex      (sp),hl             ; the new name's text starts here: into the slot
                ; An open old file is 64 and outranks the new name's 65 (CF-3300). The open check reads only the
; channel rows' FCB names, so its order against the find does not matter.
                call    fat_mount
                jr      c,hkn_io            ; no disk / bad BPB
                call    hkk_open_check      ; CF=1: the old name is open
                jr      c,hkn_open
                call    ff_name             ; locate the old file: FWR_DIRSEC / DIROFF
                jp      c,hkn_nf
                ; The rename is the kernel's FREN, as the CF-3300's NAME enters SFIRST and then FREN
                ; (evidence/AE_basdup.out). Its FCB is built on the stack: +0 the old name's drive,
                ; +1 the old name, +17 the new one, both upper case as the entries are.
                pop     bc                  ; BC = the new name's text
                ld      hl,-28
                add     hl,sp
                ld      sp,hl               ; [FCB]
                ex      de,hl               ; DE = the FCB
                push    bc                  ; [text][FCB]
                ld      hl,DK_FCB_DRV
                ld      a,(hl)
                ld      (de),a              ; +0
                inc     de
                inc     hl
                call    cpy_up11            ; +1..11 the old name
                pop     hl                  ; the new name's text
                call    fb_fname            ; -> DISK_FCB_NAME (may raise); HL past it
                push    hl                  ; [cursor][FCB]
                ld      hl,2+17
                add     hl,sp
                ex      de,hl
                ld      hl,DISK_FCB_NAME
                call    cpy_up11            ; +17..27 the new name
                ld      hl,2
                add     hl,sp
                ld      a,(DK_FCB_DRV)      ; the new name's drive: none typed (0), or the old one's
                or      a
                jr      z,hkn_same
                ld      c,(hl)
                call    same_drv
                ld      a,71                ; Rename across disk
                jp      nz,hnd_raise
hkn_same:
                ex      de,hl               ; DE = the FCB
                call    fren_wild           ; A 0 renamed; $FF Cy none, $FF NC the new name exists; 2 I/O
                ld      b,a
                sbc     a,a
                ld      c,a                 ; C = $FF: Cy
                pop     de                  ; the cursor
                ld      hl,28
                add     hl,sp
                ld      sp,hl               ; the FCB let go
                push    de                  ; hkn_done's slot
                inc     b
                ld      a,b                 ; 1 renamed, 3 an I/O error, 0 $FF
                jr      nz,hkn_fcb
                ; A new name that already exists is 65 `File already exists` (CF-3300).
                ; Evidence: evidence/t6enum_b8_zb.out.
                inc     c
                jr      nz,hkn_exists
                                            ; A = 0: none renamed (a hidden file FREN skips): File not found
hkn_fcb:                                    ; A = FDEL's / FREN's answer + 1
                cp      3
                jr      nz,hkn_done
                jr      hkn_io
hkn_open:                                   ; shared by KILL's and COPY's open arms
                ld      a,64                ; `File still open`
                db      $01                 ; ld bc,nn: skips the next load (BC is dead to hk_err_exit)
hkn_exists:
                ld      a,65                ; `File already exists`
                ld      (DISKOP_ERR),a      ; main raises it on status 2 (hkn_io)
hkn_io:
                ld      a,2                 ; mount / I-O -> the mapped disk code
                jr      hkn_done
hkn_noas:
                ; With no `AS` the CF-3300 looks the old name up first: missing is 53, present is 2.
; hk_srcfind is that lookup, shared with COPY's no-TO path.
; Evidence: evidence/noasto_run.out.
                ld      hl,DISK_FCB_NAME
                call    hk_srcfind
                jr      c,hkn_done          ; A = 2 (I/O) or 0 (missing -> 53)
                jp      hkd_syn             ; no `AS` -> Syntax error

; --- hk_copy: COPY's body, both halves, in the disk ROM (MSX2 TH hook; disk/docs/hooks/H.COPY.md) ---
;
;   in   TEMP2 = the statement cursor, just past the COPY token
;   out  A = the disposition, decoded by hkn_done; CF = 1 (claimed)
;
; Dispositions are KILL's 0/1/2 plus 3 = ERR 5. A missing `TO` folds into 3: the CF-3300
; parses the one-argument form and refuses it with ERR 5, not ERR 2 (evidence/AE_copynoto.out).
;
; The one 8.3 buffer is reused, so the source is stashed first: DISK_FCB_NAME moves into
; COPY_SRC so the destination can overwrite it. The other order copies a file onto itself.
hk_copy:
                call    hk_patarg           ; the source; HL past it
                push    hl                  ; hkn_done's slot (the cursor after the destination goes in)
                ld      hl,DK_FCB_DRV       ; stash the source: its drive, then its name
                ld      de,COPY_SRCDRV      ; owned by COPY alone
                ld      bc,12
                ldir
                ex      (sp),hl             ; HL = the text past the source (the slot: stale until TO)
                call    skip_sp             ; skip blanks before `TO`
hkc_to:
                cp      TO_TOKEN
                jr      nz,hkc_noto         ; no `TO`: ERR 5 at the statement's end, else ERR 2
                inc     hl
                call    hk_patarg           ; destination name -> DISK_FCB_NAME (may raise); HL past it
                ex      (sp),hl             ; the slot := the cursor
                ; An open source or destination is 64 (CF-3300). DISK_FCB_NAME holds the destination and COPY_SRC
; the source; hoc_name takes the source's pattern at DE. No disk is read for this, so a machine with one drive does
; not ask for a diskette first (evidence/copydrive_probe.py).
                call    hkk_open_check      ; the destination
                jr      c,hkn_open          ; `File still open`: NAME's arm
                ld      de,COPY_SRC
                call    hoc_name            ; the source
                jr      c,hkn_open
                pop     hl
                push    hl
                call    hkd_end             ; anything more: nothing is copied
                call    hkc_body            ; A = 0/1/2/3
                jr      hkc_done
hkc_noto:
                ; With no `TO` and the statement ended (`:`, the line's end, a `'` comment) the CF-3300 refuses
                ; with 5, but only if the source exists: a missing one is 53. Anything else after the source is
                ; Syntax error, the source not looked up (the CF-3300 and the NMS 1200,
                ; evidence/AE_copynoto.out).
                call    hkd_end
                ld      hl,COPY_SRC
                call    hk_srcfind          ; shared with NAME's no-AS
                jr      c,hkc_done          ; A = 2 (I/O) or 0 (missing -> 53)
hkc_ref:
                ld      a,3                 ; refused -> ERR 5
hkc_done:
                ; hkc_body returns its disposition in A rather than storing it (see hkn_done).
                                            ; 0 / 1 / 2 / 3
hkn_done:
                ; The end of KILL, NAME and COPY. A = 1 done: the next statement (fb_stmt_end);
                ; 0 -> 53 File not found; 2 -> the code pending in DISKOP_ERR; 3 -> 5 Illegal
                ; function call, raised through ERROR. The text cursor is the slot on the stack.
                pop     hl
                dec     a
                jp      z, fb_stmt_end      ; 1
                ld      b, a                ; 0 / 2 / 3 -> -1 / 1 / 2
                ld      a, 53
                inc     b
                jr      z, hnd_raise        ; 0: File not found
                ld      a, (DISKOP_ERR)
                dec     b
                dec     b
                jr      z, hnd_raise        ; 2: the pending disk code
                ld      a, 5                ; 3: Illegal function call
hnd_raise:
; hk_err_exit: an error from a hook handler under any BASIC, A = the code: E := it, then CALBAS into
; ERROR ($406F, MS-BASIC's published entry), measured. ERROR resets the stack, so the frames above are let go.
; evidence/AE_fbkill_err.out, AE_fbkill_err_zb.out.
hk_err_exit:
                ld      e, a
                ld      ix, $406F
                jp      $0159               ; CALBAS



; auto_find -- is there an AUTOEXEC.BAS? CF = 1: no disk, a bad BPB, or not found;
; CF = 0: found (FAT_FILESIZE holds its size). Shared with boot_date (fat.asm), which asks
; no date when the file is there, whatever its size.
auto_find:
                ld      hl,ho_tpl + 5       ; "AUTOEXEC.BAS", 0 in the hand-over's line (disk/kernel-errtext.asm)
                call    fb_83               ; -> DISK_FCB_NAME
                ld      hl,DISK_FCB_NAME
; hk_srcfind -- mount, then look the 8.3 name at HL up. NAME's no-AS and COPY's no-TO paths need it:
; the CF-3300 looks the source up before refusing the missing connective.
;   out: CF=0 found; CF=1 with A = 2 (mount failed -> I/O) or 0 (missing -> 53)
hk_srcfind:
                ei                          ; as hk_ochk (disk/driver.asm): the mount's reads are
                                            ; masked otherwise
                push    hl
                call    fat_mount
                pop     hl
                ld      a,2                 ; (flags kept) mount failure -> I/O
                ret     c
                call    fat_find
                ld      a,0                 ; (flags kept) 0 = not found -> 53
                ret



; --- hk_files: FILES and LFILES, in the disk ROM (MSX2 TH hook; disk/docs/hooks/H.FILE.md) ---
;
; MS-BASIC's statement hook on any BASIC: HL = the text past the token; A = 1 for LFILES, else CHRGTR's byte.
;
;   in   HL = the statement cursor, just past the FILES/LFILES token
;
; The selector rides the stack across the evaluator: the filespec is a string expression, and
; `FILES INPUT$(5,#1)` reads a file before the listing starts. An abort inside the evaluator
; cannot leak the pushed word: raise_error resets SP from SAVSTK. The selector and the result
; live in the disk ROM's own cells (FILES_OP, FILES_HIT), never in a system variable the host
; owns.
;
;   out  A = FILES_HIT 0/1/2, decoded by hkn_done; CF = 1 (claimed)
hk_files:
                ; Evidence: evidence/AE_fbfiles_entry.out.
                ei                          ; the hook arrives DI (CALSLT)
                dec     a                   ; DISKOP_SEL_LFILES (0), or DISKOP_SEL_FILES (any other value)
                push    af                  ; the selector, across the evaluator
                xor     a
                ld      (DK_FCB_DRV),a      ; the default drive (A:) and every file, until a name is typed
                call    fcb_all
                call    skip_sp             ; skip blanks before the filespec
hkf_chk:
                or      a
                jr      z,hkf_run           ; end of statement -> whole directory
                cp      COLON
                jr      z,hkf_run           ; `FILES:...` -> ditto
                call    hk_patarg           ; HL = the text past the pattern
hkf_run:
                pop     af                  ; the selector, asserted only now
                push    hl                  ; hkn_done's slot: the cursor
                ld      (FILES_OP),a        ; op, sink and layout
                call    hkf_body            ; writes FILES_HIT itself
                ld      a,(FILES_HIT)
                jr      hkc_done            ; (-> hkn_done) 0 none -> 53 / 1 -> the next statement / 2 -> the pending code

; --- hkf_body: the directory search and the 8.3 emit (disk/docs/hooks/H.FILE.md) ---
;
;   in   FILES_OP = DISKOP_SEL_FILES | DISKOP_SEL_LFILES (op AND sink AND
;        layout); DISK_FCB_NAME = the 8.3 pattern
;   out  FILES_HIT = 0 nothing matched / 1 ok / 2 mount or DSKIO error
;
; FILES_HIT is working state here. The end reads it
; back to know whether anything was emitted.
;
; Interrupts: the hook is entered with them off and nothing here turns them on; read_sector is
; a plain local `call dskio`.
; Clean-room: own code; the FILES / LFILES measurements on the CF-3300 (oracle): disk/docs/hooks/H.FILE.md,
; Evidence.
; Evidence: evidence/filesei_probe.py.
hkf_body:
                ; Seed the matched-any flag at "nothing matched": df_first sets it to 1 at the first emit, so a
; listing that emits nothing raises ERR 53 with or without a filespec (the CF-3300 answers
; `File not found` to a bare FILES over an empty volume too).
                ; The search is the kernel's SFIRST / SNEXT, as the CF-3300's FILES (evidence/AE_basdup.out): the
                ; volume label, hidden and system files are not found, and a device name is (FILES "CON" lists
                ; CON on both references; evidence/AE_filesdev.out). The search FCB is the parse's name block
                ; (its drive byte is not read under BASIC); the DTA it fills (33 B) is a frame on the stack, and
                ; the DTA pointer is put back after.
                xor     a
                ld      (FILES_HIT),a       ; nothing matched yet
                ld      (DISKOP_ERR),a      ; a failed read leaves its code; the end of the root none
                ld      hl,(DOS_DTAPTR)
                push    hl                  ; [DTA]
                ld      hl,-33
                add     hl,sp
                ld      sp,hl               ; [found 33][DTA]
                ld      (DOS_DTAPTR),hl     ; the found FCB lands in the frame
                ld      de,DISK_FCB_NAME-1
                call    sfirst_body
hfb_lp:
                or      a
                jr      nz,hfb_end          ; no more
                ld      hl,1
                add     hl,sp               ; HL = the found name (the DTA's +1)
                call    df_first            ; the first entry starts a fresh row
                call    df_emit
                ld      de,DISK_FCB_NAME-1
                call    snext_body
                jr      hfb_lp
hfb_end:
                ld      hl,33
                add     hl,sp
                ld      sp,hl
                pop     hl
                ld      (DOS_DTAPTR),hl     ; the DTA as it was
                call    derr
                jp      nz,hkf_io
                ; The screen form leaves the cursor where the last entry ended (CF-3300, measured); the printer form
; puts the head column back to 0, but only when something was emitted: on no match both machines
; print `File not found`, send nothing, and leave the head parked.
                call    op_lfiles
                ret     nz                  ; screen: leave the cursor put
                ld      a,(FILES_HIT)
                dec     a                   ; 1 = at least one entry emitted
                ret     nz                  ; nothing emitted -> head never moved
                ld      (LPTPOS),a          ; A is 0 here
                ret
; df_emit -- print one directory entry's 8.3 name field. HL -> the 32-byte
; directory entry (name at +0..10). Clobbers regs; the entry index lives in RAM
; so the caller re-derives the pointer.
; The printer form has no separator and no wrap: the wrap decision reads CSRX and LINLEN, the screen
; cursor and width, which would be an unrelated device there.
df_emit:
                call    op_lfiles
                jr      z,de_field
                ld      a,(CSRX)
                dec     a                   ; 0-based column (0 = line start): Z = first
                ; The space is a trailing one shared with the printer, not a separator emitted
                ; The space is a trailing one shared with the printer, not a separator before the next field; the
; two differ only where the cursor comes to rest. df_room's `cp 13` requires field + space to fit,
; which keeps the trailing space off the last column.
                call    nz,df_room          ; mid-line: wrap unless 13 columns are left
de_field:
                ld      b,8                 ; 8 name chars, raw off the disk
de_name:
                ld      a,(hl)
                call    df_out              ; keeps HL / DE / BC
                inc     hl
                djnz    de_name
                push    hl                  ; '.' between name and extension -- or a
                ld      a,(hl)              ; space when the extension is blank: the CF-3300 lists
                inc     hl                  ; `Q` with no dot, the 12-column field kept
                or      (hl)                ; Directory
                ; Evidence: evidence/filesnoext_run.out.
                inc     hl                  ; bytes are printable, so the OR of the three is
                or      (hl)                ; exactly ' ' only when all three are spaces
                cp      ' '
                jr      z,de_dot
                ld      a,'.'
de_dot:
                call    df_out
                pop     hl
                ld      b,3                 ; 3 extension chars
de_ext:
                ld      a,(hl)
                call    df_out
                inc     hl
                djnz    de_ext
                ; The trailing space goes to both sinks; only the CR/LF after it is printer-only.
                ld      a,' '
                call    df_out
                call    op_lfiles
                jr      z,df_crlf           ; the printer: CR/LF after every entry
                ; The screen form ends a full row at once: after a row with no room for another field (3 at WIDTH
; 40, 2 at WIDTH 37) the CF-3300 starts a new line, so a PRINT after FILES begins on its own row; a
; partly filled row leaves the cursor on it. Same `cp 13` as the pre-check.
; Evidence: evidence/filesnl_run.out.
                ld      a,(CSRX)
                dec     a                   ; 0-based column
df_room:                                    ; df_emit's pre-check calls here
                ld      b,a
                ld      a,(LINLEN)
                sub     b                   ; columns left on this line
                cp      13                  ; need 12 (field) + 1 (its space)
                ret     nc                  ; room for another field: stay here
                ; fall through -> CR/LF

; df_crlf -- end the current line on the active sink.
df_crlf:
                ld      a,13
                call    df_out
                ld      a,10
                ; fall through -> df_out (its `ret` is this routine's)

; df_out -- emit the byte in A to the active sink: CHPUT for FILES, LPTOUT for LFILES. Preserves
; HL/DE/BC as main's `pchar` does. A plain `call` reaches both: page 0 holds the main ROM while BASIC
; runs (calbak's `jp CALSLT` ($001C) depends on it). The MSX-DOS side pages the BIOS in by hand
; because page 0 is RAM there.
df_out:
                push    hl
                push    de
                push    bc
                ld      c,a                 ; C survives the FILES_OP load
                call    op_lfiles
                ld      a,c
                jp      z,dfo_lpt
                call    CHPUT
                jp      dbf_out             ; pop bc / de / hl, ret

; wrseq_wr_writeback -- the FCB (IX) after a WRITTEN sequential record (wrseq_body calls this
; only on A=$00; spec-diskbasic-option-closure.md item 5). Fully register-transparent:
; preserves AF/BC/DE/HL so wrseq_body returns bdos_seqwrite's exact registers (the kernel
; mirrors H := B, L := A). Everything comes from this FCB and this call alone, not from a
; counter shared by all FCBs and both directions:
;   +32 CR / +12 EX   := R + 1, R = this FCB's own EX * 128 + CR (fcb_rec / fcb_setrec)
;   +20..23, +24      := fcb_mark_written (BDOSX8)
;   +16..19           := BDOS_WRBYTES, the size so far (FMAKE zeroed it; stock keeps it)
;   +26/27            := BDOS_WRFIRST (bsw_first sets it on the first record)
;   +28/29, +30/31    := BDOS_WRCLUS, the cluster just written, and ITS index in the chain:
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
                call    fcb_size_keep       ; +16..19
                ld      hl, (BDOS_WRFIRST)
                call    set_hl_first
                ld      hl, (BDOS_WRCLUS)
                ld      (FAT_CURCLUS), hl   ; wfk_cache's source: the cluster just written
                call    wfk_cache           ; +28/29 := it, +30/31 := spc_div(WRBLK_CURSEC)
wfk_pops:                                   ; (the disk banner's exit too)
                pop     hl
                pop     de
                pop     bc
                pop     af
                ret
; clk_get -- H, L, D := the clock chip's three numbers at register C and below: year - 1980, month, day from
; CLK_YEAR; hour, minute, second from CLK_HOUR. 0, 0, 0 without a chip. The clock stands still meanwhile, as on the
; references, so no digit moves between two reads. Out: A = 0; trashes BC.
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
                call    clk_mode
                xor     a
                ret
; clk_find -- CLK_FOUND := $FF when the clock chip answers, 0 when not: a register of its free RAM (block 2) keeps
; what is written to it. The register gets its own value back.
; CLEAN-ROOM: the chip's published register map (MSX2 Technical Handbook, clock-IC) and the flag cell's value on five
; disk ROMs, read as RAM.
clk_find:
                ld      a, $0A
                call    clk_mode            ; block 2
                xor     a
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
; Evidence: probes/disk/dskchg.asm, probes/disk/rndfcb.asm, evidence/bisect_A_inpquote.out,
;   evidence/diskngram.py, evidence/dskchg_stock2.out, evidence/rndfcb_stock.out.

