; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
; Part of zerobas-disk, included by disk.asm in layout order (build with `pasmo -I disk`).
; KILL, NAME, COPY, FILES and the AUTOEXEC.BAS probe.
; CLEAN-ROOM: every constant, address and algorithm here traces to a public source
; or a black-box oracle probe; nothing is derived from disassembly. See zerobas's disk/PROVENANCE.md.

; --- hk_kill: KILL's body, run in the disk ROM (disk/docs/hooks/H.KILL.md) ---
; Main's ex_kill hands the cursor over and decodes the status; the body is here.
;
;   in   FN_RESUME = the statement cursor, just past the KILL token
;   out  DISKOP_STATUS = the dirverb disposition; FN_RESUME = the resume cursor;
;        CF = 1 (claimed), which is what chan_gate tests
;
; No `ei`: measured on a real disk, KILL advances TIME the same with and without one; the verb
; takes ~33 ms and subrom_call re-enables interrupts itself.
; Evidence: evidence/xslot_kill_ei.py.
hk_kill:
                ; MS-BASIC's statement hook on any BASIC: HL = the text past KILL. fb_fname parses the
                ; name (may raise 13 / 56 / 62); hkn_done ends the statement.
                call    fb_fname            ; DISK_FCB_NAME; HL = the text past the name
                push    hl                  ; hkn_done's slot: the cursor
                ; The delete is the kernel's FDEL, as the CF-3300's KILL (evidence/AE_basdup.out). The mount
                ; first keeps a disk-offline KILL answering `Disk offline`: FDEL answers a failed mount as no match.
                call    fat_mount
                ld      a,2                 ; mount / DSKIO error -> disk_error
                jr      c,hkk_done
                ; An open file is refused before anything is deleted: 64 `File still open`, for a file open for
; output or input, live or saved channel, and through a wildcard (CF-3300). Returned as DISKOP_ERR + status 2.
                call    hkk_open_check      ; CF=1: an open file matches the pattern
                jr      c,hkn_open          ; File still open: NAME's arm
                ld      de,DISK_FCB_NAME-1  ; the drive byte, then the name: all FDEL reads
                call    fdel_body           ; every match: A = 0 deleted, $FF none, 2 an I/O error
                inc     a                   ; -> 1 / 0 / 3
                cp      3
                jr      nz,hkk_done
                dec     a                   ; the I/O error: 2
hkk_done:
                ; The disposition goes to hkn_done in A and is decoded there. DISKOP_STATUS is shared with main's
; FAT primitives, so it is not pre-set (NAME would answer `Syntax error` at an empty drive).
                jr      hkn_done            ; 0 none matched / 1 deleted / 2 mount error or open file

; --- hk_name: NAME's body, run in the disk ROM (MSX2 TH hook; disk/docs/hooks/H.NAME.md) ---
;
;   in   FN_RESUME = the statement cursor, just past the NAME token
;   out  DISKOP_STATUS, and main's ex_name decodes it; CF = 1 (claimed)
;
; NAME's outcomes are KILL's three (0 not found, 1 done, 2 mount / I-O), decoded by hkn_done;
; the missing-`AS` syntax error is a fourth, status 4.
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
                ; (evidence/AE_basdup.out). Its FCB is built on the stack: +0 the drive (0, the one the parse
                ; selected), +1 the old name, +17 the new one, both upper case as the entries are.
                pop     bc                  ; BC = the new name's text
                ld      hl,-28
                add     hl,sp
                ld      sp,hl               ; [FCB]
                ex      de,hl               ; DE = the FCB
                push    bc                  ; [text][FCB]
                xor     a
                ld      (de),a              ; +0
                inc     de
                ld      hl,DISK_FCB_NAME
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
                ld      a,b
                or      a
                ld      a,1
                jr      z,hkn_done          ; renamed
                ld      a,b
                cp      2
                jr      z,hkn_done          ; I/O: the pending disk code
                ; A new name that already exists is 65 `File already exists` (CF-3300).
                ; Evidence: evidence/t6enum_b8_zb.out.
                inc     c
                jr      nz,hkn_exists
                xor     a                   ; none renamed (a hidden file FREN skips): File not found
                jr      hkn_done
hkn_open:                                   ; shared by KILL's and COPY's open arms
                ld      a,64                ; `File still open`
                db      $01                 ; ld bc,nn: skips the next load (BC is dead to hk_err_exit)
hkn_exists:
                ld      a,65                ; `File already exists`
                ld      (DISKOP_ERR),a      ; reported by disk_error through status 2 (hkn_io)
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
hkn_syn:
                ld      a,4                 ; no `AS` -> Syntax error
hkn_done:
                ; The end of KILL, NAME and COPY. A = 1 done: the next statement (fb_stmt_end);
                ; 0 -> 53 File not found; 2 -> the code pending in DISKOP_ERR; 3 -> 5 Illegal
                ; function call; 4 -> 2 Syntax error, raised through ERROR. The text cursor is
                ; the slot on the stack.
                pop     hl
                dec     a
                jp      z, fb_stmt_end      ; 1
                ld      b, a                ; 0 / 2 / 3 / 4 -> -1 / 1 / 2 / 3
                ld      a, 53
                inc     b
                jr      z, hnd_raise        ; 0: File not found
                ld      a, (DISKOP_ERR)
                dec     b
                dec     b
                jr      z, hnd_raise        ; 2: the pending disk code
                ld      a, 5
                dec     b
                jr      z, hnd_raise        ; 3: Illegal function call
                ld      a, 2                ; 4: Syntax error
hnd_raise:
; hk_err_exit: an error from a hook handler under any BASIC, A = the code: E := it, then CALBAS into
; ERROR ($406F, MS-BASIC's published entry), measured. ERROR resets the stack, so the frames above are let go.
; evidence/AE_fbkill_err.out, AE_fbkill_err_zb.out.
hk_err_exit:
                ld      e, a
                ld      ix, $406F
                jp      $0159               ; CALBAS

; --- hk_claim_status: the claimed-hook tail (own design; behaviour measured, evidence/killopen_probe.py n_open and k_* rows) ---
; A = the verb's DISKOP_STATUS; stored, returns CF=1 (claimed). A pending code does not mark
; "no channel live": chan_gate's claimed path reads DISKOP_STATUS and returns, so the code survives
; with the channel left live, as on the CF-3300 (traps 64 / 65).


; --- hk_copy: COPY's body, both halves, in the disk ROM (MSX2 TH hook; disk/docs/hooks/H.COPY.md) ---
;
;   in   FN_RESUME = the statement cursor, just past the COPY token
;   out  DISKOP_STATUS, decoded by hkn_done; CF = 1 (claimed)
;
; Dispositions are KILL's 0/1/2 plus 3 = ERR 5 and 4 = ERR 2. A missing `TO` folds into 3: the CF-3300
; parses the one-argument form and refuses it with ERR 5, not ERR 2 (evidence/AE_copynoto.out).
;
; The one 8.3 buffer is reused, so the source is stashed first: DISK_FCB_NAME moves into
; COPY_SRC so the destination can overwrite it. The other order copies a file onto itself.
hk_copy:
                call    fb_fname            ; the source; HL past it
                push    hl                  ; hkn_done's slot (the cursor after the destination goes in)
                ld      hl,DISK_FCB_NAME    ; stash the source
                ld      de,COPY_SRC         ; owned by COPY alone
                call    ldir_11
                ld      a,(DK_FCB_DRV)
                ld      (COPY_OTHERDRV),a   ; its drive: the destination's name takes DK_FCB_DRV next
                ex      (sp),hl             ; HL = the text past the source (the slot: stale until TO)
                call    skip_sp             ; skip blanks before `TO`
hkc_to:
                cp      TO_TOKEN
                jr      nz,hkc_noto         ; no `TO`: ERR 5 at the statement's end, else ERR 2
                inc     hl
                call    fb_fname            ; destination name -> DISK_FCB_NAME (may raise); HL past it
                ex      (sp),hl             ; the slot := the cursor
                ; An open source or destination is 64 (CF-3300). DISK_FCB_NAME holds the destination and COPY_SRC
; the source; hoc_name takes the source's pattern at DE.
                call    fat_mount           ; for hkk_open_check's reads;
                jr      c,hkc_go            ; on failure hkc_body reports it
                call    hkk_open_check      ; the destination
                jr      c,hkn_open          ; `File still open`: NAME's arm
                ld      de,COPY_SRC
                call    hoc_name            ; the source
                jr      c,hkn_open
hkc_go:
                call    hkc_body            ; A = 0/1/2/3
                jr      hkc_done
hkc_noto:
                ; With no `TO` and the statement ended (`:`, the line's end, a `'` comment) the CF-3300 refuses
                ; with 5, but only if the source exists: a missing one is 53. Anything else after the source is
                ; Syntax error, the source not looked up (the CF-3300 and the NMS 1200,
                ; evidence/AE_copynoto.out).
                cp      ':'
                jr      z,hkc_end
                or      a
                jr      nz,hkn_syn
hkc_end:
                ld      hl,COPY_SRC
                call    hk_srcfind          ; shared with NAME's no-AS
                jr      c,hkc_done          ; A = 2 (I/O) or 0 (missing -> 53)
hkc_ref:
                ld      a,3                 ; refused -> ERR 5
hkc_done:
                ; hkc_body returns its disposition in A rather than storing it (see hkk_done).
                jr      hkn_done            ; 0 / 1 / 2 / 3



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
;   out  DISKOP_STATUS 0/1/2, decoded by hkn_done; CF = 1 (claimed)
;
; The selector rides the stack across the evaluator: the filespec is a string expression, and
; `FILES INPUT$(5,#1)` reaches the drive through fatprim_bounce, whose first instruction is
; `ld (DISKOP_OP),a`. Writing the selector before the evaluator would hand the dirverb tenant
; a FAT-primitive selector. An abort inside the evaluator cannot leak the pushed word:
; raise_error resets SP from SAVSTK.
hk_files:
                ; Evidence: evidence/AE_fbfiles_entry.out.
                ei                          ; the hook arrives DI (CALSLT)
                dec     a                   ; Z: LFILES
                ld      a,DISKOP_SEL_FILES
                jr      nz,hkf_sel
                ld      a,DISKOP_SEL_LFILES
hkf_sel:
                push    af                  ; the selector, across the evaluator
                xor     a
                ld      (FILES_HASPAT),a    ; no pattern yet
                ld      (DK_FCB_DRV),a      ; and the default drive (A:) until one is typed
                call    skip_sp             ; skip blanks before the filespec
hkf_chk:
                or      a
                jr      z,hkf_run           ; end of statement -> whole directory
                cp      COLON
                jr      z,hkf_run           ; `FILES:...` -> ditto
                call    fb_fstr             ; an expression (may raise 13 / 24): HL = the name, DE = past it
                push    de
                call    hkf_pat             ; the name, or none
                pop     hl                  ; the text past the pattern
hkf_run:
                pop     af                  ; the selector, asserted only now
                push    hl                  ; hkn_done's slot: the cursor
                ld      (DISKOP_OP),a       ; op, sink and layout
                call    hkf_body            ; writes DISKOP_STATUS itself
                ld      a,(DISKOP_STATUS)
                jr      hkc_done            ; (-> hkn_done) 0 none -> 53 / 1 -> the next statement / 2 -> the pending code

; --- hkf_body: the directory search and the 8.3 emit (disk/docs/hooks/H.FILE.md) ---
;
;   in   DISKOP_OP = DISKOP_SEL_FILES | DISKOP_SEL_LFILES (op AND sink AND
;        layout); FILES_HASPAT = 1 if DISK_FCB_NAME holds an 8.3 wildcard
;   out  DISKOP_STATUS = 0 nothing matched / 1 ok / 2 mount or DSKIO error
;
; DISKOP_STATUS is working state here: no call-back happens after `hkf_run`, so no FAT-primitive
; shim writes the cell during the walk. The end reads it back to know whether anything was emitted.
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
                ld      (DISKOP_STATUS),a
                ld      (DISKOP_ERR),a      ; a failed read leaves its code; the end of the root none
                ld      a,(FILES_HASPAT)
                or      a
                jr      nz,hfb_pat
                ld      hl,DISK_FCB_NAME    ; a bare FILES: every name
                ld      b,11
                ld      a,'?'
hfb_q:
                ld      (hl),a
                inc     hl
                djnz    hfb_q
hfb_pat:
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
                ld      a,(DISKOP_ERR)
                or      a
                jp      nz,hkf_io
                ; The screen form leaves the cursor where the last entry ended (CF-3300, measured); the printer form
; puts the head column back to 0, but only when something was emitted: on no match both machines
; print `File not found`, send nothing, and leave the head parked.
                call    op_lfiles
                ret     nz                  ; screen: leave the cursor put
                ld      a,(DISKOP_STATUS)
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
                ld      a,'.'
                jr      nz,de_dot
                ld      a,' '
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
                ld      c,a                 ; C survives the DISKOP_OP load
                call    op_lfiles
                ld      a,c
                jp      z,dfo_lpt
                call    CHPUT
                jp      dbf_out             ; pop bc / de / hl, ret

; hd_end -- ms_binl's tail: VARTAB := the program's end (DE), the lines relinked, then the statement's end.
hd_end:         ld      (VARTAB),de         ; the program's end
                ld      de,(TXTTAB)         ; MS-BASIC's relink ($4253, through CALBAS) from TXTTAB, as the NMS
                ld      ix,$4253            ; 1200's LOAD: a file saved with other line links (another TXTTAB)
                call    hkd_calbas          ; lists right (evidence/AE_diskmsent_r5.out)
                ld      a,(FILNAM)          ; BASIC's run flag: $FF for LOAD ,R
                inc     a
                ld      b,$8A               ; LOAD ,R: RUN
                jr      z,hd_line
                ld      b,$92               ; LOAD: CLEAR
; hd_line -- the file closed, then BASIC runs `:RUN` or `:CLEAR` (token B) as a direct-mode line. Both clear
; the variables and close the files as the reference's LOAD does; RUN then runs the program. (The
; reference's LOAD ,R keeps other open files open, which RUN does not.)
hd_line:
                call    ms_close            ; A = 0, HL = 0
                dec     hl                  ; $FFFF: direct mode
                ld      (CURLIN),hl
                ld      h,b
                ld      l,':'
                ld      (BUF),hl
                ld      l,a
                ld      h,a
                ld      (BUF+2),a           ; the statement's end
                ld      (BUF+3),hl          ; and a zero link: no line follows
                ld      hl,BUF
                jp      fb_stmt_end
; br6_tmpl: CALSLT for a page-1 / page-2 target with page 0 left as the caller's RAM, so a DOS
; program's buffer below $4000 is not the BIOS while the callee writes it (GETDPB's DPB; the CF-3300
; runs the callee this way). Page 3 cannot switch itself, so the slot work goes through BR_ENASLT
; (maps the BIOS in for the switch only, restores page 0): save the caller's slot for page p, ENASLT
; the target, call it, ENASLT the caller's back. The save word rides the stack, so a callee that
; CALSLTs cannot clobber it. A page-0 or page-3 target uses the BIOS's CALSLT. Interrupts:
; BR_ENASLT leaves them off, as the CF-3300's CALSLT returns. LDIR'd to BR6_RAM by install_dos_env;
; runs from page-3 RAM, so `jr` within and the BR_* / BC_* equates for every absolute reference to itself.
;   in: IYH = the slot, IX = the address, AF / BC / DE / HL for the target
; Evidence: evidence/getdpb_entry.out.
br6_tmpl:
br_cals_tmpl:
                push    af
                ld      a, ixh
                and     $C0
                jr      z, bcs_old          ; page 0: the BIOS's CALSLT
                cp      $C0
                jr      z, bcs_old          ; page 3: likewise
                push    hl
                push    de
                push    bc
                ld      d, a                ; D = the page's address high byte ($40 / $80)
                rlca
                rlca
                ld      b, a                ; B = p (1 / 2)
                in      a, ($A8)
                call    BC_FIELD
                ld      c, a                ; C = the caller's primary slot for page p
                ld      hl, EXPTBL
                add     a, l
                ld      l, a
                bit     7, (hl)
                jr      z, bcs_have         ; not expanded: the primary is the slot
                ld      a, l
                add     a, SLTTBL - EXPTBL  ; SLTTBL[primary]
                ld      l, a
                ld      a, (hl)
                call    BC_FIELD            ; its subslot for page p
                rlca
                rlca
                or      c
                or      $80
                ld      c, a                ; C = $80 | sub << 2 | primary
bcs_have:
                ld      e, c                ; E = the caller's slot, D = the page
                ld      (BC_TMP), de
                ld      h, d
                ld      a, iyh
                call    BR_ENASLT           ; the target's slot into page p
                pop     bc
                pop     de
                pop     hl
                pop     af                  ; the caller's registers for the target
                ld      iy, (BC_TMP)        ; (IY is CALSLT's input only: free now)
                push    iy                  ; [the save word][the caller's return]
                call    BC_JPIX             ; the target -- page 0 the caller's RAM
                ex      (sp), hl            ; HL = the save word (H page, L slot);
                push    af                  ; the target's HL waits on the stack
                push    bc
                push    de
                ld      a, l
                call    BR_ENASLT           ; the caller's slot back into page p
                pop     de
                pop     bc
                pop     af
                pop     hl                  ; the target's answer, every register
                ret
bcs_old:
                pop     af
                push    hl
                ld      hl, $001C           ; CALSLT, through the BIOS (br_go)
                jp      BR_GO
bc_field_tmpl:                              ; A := (A >> 2B) AND 3 (B = p, kept)
                push    bc
bcf_lp:
                rrca
                rrca
                djnz    bcf_lp
                pop     bc
                and     3
                ret
bc_jpix_tmpl:
                jp      (ix)
bc_tmp_tmpl:    dw      0
br6_end:
; Evidence: probes/disk/dskchg.asm, probes/disk/rndfcb.asm, evidence/bisect_A_inpquote.out,
;   evidence/diskngram.py, evidence/dskchg_stock2.out, evidence/rndfcb_stock.out.

