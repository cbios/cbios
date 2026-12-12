; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
; Part of zerobas-disk, included by disk.asm in layout order (build with `pasmo -I disk`).
; BSAVE / BLOAD to disk, LSET / RSET, DSKI$ / DSKO$ and the console kernel entries.
; CLEAN-ROOM: every constant, address and algorithm here traces to a public source
; or a black-box oracle probe; nothing is derived from disassembly. See zerobas's disk/PROVENANCE.md.



; --- MSX-DOS-1 kernel CONOUT-worker entry: $53A7 (disk/docs/bdos/CONOUT.md, Kernel entry) ---
; The relocated kernel calls this page-1 entry for every BDOS CONOUT ($02) character (char in E);
; it emits E via CHPUT with A := E, body = conout_body.
; Clean-room: $53A7 is a de-facto page-1 kernel-ABI address (class of $4010/$5454), known from
; call-target and register observation only; the body is conout_body (tier2-m8-spec.md).
; --- calbak: ONE inter-slot call back into main page 1 (MSX2 TH) ------------
; IX = the main page-1 target (an address from the generated basic-resident-abi.inc). A / HL / DE / BC
; pass through in both directions (measured on the references); IY is ours and IX is consumed.
; It returns with interrupts ON: CALSLT returns DI and the FDC driver keeps the caller's state per
; sector, so without the `ei` every disk verb that called back would run masked to its end (TIME
; stands still, typed keys are lost). Every caller is a BASIC-facing hook handler; the one that hands
; over to MSX-DOS masks again itself (hsy_ok).
; Evidence: scratchpad/verbclock_run.out, scratchpad/xslot_abi.py.
calbak:
                ld      iy,(EXPTBL-1)   ; IYh = main-ROM slot id (MSX2 TH idiom)
                call    CALSLT
                ei
                ret

; --- hk_dski / hk_dsko: DSKI$ / DSKO$ on MS-BASIC's hooks (H.DSKI / H.DSKO), one handler set for both BASICs ---
; Clean-room: the hook cells, CHRGTR / FRMEVL / NEWSTT / ERROR and DSKBUF_PTR are the MSX2 TH's published
; interface; the references are black-box oracles (registers, RAM >= $8000 and screens only).
; Contracts and errors: disk/docs/hooks/H.DSKI.md, H.DSKO.md. DSKO$'s arguments are read through FRMEVL,
; never by hand; DSKI$'s value "" is a length-0 descriptor in DAC itself (DAC+2 -> DAC, VALTYP 3). The
; sector moves with this ROM's own DSKIO; a failure raises the mapped code (DISKOP_ERR).
hk_dski:
                call    hkd_chr             ; HL -> `(`
                cp      '('
                jp      nz, hkd_syn
                call    hkd_chr             ; HL -> the drive
                call    hkd_ds              ; DE = the sector, the drive selected; HL at the byte after it
                cp      ')'
                jp      nz, hkd_syn
                call    hkd_chr             ; past `)`
                push    hl
                ld      hl, (DSKBUF_PTR)    ; HL = the buffer, DE = the sector
                call    read_sector
                call    hkd_chk             ; a failure raises its code
                ld      hl, FAC + 4         ; "": a length-0 descriptor in DAC itself
                ld      (FAC + 2), hl
                ld      (hl), 0
                ld      a, 3
                ld      (FACTYP), a         ; VALTYP 3
                pop     de                  ; DE = the text past `)`: hk_fn_exit hands it to BASIC in HL
; hk_fn_exit: a FUNCTION hook's exit under any BASIC. The result is in DAC typed by VALTYP; SP = the
; handler's entry SP. Drops the CALLF frame (3 words, 7 when this ROM's slot is expanded, as the
; references) and BASIC's own `call` word (MS-BASIC's), then RDPRIM ($F380, page-3 RAM on every BIOS:
; `out ($A8),a / ld e,(hl) / ld a,d / out ($A8),a / ret`) puts page 1 back on BASIC (slot 0) and its
; `ret` lands in BASIC's evaluator.
; Evidence: disk/docs/overview/basic-hooks.md, scratchpad/AE_xcallf.out.
hk_fn_exit:                                 ; in: DE = the HL BASIC gets back (DSKI$: the text past `)`)
                ld      hl, 8               ; 3 CALLF words + BASIC's
                ld      a, (HOOK_SLOT)
                rla                         ; Cy = this ROM's slot is expanded
                jr      nc, hfx_drop
                ld      l, 16               ; 7 + 1
hfx_drop:
                add     hl, sp
                ld      sp, hl
                ex      de, hl              ; HL := DE (RDPRIM reads D and (HL), keeps HL)
hfx_page:                                   ; also the tail of fb_stmt_end
                in      a, ($A8)
                and     $F3                 ; page 1 := slot 0, BASIC's
                ld      d, a                ; RDPRIM writes A, then D: both the same
                jp      $F380               ; RDPRIM -> BASIC
hk_dsko:
                call    hkd_ds              ; DE = the sector, HL at the statement's end (NEWSTT checks it)
                push    hl
                ld      hl, (DSKBUF_PTR)    ; HL = the buffer, DE = the sector
                call    img_inval           ; DSKO$ may write the FAT (A, F only)
                call    fatprim_write_sector
                call    hkd_chk
                pop     hl
; fb_stmt_end -- a STATEMENT hook's exit on any BASIC: HL = the text past the statement. SP := (SAVSTK),
; then NEWSTT ($4601) with page 1 := BASIC through RDPRIM (hfx_page), as measured on the VG-8020.
; Evidence: scratchpad/AE_fb_gt2_newstt.out.
fb_stmt_end:
                ld      sp, (SAVSTK)
                ld      de, $4601           ; NEWSTT
                push    de
                ei
                jr      hfx_page

; ms_fiel -- H.FIELD. Contract and errors: disk/docs/hooks/H.FIELD.md. HL and A go to BASIC's GETBYT as they
; came (a numeric constant already read is BASIC's to resume). Each v$ points into the record at block+9 on.
; BASIC's own GETBYT and PTRGET: the published entries of the MSX2 TH.
ms_fiel:
                ei
                cp      '#'
                jr      nz,mfl_n
                inc     hl
mfl_n:
                ld      ix,$521C            ; GETBYT: A = E = the file number
                call    CALBAS
                push    hl
                call    ms_blk              ; HL = the block; raises 52 / 59
                ld      a,(hl)
                cp      4
                ld      a,61                ; Bad file mode
                jp      nz,hk_err_exit
                push    hl
                call    ms_rlen             ; GP_RECLEN := the record length
                pop     hl
                ld      de,9
                add     hl,de
                ld      (FLD_CUROFF),hl     ; the record: where the first field starts
                ld      de,(GP_RECLEN)
                add     hl,de
                ld      (FLD_END),hl        ; the overflow bound
                pop     hl
mfl_item:
                call    skip_sp
                cp      ','
                jr      nz,fb_stmt_end      ; the end of the list
                inc     hl
                ld      ix,$521C            ; GETBYT: E = the width
                call    CALBAS
                push    de
                call    skip_sp
                and     $DF
                cp      'A'
                jr      nz,mfl_syn
                inc     hl
                ld      a,(hl)
                and     $DF
                cp      'S'
                jr      nz,mfl_syn
                inc     hl
                call    ms_strvar           ; DE = the variable
                jp      nz,mls_tm           ; not a string
                pop     bc                  ; C = the width
                push    hl
                ld      hl,(FLD_CUROFF)
                ld      a,c
                ld      (de),a              ; the descriptor: the width ...
                inc     de
                ld      a,l
                ld      (de),a
                inc     de
                ld      a,h
                ld      (de),a              ; ... and its place in the record
                ld      b,0
                add     hl,bc
                ld      (FLD_CUROFF),hl
                ex      de,hl
                ld      hl,(FLD_END)
                or      a
                sbc     hl,de               ; CF iff it runs past the record
                ld      a,50                ; Field overflow
                jp      c,hk_err_exit
                pop     hl
                jr      mfl_item
mfl_syn:
                jp      hkd_syn             ; Syntax error
; ms_strvar -- PTRGET from the name's first letter (blanks skipped): DE = the variable. ms_strfrm -- FRMEVL.
; Both: A = FACTYP, Z = a string. HL past the text read.
ms_strvar:
                call    skip_sp
                ld      ix,$5EA4            ; PTRGET
                jr      ms_strchk
ms_strfrm:
                ld      ix,$4C64            ; FRMEVL
ms_strchk:
                call    CALBAS
                ld      a,(FACTYP)
                cp      3
                ret

; ms_lset / ms_rset -- H.LSET / H.RSET. Contract: disk/docs/hooks/H.LSET.md, H.RSET.md.
ms_rset:
                ld      a,1
                db      $01                 ; ld bc,nn: skips the next two bytes
ms_lset:
                xor     a
                ei
                ld      (LRSET_JUST),a
                call    ms_strvar           ; DE = the target
                jr      nz,mls_tm
                push    de                  ; [the target's descriptor]
                call    skip_sp
                cp      $EF                 ; `=`
                jr      nz,mfl_syn
                inc     hl
                call    ms_strfrm
                jr      nz,mls_tm
                ex      (sp),hl             ; [the text]; HL = the target's descriptor
                push    hl
                call    hkd_frestr          ; HL = the source's descriptor, its temporary freed
                pop     de                  ; DE = the target's descriptor
                ld      c,(hl)              ; C = the source's length
                inc     hl
                ld      a,(hl)
                inc     hl
                ld      h,(hl)
                ld      l,a                 ; HL = the source's bytes
                ex      de,hl
                ld      b,(hl)              ; B = the target's length
                inc     hl
                ld      a,(hl)
                inc     hl
                ld      h,(hl)
                ld      l,a
                ex      de,hl               ; DE = the target's bytes
                ld      a,b
                or      a
                jr      z,mls_done          ; an empty target: nothing
                ld      a,c
                cp      b
                jr      c,mls_short
                ld      c,b                 ; a longer source: its first B bytes
mls_short:
                ld      a,(LRSET_JUST)
                or      a
                jr      z,mls_copy          ; LSET: the bytes first
mls_pad:
                ld      a,b
                cp      c
                jr      z,mls_copy          ; RSET: the blanks first
                ld      a,' '
                ld      (de),a
                inc     de
                dec     b
                jr      mls_pad
mls_copy:
                ld      a,c
                or      a
                jr      z,mls_tail
                ld      a,(hl)
                ld      (de),a
                inc     hl
                inc     de
                dec     b
                dec     c
                jr      mls_copy
mls_tail:
                ld      a,b
                or      a
                jr      z,mls_done
                ld      a,' '
                ld      (de),a
                inc     de
                dec     b
                jr      mls_tail
mls_done:
                pop     hl                  ; the text past the statement
                jp      fb_stmt_end
mls_tm:
                ld      a,13                ; Type mismatch
hdg_raise:
                jp      hk_err_exit         ; A = the code; never returns

; dsm_p1_pre / dsm_p1_post: SFIRST / SNEXT's 33-byte entry may land in a DTA in page 1, where a
; byte-by-byte or overlapping-LDIR fill (dsm_found) would write into this ROM. So the fill goes to a
; scratch and one P1_BLIT carries it. The scratch is the half of SECTOR_BUF the matched entry is not in
; (the directory sector is not needed after the match). The real DTA waits in P1_DEST (dskio's bounce
; word; no dskio runs during the fill). The CF-3300 put the entry at $4200 in that case, zerobas $FF.
;   pre:  in HL = the matched entry (kept)     post: clobbers A, BC, DE, HL
dsm_p1_pre:
                ld      de, (DOS_DTAPTR)
                ld      (P1_DEST), de       ; the real DTA
                ld      de, FAT_MBUF + 256  ; the directory buffer's other half
                or      a
                sbc     hl, de              ; CF: the entry is in the first half
                add     hl, de              ; HL back (the carry is the sbc's)
                jr      c, dpp_set
                dec     d                   ; FAT_MBUF (+256 - 256)
setdta_cache_body:                          ; $F23D := DE (runtime DTA pointer; the $5058 entry's body)
dpp_set:
                ld      (DOS_DTAPTR), de    ; the fill goes to the scratch
                ret
dsm_p1_post:
                ld      hl, (DOS_DTAPTR)    ; the scratch
                ld      de, (P1_DEST)       ; the real DTA
                ld      (DOS_DTAPTR), de
                call    dsm_rc              ; +15 = the record count
                ld      a, d
                and     $C0
                cp      $40
                ld      bc, 33
                jp      nz, P1_BLIT         ; not page 1: the FCB form, 33 bytes
                ; Into page 1 the CF-3300 writes the raw directory entry at DTA+1: +0 untouched, the
                ; attribute at +12, +13..+22 zero, no record count. From the FCB form: the attribute
                ; down one byte, +13 and +15 cleared, 32 bytes from +1.
                ; Evidence: scratchpad/srchfcb_ref.out.
                push    hl
                ld      c, 13               ; (B = 0 from the `ld bc, 33` above)
                add     hl, bc
                ld      a, (hl)             ; the attribute (+13)
                ld      (hl), b
                dec     hl
                ld      (hl), a             ; -> +12
                inc     hl
                inc     hl
                inc     hl
                ld      (hl), b             ; +15: no record count in the raw form
                pop     hl
                inc     hl                  ; from +1
                inc     de                  ; to DTA+1
                ld      c, 32
                jp      P1_BLIT



; --- MSX-DOS-1 kernel console entries: $543C/$5445/$544E ---------------
; The relocated kernel calls these page-1 entries for BDOS CONST ($0B) / CONIN ($01) / INNOE ($08)
; (tier2-m22-cpmver-spec.md §4.5). Bodies: const_body / conin_body / innoe_body, over the same
; CHSNS/CHGET inter-slot primitives as conin_line_body / conout_body.
; Clean-room: published CONST/CONIN/INNOE contracts (map.grauw.nl) + our own pg0_mainrom_in/out
; inter-slot path; no stock routine internals decoded.
bb_gtime:
                ld      hl, 0               ; no clock: 00:00:00.00 (gtime_body's zeros)
; --- gtime_body - the $55DB GTIME canonical entry (M22a) -------------------------
; A := B := C := D := E := 0: the oracle's constant 00:00:00 (clockless-MSX1 default), deliberately
; not fed by STIME's stored value (spec §5.1 r3).
gtime_body:
                xor     a
                ld      b, a
                ld      c, a
                ld      d, a
                ld      e, a
                ret
login_body:
                ld      a, (DRVCNT)         ; DRVCNT = $F347 = logical-drive count
                ld      b, a                ; B := DRVCNT (loop counter, temporarily)
                ld      hl, 1
                or      a
                jr      z, login_bits_done  ; DRVCNT=0 -> bitmap 0 (defensive)
login_shift:
                add     hl, hl
                djnz    login_shift
login_bits_done:
                dec     hl
                ld      a, l                ; A := (1<<DRVCNT)-1 (fits one byte for DRVCNT<8)
                ld      b, 0                ; B := 0 (LOGIN exit contract)
                ret
hkm_io:         ld      a,2
                jp      hkm_out
; msn_nowild -- HL = past the 11-byte name just copied: a `?` or `*` in it is 56, Bad file name, as the
; VG-8020 + NMS 1200 answers OPEN (every mode), SAVE, LOAD, BSAVE and BLOAD of such a name. MS-BASIC's own parse
; leaves both characters in FILNAM, and an open must not make or match a file by them.
; Evidence: scratchpad/AE_fix3_before.out.
msn_nowild:
                ld      b,11
mnw_lp:
                dec     hl
                ld      a,(hl)
                cp      '?'
                jp      z,fbf_bad
                cp      '*'
                jp      z,fbf_bad
                djnz    mnw_lp
                ret
; --- MSX-DOS-1 kernel CONOUT entry: $5454 ($4000 + $1454; a3 §8.38) ---------
; The relocated kernel calls $5454 to emit its sign-on banner one character at a time. It is the disk
; ROM's CONOUT: output the char in A via the BIOS CHPUT path ($00A2, through a genuine inter-slot call),
; preserving BC/DE/HL/IX/IY. MSXDOS.SYS reaches it by a fixed immediate call. Body = conout_body;
; `conout` just jumps to it.
; Clean-room: $5454 is a cross-vendor de-facto-standard entry, byte-identical across seven vendors'
; disk ROMs in the shared ASCII-kernel block ($4768-$576F), the same ABI class as $4010 DSKIO /
; $4016 GETDPB, never a byte copy (oracle-artifacts.md "Cross-vendor disk-ROM set";
; spec-diskrom-kernel.md §1.3).
msr_have:
                ld      a,b
                or      a
                ret
; ms_cvs -- H.CVS: ms_cv with C = 4 (disk/kernel-rdblk.asm).
ms_cvs:
                ld      c,4
                jp      ms_cv
                ds      $53A7 - $, $00  ; entry at $53A7
k_53A7:
                jp      conout_body     ; $53A7: BDOS $02 CONOUT canonical entry
; --- console / info functions at $F37D (oracle; MSX2 TH BDOS) ---
; Both references answer these from a BASIC program. Most bodies serve the same functions under
; MSX-DOS (the k_ entries); the DOS kernel finishes their registers there, so where the measured
; BASIC-side answer needs more, a small bb_ body gives it: CONOUT leaves the character in A, VERSION
; HL = $0022, GTIME zeroes HL too, and DSKRST is not the DOS-side one (that marks MSX-DOS as booted).
; Evidence: scratchpad/bdosset_run.out.
bdos_tab:
                ; The rows bdos_entry (disk/driver.asm) scans: the block and sequential reads first
                ; (BLOAD and the boot loaders call them most).
                db      $00                 ; TERMINATE
                dw      bb_term
                db      BDOS_F_RDBLK
                dw      k47b2_body          ; RR-positioned, as the CF-3300
                db      BDOS_F_SEQRD
                dw      wrseq_rd            ; CR / EX in the caller's FCB
                db      BDOS_F_SEQWR
                dw      wrseq_body          ; CR / the size in the FCB
                db      BDOS_F_OPEN
                dw      bdos_open
                db      BDOS_F_CLOSE
                dw      bdos_close
                db      BDOS_F_CREATE
                dw      bdos_create_body
                db      BDOS_F_SETDTA
                dw      bdos_setdta_body    ; + the $F23D cell
                db      BDOS_F_SFIRST
                dw      sfirst_body
                db      BDOS_F_SNEXT
                dw      snext_body
                db      BDOS_F_STROUT
                dw      RES_PRINT           ; '$'-terminated string at DE
                db      $01                 ; console input: both references take the key
                dw      conin_body          ; (MSX-DOS's bodies)
                db      $07
                dw      innoe_body
                db      $08
                dw      innoe_body
                db      $0A
                dw      conin_line_body
                db      $02
                dw      bb_conout
                db      $06
                dw      bb_dirio
                db      $0B
                dw      const_body
                db      $0C
                dw      bb_version
                db      $0D
                dw      bb_dskrst
                db      $0E
                dw      seldsk_set
                db      $13                 ; the kernel's, every match
                dw      fdel_body
                db      $17
                dw      fren_wild
                db      $21                 ; the kernel's random and block bodies,
                dw      rdrnd_body          ; on the FCB the $F37D FOPEN / FMAKE fill
                db      $22
                dw      wrrnd_body
                db      $23
                dw      fsize_body
                db      $24
                dw      bb_setrnd           ; A = L = $12 from $F37D
                db      $26
                dw      wrblk_body
                db      $28
                dw      wrz_ent             ; $28 WRZER: the record-size wrapper
                db      $18
                dw      login_body
                db      $19
                dw      curdrv_body
                db      $1B
                dw      getalloc_body
                db      $2A
                dw      gdate_body
                db      $2B                 ; both references take a valid date / time
                dw      sdate_body          ; from $F37D, A 0
                db      $2C
                dw      bb_gtime
                db      $2D
                dw      stime_body
                db      $2E
                dw      verify_body
                db      $2F                 ; RDABS / WRABS for a boot loader (it reads 8 sectors
                dw      rdabs_body          ; into the DTA before MSX-DOS exists, as the CF-3300
                db      $30                 ; does)
                dw      wrabs_body
                                            ; Evidence: scratchpad/f1sp3d_slotcalls.out.
bdos_more2:                                 ; A = C = the function
; The scan counts the rows (djnz) instead of stopping on a `db 0` terminator. The handler sees what
; it did: B = the function, the flags of an equal compare (`cp (hl)` and `cp b` with the same value set
; the same flags). The table ends where this code starts.
BDOS_TAB_ROWS   equ     (bdos_more2 - bdos_tab) / 3
    IF (bdos_more2 - bdos_tab) - BDOS_TAB_ROWS * 3
                db      BDOS_TAB_ROW_IS_NOT_3_BYTES
    ENDIF
    IF BDOS_TAB_ROWS > 255
                db      BDOS_TAB_HAS_MORE_ROWS_THAN_DJNZ_COUNTS
    ENDIF
                push    hl                  ; the caller's HL rides through
                ld      hl, bdos_tab        ; to the handler (RDABS / WRABS take the sector count in H)
                ld      b, BDOS_TAB_ROWS
bm_loop:
                cp      (hl)
                inc     hl
                jr      z, bm_hit
                inc     hl
                inc     hl
                djnz    bm_loop             ; past the last row: B = 0
bm_none:
                pop     hl                  ; the caller's HL back
                xor     a                   ; a function with no row answers A = 0
                ret                         ; (Z / P set, F $44) as the CF-3300; $31, $40, $5F,
                                            ; $6F (DOS 2's _DOSVER), $7F, $FF all measured
                                            ; Evidence: scratchpad/AE_f37d_high.out.
bm_hit:
                ld      b, a                ; B = the function, as `ld b,(hl)` left it
                ld      a, (hl)
                inc     hl
                ld      h, (hl)
                ld      l, a
                ex      (sp), hl            ; restores HL, leaves the handler's address
                ret                         ; -> the handler
                                            ; Evidence: scratchpad/f1sp3d_rdabs.out.
cinl_bs:        db      8, " ", 8, 0        ; BackSpace's un-echo (conin_line_body, disk/runtime.asm)
                ds      $543C - $, $00  ; entry at $543C
k_543C:
                jp      const_body      ; $543C: BDOS $0B CONST canonical entry
; fmt_tail: the fill after the ninth sector, to the index and past it (768 x $4E).
fmt_tail:
                db      0, $4E, 0, $4E, 0, $4E
                ds      $5445 - $, $00  ; entry at $5445
k_5445:
                jp      conin_body      ; $5445: BDOS $01 CONIN canonical entry
; fat_total_clusters: DE = total clusters, Cy = 0 (fat_mount's).
fat_total_clusters:
                ; fat_mount computed it; no boot-sector read, so no failure (Cy = 0, which every
                ; caller's `ret c` expects).
                ld      de, (FAT_TOTCLUS)
                or      a
                ret
                ds      $544E - $, $00  ; entry at $544E
k_544E:
                                        ; $544E: BDOS $08 INNOE canonical entry
; --- innoe_body / dirin_body - the $544E INNOE / $5462 DIRIN canonical entries
; Contracts: disk/docs/bdos/INNOE.md, DIRIN.md; identical at the probe's granularity
; (tier2-m22-cpmver-spec.md §6.3), so dirin_body tail-jumps into innoe_body. B / C / D / E kept.
; Clean-room: published INNOE/DIRIN contracts (map.grauw.nl) + CHGET; no oracle bytes.
innoe_body:
                call    bios_in
                jp      dirio_chget         ; CHGET + the shared exit (runtime.asm)

                ds      $5454 - $, $00  ; entry at $5454
conout:
                jp      conout_body     ; inter-slot CHPUT call

; --- MSX-DOS-1 kernel DIRIN entry: $5462 (disk/docs/bdos/DIRIN.md, Kernel entry) ---
; The relocated kernel calls this page-1 entry for BDOS DIRIN ($07); the entry jumps to innoe_body (§4.6).
; rrnd_sector: recover the absolute logical sector number rrnd_position's seek loop last landed on
; (FAT_CLUSSEC - 1, FAT_CURCLUS as-is).
;   out: DE = absolute logical sector number; trashes AF, BC, HL
rrnd_sector:
                ld      a, (FAT_CLUSSEC)
                dec     a                   ; the seek loop's sector: FAT_CLUSSEC - 1
                ld      hl, (FAT_CURCLUS)
                jp      clus_sec            ; DE = the absolute sector
                ds      $5462 - $, $00  ; entry at $5462
k_5462:
                jp      innoe_body      ; $5462: BDOS $07 DIRIN canonical entry
k_5465:
                jp      lstout_body     ; $5465: BDOS $05 LSTOUT canonical entry (k_5462 + 3)

; --- lstout_body - the $5465 LSTOUT (BDOS $05) -----
; Output the char (in E) to the list device via the main-ROM LPTOUT ($00A5), preserving BC/DE/HL.
; E = char is the LSTOUT ABI (= the $5454 CONOUT contract; black box: the kernel func-5 worker entry
; has E = char, A = $00; docs/archive/disk/tier2-lstout-characterisation.md §3.3).
; Pages the main BIOS ROM into page 0 (pg0_mainrom_in), calls LPTOUT, restores (pg0_mainrom_out); DI
; spans the half-mapped window; EI on exit, as conout_body does for CHPUT.
;   in:  E = char ; out: BC/DE/HL preserved (IX/IY untouched)
; It delegates to the BIOS and never touches the printer ports ($90/$91). On the CF-3300 that drives
; the printer and blocks if none is attached (tight status poll on $90); C-BIOS's $00A5 is a stub, so
; LSTOUT no-ops there (tier2-lstout-characterisation.md §4). A no-printer poll on real hardware would
; block with interrupts off (no Ctrl-STOP escape); not reachable on our targets.
; Clean-room: E = char is the BDOS LSTOUT ($05) ABI; $00A5 LPTOUT is the published BIOS entry (the
; same documented class as CHPUT $00A2 in conout_body); no oracle bytes decoded.
dfo_lpt:
                call    LPTOUT
                jp      dbf_out             ; pop bc / de / hl, ret
                ds      $546E - $, $00
; $546E is BDOS $03 AUXIN's canonical entry. No AUX device on either target; the CF-3300 answers
; A = $1A, CP/M's end of file (black-box probe).
; Evidence: probes/disk/auxinx.asm, scratchpad/auxin_callwatch.out, scratchpad/auxinx_both1.out.
k_546E:
auxin_body:
                ld      a, $1A
                ret
                ds      $5474 - $, $00
; $5474 is BDOS $04 AUXOUT's canonical entry. No AUX device exists on either target; the CF-3300
; answers E = 'A' with A = $41 (black-box probe): the char comes back in A.
; Evidence: scratchpad/auxout_callwatch.out, scratchpad/bdosx9_stock.out.
k_5474:
auxout_body:
                ld      a, e
                ret
lstout_body:
                ld      a, e                ; char arrives in E ($5465 LSTOUT contract)
                ld      (CONOUT_CHAR), a    ; stash across the slot work (A needed for paging)
                call    bios_in             ; no interrupt while the BIOS is half-mapped
                ld      a, (CONOUT_CHAR)
                call    $00A5               ; LPTOUT - output A to the list device
                jp      dirioin_done        ; page 0 back, EI, BC / DE / HL back

