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
; Evidence: evidence/verbclock_run.out, evidence/xslot_abi.py.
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
                call    dtag_clr            ; the buffer is FAT_MBUF (FWBUF), the reference's own geometry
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
; Evidence: disk/docs/overview/basic-hooks.md, evidence/AE_xcallf.out.
hk_fn_exit:                                 ; in: DE = the HL BASIC gets back (DSKI$: the text past `)`)
                call    cf_frame
                add     a, 2                ; + BASIC's word
                ld      l, a
                ld      h, 0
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
; Evidence: evidence/AE_fb_gt2_newstt.out.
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
; filo_mode: Bad file mode when NZ; also ms_filo's refusal (disk/kernel-chanout.asm), which jumps here with NZ:
; PRINT # to a file that is not open for output.
filo_mode:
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
                call    skip_as
                jr      nz,mfl_syn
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
                jr      c,hdg_raise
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
                ld      a,c
                cp      b
                jr      c,mls_short
                ld      c,b                 ; a longer source: its first B bytes (an empty target: none)
mls_short:
                ld      a,b
                sub     c
                ld      b,a                 ; B = the blanks
                ld      a,(LRSET_JUST)
                or      a
                call    nz,mls_bl           ; RSET: the blanks first (B := 0)
                inc     c
mls_copy:
                dec     c
                jr      z,mls_end
                ld      a,(hl)
                ld      (de),a
                inc     hl
                inc     de
                jr      mls_copy
mls_end:
                call    mls_bl              ; LSET: the blanks after the bytes
                pop     hl                  ; the text past the statement
                jp      fb_stmt_end
; mls_bl -- B blanks at DE (DE advances; B := 0).
mls_bl:
                inc     b
mbl_lp:
                dec     b
                ret     z
                ld      a,' '
                ld      (de),a
                inc     de
                jr      mbl_lp
mls_tm:
                ld      a,13                ; Type mismatch
hdg_raise:
                jp      hk_err_exit         ; A = the code; never returns
; skip_as -- blanks, then `AS` in either case: Z and HL past it; NZ: not there.
skip_as:
                call    skip_sp
                and     $DF
                cp      'A'
                ret     nz
                inc     hl
                ld      a,(hl)
                and     $DF
                cp      'S'
                ret     nz
                inc     hl
                ret

; dsm_p1_pre / dsm_p1_post: SFIRST / SNEXT's 33-byte entry is filled straight into the DTA, unless the DTA
; is in page 1, where a byte-by-byte or overlapping-LDIR fill (dsm_found) would write into this ROM. Then
; the fill goes to a scratch and one P1_BLIT carries it. The scratch is the half of FAT_MBUF the matched
; entry is not in, so only then is the held directory sector given up (DIR_TAG): a DIR or FILES walk
; reads each root sector once, as the references read it. The real DTA waits in P1_DEST (dskio's bounce
; word; no dskio runs during the fill). The CF-3300 put the entry at $4200 in that case, zerobas $FF.
;   pre:  in HL = the matched entry (kept)     post: clobbers A, BC, DE, HL
dsm_p1_post:
                ld      hl, (DOS_DTAPTR)    ; the scratch (the DTA itself outside page 1)
                ld      de, (P1_DEST)       ; the real DTA
                ld      (DOS_DTAPTR), de
                call    dsm_rc              ; +15 = the record count
                ld      a, d
                and     $C0
                cp      $40
                ret     nz                  ; not page 1: filled in place, the FCB form
                call    dtag_clr            ; the found FCB was built in FAT_MBUF's other half
                ld      bc, 33              ; (B = 0 below)
                ; Into page 1 the CF-3300 writes the raw directory entry at DTA+1: +0 untouched, the
                ; attribute at +12, +13..+22 zero, no record count. From the FCB form: the attribute
                ; down one byte, +13 and +15 cleared, 32 bytes from +1.
                ; Evidence: evidence/srchfcb_ref.out.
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
; stamp_now -- the moment a write is stamped with: DE := the FAT date word, HL := the time word (hour << 11 |
; minute << 5 | second / 2; 0 without a clock). Trashes AF, BC.
stamp_now:
                call    gtime_body          ; H = hour, L = minute, D = second
                ld      a, l
                add     a, a
                add     a, a
                ld      l, a                ; hour << 8 | minute << 2
                add     hl, hl
                add     hl, hl
                add     hl, hl
                srl     d
                ld      a, l
                or      d
                ld      l, a
                push    hl
                call    date_fat_word
                pop     hl
                ret
                ds      $535D - $, $00  ; entry at $535D
k_535D:
; ctl_echo -- $535D: MSX-DOS's break handler echoes its `^C` here (A = 03): the control character A printed as caret
; + letter, as the console shows control characters. Out: A = the letter (A + $40); BC, DE, HL kept.
; Measured on the CF-3300 with A = 03 only (registers at the entry and at the return point).
; Evidence: evidence/AE_breakctx.out.
ctl_echo:
                push    de
                ld      e, a
                call    cinl_echo           ; E < $20: `^`, then E := E + $40 (disk/pageenv.asm)
                ld      a, e
                pop     de
                ret
dsm_p1_pre:
                ld      de, (DOS_DTAPTR)
                ld      (P1_DEST), de       ; the real DTA
                ld      a, d
                and     $C0
                cp      $40
                ret     nz                  ; not page 1: the fill goes straight there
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
; --- MSX-DOS-1 kernel CONOUT entry: $5454 ($4000 + $1454; a3 §8.38) ---------
; The relocated kernel calls $5454 to emit its sign-on banner one character at a time. It is the disk
; ROM's CONOUT: output the char in A via the BIOS CHPUT path ($00A2, through a genuine inter-slot call),
; preserving BC/DE/HL/IX/IY. MSXDOS.SYS reaches it by a fixed immediate call. Body = conout_body;
; `conout` just jumps to it.
; Clean-room: $5454 is a cross-vendor de-facto-standard entry, byte-identical across seven vendors'
; disk ROMs in the shared ASCII-kernel block ($4768-$576F), the same ABI class as $4010 DSKIO /
; $4016 GETDPB, never a byte copy (oracle-artifacts.md "Cross-vendor disk-ROM set";
; spec-diskrom-kernel.md §1.3).
; zb_host_cmp -- Z = zerobas BASIC hosts the disk ROM (ZB_HOST = ZB_HOST_SIG), Cy = 0; HL / DE changed, A kept.
; Evidence: evidence/AE_msx2host_boottrace.out.
zb_host_cmp:
                ld      hl,(ZB_HOST)
                ld      de,ZB_HOST_SIG
                jp      hl_cmp_de           ; or a / sbc hl,de / ret
; clk_wr1 -- the clock chip's register C := A (its low four bits), C - 1. A, B kept. clk_wr_a: register A, the value pushed.
clk_wr1:
                push    af
                ld      a, c
                dec     c
clk_wr_a:
                out     (CLK_REG), a
                pop     af
                out     (CLK_DATA), a
                ret
; --- fdc_di_save / fdc_io_done: bracket a sector op with a DI..(EI) guard ---
; The WD2793 data transfer is a tight DRQ poll: a foreign interrupt (the 50 Hz
; VDP IRQ, live once MSX-DOS / COMMAND.COM run with EI) preempting the loop drops
; an FDC byte -> LOST DATA, an endless restore-retry livelock. fdc_di_save
; records the caller's IFF2 then masks; fdc_io_done restores it on every exit,
; leaving the result (A = error code, Cy, HL) untouched. (`ld a,i` puts IFF2 in
; P/V; the entry clobbers A, but fdc_read_phys/fdc_write_phys take no A input.)
; On an NMOS Z80 (and openMSX) an interrupt accepted during `ld a,i` makes P/V
; read 0 although interrupts were on; recording that would leave the CPU masked
; for every later sector. A wrong read is only ever a false 0, and by the second
; read the handler has returned with EI, so a 1 from either is the truth. The
; last read's flags survive the `di` and the `ld a,0`.
; Evidence: disk/docs/overview/hardware-and-driver.md.
fdc_di_save:
                ld      a, i            ; P/V = IFF2 (interrupts enabled?)
                jp      pe, fdc_dis_x   ; PE -> IFF2 was set
                ld      a, i            ; a false 0 is possible: ask again
fdc_dis_x:
                di
                ld      a, 0            ; (no flags touched)
                jp      po, fdc_dis_st  ; PO -> masked: remember 0
                inc     a               ; enabled: remember 1
fdc_dis_st:
                ld      (FDC_IFF), a
                ret
                ds      $53A7 - $, $00  ; entry at $53A7
k_53A7:
                jp      conout_body     ; $53A7: BDOS $02 CONOUT canonical entry
; --- console / info functions at $F37D (oracle; MSX2 TH BDOS) ---
; Both references answer these from a BASIC program. Most bodies serve the same functions under
; MSX-DOS (the k_ entries); the DOS kernel finishes their registers there, so where the measured
; BASIC-side answer needs more, a small bb_ body gives it: CONOUT leaves the character in A, VERSION
; HL = $0022, GTIME zeroes HL too, and DSKRST is not the DOS-side one (that marks MSX-DOS as booted).
; Evidence: evidence/bdosset_run.out.
bdos_tab:
                ; One word per function number, $00 to the last row; a function with no body
                ; points at bm_zero.
                dw      bb_term             ; $00
                dw      conin_body          ; $01
                dw      bb_conout           ; $02
                dw      bm_zero             ; $03
                dw      bm_zero             ; $04
                dw      bm_zero             ; $05
                dw      bb_dirio            ; $06
                dw      innoe_hold          ; $07
                dw      innoe_body          ; $08
                dw      RES_PRINT           ; $09
                dw      conin_line_body     ; $0A
                dw      const_body          ; $0B
                dw      bb_version          ; $0C
                dw      bb_dskrst           ; $0D
                dw      seldsk_set          ; $0E
                dw      bdos_open           ; $0F
                dw      bdos_close          ; $10
                dw      sfirst_body         ; $11
                dw      snext_body          ; $12
                dw      fdel_body           ; $13
                dw      wrseq_rd            ; $14
                dw      wrseq_body          ; $15
                dw      bdos_create_body    ; $16
                dw      fren_wild           ; $17
                dw      login_body          ; $18
                dw      curdrv_body         ; $19
                dw      bdos_setdta_body    ; $1A
                dw      getalloc_body       ; $1B
                dw      bm_zero             ; $1C
                dw      bm_zero             ; $1D
                dw      bm_zero             ; $1E
                dw      bm_zero             ; $1F
                dw      bm_zero             ; $20
                dw      rdrnd_body          ; $21
                dw      wrrnd_body          ; $22
                dw      fsize_body          ; $23
                dw      bb_setrnd           ; $24
                dw      bm_zero             ; $25
                dw      wrblk_body          ; $26
                dw      k47b2_body          ; $27
                dw      wrz_ent             ; $28
                dw      bm_zero             ; $29
                dw      gdate_body          ; $2A
                dw      sdate_body          ; $2B
                dw      gtime_body          ; $2C
                dw      stime_body          ; $2D
                dw      verify_body         ; $2E
                dw      rdabs_body          ; $2F
                dw      wrabs_body          ; $30
bdos_more2:                                 ; A = C = the function
; The handler sees B = the function and the flags of an equal compare, as a row scan left them.
BDOS_TAB_N      equ     (bdos_more2 - bdos_tab) / 2
                push    hl                  ; the caller's HL rides through
                cp      BDOS_TAB_N          ; to the handler (RDABS / WRABS take the sector count in H)
                jr      nc, bm_none
                ld      b, a
                ld      hl, bdos_tab
                add     a, a
                add     a, l
                ld      l, a
                adc     a, h
                sub     l
                ld      h, a                ; HL = the function's word
                ld      a, (hl)
                inc     hl
                ld      h, (hl)
                ld      l, a
                ld      a, b
                cp      b                   ; Z: the flags an equal compare leaves
                ex      (sp), hl            ; restores HL, leaves the handler's address
                ret                         ; -> the handler
                                            ; Evidence: evidence/f1sp3d_rdabs.out.
bm_none:
                pop     hl                  ; the caller's HL back
bm_zero:
                xor     a                   ; a function with no body answers A = 0 and B = 0
                ld      b, a
                ret                         ; (Z / P set, F $44) as the CF-3300; $31, $40, $5F,
                                            ; $6F (DOS 2's _DOSVER), $7F, $FF all measured
                                            ; Evidence: evidence/AE_f37d_high.out.
; dp_err -- dskio_phy's F for a failure code A: 2 (past the disk) $41, 8 (a write past it) $11, 12 (a media byte
; not taken) $89, as both references. A write past the disk also leaves B = the count as entered (H), as the
; CF-3300 does after writing the sectors before the end (the VG-8020's NMS 1200 leaves the sectors not written).
; The other codes were not measured: the carry alone. Out: E = F.
dp_err:
                ld      e, $41
                cp      2
                ret     z
                ld      e, $11
                cp      8
                jr      nz, dpe_12
                ld      b, h
                ret
dpe_12:
                ld      e, $89
                cp      12
                ret     z
                ld      e, $01
                ret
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
; --- innoe_body - the $544E INNOE canonical entry; $5462 DIRIN's is innoe_hold itself
; Contracts: disk/docs/bdos/INNOE.md, DIRIN.md. Both read a key without an echo; INNOE (and CONIN, through it)
; breaks on Ctrl-C, DIRIN returns it, as the CF-3300 (evidence/AE_dosctlc_fns.out). B / C / D / E kept.
; Clean-room: published INNOE/DIRIN contracts (map.grauw.nl) + CHGET; no oracle bytes.
innoe_body:
                call    innoe_hold          ; the held key, else CHGET (runtime.asm)
                jp      cc_chk              ; a Ctrl-C breaks (disk/kernel-dskfmt.asm)

                ds      $5454 - $, $00  ; entry at $5454
conout:
                jp      dirio54         ; DIRIO: a key for E = $FF, else conout_body (runtime.asm)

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
                jp      innoe_hold      ; $5462: BDOS $07 DIRIN canonical entry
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
; Evidence: probes/disk/auxinx.asm, evidence/auxin_callwatch.out, evidence/auxinx_both1.out.
k_546E:
auxin_body:
                ld      a, $1A
                ret
fmt_t_q:        db      "? ",0
                ds      $5474 - $, $00
; $5474 is BDOS $04 AUXOUT's canonical entry. No AUX device exists on either target; the CF-3300
; answers E = 'A' with A = $41 (black-box probe): the char comes back in A.
; Evidence: evidence/auxout_callwatch.out, evidence/bdosx9_stock.out.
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

