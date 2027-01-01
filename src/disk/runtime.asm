; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
; Part of zerobas-disk, included by disk.asm (build with `pasmo -I disk`).
; Page-3 RAM templates and bodies: the console entries (conout_body, DIRIO's input,
; const_body, conin_line_body); the int_h_hiram template (the live $0038 handler) with
; the br_* bridge templates that share its RAM block; dos_go; install_bridges;
; relocated FCB and file-size helpers.
; CLEAN-ROOM: every constant, address and algorithm here traces to a public source
; or a black-box oracle probe; nothing is derived from disassembly. See zerobas's disk/PROVENANCE.md.

; --- shared page-0 main-ROM inter-slot helpers (CONOUT M8 + int_h A-2) ----------
; br_mainin_tmpl (below) pages the main BIOS ROM into page 0; its callers keep the $A8 to go back to on the stack. The main-ROM slot is read at runtime from EXPTBL[0] ($FCC1), the standard cell
; holding the slot id (bit7=expanded, [3:2]=subslot, [1:0]=primary). Sets page 0's primary to
; that primary and, if the slot is expanded, programs its page-0 subslot too. Only the page-0
; (and, transiently, page-3) $A8 fields move: page 1 (this ROM) keeps running and page 2 (the
; stack) survives, so call/ret is safe. Caller must be DI.
; Clobbers A,B,C,D,E,H,L.
; CLEAN-ROOM: EXPTBL/$FCC1, SLTTBL/$FCC5, the $A8 primary register and the $FFFF
; secondary protocol are documented MSX BIOS ABI (MSX2 TH ch.2/2.4); no oracle bytes.
; On the CF-3300 EXPTBL[0]=$00 (unexpanded), so the primary path is exercised; the expanded
; sub-path is spec-derived and not reachable there.

; --- conout_body - the real $5454 CONOUT (M8/8.67; char-reg fix M10/§8.80) ------
; Emit the char (in E) via the main-ROM CHPUT ($00A2). Reached from the $5454 veneer
; (jp conout_body). Pages the main ROM into page 0 (bios_in), calls CHPUT, restores
; (dirioin_done). DI spans the window; EI on exit.
;   in:  E = char ; out: A = char, BC/DE/HL/IX/IY preserved
; The char is read from E, not A: the relocated MSX-DOS kernel's per-char output loads E and
; leaves A=0, while the early MSXDOS.SYS sign-on passes it in both. E is the register common
; to both callers (black-box: the $7922-entry call sequence spells the sign-on text in E).
; CLEAN-ROOM: E=char is the MSX-DOS BDOS CONOUT (func 2) ABI convention; no oracle bytes.
;


; --- cpmver_body - the $41EF CPMVER canonical entry (M22a) -----------------------
; A := $22 (the published CP/M-2.2-compatibility version constant, map.grauw.nl _CPMVER),
; B := 0. HL is overwritten by the kernel's own exit mirror regardless ($F306 stays set,
; §5.2). The body is in disk/pageenv.asm.

; --- stime_body - the $55E6 STIME canonical entry (M22a) -------------------------
; A := 0 (success); B := H (hours); C := L (minutes) -- the published STIME contract's
; minimal valid-input path (map.grauw.nl); D/E (seconds/hundredths) untouched, matching the
; pinned oracle (§5.1 r2). Range validation (A:=$FF on out-of-range input) is not
; implemented: stock's invalid path was never observed (§8.2). The body is in disk/kernel-date.asm.

; ed_one -- one key read and done. The keys' routines end in a RET; under them on the stack: ed_key, the buffer.
ed_one:
                call    innoe_hold          ; (keeps BC, DE, HL: bios_in)
ed_do:                                      ; the key A
                push    hl
                push    bc
                ld      hl, ed_keys
                ld      bc, ed_jumps - ed_keys
                cpir
                jr      z, ed_found
                pop     bc
                pop     hl
                or      a                   ; one byte
ed_typed:                                   ; Cy = 1: a graphic character
                call    ed_put
                ret     c                   ; full: dropped
                bit     0, d
                ret     nz                  ; insert on: no template position used
; ed_del -- the template position past one character. Keeps BC, D.
ed_del:
                ld      a, (hl)
                dec     a
                call    z, ed_skip1         ; $01: its second byte too
; ed_skip1 -- the template position on by one byte, if any is left. Keeps A; Cy = 0.
ed_skip1:
                inc     e
                dec     e
                ret     z
                inc     hl
                dec     e
                or      a
                ret
ed_found:
                ld      c, ed_jumps - ed_keys - 1 ; (B = 0)
                add     hl, bc              ; the same place in ed_jumps
                ld      c, (hl)
                ld      hl, ed_del
                add     hl, bc
                pop     bc
                ex      (sp), hl
                ret                         ; to the key's routine, A = the key
; ed_right -- one template character into the line. Cy = 1: none left, or no room (the template position stays).
ed_right:
                inc     e
                dec     e
                scf
                ret     z
                ld      a, (hl)
                dec     a
                sub     1                   ; Cy: it is $01
                ld      a, (hl)
                jr      nc, er_put
                inc     hl
                ld      a, (hl)
                dec     hl
er_put:
                call    ed_put
                jr      nc, ed_del
                ret
ed_down:
                call    ed_right
                jr      nc, ed_down
                ret
ed_ins_go:
                jp      ed_ins              ; (disk/driver.asm)
ed_graph:                                   ; $01
                call    ed_second
                jr      c, ed_typed
                jr      ed_do               ; not a graphic character: the $01 dropped, the key as any other
ed_bs:
                call    ed_erase1
                bit     0, d
                ret     nz                  ; insert on: the template stays
                pop     af                  ; (ed_key)
eb_back:
                ex      (sp), hl            ; the template's length, from the buffer
                inc     hl
                ld      a, (hl)
                dec     hl
                ex      (sp), hl
                cp      e
                jr      z, ed_key           ; at the template's start
                dec     hl
                inc     e
                dec     hl
                ld      a, (hl)
                inc     hl
                dec     a
                jr      z, eb_back          ; behind a $01: that one too
                jr      ed_key
ed_sel:
                call    ed_find             ; A = how many bytes to copy
es_lp:
                ret     z
                push    af
                ld      a, (hl)
                or      a
                call    ed_put
                call    nc, ed_skip1
                pop     af
                dec     a
                jr      es_lp
ed_cls:
                call    ed_find             ; A = how many to skip
ec_lp:
                ret     z
                call    ed_skip1            ; (keeps A)
                dec     a
                jr      ec_lp
ed_esc:
                call    ed_erase1
                jr      nc, ed_esc
                pop     hl                  ; (ed_key)
ed_again:
                jp      ed_top
ed_home:
                call    ed_msg
                db      "@", 13, 10, "$"
                pop     hl                  ; (ed_key)
                call    ed_save             ; the line is the new template
                jr      ed_again
; Ctrl-C. DISKVE's high byte tells MSX-DOS from BASIC, as bdos_dskio's (0 under BASIC). Under MSX-DOS its break handler
; (brk_go, disk/pageenv.asm) echoes the `^C` itself through $535D and ends the program. Under Disk BASIC the program is
; left to BASIC's prompt (`Ok`, no `^C` echo) through READYR, the main ROM's published warm start at $409B (cc_basic).
; Evidence: evidence/f37dbufin_probe.py@75c35e018.
cc_break:
                ld      a, (DISKVE + 1)
                or      a
                ld      a, $03
                jp      z, cc_basic
                jp      brk_go
ed_lf_go:
                jp      ed_lf               ; (disk/kernel-chanrand.asm)
ed_cr:
                ld      e, a
                call    conout_body         ; CR: the CF-3300 leaves the cursor at column 0 of the line
                pop     hl                  ; (ed_key)
                call    ed_save
                ld      a, b                ; (ed_save keeps BC, HL = after the last character)
                cp      c
                ld      a, $0D              ; A = $0D, as both references answer BUFIN from $F37D
                jr      z, ecr_full         ; the line fills the buffer: its CR is not stored
                ld      (hl), a
ecr_full:
                pop     hl                  ; the buffer
                pop     hl
                pop     bc
ed_drop:
                ret
; con_sw -- a key A that is Ctrl-P ($10) or Ctrl-N ($0E): the printer echo on (1) or off (0), the CF-3300's values; Z, A = 0.
; Any other key: NZ, A kept.
con_sw:
                cp      $10
                jr      z, csw_set
                cp      $0E
                ret     nz
csw_set:
                sub     $0E                 ; (no borrow: CF = 0)
                rra
                ld      (PRN_ECHO), a
                xor     a
                ret
; fcb_mark_written -- what a WRITE does to the FCB at IX: +20..21 := the date (0821h on a CF-3300 as it
; starts), +22..23 := the time (0 without a clock), and +24's 40h cleared. Trashes A, BC, DE, HL
fcb_mark_written:
                call    stamp_now
                ld      (ix+20), e
                ld      (ix+21), d
                ld      (ix+22), l
                ld      (ix+23), h
fcb_wrote:
                res     6, (ix+24)
                ret
; The keys that have a routine, and in the same order the routines. Any other key, control keys as Ctrl-E and Ctrl-S too,
; is stored (cinl_echo shows ^E).
ed_keys:
                db      $0D                 ; Return
                db      $08, $1D            ; BS, LEFT
                db      $1C, $1F            ; RIGHT / ^\: one template character; DOWN / ^_: the rest
                db      $7F                 ; DEL: skips one
                db      $12                 ; INS / ^R: insert on / off (an inserted key uses no template position)
                db      $18, $0C            ; SELECT / ^X c: copies up to the next c; CLS / ^L c: skips up to it
                db      $0B                 ; HOME / ^K: `@`, a new line, the line is the template
                db      $1B, $15, $1E       ; ESC, ^U, UP: start over
                db      $01                 ; a graphic character's first byte
                db      $03, $0A            ; ^C, ^J
                db      $10, $0E            ; ^P / ^N: the printer echo
                db      $06                 ; ^F: dropped
ed_jumps:
                db      ed_cr - ed_del
                db      ed_bs - ed_del, ed_bs - ed_del
                db      ed_right - ed_del, ed_down - ed_del
                db      ed_del - ed_del
                db      ed_ins_go - ed_del
                db      ed_sel - ed_del, ed_cls - ed_del
                db      ed_home - ed_del
                db      ed_esc - ed_del, ed_esc - ed_del, ed_esc - ed_del
                db      ed_graph - ed_del
                db      cc_break - ed_del, ed_lf_go - ed_del
                db      con_sw - ed_del, con_sw - ed_del
                db      ed_drop - ed_del
; dta_push -- the DTA's address pushed, then dta_fnd: the DTA := FND_FCB. Clobbers HL.
dta_push:
                ld      hl, (DOS_DTAPTR)
                ex      (sp), hl
                push    hl
dta_fnd:
                ld      hl, FND_FCB
                jp      dta_set

; install_bridges -- p0_env_tab and the block to DE, the block's own addresses set to where it lies. They are assembled for BR_BASE, whose
; two pages occur as no other byte in it: every byte that is one of them is the high byte of such an address, and the distance is added.
; Out: HL = the copy of p0_env_tab. Clobbers A, BC, DE.
install_bridges:
                ld      hl, p0_env_tab
                ld      bc, int_h_hiram_end - p0_env_tab
                ldir
                ld      hl, -(BR_BASE + (int_h_hiram_end - int_h_hiram_tmpl))
                add     hl, de
                ex      de, hl              ; DE = the distance, HL = behind the copy
ib_lp:
                dec     hl
                ld      a, (hl)
                cp      low (WA_JMPTAB + 3) ; p0_env_tab's first byte
                ret     z
                and     $FE
                cp      high BR_BASE
                jr      nz, ib_lp
                dec     hl
                ld      a, (hl)
                add     a, e
                ld      (hl), a
                inc     hl
                ld      a, (hl)
                adc     a, d
                ld      (hl), a
                dec     hl
                jr      ib_lp
; p0_env_tab -- page 0's jumps for MSX-DOS (dos_go lays them): (cell, routine) pairs up to a 0. It lies in front of the block and is
; copied with it, so its addresses are fixed in the same pass; the copy's place is the interrupt stack's, free by the time of the
; first interrupt. Outside the FDC window. The first byte ends install_bridges' pass: no other byte of the block may be that one.
; Page 0 is zero (dos_go's fill) before these go in, as on the CF-3300 at the
; boot code's entry ($0000-$003F: vectors at $000C/$0014/$001C/$0024/$0030/$0038 only, every
; other byte 0; read black-box). The CF-3300's `jp 0` NOP-slides through the zeros, and
; CALCULUS reads $0006 as its TPA top (0 there; "Not enough TPA-memory" otherwise). There is no $0005 entry either: $F37D's door is a
; CALLF through the $0030 entry.
; CLEAN-ROOM: page-0 RAM read as RAM on the CF-3300; own code.
; Evidence: evidence/AE_bootp0_page0.out.
p0_env_tab:
                dw      WA_JMPTAB + 3, WA_SEG_RAM   ; the $F368 table's two MSX-DOS entries
                dw      WA_JMPTAB, WA_SEG_ROM
                dw      $000C, BR_RDSLT ; RST 8  RDSLT  -- page-3 bridges to the
                dw      $0014, BR_WRSLT ; RST 10 WRSLT     main BIOS's own entries
                dw      $001C, BR_CALS  ; RST 18 CALSLT    (br_cals_tmpl)
                dw      $0024, BR_ENASLT ; ENASLT
                dw      $0030, BR_CALLF ; RST 30 CALLF
                dw      $0038, BR_BASE  ; the interrupt, in high RAM: page 1 is the program's
                dw      0               ; end of table
; The interrupted stack can be anywhere, page 0 or 1 included (a program's own stack in its image): the
; bridge pages the main BIOS into page 0 and KEYINT's H.TIMI pages the disk ROM into page 1, either of which
; would unmap it. So the handler runs on its own stack and puts the caller's SP back before returning.
; A program's timer hook may page its RAM into page 0 and let interrupts in: then the handler is entered again from its own
; stack and goes on below what is there, as on the reference machines (evidence/intnest_ref.out). An interrupt takes 6 bytes of the
; program's stack; the references take 18.
int_h_hiram_tmpl:
                push    af
                push    hl
                ld      hl, BR_BASE         ; the stack's top is the block's start
                sbc     hl, sp              ; (the carry does not matter: SP is below it by two or more)
                ld      a, h                ; 0: SP is in the 256 bytes below it
                ld      hl, 0
                add     hl, sp
                or      a
                jr      z, ih_nested
                ld      sp, BR_BASE
ih_nested:      push    hl                  ; the caller's SP
                push    bc
                push    de
                di
                in      a, ($A8)
                push    af
                call    BR_MAININ           ; the main BIOS into page 0 (clobbers A..L)
                call    $0038               ; main-ROM KEYINT: ack + H.KEYI + H.TIMI + kb + JIFFY
                di                          ; close KEYINT's internal EI before un-mapping
                pop     af                  ; page 0: DOS's RAM again
                call    BR_P0OUT
                pop     de
                pop     bc
                pop     hl
                ld      sp, hl
                pop     hl
                pop     af
                ei
                ret
; What has to work from BASIC as well lies first, below FCB #0 ($DE90): BASIC's start writes the file blocks over the rest. A program
; that puts RAM into page 0 from BASIC can still use RDSLT, WRSLT, and CALSLT and RST $30 to a BIOS entry, as on six reference machines, and the
; interrupt, as on three of them (evidence/page0basic_ref.out).
; br_callf: RST 30h. Its inline operand gives IYH = the slot (IYL: don't care) and IX = the address, the return goes
; past it, and br_cals makes the call, not the BIOS's CALLF: that one maps the BIOS into page 0 for the call, and a
; boot code reading MSXDOS.SYS into its DTA at $0100 through the $F37D door (RST 30h, the CF-3300's) would then write
; it into the BIOS. A page-0 / page-3 target still takes the BIOS's CALSLT (br_cals). $80 is slot 0 with
; the BIOS paged in, whether slot 0 is expanded or not, as on the MSX2 machines and the VG-8020 with
; an external drive; the CF-3300 alone calls the RAM there (evidence/bootcallf_gen.out).
br_callf_tmpl:
                ex      (sp), hl            ; HL -> slot, lo, hi
                push    af
                ld      a, (hl)
                ld      iyh, a
                inc     hl
                ld      a, (hl)
                ld      ixl, a
                inc     hl
                ld      a, (hl)
                ld      ixh, a
                inc     hl                  ; the caller's return: past the operand
                pop     af
                ex      (sp), hl
                ; (falls into br_cals_tmpl)
; br_cals: CALSLT for a page-1 / page-2 target with page 0 left as the caller's RAM, so a DOS
; program's buffer below $4000 is not the BIOS while the callee writes it (GETDPB's DPB; the CF-3300
; runs the callee this way). Page 3 cannot switch itself, so the slot work goes through BR_ENASLT
; (maps the BIOS in for the switch only, restores page 0): save the caller's slot for page p, ENASLT
; the target, call it, ENASLT the caller's back. The save word rides the stack, so a callee that
; CALSLTs cannot clobber it. A page-0 or page-3 target uses the BIOS's CALSLT. Interrupts:
; BR_ENASLT leaves them off, as the CF-3300's CALSLT returns. Copied with the block;
; runs from page-3 RAM, so `jr` within and the BR_* / BC_* equates for every absolute reference to itself.
;   in: IYH = the slot, IX = the address, AF / BC / DE / HL for the target
; Evidence: evidence/getdpb_entry.out.
br_cals_tmpl:
                push    af
                ld      a, (WA_JMPTAB)      ; $C3 when MSX-DOS runs, or a boot sector's program
                sub     $C3
                jr      nz, brc_bios        ; BASIC: the BIOS's CALSLT for every page
                ld      a, ixh
                add     a, $40
                jp      m, BC_P12           ; page 1 or 2
brc_bios:       pop     af                  ; page 0 or 3: the BIOS's CALSLT
                push    hl
                ld      l, $1C              ; CALSLT, through the BIOS
                jr      br_go_tmpl
; The bridges' shared tail. br_go puts the BIOS into page 0 and calls the entry, with every register the caller's; br_back follows.
; In: L = the entry, below $0100; stack [HL][return]. The call's own operand holds the entry (BR_TGT).
br_wrslt_tmpl:
                push    hl
                ld      l, $14              ; WRSLT
                jr      br_go_tmpl
br_rdslt_tmpl:
                push    hl
                ld      l, $0C              ; RDSLT
br_go_tmpl:
                di
                ld      h, 0
                ld      (BR_TGT), hl
                push    af
                in      a, ($A8)
                ld      h, a                ; H = the caller's $A8, under the frame
                pop     af
                ex      (sp), hl
                push    af
                push    bc
                push    de
                push    hl
                call    BR_MAININ
                pop     hl
                pop     de
                pop     bc
                pop     af
br_call_tmpl:   call    $0000               ; the BIOS entry
; br_back -- where a bridged main-BIOS entry returns (br_go's frame). The caller's $A8 rides on the stack: a callee may page the BIOS
; in itself and reuse that cell. Only page 0 goes back (ENASLT's pages 1-2 stay as the BIOS
; set them); the interrupt state is the callee's, as the BIOS leaves it.
;   in: stack [saved $A8 in H][caller's return]
br_back_tmpl:
                ex      (sp), hl            ; H = the caller's $A8
                push    af                  ; the callee's answer
                ld      a, i                ; P/V = IFF2
                jp      pe, BR_BACK + (brb_iff - br_back_tmpl) ; the RAM copy (absolute)
                ld      a, i                ; a false 0 is possible, ask again
brb_iff:        push    af
                di
                in      a, ($A8)
                xor     h
                and     $FC
                xor     h                   ; page 0's primary from before the call, the other pages as they are
                ; ENASLT's A is the $A8 it set, and the BIOS set it with page 0 still the BIOS, so the
                ; caller would get $FC where the CF-3300 returns the final value ($FF with every page
                ; RAM; a disk's boot code reads it). The bridged entry is BR_TGT; RDSLT's and CALSLT's
                ; A are left alone. RDSLT and WRSLT likewise: their D is the $A8 at entry (and WRSLT's A
                ; too) -- the CF-3300 hands back the caller's, the bridge's BIOS call saw $FC.
                ; Evidence: evidence/sdsboot_ena_zb3.out.
                ld      l, a                ; L = the $A8 now written
                push    hl
                push    de
                push    bc
                call    BR_P0OUT            ; page 0: DOS's RAM again
                pop     bc
                pop     de
                pop     hl
                ld      a, (BR_TGT)
                cp      $18
                jr      nc, brb_a
                ld      d, l                ; RDSLT ($0C) and WRSLT ($14): D
brb_a:          bit     3, a
                jr      nz, brb_keep        ; RDSLT and CALSLT ($1C): A stays
                ld      a, l                ; WRSLT and ENASLT ($24): A
                ld      hl, 3
                add     hl, sp              ; [IFF af][callee af]: +3 = the callee's A
                ld      (hl), a
brb_keep:
                pop     af
                jp      po, BR_BACK_DI      ; interrupts were off: leave them off
                ei
br_back_di_tmpl:
                pop     af
                pop     hl
                ret
; br_p0out -- page 0 back as it was: A = the caller's $A8, whose page 0 is RAM (this code is entered through page 0's own vectors),
; or the BIOS under BASIC (dirioin_done). In slot 0 the RAM shares its primary slot with the BIOS: the subslot too, then.
; Caller DI; clobbers A..L. It runs from the ROM too, so it uses no address of the block.
br_p0out_tmpl:
                out     ($A8), a
                and     $03
                jr      z, bpo_sub
                ret
; br_mainin / br_p0in -- the page-0 switch, in RAM or from this ROM: the main BIOS (br_mainin) or the slot in C (br_p0in, ENASLT's
; page-0 case) into page 0. The caller keeps the $A8 to go back to.
; Caller DI; clobbers A..L.
br_mainin_tmpl:
                ld      a, (EXPTBL)
                ld      c, a
br_p0in_tmpl:
                ld      d, $03              ; page 0's field
; br_pnin -- ENASLT from page-3 RAM: slot C into the page whose 2-bit field D names ($03 / $0C / $30). The
; primary goes into $A8. An expanded slot's subslot goes into its secondary register ($FFFF) and SLTTBL[P], which
; this code reaches only when P is page 3's own primary: parking page 3 elsewhere would unmap it. Otherwise the
; subslot is left as it is and Cy = 1 (ENASLT's pages 1-2 then take the BIOS's). CLEAN-ROOM: MSX2 TH ch.2 slot
; registers and SLTTBL; own code.
;   in: C = the slot id (F000SSPP), D = the field; DI.   out: A = $A8, Cy = 1 subslot not reachable.
;   clobbers B, E, H, L.
br_pnin_tmpl:
                ld      a, c
                rrca
                rrca                        ; S first, then P
                ld      b, 2
; Both fields copied into all four 2-bit fields: H = S's, L = P's. A loop here and not a call: this code also
; runs from the ROM, through bios_in and dos_clear_screen, where no RAM copy of it exists.
bpn_x55:        and     $03
                ld      e, a
                rlca
                rlca
                or      e
                ld      e, a
                rlca
                rlca
                rlca
                rlca
                or      e
                ld      h, l
                ld      l, a
                ld      a, c
                djnz    bpn_x55
                ld      b, l                ; B = P in every field
                in      a, ($A8)
                ld      l, a
                xor     b
                and     d
                xor     l
                out     ($A8), a            ; the page's primary := P (Cy = 0)
                bit     7, c
                ret     z                   ; not expanded: done, A = $A8
                xor     b
                and     $C0
                jr      z, bpn_sub          ; (behind the part that has to work from BASIC)
br_closed:      nop                         ; The copy's byte here is the first of BASIC's file block 1, and 0 there says that
                                            ; the file is closed: a boot sector that lets BASIC run a statement (CALL SYSTEM)
                                            ; has BASIC close its files (disk/disk.asm checks the place).
                scf                         ; P is not page 3's primary: its $FFFF is out of reach
                in      a, ($A8)
                ret
br_low_end:
bpn_sub:
                ld      b, h                ; B = S in every field
                ld      a, ($FFFF)
                cpl                         ; reads inverted
                ld      l, a
                xor     b
                and     d
                xor     l
; A into the secondary-slot register of page 3's primary slot (C's bits 1-0) and into its mirror SLTTBL[P]: a
; BIOS that pages its sub ROM (C-BIOS MSX2: 3-0, page 0) restores the subslot from the mirror, so the mirror
; follows every $FFFF write that outlives the routine. Evidence: evidence/AE_msx2host_boottrace.out.
                ld      ($FFFF), a          ; the page's subslot := S
                ld      b, a
                ld      a, c
                and     $03
                add     a, low SLTTBL       ; $FCC5 + P: no carry (Cy = 0)
                ld      l, a
                ld      h, high SLTTBL
                ld      (hl), b             ; SLTTBL[P] follows
                in      a, ($A8)
                ret
bpo_sub:
                ld      a, (WA_JMPTAB)      ; $C3 when MSX-DOS runs, or a boot sector's program; $C9 under BASIC
                sub     $C3
                ld      hl, (RAMAD0)
                ld      c, l
                or      l                   ; MSX-DOS runs and its RAM is in slot 0: bits 1-0 clear
                and     $03
                jr      z, br_p0in_tmpl
                ret
br_enaslt_tmpl:
                push    bc
                push    de
                push    hl
                di
                ld      c, a
                ld      a, h
                cp      $40
                jr      c, bre_p0           ; page 0: the BIOS cannot switch the page it runs in
                cp      $C0
                jr      nc, bre_bios        ; page 3: this code's own page
                ld      d, $0C
                rlca
                jr      nc, bre_p12
                ld      d, $30
bre_p12:        call    BR_PNIN             ; pages 1-2 from here
                jr      nc, bre_out
bre_bios:       ld      a, c
                pop     hl
                pop     de
                pop     bc
                push    hl
                ld      l, $24              ; the BIOS's ENASLT: a subslot this code cannot reach
                jp      BR_GO
bre_p0:         call    BR_P0IN
bre_out:        pop     hl
                pop     de
                pop     bc
                ret
bcs_p12:                                    ; CALSLT to page 1 or 2 (AF on the stack)
                ld      a, ixh
                and     $C0
                push    hl
                push    de
                push    bc
                ld      d, a                ; D = the page's address high byte ($40 / $80)
                rlca
                rlca
                ld      b, a                ; B = p (1 / 2)
                call    BC_SLOT             ; C = the caller's slot for page p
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
bcs_tail:                                   ; (fdc_again, disk/driver.asm, uses these three in the ROM)
                pop     af
                pop     hl                  ; the target's answer, every register
                ret
; bc_slot -- C := the slot that is in page B (1-3), as F000SSPP. B, DE kept; A, HL clobbered.
bc_slot_tmpl:
                in      a, ($A8)
                call    BC_FIELD
                ld      c, a                ; C = the caller's primary slot for page p
                ld      hl, EXPTBL
                add     a, l
                ld      l, a
                bit     7, (hl)
                ret     z                   ; not expanded: the primary is the slot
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
                ret
bc_field_tmpl:                              ; A := (A >> 2B) AND 3 (B = p, kept)
                push    bc
bcf_lp:
                rrca
                rrca
                djnz    bcf_lp
                pop     bc
                and     3
                ret
; ram_low -- pages 0 and 1 of RAMAD0-3 for set_ramad (disk/init.asm). In: A = 15, D and E = NO_RAM. Every slot is tried from 3-3
; down to 0-0, so the lowest with RAM stays, and page 0 ends in the BIOS's own slot. A slot that is not expanded is tried four times,
; last with SS = 0. Interrupts are on again at the end.
ram_low_tmpl:
                ld      b, a                ; %0000SSPP
                and     3
                ld      hl, EXPTBL
                add     a, l                ; (EXPTBL + 3 does not carry)
                ld      l, a
                ld      a, (hl)
                and     $80
                or      b
                ld      c, a                ; the slot
                ld      hl, 0
                call    RAM_TST
                jr      nz, rlo_p1
                ld      e, c
rlo_p1:
                ld      h, $40              ; page 1
                call    RAM_TST
                jr      nz, rlo_next
                ld      d, c
rlo_next:
                ld      a, b
                sub     4                   ; the subslot below
                jr      nc, ram_low_tmpl
                add     a, 15               ; the slot below, SS = 3
                cp      12
                jr      nc, ram_low_tmpl
                ld      (RAMAD0), de
                ld      a, (HOOK_SLOT)      ; this ROM back into page 1 (H = $40)
                call    BR_ENASLT
                ei                          ; INIT reads the disk next, with interrupts on
                ret
; ram_tst -- Z: slot C has RAM at HL. The byte is inverted, looked at and put back; the slot stays in the page. BC, DE, HL kept.
ram_tst_tmpl:
                push    bc
                push    de
                push    hl
                ld      a, c
                call    BR_ENASLT
                pop     hl
                ld      a, (hl)
                cpl
                ld      (hl), a
                cp      (hl)
                cpl
                ld      (hl), a
                pop     de
                pop     bc
                ret
bc_jpix_tmpl:
                jp      (ix)
int_h_hiram_end:                            ; BC_TMP lies behind the block's copy (disk/pageenv.asm)
; g_init -- INIT behind another disk ROM: the RAM, our drives behind those already in DRVTBL and DPBLIST, and H.TIMI for
; the motor. One drive counts as two letters unless $F33F is 0, which the first disk ROM leaves with CTRL held at power-on.
; Evidence: evidence/fardrive_calls.out, evidence/dos2k_slave_which.out.
;   in: the INIT's AF on the stack (A = our slot byte)
g_init:
                ld      hl, (HIMEM)
                ld      de, -G_CELLS
                add     hl, de
                push    hl
                ld      de, G_CELLS - G_SIZE
                add     hl, de
                call    lr_stk              ; HIMEM, the stack and MS-BASIC's layout below it
                pop     de
                pop     af                  ; our slot
                push    af
                call    sw_put
                di
                call    g_x
                call    drv_find
                ld      (MOTOR_CNT), hl     ; := 0 (drv_find leaves HL so), and DSKCHG_CNT: the first DSKCHG says unknown
                ld      a, (DRV_NUM)
                ld      hl, DSK_CURDRV
                dec     a
                or      (hl)
                cp      1                   ; Cy: one drive, and it doesn't count as two
                sbc     a, a
                add     a, 2
                pop     de                  ; D = our slot
                push    de
                ld      e, a
                push    de
                call    g_x
                xor     a
                call    ent_of              ; the first free entry: HL; C = the drives before
                pop     de
                call    st_de               ; the drives, our slot
                ld      b, 0
                ld      hl, DPBLIST
                add     hl, bc
                add     hl, bc
                ld      de, (HIMEM)
                call    gin_dpb
                call    gin_dpb
                ld      hl, DEVICE
                ld      a, (hl)
                inc     (hl)
                ld      e, a
                add     a, a
                add     a, e
                add     a, low DRVINT
                ld      e, a
                ld      d, high DRVINT      ; DRVINT's entry DEVICE: what was in H.TIMI. A DOS 2 kernel moves the entries
                call    timi_to             ; one down when the ROM scan is over: ms_timi goes by DRVTBL
                ld      hl, H_TIMI
                ld      de, ms_timi
                pop     af                  ; our slot
                call    hook_a
                ei
                ret
; dio_drv -- the DSKIO entry (dskio_phy): the drive, then dskio_ext with its registers.
dio_drv:
                call    gate
                jp      nz, g_io
                push    af                  ; Cy = the direction
                call    drv_sel
                pop     af
; dskio_ext: the $4010 DSKIO entry (disk/init.asm). A WRITE through it (Cy = 1) comes from outside the engine
; (a disk tool's PHYDIO) and may hit the FAT span, so it invalidates the image first, without looking at which
; sectors the caller writes. A read leaves it. Registers as dskio takes them.
; Evidence: evidence/AE_dc_padwatch.out.
dskio_ext:
                push    af                  ; Cy = the direction
                ld      a, c                ; a media byte below $F8 is refused: A 12, Cy 1, B as asked
                cp      $F8                 ; as the CF-3300, with a disk or without
                                            ; (evidence/AE_media_sweep.out)
                jp      c, dxe_bad          ; zerobas's own C 0 calls go to dskio
                pop     af
                push    af
                call    c, img_inval        ; a write: the image first
                                            ; the last sector must fit 16 bits, then dskio
; A transfer whose last sector DE + B - 1 (B 0: 256) does not fit 16 bits is
; refused before any sector: A 2 (not ready), Cy, B as asked, as the reference (disk/docs/bios/DSKIO.md, Errors).
; Evidence: evidence/XDSK6_run1.out.
                push    hl
                ld      a, b
                dec     a
                ld      l, a
                ld      h, 0                ; HL = B - 1
                add     hl, de              ; Cy: the last sector is past $FFFF
                pop     hl
                jp      c, dxw_bad
                pop     af
; The last step. B 0 counts as 256, as on both references (the count runs down from 0 in 8 bits:
; one sector read from 1439, then error 2 with B $FF): two runs of 128, the second from DE + 128 with the same HL
; (128 x 512 is 64 KB). Our own engine calls dskio directly, where B 0 transfers nothing.
; Evidence: evidence/XDSK1_cf3300.out (case 04), docs/bios/PHYDIO.md R-PD-PAST.
                inc     b
                dec     b                   ; (the carry, the direction, kept)
                jp      nz, dskio
                push    af
                push    bc
                push    hl
                push    de
                ld      b, 128
                call    dskio
                pop     hl                  ; the sector
                jp      c, db_fail
                ld      de, 128
                add     hl, de
                ex      de, hl              ; DE + 128
                pop     hl
                pop     bc
                ld      b, 128
db_go:
                pop     af
                jp      dskio               ; its B left is the whole count's
dxw_bad:                                    ; disk/runtime.asm's: A = 2, Cy
                pop     af
                jp      fsr_no
                include "guest.asm"
                IF (FDC_WIN_HI - $7FC0)
FDC_WIN_PIN_IS_LITERAL: equ the_pin_below_is_FDC_WIN_HI_spelled_out_for_the_placer_and_the_wall_check
                ENDIF
FAR_PART        defl    6
                include "far.asm"
; row_is0 -- HL = file 0's row less the row at IX: Z for file 0. Clobbers A, DE, HL.
row_is0:
                call    dout_slot0
                push    ix
                pop     de
                or      a
                sbc     hl,de
                ret
; dw_dev -- A := the device of the FCB IX: CON 0 (its +24 $FF, or $BF after its read's ^Z), PRN $3C, LST $3D; Z = CON.
dw_dev:
                ld      a, (ix+24)
                inc     a
                and     $3F
                ret
; The line ends with its CR, so "Invalid date" opens with the LF and stands right under it; the question opens
; with CR LF, below the cleared screen's top row as below "Invalid date" (the VG-8020's rows).
; Evidence: evidence/AE_bootdate_edit.out.
bd_invalid:     db      10, "Invalid date"      ; runs on into the question
bd_prompt:      db      13, 10, "Enter date (", 0
; The three orders, 16 bytes apart (bd_ask), with a routine in each gap. The first is 年-月-日, as graphic characters.
bd_orders:      db      1, $48, "-", 1, $41, "-", 1, $47, "):", 0
; derr -- A = the pending disk error's code (DISKOP_ERR), Z: none.
derr:
                ld      a, (DISKOP_ERR)
                or      a
                ret
                db      "M-D-Y):", 0
; bd_sep -- step past the character at DE. Out: CF = 0: `-`, `/` or `.`, A = 0..2 for the three; else CF = 1.
bd_sep:
                ld      a, (de)
                inc     de
                sub     '-'                 ; `-`, `.` and `/` are consecutive codes
                cp      3
                ccf
                ret
                db      "D-M-Y):", 0
                IF (bd_orders / 256 - (bd_orders + 32) / 256)
BD_ORDERS_CROSS_A_PAGE: equ bd_ask_steps_through_them_in_L_alone
                ENDIF
                IF ($ > FDC_WIN_LO)
CODE_RUNS_INTO_THE_FDC_WINDOW: equ code_below_the_window_must_end_at_FDC_WIN_LO
                ENDIF
                ds      $7FC0 - $, $00      ; FDC_WIN_HI: skip OVER the dead FDC window
; fw_done -- fren_wild's end (disk/kernel.asm), [idx][cnt] dropped: A =
; $FF when nothing was renamed, else 0.
fw_done:                                    ; Z = nothing renamed (fw_end's `or`)
                jp      z, ds_none          ; nothing matched: $FF
fw_hl0:                                     ; (fdel_body's and wrrnd_zero's exit too)
                call     clr_f306   ; dispatcher-flag rule
                ld      h, a
                ld      l, a                ; HL = 0, as the CF-3300 leaves it (BDOSX3 rec 14)
                ret
; g_prm -- the prompt for drive A. It must stay a routine: a kernel of MSX-DOS 2 has its prompt at $F24F, drops one return
; address and goes back to g_sel. The RET that MSX-DOS 1 has there comes back here. Evidence: evidence/dos2k_second_hbf700p.out.
g_prm:
                add     a, 'A'
                call    $F24F
                jp      dsl_ask
                ds      $7FD1 - $, $00
; conout_body's stub + conout_tab (below the window) reach conout_emit_e by absolute call.
; The `ds` above pins it at $7FD1, above the window top $7FBF, so its own instruction fetches
; never read FDC registers; the IF guard below fires loudly if it would start in or below the
; window. Spec: tier2-m22b-slice2-reloc-spec.md.
                IF ($ < FDC_WIN_HI)
CONOUT_EMIT_IN_HOLE: equ conout_emit_e_would_start_in_or_below_the_FDC_register_window
                ENDIF
; conout_emit_e -- CHPUT the char in E via the inter-slot window above, then maintain the
; logical column at $F237 (ce_col). The column work runs INSIDE this routine's HL push/pop
; guard, so conout_body keeps its BC/DE/HL/IX/IY-preserved contract (the kernel console loop
; holds its string pointer in HL). $F237 is a page-1 kernel-ABI DATA cell shared across every
; output path (func-2/func-9/BUFIN-echo, §5.5), addressed by its literal address.
; CLEAN-ROOM: the do-while tab rule + column semantics are derived from OUR OWN injected
; TABTEST files' observable output + the published _CONOUT contract; no stock bytes decoded.
;   in: E=char ; out: A = the UPDATED $F237 column (NOT the char -- the TAB loop tests
;   A & 7; conout_body's normal path reloads the char via `ld a,e`); BC/DE/HL/IX/IY preserved.
conout_echo:                                ; with Ctrl-P's printer echo on, the char goes to the printer first: a TAB as its spaces
                ld      a, (PRN_ECHO)
                dec     a                   ; only when exactly 1: under BASIC the cell keeps the RAM fill $FF
                call    z, lstout_body      ; keeps BC/DE/HL
conout_emit_e:
                call    bios_in             ; no interrupt while the BIOS is half-mapped (E kept)
                ld      a, e                ; the character arrives in E ($5454 CONOUT contract)
                call    $00A2               ; CHPUT - emit A; preserves all registers
                jp      ce_col              ; the column rule (ce_col) and this routine's exit: A := the
                                            ; updated column. A JP, not a call: no deeper on the stack than
                                            ; before -- a `call` here (2 B more) broke calculus.dsk's boot loader
; ldir_11 -- LDIR of 11 bytes.
ldir_11:
                ld      bc,11
                ldir
                ret
; const_take -- const_body's: the waiting key out of the BIOS buffer (CHGET) into the hold; A = $FF.
const_take:
                call    $009F
                ld      (HOLD_K), a
                ld      a, $FF
cch_gone:
                ld      (HOLD_F), a         ; A = 0 ($FF from const_take)
                ret

; --- pad to a full 16 KB page ($4000-$7FFF) --------------------------------



; rrnd_position / rdrnd_body / wrrnd_body: MSX-DOS 1 RDRND ($21) and WRRND ($22), the bodies of the
; canonical entries $4788 / $4793. Entry: DE = the kernel's copy of the FCB (IX once fcb_ix / dev_wr128 ran);
; the random record is +33..34 (r0, r1).
;
; rrnd_position is SEQREAD's positioner (srd_pos) entered with the random record instead of EX * 128 + CR:
; from the FCB's own size, chain start and running cluster, no directory or FAT re-read. Cy = 1: the record
; starts at or past the end of the file (or the disk is unreadable). Cy = 0: SECTOR_BUF holds the record's
; sector, RDBLK_BUFPOS its place in it. RDRND then delivers it as
; SEQREAD does (bsr_have); WRRND writes over it and holds the sector, or, past the end, grows the file
; through WRBLK (wrrnd_ext).
;
; Exit: A = 0, HL = 0 on success. Both set CR := r0 MOD 128 and EX := RR >> 7, as the references do.
rrnd_position:
                call    rr_rec              ; HL = the record (r0 / r1)
                ld      a, (ix+35)          ; a third byte: 8 MB or more, past the end of any file
                or      a
                scf
                ret     nz
                jp      srd_hl
                ds      $8000 - $, $00
