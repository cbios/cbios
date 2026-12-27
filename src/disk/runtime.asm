; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
; Part of zerobas-disk, included by disk.asm (build with `pasmo -I disk`).
; Page-3 RAM templates and bodies: the console entries (conout_body, dirio_in_body,
; const_body, conin_line_body); the int_h_hiram template (the live $0038 handler) with
; the br_* bridge templates that share its RAM block; dos_go; install_dos_env;
; relocated FCB and file-size helpers.
; CLEAN-ROOM: every constant, address and algorithm here traces to a public source
; or a black-box oracle probe; nothing is derived from disassembly. See zerobas's disk/PROVENANCE.md.

; --- shared page-0 main-ROM inter-slot helpers (CONOUT M8 + int_h A-2) ----------
; br_mainin_tmpl (below) saves the current $A8 to PG_SV_A8 and pages the main BIOS ROM into
; page 0. The main-ROM slot is read at runtime from EXPTBL[0] ($FCC1), the standard cell
; holding the slot id (bit7=expanded, [3:2]=subslot, [1:0]=primary). Sets page 0's primary to
; that primary and, if the slot is expanded, programs its page-0 subslot too. Only the page-0
; (and, transiently, page-3) $A8 fields move: page 1 (this ROM) keeps running and page 2 (the
; stack) survives, so call/ret is safe. Caller must be DI and pair it with pg0_mainrom_out.
; Clobbers A,B,C,D,E,H,L.
; CLEAN-ROOM: EXPTBL/$FCC1, SLTTBL/$FCC5, the $A8 primary register and the $FFFF
; secondary protocol are documented MSX BIOS ABI (MSX2 TH ch.2/2.4); no oracle bytes.
; On the CF-3300 EXPTBL[0]=$00 (unexpanded), so the primary path is exercised; the expanded
; sub-path is spec-derived and not reachable there.

; pg0_mainrom_out is in disk/fat.asm.

; --- conout_body - the real $5454 CONOUT (M8/8.67; char-reg fix M10/§8.80) ------
; Emit the char (in E) via the main-ROM CHPUT ($00A2). Reached from the $5454 veneer
; (jp conout_body). Pages the main ROM into page 0 (br_mainin_tmpl), calls CHPUT, restores
; (pg0_mainrom_out). DI spans the window; EI on exit.
;   in:  E = char ; out: A = char, BC/DE/HL/IX/IY preserved
; The char is read from E, not A: the relocated MSX-DOS kernel's per-char output loads E and
; leaves A=0, while the early MSXDOS.SYS sign-on passes it in both. E is the register common
; to both callers (black-box: the $7922-entry call sequence spells the sign-on text in E).
; CLEAN-ROOM: E=char is the MSX-DOS BDOS CONOUT (func 2) ABI convention; no oracle bytes.
;
; $5454 is the canonical BDOS $06 DIRIO entry (BDOS $02 CONOUT comes in at $53A7). Output through it is raw: the
; console column ($F237) is left alone whatever C and $F306 hold, for the DOS's DIRIO calls and for direct callers
; such as the early sign-on alike (evidence/C54_run.out). Output through conout_body gets the console checks, the
; printer echo, TAB expansion and the column count.
; The caller's AF is pushed first, before anything touches flags: callers rely on their entry
; flags surviving the call (the kernel path tests them for line-wrap bookkeeping).
; dirio54 -- the $5454 entry: E = $FF reads a key (or 0) without waiting, echo or a ^C check, for every
; caller and whatever C holds, as on the references; any other E is written raw (conout_dirio_out).
; BDOS $02 at $53A7 still prints $FF.
; Evidence: evidence/DIRIO54_run.out.
c54_in:
                pop     af
; --- dirio_in_body - the $5454/$06 DIRIO input direction (M22a) ------------------
; Non-blocking read: CHSNS ($009C); if a key is queued, CHGET ($009F) it (no echo, per the
; published DIRIO contract) and return A=char; else A=$00. B/C/D/E survive (§5.3); HL is
; overwritten by the kernel's own exit mirror regardless (§5.2).
; CLEAN-ROOM: published DIRIO contract (map.grauw.nl) + CHSNS ($009C, the same
; documented MSX BIOS class as CHGET/CHPUT already used here); no oracle bytes.
dirio_in_body:
                call    const_body          ; a waiting key into an empty hold; A = 0, Z: none held
                ret     z
                                            ; the held key, the hold emptied
; hold_get -- the console's held key (const_body, disk/runtime.asm): Z: A = the key, the hold emptied; NZ: none
; held (A clobbered). Other registers kept.
hold_get:
                ld      a, (HOLD_F)
                inc     a                   ; $FF -> 0
                ret     nz
                ld      (HOLD_F), a
                ld      a, (HOLD_K)
                ret
; conout_tab ($09): emit spaces to the next 8-column stop (at least one). conout_emit_e does
; col++ per space and returns A = the new column, so the loop re-tests A & 7. The stop is the
; LOGICAL column ($F237), not the screen cursor (§5.3). Exits A=$00 as stock does (§8.1).
; do{ emit ' '; col++ }while(col&7).
conout_tab:
                push    de                  ; preserve caller DE (loop clobbers E with $20)
conout_tab_loop:
                ld      e, $20              ; a space
                call    conout_emit_e       ; CHPUT ' ' + col++ ; returns A = the new column
                and     $07                 ; stop at an 8-column boundary
                jr      nz, conout_tab_loop
                pop     de                  ; restore caller DE
                pop     af                  ; restore caller AF/flags (pushed at conout_body entry)
                ld      a, 0                ; exit A := $00 (stock's post-TAB value, §8.1)
                ret


; --- const_body - the $543C CONST canonical entry (M22a) -------------------------
; A = $FF with a key held or waiting, else 0, as the references: a waiting key is TAKEN out of the BIOS buffer
; (CHGET) into the hold (HOLD_F / HOLD_K, the CF-3300's cells), which every input call serves first; with one
; held already nothing more is taken. Z iff A = 0. B / C / D / E / HL kept. Console output calls it too
; (co_ctl): any output takes a waiting key into an empty hold, as on the references.
; Evidence: evidence/HOLDCELL_run.out, evidence/XBCON2_run2.out.
; CLEAN-ROOM: published CONST contract (map.grauw.nl) + CHSNS / CHGET; the hold measured black-box; no oracle bytes.
const_body:
                ld      a, (HOLD_F)
                or      a
                ret     nz                  ; one held: $FF, nothing taken
                call    bios_in
                call    $009C               ; CHSNS: A=$00 empty / nonzero ready (BIOS ABI)
                or      a
                call    nz, const_take      ; take it: A = $FF (below)
                jp      dirioin_done


; --- cpmver_body - the $41EF CPMVER canonical entry (M22a) -----------------------
; A := $22 (the published CP/M-2.2-compatibility version constant, map.grauw.nl _CPMVER),
; B := 0. HL is overwritten by the kernel's own exit mirror regardless ($F306 stays set,
; §5.2). The body is in disk/pageenv.asm.

; --- stime_body - the $55E6 STIME canonical entry (M22a) -------------------------
; A := 0 (success); B := H (hours); C := L (minutes) -- the published STIME contract's
; minimal valid-input path (map.grauw.nl); D/E (seconds/hundredths) untouched, matching the
; pinned oracle (§5.1 r2). Range validation (A:=$FF on out-of-range input) is not
; implemented: stock's invalid path was never observed (§8.2). The body is in disk/kernel-date.asm.

; --- conin_line_body - the $50E0 CONIN line routine (disk/docs/bdos/BUFIN.md) ---
; BDOS $0A's line read, with the template keys, as the CF-3300 does it (evidence/AE_buftmpl.out, AE_buftmpl_watch.out):
; the template is the buffer as it arrives ([DE+1] the count, [DE+2..] the characters; a count above the length [DE+0]
; is none), left untouched while keys are typed; the line is built at ED_LINE ($F459, the CF-3300's own address) and
; written into the buffer at Enter -- count, characters, CR. The state is in registers, as the CF-3300's:
; B the line's length, C the maximum, D the insert flag, E the template characters left, HL the template pointer.
;   RIGHT / ^\ one template character; DOWN / ^_ the rest; DEL skips one; INS / ^R toggles insert (an inserted key
;   uses no template position; a typed key otherwise uses one); SELECT / ^X c copies up to the next c, CLS / ^L c skips
;   up to it (the search starts after the current character); HOME / ^K echoes @ and a new line and makes the line
;   the template; ESC / ^U start over; BS / LEFT erase one character and, insert off, back the template up one; UP
;   nothing. The other control keys go to cinl_ctl (disk/kernel-dskfmt.asm): ^C, ^P / ^N, and the stored rest.
; CLEAN-ROOM: the published BDOS $0A buffer layout and black-box readings (keys in; the buffers, the screen, and the
; write addresses and registers of the copy into the buffer out). No stock routine read or decoded.
;   in:  DE = buffer base ; out: buffer filled (func-$0A layout); BC/DE/HL preserved
conin_line_body:
                push    bc
                push    hl
                ld      (CONIN_BUF), de
                ex      de, hl
                ld      a, (hl)
                ld      c, a                ; C = the maximum
                inc     hl
                cp      (hl)
                jr      nc, ed_top          ; the count fits: the template
                ld      (hl), 0             ; above the length: none
ed_top:                                     ; (ESC / ^U / HOME start over here)
                ld      hl, (CONIN_BUF)
                inc     hl
                ld      e, (hl)             ; E = the template's length
                ld      a, e
                ld      (ED_TLEN), a
                inc     hl                  ; HL = its first character
                ld      b, 0                ; an empty line
                ld      d, b                ; insert off
ed_key:
                call    innoe_hold          ; (keeps BC, DE, HL: bios_in)
                cp      $0D
                jp      z, ed_cr
                cp      $08
                jr      z, ed_bs
                cp      $1D                 ; LEFT
                jr      z, ed_bs
                cp      $1C                 ; RIGHT
                jr      z, ed_right
                cp      $1F                 ; DOWN
                jr      z, ed_down
                cp      $7F                 ; DEL
                jr      z, ed_del
                cp      $12                 ; INS / ^R
                jr      z, ed_ins
                cp      $18                 ; SELECT / ^X
                jr      z, ed_sel
                cp      $0C                 ; CLS / ^L
                jr      z, ed_cls
                cp      $0B                 ; HOME / ^K
                jr      z, ed_home
                cp      $1E                 ; UP: nothing
                jr      z, ed_key
                cp      $20
                jp      c, cinl_ctl         ; ^C ^P ^N ^U ESC; the rest come back to ed_typed
ed_typed:
                call    ed_put
                jr      c, ed_key           ; full: dropped
                inc     d
                dec     d
                jr      nz, ed_key          ; insert on: no template position used
ed_del:
                call    ed_skip1
                jr      ed_key
ed_down:
                call    ed_copy1
                jr      nc, ed_down
ed_right:
                call    ed_copy1
                jr      ed_key
ed_ins:
                ld      a, d
                xor     1
                ld      d, a
                jr      ed_key
ed_bs:
                call    ed_erase1
                inc     d
                dec     d
                jr      nz, ed_key          ; insert on: the template stays
                ld      a, (ED_TLEN)
                cp      e
                jr      z, ed_key           ; at the template's start
                dec     hl
                inc     e
                jr      ed_key
ed_sel:
                call    ed_find             ; A = how many to copy
es_lp:          dec     a
                jp      m, ed_key
                call    ed_copy1            ; (keeps A)
                jr      es_lp
ed_cls:
                call    ed_find             ; A = how many to skip
ec_lp:          dec     a
                jp      m, ed_key
                call    ed_skip1            ; (keeps A)
                jr      ec_lp
ed_home:
                call    ed_msg
                db      "@", 13, 10, 0
                call    ed_save             ; the line is the new template
                jp      ed_top
; ed_copy1 -- one template character into the line. Cy = 1: none left, or the line is full. Keeps A.
ed_copy1:
                inc     e
                dec     e
                scf
                ret     z
                push    af
                ld      a, (hl)
                call    ed_put
                jr      c, ec1_full         ; full: the template position stays
                pop     af
; ed_skip1 -- the template position on by one, if any is left. Keeps A; Cy = 0.
ed_skip1:
                inc     e
                dec     e
                ret     z
                inc     hl
                dec     e
                or      a                   ; (ed_copy1's pushed flags had Cy set)
                ret
ec1_full:       pop     af
                scf
                ret

; install_dos_env -- at every DOS entry (lay_page0_env), on every host: page 0 zeroed, the
; $0038 handler and the slot bridges to INT_H_HIRAM (one block). Built here and not at
; init: INT_H_HIRAM is BASIC's RAM until MSX-DOS starts.
install_dos_env:
                ld      hl, $0000           ; page 0 zeroed first
                ld      bc, $003F
                xor     a
                call    fill
                call    put_block
                dw      int_h_hiram_end - int_h_hiram_tmpl, INT_H_HIRAM
; The interrupted stack can be anywhere, page 0 or 1 included (a program's own stack in its image): the
; bridge pages the main BIOS into page 0 and KEYINT's H.TIMI pages the disk ROM into page 1, either of which
; would unmap it. So the handler runs on its own stack and puts the caller's SP back before returning.
int_h_hiram_tmpl:
                ld      (INT_SP_SAVE), sp
                ld      sp, INT_STK_TOP
                push    af
                push    bc
                push    de
                push    hl
                di
                call    BR_MAININ           ; the main BIOS into page 0 (clobbers A..L)
                call    $0038               ; main-ROM KEYINT: ack + H.KEYI + H.TIMI + kb + JIFFY
                di                          ; close KEYINT's internal EI before un-mapping
                ld      a, (PG_SV_A8)       ; page 0: DOS's RAM again
                out     ($A8), a
                pop     hl
                pop     de
                pop     bc
                pop     af
                ld      sp, (INT_SP_SAVE)
                ei
                ret
; br_mainin / br_p0in -- the page-0 switch, in RAM or from this ROM: the main BIOS (br_mainin) or the slot in C (br_p0in, ENASLT's
; page-0 case) into page 0, the caller's $A8 kept in PG_SV_A8 (br_go and the interrupt bridge restore from it).
; Caller DI; clobbers A..L.
br_mainin_tmpl:
                ld      a, (EXPTBL)
                ld      c, a
br_p0in_tmpl:
                in      a, ($A8)
                ld      (PG_SV_A8), a       ; the caller's $A8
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
                scf
                jr      nz, bpn_out         ; P is not page 3's primary: its $FFFF is out of reach
                ld      b, h                ; B = S in every field
                ld      a, ($FFFF)
                cpl                         ; reads inverted
                ld      l, a
                xor     b
                and     d
                xor     l
; bpn_sub -- A into the secondary-slot register of page 3's primary slot (C's bits 1-0) and into its mirror SLTTBL[P]: a
; BIOS that pages its sub ROM (C-BIOS MSX2: 3-0, page 0) restores the subslot from the mirror, so the mirror
; follows every $FFFF write that outlives the routine. Evidence: evidence/AE_msx2host_boottrace.out.
bpn_sub:
                ld      ($FFFF), a          ; the page's subslot := S
                ld      b, a
                ld      a, c
                and     $03
                add     a, low SLTTBL       ; $FCC5 + P: no carry (Cy = 0)
                ld      l, a
                ld      h, high SLTTBL
                ld      (hl), b             ; SLTTBL[P] follows
bpn_out:        in      a, ($A8)
                ret
; br_back -- where a bridged main-BIOS entry returns (br_go's frame). The caller's $A8 rides on the stack, not in PG_SV_A8: a callee may page the BIOS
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
                ld      a, h
                and     $03
                ld      l, a                ; L = page 0's primary before the call
                in      a, ($A8)
                and     $FC
                or      l
                out     ($A8), a            ; page 0: DOS's RAM again
                ; ENASLT's A is the $A8 it set, and the BIOS set it with page 0 still the BIOS, so the
                ; caller would get $FC where the CF-3300 returns the final value ($FF with every page
                ; RAM; a disk's boot code reads it). The bridged entry is BR_TGT; RDSLT's and CALSLT's
                ; A are left alone. RDSLT and WRSLT likewise: their D is the $A8 at entry (and WRSLT's A
                ; too) -- the CF-3300 hands back the caller's, the bridge's BIOS call saw $FC.
                ; Evidence: evidence/sdsboot_ena_zb3.out.
                ld      l, a                ; L = the $A8 just written
                ld      a, (BR_TGT)
                cp      $24                 ; ENASLT: A
                jr      z, brb_a
                cp      $1C                 ; CALSLT: neither
                jr      z, brb_keep
                ld      d, l                ; RDSLT: D
                cp      $0C
                jr      z, brb_keep         ; WRSLT: D and A
brb_a:
                ld      a, l
                ld      hl, 3
                add     hl, sp              ; [IFF af][callee af]: +3 = the callee's A
                ld      (hl), a
brb_keep:
                pop     af
                jp      po, BR_BACK_DI      ; interrupts were off: leave them off
                pop     af
                pop     hl
                ei
                ret
br_back_di_tmpl:
                pop     af
                pop     hl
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
                jr      br_go_tmpl
bre_p0:         call    BR_P0IN
bre_out:        pop     hl
                pop     de
                pop     bc
                ret
; The bridges' shared tail. br_go puts the BIOS into page 0, then [target][BR_BACK][caller's $A8][caller's return],
; every register the caller's. In: L = the target, a BIOS entry below $0100; stack [HL][return]. BR_TGT and BR_HL are
; read before the target runs.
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
                pop     hl
                push    af
                push    bc
                push    de
                push    hl
                call    BR_MAININ
                pop     hl
                pop     de
                pop     bc
                pop     af
                ld      (BR_HL), hl
                ld      hl, (PG_SV_A8 - 1)  ; H = the caller's $A8
                push    hl
                ld      hl, BR_BACK
                push    hl
                ld      hl, (BR_TGT)
                push    hl
                ld      hl, (BR_HL)
                ret                         ; -> the BIOS entry
br_tgt_tmpl:    dw      0
br_hl_tmpl:     dw      0
bcs_old:
                pop     af
                push    hl
                ld      l, $1C              ; CALSLT, through the BIOS
                jr      br_go_tmpl
; br_callf: RST 30h. Its inline operand gives IYH = the slot (IYL: don't care) and IX = the address, the return goes
; past it, and br_cals makes the call, not the BIOS's CALLF: that one maps the BIOS into page 0 for the call, and a
; boot code reading MSXDOS.SYS into its DTA at $0100 through the $F37D door (RST 30h, the CF-3300's) would then write
; it into the BIOS. A page-0 / page-3 target still takes the BIOS's CALSLT (bcs_old). $80 is slot 0 with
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
; br_cals_tmpl: CALSLT for a page-1 / page-2 target with page 0 left as the caller's RAM, so a DOS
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
int_h_hiram_end:
                ret
                include "guest.asm"
                IF (FDC_WIN_HI - $7FC0)
FDC_WIN_PIN_IS_LITERAL: equ the_pin_below_is_FDC_WIN_HI_spelled_out_for_the_placer_and_the_wall_check
                ENDIF
bdd_retry:
                pop     af
                pop     bc
                pop     de
                pop     hl
; bdos_dskio: dskio for the BDOS's own transfers (write_sector, dskio_calslt -> read_sector, RDABS / WRABS; never the
; published $4010, whose raw codes PHYDIO and Disk BASIC expect). Same interface as dskio. On an error, when a
; disk-error handler is installed (DISKVE ($F323) names a cell holding its address; init zeroes the high byte under
; BASIC (install_basic_hooks), MSX-DOS's own leaves $D609) the handler is entered as on the CF-3300 (black box):
; A = the drive, B = 1, C = DSKIO's code | 1 for a write. Its answer in C: 1 Retry (the same transfer again), 2 Abort (a
; warm boot: the CF-3300 lands at COMMAND.COM's prompt), 0 Ignore: Cy = 0 with A = $FF (dskio's own success leaves
; A = 0), so FMAKE carries on and RDABS / WRABS tell the two apart. With no handler: dskio's result, every register
; as it left it (BASIC's route).
; Evidence: evidence/AE_fbdrvtbl.out, evidence/AE_fberrp.out, evidence/XE2_ign_stock.out,
;   evidence/XE3_stock.out, evidence/XE4_scr_stock.out.
bdos_dskio:
                push    hl
                push    de
                push    bc
                push    af
                call    dskio_any
                jr      nc, bdd_drop
                push    af
                ; A failed transfer (a disk taken out, write-protected, unreadable): the next mount loads in full, not the 2-second skip.
                ; IMG_ST only: the geometry stays, since an Ignore lets the operation carry on with its geometry. A dirty image (bit 7)
                ; stays dirty (a failed data or directory write leaves the FAT changes pending, as the CF-3300's $50A9 writes them),
                ; and the full mount keeps it rather than read the disk's older FAT over it. A failed FAT write itself has cleared
                ; bit 7 first (img_flush).
                ld      hl, IMG_ST
                res     0, (hl)
                ld      a, (DISKVE + 1)     ; the key: a handler cell outside page 0
                or      a
                jp      nz, bdd_hand
                pop     af
bdd_drop:                                   ; drop the saved inputs; DE is dskio's scratch
                pop     de
                pop     de
                pop     de
                pop     de
                ret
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
                jp      z, dpe_8
                ld      e, $89
                cp      12
                ret     z
                ld      e, $01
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
                push    de
                push    hl
                ld      b, 128
                call    dskio
                pop     hl
                pop     de
                jp      db_more
FAR_PART        defl    6
                include "far.asm"
                IF ($ > FDC_WIN_LO)
CODE_RUNS_INTO_THE_FDC_WINDOW: equ code_below_the_window_must_end_at_FDC_WIN_LO
                ENDIF
                ds      $7FC0 - $, $00      ; FDC_WIN_HI: skip OVER the dead FDC window
; fw_done -- fren_wild's end (disk/kernel.asm): [idx][cnt] and the frame dropped; A =
; $FF when nothing was renamed, else 0.
fw_done:                                    ; Z = nothing renamed (fw_end's `or`)
                ld      hl, 12
                add     hl, sp              ; (keeps Z)
                ld      sp, hl              ; the frame dropped
                jp      z, fren_miss        ; nothing matched: $FF
fw_hl0:                                     ; (fdel_body's and wrrnd_zero's exit too)
                call     clr_f306   ; dispatcher-flag rule
                ld      h, a
                ld      l, a                ; HL = 0, as the CF-3300 leaves it (BDOSX3 rec 14)
                ret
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
conout_emit_e:
                ld      a, e                ; char arrives in E ($5454 CONOUT contract)
                ld      (CONOUT_CHAR), a    ; stash the char (A is needed for slot work)
                call    bios_in             ; no interrupt while the BIOS is half-mapped
                ld      a, (CONOUT_CHAR)
                call    $00A2               ; CHPUT - emit A; preserves all registers
                jp      ce_col              ; the column rule (ce_col) and this routine's exit: A := the
                                            ; updated column. A JP, not a call: no deeper on the stack than
                                            ; before -- a `call` here (2 B more) broke calculus.dsk's boot loader

; --- pad to a full 16 KB page ($4000-$7FFF) --------------------------------
; innoe_hold -- innoe_body's ($07 / $08, and CONIN's and BUFIN's read): the held key, else wait for one.
innoe_hold:
                call    hold_get
                ret     z
                call    bios_in
                jp      dirio_chget
; const_take -- const_body's: the waiting key out of the BIOS buffer (CHGET) into the hold; A = $FF.
const_take:
                call    $009F
                ld      (HOLD_K), a
                ld      a, $FF
                ld      (HOLD_F), a
                ret



; rrnd_position / rdrnd_body / wrrnd_body: MSX-DOS 1 RDRND ($21) and WRRND ($22), the bodies of the
; canonical entries $4788 / $4793. Entry: DE = the kernel's copy of the FCB (IX once fcb_ix / dev_wr128 ran);
; the random record is +33..34 (r0, r1).
;
; rrnd_position is SEQREAD's positioner (srd_pos) entered with the random record instead of EX * 128 + CR:
; from the FCB's own size, chain start and running cluster, no directory or FAT re-read. Cy = 1: the record
; starts at or past the end of the file (or the disk is unreadable). Cy = 0: SECTOR_BUF holds the record's
; sector, RDBLK_BUFPOS its place in it, BDOS_BYTESLEFT what the file has from it on. RDRND then delivers it as
; SEQREAD does (bsr_have); WRRND writes over it and holds the sector, or, past the end, grows the file
; through WRBLK (wrrnd_ext).
;
; Exit: A = 0, HL = 0 on success. Both set CR := r0 MOD 128 and EX := RR >> 7, as the references do.
rrnd_position:
                call    get_rr              ; HL = the record (r0 / r1)
                jp      srd_hl
                ds      $8000 - $, $00
