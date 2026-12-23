; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
; Part of zerobas-disk, included by disk.asm (build with `pasmo -I disk`).
; Page-3 RAM templates and bodies: the console entries (conout_body, dirio_in_body,
; const_body, conin_line_body); the int_h_hiram template (the live $0038 handler) with
; the br_* bridge templates that share its RAM block; dos_go; install_dos_env;
; relocated FCB and file-size helpers; gdp_ext.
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
                jr      dirio_in_body
dirio54:
                push    af
                ld      a, e
                inc     a
                jr      z, c54_in
                push    hl
                jp      conout_dirio_out    ; (disk/kernel-dskfmt.asm) pops HL, then AF
; --- dirio_in_body - the $5454/$06 DIRIO input direction (M22a) ------------------
; Non-blocking read: CHSNS ($009C); if a key is queued, CHGET ($009F) it (no echo, per the
; published DIRIO contract) and return A=char; else A=$00. B/C/D/E survive (§5.3); HL is
; overwritten by the kernel's own exit mirror regardless (§5.2).
; CLEAN-ROOM: published DIRIO contract (map.grauw.nl) + CHSNS ($009C, the same
; documented MSX BIOS class as CHGET/CHPUT already used here); no oracle bytes.
dirio_in_body:
                call    const_body          ; a waiting key into an empty hold; A = 0, Z: none held
                ret     z
                jp      hold_get            ; the held key, the hold emptied
; innoe_hold (below) jumps in here.
dirio_chget:
                call    $009F               ; CHGET: A := char (no echo, DIRIO contract)
; the shared exit of the console bodies: page the BIOS back out, keep A.
dirioin_done:
                push    af                  ; stash result across mainrom_out (clobbers A)
                call    pg0_mainrom_out
                ei
                pop     af
                jp      dbf_out             ; bios_in's order
; TAB expansion and the $F237 logical-column bookkeeping. The per-char emit
; (conout_emit_e) sits above the FDC window and is reached by absolute call.
; Contract: char in E, A := E.
conout_body:
                push    af                  ; preserve caller AF/flags before any check
conout_not_dispatch:
                call    co_ctl              ; a pending ^C / ^S under MSX-DOS (disk/kernel.asm)
cnd_echo:
                ld      a, (PRN_ECHO)       ; Ctrl-P's printer echo: the char to the
                dec     a                   ; printer too. Only when exactly 1: under BASIC the cell keeps
                call    z, lstout_body      ; the RAM fill $FF. lstout_body keeps BC/DE/HL.
                ld      a, e                ; char arrives in E ($5454 CONOUT contract)
                cp      $09                 ; TAB? -> expand to the next 8-column stop
                jr      z, conout_tab
                call    conout_emit_e       ; CHPUT the char + $F237 column bookkeeping
                pop     af                  ; restore caller AF/flags (pushed at entry)
                ld      a, e                ; return A := E (the emitted char, §5.1)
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
                jr      dirioin_done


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
ed_esc:                                     ; ESC / ^U (cinl_ctl): un-echo the line, start over
                call    ed_erase1
                jr      nc, ed_esc
                jp      ed_top
ed_home:
                call    ed_msg
                db      "@", 13, 10, 0
                call    ed_save             ; the line is the new template
                jp      ed_top
ed_cr:
                ld      e, a
                call    conout_echo         ; CR: the CF-3300 leaves the cursor at column 0 of the line (BC kept)
                call    ed_save
                ld      (hl), $0D           ; CR after the last character, as both references
                ld      a, (hl)             ; A = $0D, as both references answer BUFIN from $F37D
                pop     hl
                pop     bc
                ret
; ed_save -- the line into the buffer: [+1] := B, [+2..] := ED_LINE's B characters. Out: HL past the last.
; Keeps BC; trashes A, DE.
ed_save:
                ld      hl, (CONIN_BUF)
                inc     hl
                ld      (hl), b
                inc     hl
                ex      de, hl
                ld      hl, ED_LINE
                ld      a, b
                or      a
                jr      z, esv_0
                push    bc
                ld      c, b
                ld      b, 0
                ldir
                pop     bc
esv_0:          ex      de, hl
                ret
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
; br_back -- where a bridged main-BIOS entry returns (br_go's frame, or via the `jp` after
; BR_CFOP). The caller's $A8 rides on the stack, not in PG_SV_A8: a callee may page the BIOS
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
                cp      $14                 ; WRSLT: D and A
                jr      z, brb_wr
                cp      $0C                 ; RDSLT: D
                jr      nz, brb_keep
                ld      d, l
                jr      brb_keep
brb_wr:
                ld      d, l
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
int_h_hiram_end:

; --- dos_go — the DOS-only cells + the step-7 "load the system" call ---
; Defaults the date-format cells $F30D=01 / $F30E=00 (as stock's disk ROM, observed
; black-box): COMMAND.COM reads $F30E at PC $CDA7 to format the boot date, and left $FF the
; date prints malformed and the prompt loops. (tier2-gdate-spec.md)
; Also zeroes the printer-echo cell $F23B: the main-BIOS RAM scan leaves it $FF, and
; COMMAND.COM's DIR line-end code then treats it as "a list device is attached" and echoes
; each line's CR/LF through BDOS $05 LSTOUT (2 extra calls per file). Stock zeroes it once in
; this boot phase (black-box write at $57BE, docs/archive/disk/tier2-m27-lstout-spec.md);
; COMMAND.COM's own save/restore keeps it 0 afterwards.
; dos_go is step 7 for INIT and CALL SYSTEM (hk_system, kernel-basent.asm): RAM into page 0, the page-0
; vectors and the $F368 table, IX = the drive-A DPB, then the boot call; a data disk returns and page 0 is
; the BIOS again. INIT clears the screen first (dos_clear_screen); the CF-3300 returns to MSX-DOS from
; CALL SYSTEM without clearing it. boot_callc marks BASENT_REQ for the call; a disk that returns puts the
; old value back. The mark is DOS_TRY, not DOS_SIG: a boot code that
; cannot open MSXDOS.SYS jumps to $4022 from INSIDE this call, and $4022 must tell that apart
; from MSX-DOS's own `BASIC`. DOS_SIG is set when MSX-DOS really starts: MSXDOS.SYS calls
; $50A9 (w50a9_stub, kernel.asm), which no failing boot code does.
; Evidence: evidence/bootdate_run.out, evidence/callsystem_warm.out.
dos_go:
                di
                call    page0_ram_in
                call    lay_page0_env
                ld      ix,(DPBLIST)
                call    dos_handoff_keep
                jp      page0_ram_out
dos_handoff_keep:
                ld      hl, ($F30D)         ; save host $F30D/$F30E (date-format config)
                push    hl
                ld      a, ($F23B)          ; save host $F23B (printer-echo state)
                push    af
                xor     a
                ld      ($F23B), a          ; DOS default: $F23B = 0 (no printer echo)
                ld      ($F237), a          ; DOS default: $F237 = 0 (logical console column;
                                            ;   seeded before any output so TAB expansion starts
                                            ;   clean; DOS-console scratch, no host save/restore)
                ld      hl, $0001
                ld      ($F30D), hl         ; DOS default: $F30D=01, $F30E=00 (date format)
                scf                         ; Cy = 1 -> step-7 "load the system" entry
                ; the boot sector's step-7 call, as at hsy_boot
                ; z80flow: targets external reads=DE,HL,F
                call    boot_callc          ; DOS disk JPs into MSXDOS.SYS (no return)
                pop     af                  ; data disk returned: recover host $F23B
                ld      ($F23B), a
                pop     hl                  ; recover host values
                ld      ($F30D), hl
                ret                         ; the disk did not boot: the mark as it
                                            ; was before (disk/kernel-date.asm)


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
; install_dos_env -- at every DOS entry (lay_page0_env), on every host: page 0 zeroed, the
; $0038 handler and the slot bridges to INT_H_HIRAM (five pieces, end to end). Built here and not at
; init: INT_H_HIRAM is BASIC's RAM until MSX-DOS starts.
install_dos_env:
                ld      hl, $0000           ; page 0 zeroed first
                ld      de, $0001
                ld      bc, $003F
                ld      (hl), l
                ldir
                ld      hl, int_h_hiram_tmpl
                ld      de, INT_H_HIRAM
                ld      bc, int_h_hiram_end - int_h_hiram_tmpl
                ldir
                ld      hl, br1_tmpl
                ld      bc, br1_end - br1_tmpl
                ldir
                ld      hl, br2_tmpl
                ld      bc, br2_end - br2_tmpl
                ldir
                ld      hl, br5_tmpl
                ld      bc, br5_end - br5_tmpl
                ldir
                jp      install_br6         ; ... then br6
; ce_col -- conout_emit_e's logical column ($F237) after the char in CONOUT_CHAR, the
; CF-3300's rule (black-box, BDOSXL): printable +1; CR, FF and HOME ($0B) -> 0; BS,
; cursor-left ($1D) and DEL ($7F) -1 (also at 0: $FF, as the CF-3300); every other control
; code (LF, BEL, ESC ...) leaves it. DIRIO's output does not count at all (conout_dirio_out,
; disk/kernel.asm).
; CLEAN-ROOM: the published column cell and black-box readings (BDOSXL's ($F237) per case).
; Entered by conout_emit_e's JP, with its BC / DE / HL on the stack: it pops them and returns
; for it. Out: A = the column.
; Out: A = the column.
; Evidence: evidence/XL2_stock.out.
ce_col:
                ld      hl, $F237
                ld      a, (CONOUT_CHAR)
                cp      $7F
                jr      z, cec_dec          ; DEL: -1
                cp      $20
                jr      nc, cec_inc         ; printable: +1
                cp      $08
                jr      z, cec_dec          ; BS
                sub     $0B
                cp      3
                jr      c, cec_zero         ; HOME, FF, CR ($0B .. $0D; below $0B wraps high)
                cp      $1D - $0B
                jr      nz, cec_done        ; other control codes: unchanged
cec_dec:        dec     (hl)                ; BS, cursor-left, DEL: -2 here, +1 below
                dec     (hl)
cec_inc:        inc     (hl)
                jr      cec_done
cec_zero:       ld      (hl), 0
cec_done:       ld      a, (hl)
                jp      dirioin_done        ; page 0 back, EI, the pops
co_c:           cp      $03
                jp      nz, co_out          ; any other key: left in the buffer
                call    innoe_hold          ; take the ^C
; co_brk / cc_break -- a Ctrl-C under MSX-DOS, from the line input, CONIN / INNOE or console output: MSX-DOS's
; break handler (brk_go, disk/pageenv.asm), which echoes the `^C` itself through $535D.
co_brk:
cc_break:       jp      brk_go
; ms_blk -- HL = the block of file A (FILTAB's list): past MAXFIL is Bad file number (52), a closed one File
; not open (59). Clobbers DE.
ms_blk:
                ld      d,a
                ld      a,(MAXFIL)
                cp      d
                ld      a,52
                jr      c,msb_err
                ld      a,d
                call    ft_blk              ; HL = the block (disk/kernel-chanout.asm)
                ld      a,(hl)
                or      a
                ret     nz
                ld      a,59                ; File not open
msb_err:
                jp      hk_err_exit

; dnb -- k47b2_nextbyte's fetch (HL = BDOS_BYTESLEFT + 3): a file's next byte from its sector, or CON's next
; typed byte (dev_seek), a new line read when the held one is used up. Out: A = the byte, Cy = 0.
dnb:
                ld      a, (hl)
                sub     $80
                jp      c, rdblk_getbyte    ; a file
                ld      e, a                ; E = the index in the line
                ld      a, (FAT_MBUF + 1)
                cp      e
                call    z, dnb_line         ; used up: the next line (E = 0, HL = BYTESLEFT + 3 = $80)
                inc     (hl)
                ld      d, 0
                ld      hl, FAT_MBUF + 2
                add     hl, de
                ld      a, (hl)
                cp      $1A
                jp      z, dnb_z            ; ^Z (disk/kernel-chanrand.asm)
                cp      $0A
                ld      e, a
                call    z, conout_echo      ; the line's LF is echoed as it is delivered: a read that
                                            ; stops at the CR leaves the cursor on the line, as the CF-3300
dnb_ok:
                or      a                   ; Cy = 0
                ret
; gtime_body -- BDOS $2C GTIME: BC = HL = hour and minute, D = second, E = 0, A = 0. Without a clock chip
; 00:00:00 (R-BS-TIME).
; Evidence: evidence/AE_xclkdos_msx2.out.
gtime_body:
                ld      c, CLK_HOUR
                call    clk_get
                ld      b, h
                ld      c, l
                ld      e, a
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
; spc_a -- A := the mounted drive's sectors per cluster: its DPB's cluster mask (+6) + 1, where the CF-3300 keeps
; it (no cell of its own). Keeps BC, DE, HL; trashes F.
spc_a:
                push    hl
                push    de
                call    dpb_ptr
                ld      de, 6
                add     hl, de
                ld      a, (hl)
                inc     a
                pop     de
                pop     hl
                ret
                IF ($ > FDC_WIN_LO)
CODE_RUNS_INTO_THE_FDC_WINDOW: equ code_below_the_window_must_end_at_FDC_WIN_LO
                ENDIF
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
                call    dskio
                jr      nc, bdd_drop
                push    af
                ; A failed transfer (a disk taken out, write-protected, unreadable): the next mount loads in full, not the 2-second skip.
                ; IMG_ST only: the geometry stays, since an Ignore lets the operation carry on with its geometry. A dirty image (bit 7)
                ; stays dirty (a failed data or directory write leaves the FAT changes pending, as the CF-3300's $50A9 writes them),
                ; and the full mount keeps it rather than read the disk's older FAT over it. A failed FAT write itself has cleared
                ; bit 7 first (img_flush).
                ld      a, (IMG_ST)
                and     $80
                ld      (IMG_ST), a
                ld      a, (DISKVE + 1)     ; the key: a handler cell outside page 0
                or      a
                jp      nz, bdd_hand
                pop     af
bdd_drop:                                   ; drop the saved inputs, nothing else touched
                inc     sp
                inc     sp
                inc     sp
                inc     sp
                inc     sp
                inc     sp
                inc     sp
                inc     sp
                ret
; dxe_go -- dskio_ext's last step. B 0 counts as 256, as on both references (the count runs down from 0 in 8 bits:
; one sector read from 1439, then error 2 with B $FF): two runs of 128, the second from DE + 128 with the same HL
; (128 x 512 is 64 KB). Our own engine calls dskio directly, where B 0 transfers nothing.
; Evidence: evidence/XDSK1_cf3300.out (case 04), docs/bios/PHYDIO.md R-PD-PAST.
dxe_go:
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
; install_br6: install_dos_env's last piece: br6, the page-1/2 CALSLT, LDIR'd on from where br5
; ended (DE runs on).
install_br6:
                ld      hl, br6_tmpl
                ld      bc, br6_end - br6_tmpl
                ldir
                ret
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
                ds      $8000 - $, $00
