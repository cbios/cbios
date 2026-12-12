; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
; Part of zerobas-disk, included by disk.asm (build with `pasmo -I disk`).
; Page-3 RAM templates and bodies: the console entries (conout_body, dirio_in_body,
; const_body, conin_line_body); the int_h_hiram template (the live $0038 handler) with
; the br_* bridge templates that share its RAM block; dos_handoff; install_dos_env;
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
; $5454 is also the canonical BDOS $06 DIRIO entry; the kernel routes both funcs here
; (tier2-m22-cpmver-spec.md §4.7/§6.3). C holds the function code only on calls routed
; through the kernel's common BDOS dispatch (return address $D88A); direct callers
; (COMMAND.COM's column-padding loop, the early $0320 sign-on) can leave anything in C. So the
; return address is peeked first, without disturbing the stack, and C is trusted only when it
; is $D88A; only then is E=$FF (the published DIRIO input convention) tested.
; The caller's AF is pushed first, before anything touches flags: callers rely on their entry
; flags surviving the call (the kernel path tests them for line-wrap bookkeeping).
conout_body:
                push    af                  ; preserve caller AF/flags before any check
                push    hl                  ; HL scratch for the return-address peek
                ld      hl, 4
                add     hl, sp              ; HL -> caller's return address (2 pushes = +4)
                ld      a, (hl)
                cp      $8A
                jr      nz, conout_not_dispatch
                inc     hl
                ld      a, (hl)
                cp      $D8
                jr      nz, conout_not_dispatch
                ; ret == $D88A: C holds the BDOS func code here (§4.7).
                ld      a, c
                cp      $06
                jr      nz, conout_not_dispatch
                ld      a, e
                inc     a                   ; E = $FF? (both continuations reload A)
                jp      nz, conout_dirio_out ; DIRIO OUTPUT: raw
                pop     hl                  ; restore caller's HL
                pop     af                  ; restore caller's AF for dirio_in_body
; --- dirio_in_body - the $5454/$06 DIRIO input direction (M22a) ------------------
; Non-blocking read: CHSNS ($009C); if a key is queued, CHGET ($009F) it (no echo, per the
; published DIRIO contract) and return A=char; else A=$00. B/C/D/E survive (§5.3); HL is
; overwritten by the kernel's own exit mirror regardless (§5.2).
; CLEAN-ROOM: published DIRIO contract (map.grauw.nl) + CHSNS ($009C, the same
; documented MSX BIOS class as CHGET/CHPUT already used here); no oracle bytes.
dirio_in_body:
                call    bios_in
                call    $009C               ; CHSNS: A=$00 empty / nonzero ready (BIOS ABI)
                or      a
                jr      z, dirioin_done     ; no key queued: A = 0 already
; innoe_body (disk/kernel-console.asm) jumps in here after its own entry.
dirio_chget:
                call    $009F               ; CHGET: A := char (no echo, DIRIO contract)
; the shared exit of the console bodies: page the BIOS back out, keep A.
dirioin_done:
                push    af                  ; stash result across mainrom_out (clobbers A)
                call    pg0_mainrom_out
                ei
                pop     af
                pop     bc                  ; bios_in's order
                pop     de
                pop     hl
                ret
; TAB expansion and the $F237 logical-column bookkeeping. The per-char emit
; (conout_emit_e) sits above the FDC window and is reached by absolute call.
; Contract: char in E, A := E.
conout_not_dispatch:
                pop     hl                  ; restore caller's HL; caller AF stays on the stack
                call    co_ctl              ; a pending ^C / ^S under MSX-DOS (disk/kernel.asm)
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
; Non-blocking poll: CHSNS ($009C) -> A=$FF ready / A=$00 empty (the published CONST
; contract; CHSNS itself returns nonzero/zero, normalized to $FF/$00 here). B/C/D/E preserved.
; CLEAN-ROOM: published CONST contract (map.grauw.nl) + CHSNS; no oracle bytes.
const_body:
                call    bios_in
                call    $009C               ; CHSNS: A=$00 empty / nonzero ready (BIOS ABI)
                add     a, $FF              ; CF := (A != 0)
                sbc     a, a                ; MSX-DOS CONST contract: ready -> A=$FF, else $00
                jr      dirioin_done        ; dirio_in_body's exit


; --- cpmver_body - the $41EF CPMVER canonical entry (M22a) -----------------------
; A := $22 (the published CP/M-2.2-compatibility version constant, map.grauw.nl _CPMVER),
; B := 0. HL is overwritten by the kernel's own exit mirror regardless ($F306 stays set,
; §5.2). The body is in disk/pageenv.asm.

; --- stime_body - the $55E6 STIME canonical entry (M22a) -------------------------
; A := 0 (success); B := H (hours); C := L (minutes) -- the published STIME contract's
; minimal valid-input path (map.grauw.nl); D/E (seconds/hundredths) untouched, matching the
; pinned oracle (§5.1 r2). Range validation (A:=$FF on out-of-range input) is not
; implemented: stock's invalid path was never observed (§8.2). The body is in disk/kernel-date.asm.

; --- dskrst_body - the $509F DSKRST canonical entry (M22a) -----------------------
; Contract only (the body is no longer in this file): a tail-jump into the $50A9
; continuation stub, which gives the pinned A=0; (W50A9_WRKB):=0; DE=IX=$F1AA. HL is
; overwritten by the kernel's own exit mirror regardless, so the stub's HL is immaterial.
; Real flush semantics are unverifiable (no dirty buffers at these call sites): the register
; contract is the observable surface (§8.4).

; --- conin_line_body - the $50E0 CONIN line routine (disk/docs/bdos/BUFIN.md) ---
; The documented BDOS func-$0A buffered-line read (disk/docs/bdos/BUFIN.md), written from the
; published CHGET ($009F) contract, the CONOUT veneer (echo) and the func-$0A buffer layout
; ([DE+0]=max/[DE+1]=count/[DE+2..]=chars). Reached from the $50E0 veneer
; (jp conin_line_body). No return register: the result lives in the buffer. One CHGET per
; char: CR ends the line, BS backs up one char (buffer edit only), else echo via
; conout_body and store. Under MSX-DOS the other control keys go to cinl_ctl
; (disk/kernel-dskfmt.asm): Ctrl-C / P / N / U / ESC / X / R act as the CF-3300's, a stored one
; echoes as ^E; under BASIC they are stored.
; CLEAN-ROOM: CHGET/CHPUT/func-$0A buffer are the published/cross-vendor BDOS ABI; the
; stock $50E0 routine's internals were never read (only its entry regs, black-box).
;   in:  DE = buffer base ; out: buffer filled (func-$0A layout); BC/DE/HL preserved
conin_line_body:
                push    bc
                push    hl
                ld      (CONIN_BUF), de     ; stash buffer base (pg0_mainrom_* clobbers D/E)
                ld      a, (de)
                ld      (CONIN_MAX), a      ; max length = buf[0]
                xor     a
                ld      (CONIN_COUNT), a    ; running fill count starts at 0
cinl_getchar:
                call    innoe_body          ; A = the key read
                cp      $0D                 ; CR -> line done
                jr      z, cinl_cr
                cp      $08                 ; BS -> edit back one char
                jr      z, cinl_bsp
                cp      $20                 ; the other control keys (disk/kernel-dskfmt.asm)
                jp      c, cinl_ctl
cinl_store:
                ld      c, a                ; C = the char to store/echo
                ld      hl, (CONIN_MAX)     ; L = max, H = fill count (CONIN_COUNT
                ld      a, l                ; = CONIN_MAX + 1): one word load
                cp      h
                jr      z, cinl_getchar     ; buffer full -> drop the char (no room)
                ld      de, (CONIN_BUF)
                inc     de
                inc     de                  ; DE -> buf[2 + count]
                ld      l, h
                ld      h, 0
                add     hl, de
                ld      (hl), c             ; store the char
                ld      hl, CONIN_COUNT
                inc     (hl)                ; count++
                ld      e, c                ; echo (E = char): conout_body, or ^E for a control
                call    cinl_echo           ; key under MSX-DOS
                jr      cinl_getchar
cinl_bsp:
                ld      hl, CONIN_COUNT
                ld      a, (hl)
                or      a
                jr      z, cinl_getchar     ; nothing to erase -> ignore
                dec     (hl)
                ; and un-echo it (BS, space, BS), as the CF-3300's BUFIN does.
                ; Evidence: scratchpad/XK_stock.out.
                ld      hl, cinl_bs
                call    fmt_pr
                jr      cinl_getchar
cinl_cr:
                ld      e, a                ; Return echoes CR: the CF-3300 leaves the
                call    conout_body         ; cursor at column 0 of the input line
cinl_done:
                ld      de, (CONIN_BUF)
                inc     de                  ; DE -> buf[1] = count
                ld      a, (CONIN_COUNT)
                ld      (de), a
                inc     de                  ; DE -> buf[2] (first char slot)
                ld      l, a
                ld      h, 0
                add     hl, de              ; HL -> buf[2 + count]
                ld      (hl), $0D           ; terminate with CR right after the last stored char (buf[2] if count=0): observed on
                                            ; stock's own buffer; COMMAND.COM's date-reply parser scans from buf[2]
                                            ; for it rather than trusting count (tier2-conin-spec.md §6)
                ld      a, (hl)             ; A = $0D, as both references answer BUFIN from $F37D (CONIN.md R-BC-BUFIN)
                pop     hl
                pop     bc
                ret

; --- int_h_body - REMOVED 2026-09-09 (D-INTHDEAD) ---------------------------------
; The old page-1 $0038 handler is gone; int_h_hiram_tmpl below is the live one and
; implements the contract measured from the stock machine: its $0038 handler saves registers
; and calls the main-ROM KEYINT inter-slot (docs/archive/disk/provider-oracle-scope.md §8.70 O-2, a
; `pctrace --arm 0xDDAE --stock` reading). p0_env_tab (disk/kernel-basent.asm) vectors $0038 to
; INT_H_HIRAM, never to page 1.
;
; --- int_h_hiram_tmpl - the LIVE $0038 handler, A-3 + A-5 (tier2-a5-spec.md) ------
; Relocated by LDIR into INT_H_HIRAM ($DDAE, page-3 high RAM) during init, so it survives
; COMMAND.COM reclaiming page 1. Relocatable: straight-line, only a PC-relative jr and the
; fixed call $0038 (no template-relative call/jp); all data refs ($A8/$FFFF, EXPTBL/SLTTBL,
; PG_SV_A8, $0038) are absolute addresses. Pages the main ROM into page 0 only (page 1, the
; TPA, is never touched), calls the main-BIOS KEYINT, restores, EI, RET. BIOS-agnostic
; (EXPTBL[0]); the expanded-slot path is spec-derived (the CF-3300 is unexpanded).
; CLEAN-ROOM: our own code/address; $DDAE is an oracle WHERE, never stock's bytes.
;
; Runs on the interrupted code's stack (the standard MSX interrupt convention), not a private
; one: KEYINT needs ~60 B, unbounded via the H.TIMI/H.KEYI hooks, and overflowed a 48-byte
; private stack into the WA_SEG trampoline laid out just below it (tier2-a5-spec.md). Caller
; stacks here (kernel, COMMAND.COM) have ample room.
int_h_hiram_tmpl:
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
                ei
                ret
; br_mainin / br_p0in -- the page-0 switch, in RAM: the main BIOS (br_mainin) or the slot in C (br_p0in, ENASLT's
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
                call    BR_X55              ; A = P in every field
                ld      b, a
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
                ld      a, c
                rrca
                rrca
                call    BR_X55              ; A = S in every field
                ld      b, a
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
; br_x55 -- A := (A and 3) copied into all four 2-bit fields. clobbers E.
br_x55_tmpl:
                and     $03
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
                ; Evidence: scratchpad/sdsboot_ena_zb3.out.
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

; --- dos_handoff — DOS-only $F338 default + the step-7 "load the system" call ---
; COMMAND.COM's startup branches on $F338 (observed: a read at PC $C26B): 0 = "no AUTOEXEC
; -> prompt", nonzero -> the wrong path (SELDSK/loop). Stock's disk ROM clears $F338 at boot,
; so it is defaulted to 0 just before the boot sector's step-7 entry. $F338 is dual-purpose
; (a $C9 RET BASIC hook stub on C-BIOS, $00 for DOS), so the host value is SAVED and
; RESTORED if the call returns, which only a non-system / data disk does (a real DOS disk JPs
; into MSXDOS.SYS and never returns, so the 0 persists to COMMAND.COM's read; the push is
; abandoned, MSXDOS.SYS resets SP). Called from boot_sig_ok with IX=$F195 and the page-0 env
; laid. (tier2-f338-default-spec.md)
; Also defaults the date-format cells $F30D=01 / $F30E=00 (as stock's disk ROM, observed
; black-box): COMMAND.COM reads $F30E at PC $CDA7 to format the boot date, and left $FF the
; date prints malformed and the prompt loops. (tier2-gdate-spec.md)
; Also zeroes the printer-echo cell $F23B: the main-BIOS RAM scan leaves it $FF, and
; COMMAND.COM's DIR line-end code then treats it as "a list device is attached" and echoes
; each line's CR/LF through BDOS $05 LSTOUT (2 extra calls per file). Stock zeroes it once in
; this boot phase (black-box write at $57BE, docs/archive/disk/tier2-m27-lstout-spec.md);
; COMMAND.COM's own save/restore keeps it 0 afterwards.
; Both entries mark BASENT_REQ for the duration; a disk that returns puts the old value back.
; CALL SYSTEM (hk_system, kernel-basent.asm) enters at dos_handoff_keep: the CF-3300 returns
; to MSX-DOS without clearing the screen. The mark is DOS_TRY, not DOS_SIG: a boot code that
; cannot open MSXDOS.SYS jumps to $4022 from INSIDE this call, and $4022 must tell that apart
; from MSX-DOS's own `BASIC`. DOS_SIG is set when MSX-DOS really starts: MSXDOS.SYS calls
; $50A9 (w50a9_stub, kernel.asm), which no failing boot code does.
; Evidence: scratchpad/bootdate_run.out, scratchpad/callsystem_warm.out.
dos_handoff:
                call    dos_clear_screen    ; blank BASIC banner + home cursor (below)
dos_handoff_keep:
                ld      hl, (BASENT_REQ)    ; the mark, saved ...
                push    hl
                ld      hl, DOS_TRY         ; ... and set: a boot code is being run
                ld      (BASENT_REQ), hl    ; ($50A9 makes it DOS_SIG)
                ld      a, ($F338)          ; save host $F338 (BASIC hook stub on C-BIOS)
                push    af
                ld      hl, ($F30D)         ; save host $F30D/$F30E (date-format config)
                push    hl
                ld      a, ($F23B)          ; save host $F23B (printer-echo state)
                push    af
                xor     a
                ld      ($F338), a          ; DOS default: $F338 = 0
                ld      ($F23B), a          ; DOS default: $F23B = 0 (no printer echo)
                ld      ($F237), a          ; DOS default: $F237 = 0 (logical console column;
                                            ;   seeded before any output so TAB expansion starts
                                            ;   clean; DOS-console scratch, no host save/restore)
                ld      hl, $0001
                ld      ($F30D), hl         ; DOS default: $F30D=01, $F30E=00 (date format)
                ld      de, $F368           ; the boot code is entered with
                ld      hl, $F323           ; DE = $F368, HL = $F323, as on the CF-3300
                scf                         ; Cy = 1 -> step-7 "load the system" entry
                ; the boot sector's step-7 call, as at hsy_boot
                ; z80flow: targets external reads=DE,HL,F
                call    BOOT_ENTRY          ; DOS disk JPs into MSXDOS.SYS (no return)
                pop     af                  ; data disk returned: recover host $F23B
                ld      ($F23B), a
                pop     hl                  ; recover host values
                ld      ($F30D), hl
                pop     af                  ; recover host $F338
                ld      ($F338), a          ; restore the dual-purpose stub for BASIC
                jp      bt_req              ; the disk did not boot: the mark as it
                                            ; was before (disk/kernel-date.asm)


; FDC window $7F80-$7FBF: the National WD2793 registers ($7FB8-$7FBF, equates.inc) are
; memory-mapped and mirrored x8 across the whole window, so NOTHING -- executable or data
; read through the page -- may land there: it reads back as register values. The window is
; dead $00 pad, and the IF guard below turns code growing into it into a loud build error (a
; bare negative `ds` only warns).
; frl_cache -- a random channel's chain walk starts where the last one ended, as an MSX-DOS
; FCB keeps it: +28..29 the last cluster accessed, +30..31 its index in the chain (the
; kernel's BDOS seek, ws_cid, uses the same two fields; dout_open zeroes them, and cluster 0
; is never a data cluster, so 0 = no cache). Saves frnd_locate (disk/kernel.asm) walking from
; the file's first cluster on every PUT / GET.
; In: GP_CLIDX = the record's cluster index. Out: Z + HL = the cluster to walk from,
; GP_CLIDX = the steps left (a hit: the record at or past the cached index); NZ = walk from
; the first cluster. +28..29 is zeroed either way and only frl_done sets it again, so a walk
; that fails leaves no stale cache.
; Evidence: scratchpad/fdcput128_zb.out.
frl_cache:
                ld      c, (ix+30)
                ld      b, (ix+31)          ; BC = the cached index
                ld      e, (ix+28)
                ld      d, (ix+29)          ; DE = the cached cluster
                xor     a                   ; through A (`ld a,d` below reloads it)
                ld      (ix+28), a
                ld      (ix+29), a
                ld      hl, (GP_CLIDX)
                call    set_c30
                ld      a, d
                or      e
                jr      z, frc_miss         ; nothing cached
                sbc     hl, bc              ; (CF = 0) the steps from the cache
                jr      c, frc_miss         ; the record lies before it
                ld      (GP_CLIDX), hl
                ex      de, hl              ; HL = the cached cluster
                xor     a                   ; Z: a hit
                ret
frc_miss:
                or      1                   ; NZ: from the first cluster
                ret
; frnd_pass_len -- BC := min(GP_LEFT, 512 - GP_WITHIN), and GP_LEFT -= BC: the bytes of the
; record that fit in the sector this pass holds. Clobbers A, DE, HL. GP_WITHIN is 0..511, so
; 512 - WITHIN cannot borrow; one store tail serves both arms (n into DE, GP_LEFT := 0).
frnd_pass_len:
                ld      hl, 512
                ld      de, (GP_WITHIN)
                or      a
                sbc     hl, de              ; HL = room in the sector (1..512); CF = 0
                ex      de, hl
                ld      hl, (GP_LEFT)
                sbc     hl, de              ; left - room
                jr      nc, fpl_split       ; left >= room: this pass takes the room
                add     hl, de              ; the rest fits: n = left, none over
                ex      de, hl              ; DE = n
                ld      hl, 0               ; GP_LEFT := 0
fpl_split:
                ld      (GP_LEFT), hl
                ld      b, d
                ld      c, e
                ld      hl, (GP_WITHIN)
                jp      fre_mbuf            ; HL += FAT_MBUF (disk/fat.asm)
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
                call    fcb_rec
                inc     hl
                call    fcb_setrec          ; CR / EX := R + 1
                push    ix
                pop     hl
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
; $0038 handler and the slot bridges to INT_H_HIRAM (three pieces, end to end), the $F368
; hook bodies to WA_SEG, and $F368 / $F368+3 pointed at them. Built here and not at init:
; WA_SEG and INT_H_HIRAM are BASIC's RAM until MSX-DOS starts.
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
                ld      a, $C3
                ld      (WA_JMPTAB), a
                ld      (WA_JMPTAB + 3), a
                ; Page 0 is zero (the fill above) before the RST vectors go in, as on the CF-3300 at the
                ; boot code's entry ($0000-$003F: vectors at $000C/$0014/$001C/$0024/$0030/$0038 only,
                ; every other byte 0; read black-box). The CF-3300's `jp 0` NOP-slides through the zeros,
                ; and CALCULUS reads $0006 as its TPA top (0 there; "Not enough TPA-memory" otherwise).
                ; CLEAN-ROOM: page-0 RAM read as RAM on the CF-3300; own code.
                ; Evidence: scratchpad/AE_bootp0_page0.out.
                ld      hl, WA_SEG_ROM
                ld      (WA_JMPTAB + 1), hl
                ld      hl, WA_SEG_RAM
                ld      (WA_JMPTAB + 4), hl
                call    install_resident    ; ... and the hook bodies right after br2 (WA_SEG: where DE runs on to)
                ld      hl, br5_tmpl        ; ... then br5
                ld      bc, br5_end - br5_tmpl
                ldir
                jp      wa_patch            ; the hook bodies' subslots, then br6
; ce_col -- conout_emit_e's logical column ($F237) after the char in CONOUT_CHAR, the
; CF-3300's rule (black-box, BDOSXL): printable +1; CR, FF and HOME ($0B) -> 0; BS,
; cursor-left ($1D) and DEL ($7F) -1 (also at 0: $FF, as the CF-3300); every other control
; code (LF, BEL, ESC ...) leaves it. DIRIO's output does not count at all (conout_dirio_out,
; disk/kernel.asm).
; CLEAN-ROOM: the published column cell and black-box readings (BDOSXL's ($F237) per case).
; Entered by conout_emit_e's JP, with its BC / DE / HL on the stack: it pops them and returns
; for it. Out: A = the column.
; Out: A = the column.
; Evidence: scratchpad/XL2_stock.out.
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
cec_dec:        dec     (hl)                ; BS, cursor-left, DEL
                jr      cec_done
cec_inc:        inc     (hl)
                jr      cec_done
cec_zero:       ld      (hl), 0
cec_done:       ld      a, (hl)
                pop     bc                  ; conout_emit_e's (bios_in's order)
                pop     de
                pop     hl
                ret
co_c:           cp      $03
                jp      nz, co_out          ; any other key: left in the buffer
                call    innoe_body          ; take the ^C
co_brk:                                     ; `^C`, then the warm boot -- the line input's ^C
cc_break:       ld      hl, cc_ctlc
                call    fmt_pr
                jp      $0000               ; the warm boot: COMMAND.COM's A> again, as bdos_dskio's
                                            ; Abort. (Entering the handler BREAKV names, $D76D, from
                                            ; inside the call hung after the ^C.)
; ms_blk -- HL = the block of file A (FILTAB's list): past MAXFIL is Bad file number (52), a closed one File
; not open (59). Clobbers DE.
ms_blk:
                ld      d,a
                ld      a,(MAXFIL)
                cp      d
                ld      a,52
                jp      c,hk_err_exit
                ld      a,d
                ld      hl,(FILTAB)
                add     a,a
                ld      e,a
                ld      d,0
                add     hl,de
                ld      a,(hl)
                inc     hl
                ld      h,(hl)
                ld      l,a
                ld      a,(hl)
                or      a
                ret     nz
                ld      a,59                ; File not open
                jp      hk_err_exit

; zb_host_cmp -- Z = zerobas BASIC hosts the disk ROM (ZB_HOST = ZB_HOST_SIG), Cy = 0; HL / DE changed, A kept.
; Evidence: scratchpad/AE_msx2host_boottrace.out.
zb_host_cmp:
                ld      hl,(ZB_HOST)
                ld      de,ZB_HOST_SIG
                jp      hl_cmp_de           ; or a / sbc hl,de / ret
                IF ($ > FDC_WIN_LO)
CODE_RUNS_INTO_THE_FDC_WINDOW: equ code_below_the_window_must_end_at_FDC_WIN_LO
                ENDIF
                IF (FDC_WIN_HI - $7FC0)
FDC_WIN_PIN_IS_LITERAL: equ the_pin_below_is_FDC_WIN_HI_spelled_out_for_the_placer_and_the_wall_check
                ENDIF
                ds      $7FC0 - $, $00      ; FDC_WIN_HI: skip OVER the dead FDC window
; fw_done -- fren_wild's end (disk/kernel.asm): [idx][cnt] and the frame dropped; A =
; $FF when nothing was renamed, else 0.
fw_done:                                    ; Z = nothing renamed (fw_end's `or`)
                ld      hl, 12
                add     hl, sp              ; (keeps Z)
                ld      sp, hl              ; the frame dropped
                jp      z, fren_miss        ; nothing matched: $FF
fw_hl0:                                     ; (fdel_ok's and wrrnd_zero's exit too)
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
                call    pg0_mainrom_out     ; restore page 0
                ei
                jp      ce_col              ; the column rule (ce_col) and this routine's exit: A := the
                                            ; updated column. A JP, not a call: no deeper on the stack than
                                            ; before -- a `call` here (2 B more) broke calculus.dsk's boot loader

; --- pad to a full 16 KB page ($4000-$7FFF) --------------------------------
; wa_patch -- install_dos_env's tail: the $F368 / $F36B bodies' page-1 bits := our subslot / the RAM's
wa_patch:
                ld      a, (HOOK_SLOT)
                and     $0C
                ld      (WA_SEG_ROM + (wsr_ld - wa_seg_rom_tmpl) + 1), a
                call    ram_p1bits
                ld      (WA_SEG_RAM + (wsm_ld - wa_seg_ram_tmpl) + 1), a
                                            ; ... and br6
; install_br6: install_dos_env's last piece: br6, the page-1/2 CALSLT, LDIR'd on from where br5
; ended (DE runs on).
install_br6:
                ld      hl, br6_tmpl
                ld      bc, br6_end - br6_tmpl
                ldir
                ret
                ds      $8000 - $, $00
