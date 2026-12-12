; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
; Part of zerobas-disk, included by disk.asm (build with `pasmo -I disk`).
; ROM header + signature, INIT, DOS-boot bridge, $4030/$50A9, DRVTBL, work-area builders + templates
; CLEAN-ROOM: every constant, address and algorithm here traces to a public source
; or a black-box oracle probe; nothing is derived from disassembly. See zerobas's disk/PROVENANCE.md.

; --- ROM skeleton -----------------------------------------------------------
                org     $4000

; --- MSX cartridge / disk-ROM header ---------------------------------------
; Standard 16-byte cartridge header (MSX2 TH): ID, INIT, STATEMENT, DEVICE, TEXT, then 6 reserved
; bytes. INIT is a word at $4002 (the BIOS CALLs through it).
                db      "AB"            ; ROM signature              ($4000)
                dw      init_gate       ; INIT entry point ($4002)
                dw      stmt_hdl        ; STATEMENT expansion ($4004): CALL FORMAT under another BASIC
                dw      0               ; DEVICE expansion (none)    ($4006)
                dw      0               ; TEXT / BASIC program (none)($4008)
                dw      0,0,0           ; reserved                   ($400A-$400F)

; --- Disk-ROM entry-point table (MSX2 TH, disk ROM interface) --------------
; Six JPs at fixed offsets from the ROM base, 3 bytes each, called by the BIOS disk subsystem. The
; `ds` is a compile-time assert that the header above is exactly 16 bytes.
                ds      $4010 - $, $00
                jp      dskio_ext       ; +$10  sector read/write    ($4010) -- a write invalidates
                                        ; the FAT image first
                jp      dskchg_body          ; +$13  disk-change status   ($4013)
                jp      gdp_ext         ; +$16  build DPB from BPB   ($4016)
                jp      choice          ; +$19  format-choice string ($4019)
                jp      dskfmt_body          ; +$1C  format disk          ($401C)
                jp      mtoff           ; +$1F  motors off           ($401F)

; --- extended disk-ROM kernel entry: $4030 ($4000 + $30) -------------------
; MSXDOS.SYS's resident init CALLs $4030 expecting the disk ROM's "get work area" routine. The
; MSX-DOS-1 boot does not call the $4022-$402F slots (a3 §8.11), but the later COMMAND.COM-load phase
; calls $402D (observed on stock), so $402D carries a Tier-2 kernel veneer; the rest of $4022-$402C
; stay $00 fill. $4030 ignores its inputs and returns a fixed work-area pointer in HL, preserving
; every other register (black-box oracle, a3 §8.13). Inlined at exactly $4030 (not a JP) so it lands
; on the address the boot CALLs; `ld hl,nn`+`ret` preserves AF too.
                ; $4022: BASENT, the standard disk-ROM entry "start BASIC" that MSX-DOS's BASIC
                ; command calls.
                ds      $4022 - $, $00  ; pad up to $4022
                jp      basent_body     ; $4022: BASENT -- leave DOS for disk BASIC
                ds      $4025 - $, $00
                ; $4025 is the published FORMAT entry: MSX-DOS's `format` hands the whole dialogue to
                ; it (observed trace).
                ; Evidence: disk/docs/fixed/4025.md.
k_4025:         jp      fmt_dos         ; $4025: FORMAT (kernel.asm)
                ds      $402D - $, $00  ; pad $4028-$402C (unmeasured)
                ret                     ; $402D: a COMMAND.COM-load kernel entry, no body: returns at once
                ds      $4030 - $, $00
                ld      hl, (CLAIM_D)   ; $4030: return our work-area base -- GETWRK_AREA - N, N the
                ret                     ; ($4033) foreign claim (init_gate);
                                        ; HL = work area, all else preserved

; --- INIT -------------------------------------------------------------------
; Called by the BIOS boot scan (or by zerobas-BASIC's slot scan, which finishes the scan C-BIOS skips;
; see basic/initext.asm).
; INIT runs in two phases, as a stock disk ROM. Phase 1 (INIT itself) keeps the slot byte, lowers
; HIMEM and claims the hooks, including H.RUNC ($FECB). The host's first H.RUNC call (the cold start,
; after the scan) runs `init_p2`, phase 2: the rest of the set-up and the DOS boot. Item 1 below is
; phase 1, item 2 phase 2.
;
;   What INIT and H.RUNC must do, the H.PHYD bytes and the slot byte in A: disk/docs/overview/boot-and-init.md
;   (oracle: the CF-3300; disk/PROVENANCE.md §INIT; MSX2 TH §2 inter-slot calls). zerobas-BASIC does not use
;   H.PHYD: it reaches the file layer through the SYSTEM vector ($F37D, published here with the default DTA
;   seeded), calling the BDOS entry across slots
;   with CALSLT (the slot from the INIT scan's DISKSLOT capture). Its own slot scan (basic/initext.asm)
;   likewise leaves the slot byte in A at the CALSLT to init_p2, entered from `hrunc_h`.
init_p2:

                ; --- publish the BDOS entry as an executable JP vector ---------
                ; $F37D (SYSTEM) must hold `JP <bdos dispatcher>`, not a bare address word: the
                ; MSX-DOS boot CALLs it to Open/Read MSXDOS.SYS (black-box, a3 §8.9: step 7 does `CALL
                ; $F37D` with C=$0F, BDOS Open File, and DE = an FCB in the boot sector) and executes
                ; these bytes. bdos_entry is an oracle-validated FCB BDOS (Open $0F / SeqRead $14 /
                ; Close $10 / SetDTA $1A), reachable from here even with RAM in page 0: our ROM stays
                ; in page 1 and bdos_entry's scratch is all page-3 RAM, both mapped throughout boot.
                ld      a, $C3              ; JP opcode
                ld      (SYSTEM), a
                ld      hl, F37D_DOOR       ; the CF-3300's $F331 door
                ld      (SYSTEM + 1), hl    ; $F37D = JP $F331 (install_f37d lays the CALLF)
                ; default the settable DTA to the MSX-DOS default ($0080), so a SeqRead before any $1A
                ; behaves as MSX-DOS does.
                call    dta_init            ; both DTA cells := $0080 (disk/driver.asm)
                ; --- populate RAMAD0-3 so MSX-DOS can re-page RAM into page 0 ---
                ; The disk ROM's INIT owns the per-page RAM-slot table: MSXDOS.SYS's resident init
                ; reads RAMAD0-3 ($F341-4) to map RAM into page 0 (where the BIOS ROM was), and an
                ; empty slot ($FF) wedges it at $0038. set_ramad fills RAMAD and clears the $F340
                ; cold/warm seed so MSX-DOS cold-boots (banner/date/AUTOEXEC.BAT) on every host incl.
                ; C-BIOS (provider-oracle-scope.md §8.16, tier2-cbios-dosboot-autoexec-f340.md).
                call    set_ramad
                ; A BASENT restart wants BASIC, not DOS: basent_pending is tested once, here.
                ; basent_resume (fat.asm) sets the mark (DOS_SIG after MSX-DOS's `BASIC`, and after a
                ; boot loader's fallback first asks the date), clears the request and falls through to
                ; BASIC as for a non-system disk.
                ; Evidence: scratchpad/sdatebasic.out, scratchpad/sdatemem.out.
                call    basent_pending
                jp      z, basent_resume    ; HL = the mark; returns to H.RUNC's caller
                                            ; (a BASENT restart keeps the DOS date)
                ; The DOS date starts at 1984-01-01, MSX-DOS's default, as a day count since
                ; 1980-01-01 in DATE_DAYS -- the cell and value the CF-3300 has from boot (observed).
                ; SDATE moves it; GDATE and every file stamp read it. Not set on a BASENT restart: the
                ; date set in DOS must reach BASIC, as on the CF-3300.
                ld      hl, 1461
                ld      (DATE_DAYS), hl
                xor     a                   ; MSX-DOS not booted (the CF-3300's
                ld      (DOS_F346), a       ; 0) -- at power-on only: A>BASIC keeps 255
                ; fall into the DOS-boot bridge (TH ch.3); it returns to the H.RUNC caller (the host's
                ; cold start), falling through to BASIC for a non-system disk.

; --- DOS-boot bridge (MSX2 TH ch.3 steps 4-5) ------------------------------
; Read logical sector 0 into the standard boot load address $C000; if it carries a boot signature
; ($EB/$E9 at byte 0) run the "custom boot program" at $C01E with CY reset (step 5). A data disk's
; byte $1E is the documented RET NC stub, so this returns and INIT falls through to BASIC unchanged
; (the bridge runs in every host's INIT). Steps 6-7 (the page-0 MSX-DOS environment + the CY-set
; $C01E) are below; see provider-oracle-scope.md §8. No disk / read error / no signature all return
; cleanly to BASIC.
CHPUT           equ     $00A2   ; MSX BIOS: emit the character in A (MSX2 TH)
BOOT_LOAD       equ     $C000   ; standard boot-sector load address (MSX2 TH ch.3)
BOOT_ENTRY      equ     $C01E   ; custom-boot-program entry (BOOT_LOAD + $1E)
; page-0 RAM-swap scratch (transient, used only during INIT's boot bridge).
BOOT_SV_A8      equ     $F2F9   ; saved $A8 primary-slot config (1 B)
BOOT_SV_SEC     equ     $F2FA   ; saved slot secondary ($FFFF) live value (1 B)
; BDOS $27 (Random Block Read) scratch, transient within one RDBLK call, in free page-3 RAM. Only the
; DOS-boot path (on a real-BIOS host) calls $27, so this never collides with the zerobas-BASIC host
; buffers (which use the standard DSKIO path, not bdos_entry). (disk/PROVENANCE.md §BDOS interface)
; The RDBLK block is per call, so the sequential writer's block (BDOS_WR* / FWR_* + BDOS_DIRSEC /
; DIROFF, disk/equates.inc) overlays it: no call holds a writer cell and a reader cell live at once.
; DIRSEC / DIROFF lie over DONE / DST, never RECSIZE / CNT / BUFPOS: OPEN FOR INPUT keeps the entry
; across din_fill, which writes those three (disk/disk.asm asserts).
; Evidence: scratchpad/copyslow_s6e_overlay.md.
RDBLK_RECSIZE   equ     $F2CD   ; record size from FCB+14 (word)
RDBLK_CNT       equ     $F2CF   ; bytes left in the current record (word)
RDBLK_BUFPOS    equ     $F2D4   ; byte offset into SECTOR_BUF (word, 0..512)
RDBLK_REQ       equ     $F2D6   ; records requested (HL on entry) (word)
RDBLK_DONE      equ     $F2D8   ; records delivered so far (word; = HL on return)
RDBLK_DST       equ     $F2DA   ; current DTA write pointer (word; from BDOS_DTA)
; --- the tokenised-LOAD stream cursor, ALIASED ONTO THE RDBLK SCRATCH ---------
; (disk/docs/overview/ram-sharing.md) basic/fatio-body.inc is assembled into this ROM too, and its cursor needs 6 bytes of state that
; survive the DSKIO CALSLT (which clobbers every register). A tokenised LOAD / BLOAD is a
; zerobas-BASIC host operation that reaches the disk through DSKIO, so it cannot be inside a BDOS $27
; call: the same time-division as BOOT_SV_A8/BOOT_SV_SEC over RRND_RECSEC/RRND_CLUSSEC further down,
; at no new page-3 RAM.
; Written as aliases, not literals, so they cannot drift from the cells they share if the RDBLK block
; moves. The cursor is per call (ASCII LOAD / MERGE read through channel #0; tokenised LOAD and BLOAD
; use it within their one hook call), so it takes the CF-3300's free kernel working cells $F2E6-$F2EB,
; between WRBLK_NEXTCLUS and FAT_PARITY (disk/disk.asm asserts).
FREAD_OFF       equ     $F2EA   ; byte index within FAT_DBUF (0..512) (word)
FREAD_LEFT      equ     $F2E6   ; file bytes undelivered (4-byte LE) (4 B)
; RDBLK_RRSTART: k_47B2's own entry-RR cell, for the RR := entry-RR + HL write-back to FCB+33..35 at
; return (a 24-bit FCB field, 3 bytes). Per-call lifetime only, like the other RDBLK_* cells
; (tier2-m31-rdblk-randrecord-spec.md §3.1).
RDBLK_RRSTART   equ     $F2D1   ; k_47B2 entry RR, FCB+33..35, $F2D1..$F2D3 (S6e: reordered)
; page-1 transfer bounce scratch (a3 §8.35; free page-3 RAM after RDBLK_DST)
P1_DEST         equ     $F2F7   ; the sector's own buffer while dskio moves it (dskio_route); blit1's byte (2 B)
; XFER: where the transfer block (xb_blk, disk/kernel-dirsearch.asm) runs for a buffer in pages 0-1: the start of
; the 512 bytes both references rewrite per call with their own transfer code. Evidence: scratchpad/AE_pagecase_ram.out.
XFER            equ     $F0C5   ; the transfer block's copy (xb_inst), per call: $F0C5..$F154, in the per-call transfer area
                                ; $EF95..$F194 but past every cell kept there (RND_HSEC, the BASIC statements' cells, SLOT6_CTRL):
                                ; a copy over RND_HSEC sent the next read's flush to a garbage sector (disk.asm asserts the fit)
P1_BLIT         equ     $F1D9   ; the page-1 mover (42 B), resident in the fixed area where both references
                                ; keep the routine that moves a partial sector's bytes (all pages RAM, PC $F1DD),
                                ; installed at INIT. Evidence: scratchpad/AE_pagecase_bytes.out.
; work-area segment-switch hooks ($F368/$F36B bodies), §8.58 / tier2-m5.6-spec.md.
; P1_BLIT is resident code, so it must not sit inside a buffer main re-reads from the disk
; (FSECTOR_BUF); it and the scratch chain below live in page-3 runs the RAM map vouches for
; (basic/sysvars.inc), clear of $E5C0..$E7BF. The two blocks need not be contiguous: install_resident
; (disk/kernel.asm, the free tail) copies each to its own home. The hook bodies live after the slot
; bridges, in the disk system's resident area (install_dos_env's fourth LDIR; asserted at the end of
; runtime.asm), not in BASIC's RAM at $F756: a program that has the machine to itself uses that RAM
; and calls $F368 afterwards. WA_SEG is declared with the bridges (pageenv.asm); the chain below keeps
; WA_CHAIN as its base.
WA_CHAIN        equ     $F756   ; base of the inter-slot scratch chain (was WA_SEG's)
; Inter-slot helper scratch (M8/§8.67 CONOUT + A-2/§8.70 int_h): transient page-3 RAM, dead during the
; DOS phase (SP is in page 2/3), written+read within one DI'd call. PG_SV_A8 is shared by both page-0
; main-ROM calls.
CONOUT_CHAR     equ     WA_CHAIN + (wa_seg_end_tmpl - wa_seg_rom_tmpl)  ; CONOUT: saved char (1 B)
PG_SV_A8        equ     CONOUT_CHAR + 1                              ; shared: saved $A8 config (1 B)
; A private interrupt stack (tier2-a2b-spec.md), so int_h_body is non-destructive when an interrupt
; fires with a corrupt caller SP (a primary derail): int_h saves the caller SP, runs on its own
; 48-byte stack, then restores. INT_SP_SAVE sits above the stack top so an overflow cannot clobber the
; saved SP. Region PG_SV_A8+1 .. INT_SP_SAVE+1; own-choice free page-3 RAM. The ld (nn),sp / ld
; sp,(nn) save-restore is own design, no oracle bytes (clean-room).
INT_STK_TOP     equ     PG_SV_A8 + 1 + 48                           ; SP top; 48-byte stack grows down
INT_SP_SAVE     equ     INT_STK_TOP                                 ; caller SP saved above the stack top (word)
; conin_line_body scratch (tier2-conin-spec.md v3), right after INT_SP_SAVE; dead during the DOS phase
; like the other inter-slot scratch. CONIN_BUF stashes the caller's DE (buffer base) across
; pg0_mainrom_in/out, which clobber D/E; CONIN_MAX/CONIN_COUNT track the func-$0A buffer fill state.
CONIN_BUF       equ     INT_SP_SAVE + 2                             ; CONIN: buffer base (word)
CONIN_MAX       equ     CONIN_BUF + 2                                ; CONIN: max length ([DE+0]) (1 B)
CONIN_COUNT     equ     CONIN_MAX + 1                                ; CONIN: running fill count (1 B)
; The maskable-interrupt handler must live in always-mapped memory (tier2-a3-spec.md): $0038 fires
; after COMMAND.COM reclaims page 1 as RAM (wa_seg_ram), so a page-1 handler would be unmapped exactly
; when needed and the boot would storm ($0038->$FF rst-loop). We install int_h_hiram_tmpl into page-3
; high RAM and point $0038 at it. $DDAE is the stock's own handler address (oracle data point: where,
; not how), above MSXDOS.SYS's landing and COMMAND.COM's stack, observed $FF and untouched across the
; whole boot.
INT_H_HIRAM     equ     $DDAE
SLTTBL          equ     $FCC5   ; SLTTBL base: per-primary mirror of the secondary-slot regs
SLTTBL3         equ     $FCC8   ; SLTTBL[3]: RAM mirror of slot-3 secondary-slot register (=SLTTBL+3)

; --- MSX-DOS-1 "get work area" return ($4030; a3 §8.13) ---------------------
; MSXDOS.SYS's resident init CALLs disk-ROM entry $4030 and uses the returned HL as a work-area base
; pointer. Black-box oracle (disk_probe_dosboot_4030.py --sweep on the genuine CF-3300): $4030 ignores
; its inputs and returns a fixed pointer, preserving AF/BC/DE/IX/IY. We return a pointer to our own
; reserved page-3 RAM.
;
; Kernel placement (a3 §8.24, black-box differential of the BDOS-vector write): MSXDOS.SYS places its
; resident kernel so its top sits at this work-area pointer and its base $067A (the kernel size) below
; it. A pointer inside our scratch would put the kernel onto it (§8.19), so we return the stock's
; $DD0E: the kernel lands at $D606 (MSX-DOS's top of program memory, $0006) on the CF-3300, the
; VG-8020 + HBD-F1 and here, below our scratch. Only the address matters: MSX-DOS does not fill the
; area; on the references their disk ROM and main ROM write it, and zerobas nothing
; (docs/ram-atlas.md).
GETWRK_AREA     equ     $DD0E   ; MSX-DOS work-area base returned by $4030 (the address places the kernel);
                                ; = the stock value so MSXDOS's kernel lands below our scratch
; --- MSX-DOS-1 kernel continuation entry $50A9 (a3 §8.26/§8.27) -------------
; After publishing its BDOS vector the relocated kernel does `CALL $50A9` (page 1 = our disk ROM, so
; it lands here). Black-box oracle (disk_probe_dosboot_50a9.py --stock): the routine ignores its
; register inputs, makes exactly one persistent memory write ($50A9_WRKB := $00, via its internal CALL
; $472D), and returns a fixed register contract -- A=0 / Z+N (AF=$0042), DE=IX=$F1AA, HL=$F359, BC +
; IY preserved. The returned pointers address the disk work area the kernel/disk-ROM already built;
; this entry only hands them back. We reproduce the observed contract with our own code; the stock's
; $472D body is never disassembled.
W50A9_WRKB      equ     $F242   ; the one work-area cell $50A9 clears (semantic: black-box) (1 B)
W50A9_RET_DE    equ     $F1AA   ; DE (= IX) on return: disk work-area pointer
W50A9_RET_HL    equ     $F359   ; HL on return: disk work-area pointer (DRVTBL+$11 region)
; --- $F348 DRVTBL: the disk-driver table MSXDOS.SYS dispatches through (§8.22) ---
; The disk ROM (not MSXDOS) builds this table; MSXDOS reads it to find the disk interface's slot, its
; reserved top of RAM, and the buffer pointers. On the CF-3300 DRVTBL +5 / +7 / +9 hold three buffer
; addresses, not driver entries, so nothing calls through them; set_ramad builds the table on every
; host.
; DRVTBL+1 advertises the stock reserved top of RAM ($DF93) for fidelity (MSXDOS reads it). It is not
; the kernel-placement lever: HIMEM (§8.20) and DRVTBL+1 (§8.23) were ruled out, and DRVTBL+3 (the
; $4030 work-area pointer, GETWRK_AREA above) governs placement (§8.24).
; Evidence: scratchpad/AE_drvtbl.out.
DOS_RESV_TOP    equ     $DF93   ; top-of-reserved-RAM advertised in DRVTBL+1 (not the lever)
boot_disk:                              ; (BASENT is tested in init_p2)
boot_disk_go:
                call    boot_rd         ; drive A's sector 0 -> $C000, its signature
                jp      c, bd_ask_date  ; no disk / read error -> the date, then BASIC
                                        ; (the CF-3300 and the VG-8020 + NMS 1200 both ask it then)
                jp      nz, boot_date    ; not a boot disk -> the date, then BASIC
                                        ; (Z: falls into boot_sig_ok, A / F as before)
boot_sig_ok:
                call    boot_call0      ; step 5, Cy = 0, under the DOS_TRY mark
                                        ; (disk/driver.asm)
                ; --- step 6: stand up the page-0 MSX-DOS environment ----------
                ; Switch RAM into page 0 (the page-0 BIOS ROM, incl. the inter-slot primitives,
                ; vanishes) and lay the JP-vector set the boot code + MSXDOS.SYS dereference there
                ; (RDSLT/CALSLT/ENASLT/CALLF + the int vector) as our own page-1 handlers. Interrupts
                ; stay off throughout: while page 0 is RAM the $0038 cell is not yet the BIOS handler.
                ; (provider-oracle-scope.md §8.4/§8.6)
                di
                call    page0_ram_in    ; RAM into page 0 (host-adaptive, gap B)
                call    lay_page0_env   ; write the inter-slot vector set into page 0
                ; --- hand the drive-A DPB pointer to MSXDOS.SYS in IX (§8.31) ---
                ; The boot procedure must enter MSXDOS.SYS with IX = the drive-A DPB pointer;
                ; MSXDOS.SYS keeps it (it CALLs $4030/$50A9, which preserve IX, §8.13/§8.26) and
                ; dereferences it to read the directory + COMMAND.COM. Black-box: stock MSXDOS.SYS
                ; entry ($0200) has IX=$F195; a junk IX makes the kernel compute a garbage DPB pointer
                ; and bail to "Insert DOS disk" (§8.30). The boot sector preserves IX from $C01E to
                ; the MSXDOS.SYS jump (measured), so setting it here propagates to entry. The DPB is
                ; built by build_resident before boot_disk runs.
                ld      ix, (DPBLIST)   ; IX = the drive-A DPB the kernel expects (DPBLIST)
                ; --- step 7: CY-set $C01E -- "load the system" -----------------
                ; A real DOS disk's boot code now loads MSXDOS.SYS at $0100 and JPs in (no return). A
                ; non-system / data disk's $1E stub (D0 C9) takes the C9 RET on CY set and returns
                ; here, so the environment must be torn down before BASIC: this runs in every host's
                ; INIT, incl. the C-BIOS_*_BASIC_DISK regression on test720.dsk (sig $EB, stub D0 C9).
                ; dos_handoff (free tail) defaults $F338=0 for DOS (COMMAND.COM's "no AUTOEXEC ->
                ; prompt" branch reads $F338 at PC $C26B; 0 = prompt), restores the host's
                ; dual-purpose stub for a returning data disk, then does the scf + step-7 call.
                ; (tier2-f338-default-spec.md)
                call    dos_handoff     ; DOS disk JPs into MSXDOS.SYS (no return)
                call    page0_ram_out   ; data disk returned: BIOS ROM back in page 0
                jp      bd_step7        ; the date, then H.RUNC's caller -> BASIC

; page0_ram_in -- map page 3's slot/subslot (always RAM: the stack lives there) into page 0, so the
; boot code/MSXDOS see RAM where the BIOS ROM was. Derives the RAM slot from page 3 (host-adaptive,
; never hardcoded slot 3-0). Caller must DI (while page 0 is RAM the $0038 int vector is not the
; BIOS). Saves the originals for page0_ram_out. Clobbers A, C, HL (sltt_set).
; (provider-oracle-scope.md §8.2)
; Each merge is a bit-merge in A (keep bits 7-2, bits 1-0 := bits 7-6 via ((rot2(a) xor a) and 3) xor
; a). $FFFF is read after `out ($A8)`: it lives in page 3, whose primary slot that `out` leaves as it
; was.
page0_ram_in:
                in      a, ($A8)            ; primary slot config
                ld      (BOOT_SV_A8), a
                ; page-0 primary := page-3 primary  ($A8 bits 7-6 -> bits 1-0)
                ld      c, a
                rlca
                rlca
                xor     c
                and     %00000011
                xor     c
                out     ($A8), a
                ld      a, ($FFFF)          ; slot secondary reg (reads inverted)
                cpl                         ; -> live value
                ld      (BOOT_SV_SEC), a
                ; page-0 subslot := page-3 subslot  ($FFFF bits 7-6 -> bits 1-0)
                ld      c, a
                rlca
                rlca
                xor     c
                and     %00000011
                xor     c
                ; fall into sltt_set: $FFFF AND its SLTTBL mirror

; sltt_set -- write A as page 3's primary slot's secondary-slot register ($FFFF) AND as that slot's
; SLTTBL mirror entry. A BIOS that pages its sub ROM (C-BIOS MSX2: 3-0, page 0) restores the subslot
; from the mirror, so the mirror must follow every $FFFF write that outlives the routine (MSX2 TH:
; SLTTBL holds the secondary registers' values). On MSX1 hosts a stale mirror is subslot 0 = the RAM,
; so it goes unseen.
; CLEAN-ROOM: MSX2 Technical Handbook secondary-slot register + SLTTBL ($FCC5) mirror; the C-BIOS MSX2 restart measured black box.
;   in: A = the value; page 3 on the slot to write.   clobbers C, HL
; Evidence: scratchpad/AE_msx2host_boottrace.out.
sltt_set:
                ld      ($FFFF), a
                ld      c, a
                in      a, ($A8)
                rlca
                rlca
                and     3                   ; A = page 3's primary P
                add     a, low SLTTBL       ; $FCC5 + P <= $FCC8: no carry out of L
                ld      l, a
                ld      h, high SLTTBL
                ld      (hl), c             ; SLTTBL[P] := the value
                ret


; set_ramad -- RAMAD0-3 ($F341-4) := the host's RAM-slot id. Why a disk ROM fills them:
; disk/docs/overview/boot-and-init.md, "INIT" (black-box oracle, §8.8/§8.16).
;
; RAMAD is filled on every host; software that finds RAM through these cells (MemMan's installer)
; reads it. Only the $F368
; table below is gated on the host having left RAMAD at $FF. C-BIOS does boot DOS on the *_BASIC_DISK
; machine (tier2-cbios-dosboot-autoexec-f340.md).
;
; The value is the RAM slot id in standard F000SSPP form, derived from page 3 (always RAM: the stack
; lives there) the same host-adaptive way page0_ram_in derives its swap slot -- primary from $A8 bits
; 7-6 and, if that primary is expanded (EXPTBL bit 7), the subslot from $FFFF. All four pages share
; this slot on the single-RAM-slot machines we target (CF-3300: slot 3-0 = $83, matching the stock's
; RAMAD0).
; Sources: MSX2 TH work area (RAMAD0-3, EXPTBL) + MSX2 TH ch.2 slot handling. No
; disk-ROM/MSX-DOS code is read; the disk-ROM-INIT responsibility + the read are
; black-box oracle observations (§8.8/§8.16).
set_ramad:
                ; --- clear the disk work-area flag $F340 (§8.33) -------------------
                ; MSXDOS.SYS init reads $F340 right after $4030 (observed read at PC $0246, followed
                ; by a call to $0317 taken only when the value is zero): $00 = normal (cold) init
                ; path; non-zero => COMMAND.COM warm-starts, skipping its banner, the date prompt and
                ; AUTOEXEC.BAT (tier2-cbios-dosboot-autoexec-f340.md). This runs before the RAMAD $FF
                ; gate below, which returns early on C-BIOS (RAMAD0 = $C9), so the clear is
                ; unconditional. Clearing the seed at disk-ROM cold-init is always correct: set_ramad
                ; never runs on a warm COMMAND.COM re-entry. Own work-area init; black-box (§8.33).
                xor     a
                ld      (DOS_F340), a
                ; --- seed the DOS cold-boot cells the kernel reads directly ----------
                ; Also unconditional, for the same reason. DRVCNT ($F347, logical-drive count -> LOGIN
                ; $18 online-drive bitmap via login_body and the $50D5 SELDSK entry) and CURDRV
                ; ($F247, current-drive index -> $50C4 and the boot prompt) are data cells MSX-DOS
                ; reads on any host that boots DOS, not part of the CF-3300-only RAMAD/DRVTBL plumbing
                ; below the gate. Left at C-BIOS's $C9 fill, LOGIN would return a garbage bitmap (8
                ; phantom drives) instead of $03 (drives A:/B:) (tier2-cbios-bdos-login-f347.md).
                ; Clean-room: published single-drive convention + boot state, not stock.
                                            ; CTRL held at power-on gives one logical drive -- no B: --
                ld      a, 6                ; as on the CF-3300 ($F347 reads 1, DSKF(2) and
                ; Evidence: scratchpad/bootctrl_run.out.
                call    $0141               ; FILES"B:" are 62, observed).
                                            ; SNSMAT row 6, bit 1 low = CTRL held.
                and     $02                 ; 0 = CTRL held, 2 = not
                rrca                        ; 0 / 1
                inc     a                   ; 1 drive (CTRL held), else 2: A: and B:
                ld      (DRVCNT), a         ; $F347 logical-drive count (LOGIN/SELDSK read it)
                xor     a
                ld      (CURDRV_CELL), a    ; $F247 current drive = A: ($00)
                ; RES_PRINT ($F1C9), the $-string print routine the kernel CALLs for BDOS $09 STROUT,
                ; is installed unconditionally too: it is not under the RAMAD gate, so on C-BIOS
                ; (RAMAD0 = $C9) $F1C9 would stay $FF and STROUT would print nothing. (The call is
                ; below, after DRVTBL+0 is set: it also copies DRVCNT / DRVTBL+0 to DRVINT.)
                ; HOKVLD bit 0, "the EXTBIO hook is valid": both references read 1 there from the Disk
                ; BASIC prompt on, with EXTBIO ($FFCA) still five RETs. Software that extends the BIOS
                ; (MemMan's installer) asks through EXTBIO only when the bit says it may. The hook
                ; stays C-BIOS's RET fill. Without a disk ROM the VG-8020 leaves the bit 0; with one the disk ROM
                ; sets it (scratchpad/AE_hokvld_owner.out).
                ; Evidence: scratchpad/strout_run.out.
                ld      hl, HOKVLD
                set     0, (hl)
                call    install_f37d        ; $F37D's stub (and P1_BLIT, every host)
                ; DRVTBL+0 ($F348), the master disk ROM's slot, is set on every host (HOOK_SLOT is
                ; DRVTBL+0; INIT's first store put the slot there). The CF-3300 holds its disk ROM's
                ; slot there ($87, 3-1) from the Disk BASIC prompt on, and MemMan's installer CALLSLTs
                ; that slot's $4022.
                ; Evidence: scratchpad/masters_cells.out, scratchpad/slotcalls_nowaste.out.
                call    install_res_print   ; RES_PRINT (above) -- and the DRVINT copy,
                                            ; which needs DRVCNT and DRVTBL+0 set first
                ld      a, $F9              ; DSKIO's media seating until a disk is
                ld      (DSK_MEDIA), a      ; mounted: 2 sides x 9
                xor     a                   ; the drive holds A: at power-on,
                ld      (DSK_CURDRV), a     ; and no drive is requested yet: DISK_FCB is
                call    rh_init             ; no PUT sector held (power-on
                                            ; RAM is garbage); rh_init is in disk/fat.asm
                ld      (DK_FCB_DRV), a     ; power-on RAM until BASIC parses a name; a boot
                                            ; loader that mounts before then must not meet a
                                            ; stray 2 there and wait for a key
                ld      (IMG_ST), a         ; no FAT image (power-on RAM) --
                                            ; before INIT's getdpb, whose mount must not skip
                ; --- RAMAD: always filled ---------------------------------------
                ; Both references hold their RAM slot here in plain Disk BASIC, before any DOS: the
                ; CF-3300 83 83 83 83 (slot 3-0), the VG-8020 + NMS 1200 03 03 03 03 (slot 3),
                ; observed. Software that finds RAM through these cells (MemMan's installer, DOS
                ; programs) needs it on every host, incl. C-BIOS with its $C9 fill. Only the $F368
                ; table is gated: D = 0 iff the host left RAMAD0 at $FF.
                ld      a, (RAMAD0)
                inc     a                   ; $FF -> $00
                ld      d, a                ; D = 0: uninitialised (the table's gate)
                ; --- derive the page-3 RAM slot id (F000SSPP) ---
                in      a, ($A8)
                rlca
                rlca
                and     3                   ; A = page-3 primary slot (PP)
                ld      c, a                ; C = PP
                ld      b, 0
                ld      hl, EXPTBL
                add     hl, bc              ; -> EXPTBL[PP]
                bit     7, (hl)             ; primary expanded?
                ld      a, c                ; not expanded: slot id = PP (flags preserved)
                jr      z, sr_store
                ld      a, ($FFFF)          ; expanded: fold in the page-3 subslot
                cpl                         ; $FFFF reads inverted -> live value
                rlca
                rlca
                and     3                   ; page-3 subslot (SS)
                rlca
                rlca                        ; SS << 2 (into bits 3-2)
                or      c                   ; | PP
                or      $80                 ; | expanded flag (bit 7)
sr_store:
                ld      (RAMAD0 + 0), a     ; page 0
                ld      (RAMAD0 + 1), a     ; page 1
                ld      (RAMAD0 + 2), a     ; page 2
                ld      (RAMAD0 + 3), a     ; page 3
                ; --- the $F348 DRVTBL +1..+15 on every host -----------------------
                ; The CF-3300's own values: +1 the reserved top, +3 the $4030 work area, +5 / +7 / +9
                ; its three buffers ($EF95 / $ED95 / $EB95), +11 0, +15 $AA. zerobas keeps no buffer
                ; at $EF95, so +5 is 0; +7 / +9 are SECTOR_BUF / WBUF (+9 is DSKBUF_PTR; H.RUNC sets
                ; it to the same WBUF). +13 is ig_dpb's.
                push    de                  ; D: the $F368 table's gate
                ld      bc, (CLAIM_D)       ; CLAIM_D is DRVTBL+3 -- the LDIR below writes it
                push    bc
                ld      hl, drvtbl_tmpl
                ld      de, DRVTBL + 1
                ld      bc, 12              ; +1..+12 (+13 is the DPB pointer)
                ldir
                ld      a, $AA              ; +15 sentinel (the CF-3300's)
                ld      (DRVTBL + 15), a
                ; +3 and +1 follow a foreign claim of N bytes, as the CF-3300's $F34B does ($DD0E -
                ; N).
                ; Evidence: scratchpad/AE_wasize.md.
                pop     hl                  ; GETWRK_AREA - N
                ld      (DRVTBL + 3), hl
                ld      de, DOS_RESV_TOP - GETWRK_AREA
                add     hl, de
                ld      (DRVTBL + 1), hl    ; DOS_RESV_TOP - N
                pop     de
                ld      a, d
                or      a
                ret     nz                  ; the host had RAMAD set: no table (as before)
                ; fall through to build the $F368 disk-work-area jump table -------
                ; (only reached under the $FF gate -- the real-CF-3300 DOS host)

; build_wa_table -- lay the disk system's resident jump table at $F368-$F37C. MSXDOS.SYS's resident
; init CALLs fixed work-area entries $F368/$F36B (the disk system's RAM-segment-switch hooks); on a
; 64K MSX with no memory mapper these are no-ops (one segment), confirmed black-box on the stock
; CF-3300: the calls are register/flag-transparent with no memory, FDC, or I/O-port effects (§8.18,
; disk_probe_dosboot_f368.py). Absent the table $F368 reads $FF and the CALL slides through RST 38h
; (§8.17). We point the seven slots $F368..$F37A at our own RET stub (wa_stub); $F37D (SYSTEM) is
; already JP bdos_entry from INIT and is left intact (the loop stops at $F37C). The stub is in our
; page-1 ROM, reachable as int_h/$0038 are (page 1 stays our disk ROM through boot). Clean-room: our
; own RET; the stock's $DFxx targets are never read. Source: MSX2 TH disk work area + MSX-DOS
; segment-switch hook model.
WA_JMPTAB       equ     $F368   ; disk-work-area resident jump table ($F368-$F37C, 7 slots)
build_wa_table:
                ld      hl, WA_JMPTAB
                ld      b, 7                ; 7 JP slots $F368..$F37A (3 bytes each)
bwt_loop:
                ld      (hl), $C3           ; JP opcode
                inc     hl
                ld      (hl), low wa_stub
                inc     hl
                ld      (hl), high wa_stub
                inc     hl
                djnz    bwt_loop
                ; Slots 0/1 ($F368 ROM in, $F368+3 RAM in) get their real bodies at every DOS entry
                ; (install_dos_env): the bodies are DOS-only RAM, so until then all seven are wa_stub.
                ; fall through to install the resident work-area routines (§8.28)
; build_resident -- install the disk system's resident RAM routines the kernel CALLs from fixed
; work-area addresses (a3 §8.28). After $50A9 the kernel CALLs $F1C9, a $-terminated string-print
; helper the genuine disk ROM relocates into the work area (behaviour: walks the string, emitting each
; byte through the work-area output path via the $F368/$F36B segment-switch hooks until the '$').
; Absent it ($FF) the CALL slides through RST 38h. We install our own clean-room body (never the stock
; bytes) into page-3 RAM (always mapped, no slot juggling); it emits each char via conout_body, the
; same CONOUT path func-2/conin_line_body use. Runs under the same $FF gate as set_ramad.
build_resident:
                call    install_res_print   ; body is in the free tail (res_print_tmpl, kernel.asm)
                ; --- the $F24E-$F2B7 no-op segment-hook stub table (§8.29/§8.61) ----
                ; The COMMAND.COM-load dispatch trace (disk_probe_dosboot_dispatch.py, stock) shows
                ; the kernel CALL ~18 fixed entries in $F252-$F2A3 between $50A9-return and the first
                ; real DSKIO. On a plain 64K machine that whole table is $C9 (RET): they are the disk
                ; system's RAM-segment bank in/out hooks (same no-op class as the $F368/$F36B hooks,
                ; §8.18) and do nothing without a memory mapper. Absent it ($FF) every CALL slides
                ; through RST 38h and the kernel derails (§8.28a). We fill it with RET (a constant,
                ; never the stock work-area code). The $C9 region ends at $F2B7: on the real CF-3300
                ; $F2B8+ is a kernel data structure (the "MSXDOS  SYS" name + a DPB/param block the
                ; disk ROM builds via $4354/$5667), so the fill stops at RES_STUBS_END ($F2B8).
                ld      hl, RES_STUBS
                ld      (hl), $C9               ; RET
                ld      de, RES_STUBS + 1
                ld      bc, RES_STUBS_END - RES_STUBS - 1
                ldir
                ; --- drive-A DPB at $F195 (§8.30) -----------------------------------
                ; The kernel expects a valid drive-A DPB at $F195: $4030's input is IX=$F195 and the
                ; $50A9 contract hands IX back pointing into the work area; MSXDOS.SYS dereferences
                ; that DPB to read the directory + COMMAND.COM. The disk ROM builds it at boot ($F195
                ; = drive-A id, then the 18-byte DPB our GETDPB produces byte-identical to the
                ; CF-3300, §8.13); left $FF the kernel reads garbage geometry and warm-boots (§8.29).
                ; Lay the drive-A id ($00) at $F195+0 and CALL our own GETDPB (HL=base; it fills
                ; base+1=media onward) to build the DPB from the inserted disk's BPB -- the same disk
                ; boot_disk reads next; DSKIO is already callable here. On a boot-sector read error
                ; GETDPB returns Cy=1 having written nothing past the id, so a not-ready disk cannot
                ; leave garbage. Our own code/data; never the stock $F1xx bytes.
                xor     a                       ; A = 0: drive A -- GETDPB's input too
                                                ; (dropping this `xor a` breaks BDOSXE on the CF-3300-BIOS host)
                ld      hl, (DPBLIST)           ; the DPB's published address ($F195 / $F194)
                ld      (hl), a                 ; +0 = drive-A id ($00)
                call    getdpb                  ; GETDPB: HL = DPB base (fills base+1 on)
                call    nc, dpb_boot_b          ; and drive B's at $F1AA, as the CF-3300
                ; --- p1_blit: page-3-resident routine for page-1 bounce (§8.35) --------
                ; Installed into P1_BLIT so dskio can CALL it from page-1 ROM while page 1 is
                ; temporarily remapped to RAM. install_resident (disk/kernel.asm) copies the blit and
                ; the hook bodies, each to its own home. It is a `call`, not an inline copy: an inline
                ; copy here overflows the `ds $41FD - $` anchor in pageenv.asm, and the build then
                ; emits an empty object file with no error.
                call    install_resident
                ; F365_STUB install (M15 §7.1/§7.2): the copy runs from install_f365 in the free tail,
                ; for the same reason.
                jp      install_f365
RES_STUBS       equ     $F24E   ; no-op segment-hook stub table base (§8.29)
RES_STUBS_END   equ     $F2B8   ; one past the last stub ($F2B7); $F2B8+ = kernel data (§8.61)
DRVA_DPB        equ     $F195   ; drive-A DPB base (id byte + 18-byte DPB, §8.30)
DRVTBL          equ     $F348   ; MSX-DOS-1 disk-driver table, $F348..$F357 (§8.22;
                                ; the builder below writes +0 byte, +1/+3/+5/+7/+9/
                                ; +11/+13 words and a +15 sentinel -- 16 B in all)
DRVCNT          equ     $F347   ; DRVTBL-1: logical-drive count ($02); read by $50D5 (M17) (1 B)
CURDRV_CELL     equ     $F247   ; current-drive index ($00=A:); read by $50C4 (M18) (1 B)
RES_PRINT       equ     $F1C9   ; resident $-string print routine the kernel CALLs (§8.28)
F365_STUB       equ     $F365   ; fixed disk-work-area slot-read stub (IN A,($A8);RET; M15 §7.1)
; drvtbl_tmpl -- DRVTBL+1..+12, LDIR'd by set_ramad.
drvtbl_tmpl:
                dw      DOS_RESV_TOP        ; +1  reserved top-of-RAM
                dw      GETWRK_AREA         ; +3  $4030 work-area pointer
                dw      0                   ; +5  the CF's media-check buffer ($EF95): none here
                dw      SECTOR_BUF          ; +7  the file-data buffer (the CF's $ED95)
                dw      WBUF                ; +9  the directory / FAT buffer, $EB95 (= DSKBUF_PTR)
                dw      0                   ; +11 unused (stock = $0000)
                ; +13 is not copied: it is $F355, the drive-A DPB pointer, published by init_gate's
                ; ig_dpb (the stock's +13 = $F195). +15's sentinel is written after the copy.
; (wa_stub is page0_ram_out's RET, above.)

; res_print_tmpl is in kernel.asm and installed via install_res_print.

