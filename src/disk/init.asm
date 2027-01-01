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
                jp      dskio_phy       ; +$10  sector read/write    ($4010) -- a write invalidates
                                        ; the FAT image first
                jp      dskchg_body          ; +$13  disk-change status   ($4013)
                jp      gdp_ext         ; +$16  DPB of a media byte  ($4016)
                jp      choice          ; +$19  format-choice string ($4019)
                jp      dskfmt_body          ; +$1C  format disk          ($401C)
                jp      mtoff           ; +$1F  motors off           ($401F)

; --- extended disk-ROM kernel entry: $4030 ($4000 + $30) -------------------
; MSXDOS.SYS's resident init CALLs $4030 expecting the disk ROM's "get work area" routine. The
; MSX-DOS-1 boot does not call the $4022-$402F slots (a3 §8.11), but the later COMMAND.COM-load phase
; calls $402D (observed on stock), so $402D carries a jump to its body (the disk ROM's slot); the rest of
; $4028-$402C stay $00 fill. $4030 ignores its inputs and returns a fixed work-area pointer in HL, preserving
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
k_4025:         jp      fmt_dlg         ; $4025: FORMAT (kernel.asm)
; $4029: the motors of every interface off (disk/runtime.asm). Evidence: disk/docs/fixed/4029.md.
                ds      $4029 - $, $00
                jp      mtoff_all
                ds      $402D - $, $00  ; pad $402C (unmeasured)
                jp      k402d_body      ; $402D: the disk ROM's slot, as MSXDOS.SYS asks (kernel-date.asm)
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
                ld      hl, F37D_DOOR       ; the CF-3300's $F331 door
                ld      (SYSTEM + 1), hl    ; $F37D = JP $F331 (install_f37d lays the CALLF)
                ; default the settable DTA to the MSX-DOS default ($0080), so a SeqRead before any $1A
                ; behaves as MSX-DOS does.
                call    dta_init            ; both DTA cells := $0000 (disk/driver.asm)
                ; --- populate RAMAD0-3 so MSX-DOS can re-page RAM into page 0 ---
                ; The disk ROM's INIT owns the per-page RAM-slot table: MSXDOS.SYS's resident init
                ; reads RAMAD0-3 ($F341-4) to map RAM into page 0 (where the BIOS ROM was), and an
                ; empty slot ($FF) wedges it at $0038. set_ramad fills RAMAD and clears the $F340
                ; cold/warm seed so MSX-DOS cold-boots (banner/date/AUTOEXEC.BAT) on every host incl.
                ; C-BIOS (provider-oracle-scope.md §8.16, tier2-cbios-dosboot-autoexec-f340.md).
                call    set_ramad
                ld      a, $C3              ; JP
                ld      (SYSTEM), a
                ld      (WA_JMPTAB + 6), a
                ; $F36E's address := P1_BLIT. Clobbers HL.
                ld      hl, P1_BLIT
                ld      (WA_JMPTAB + 7), hl
                call    clk_find
                ; A BASENT restart wants BASIC, not DOS: basent_pending is tested once, here.
                ; basent_resume (fat.asm) sets the mark (DOS_SIG after MSX-DOS's `BASIC`, and after a
                ; boot loader's fallback first asks the date), clears the request and falls through to
                ; BASIC as for a non-system disk.
                ; Evidence: evidence/sdatebasic.out, evidence/sdatemem.out.
                call    basent_pending
                jp      z, basent_resume    ; HL = the mark; returns to H.RUNC's caller
                                            ; (a BASENT restart keeps the DOS date)
                ; The DOS date starts at 1984-01-01, MSX-DOS's default, as a day count since
                ; 1980-01-01 in DATE_DAYS -- the cell and value the CF-3300 has from boot (observed).
                ; SDATE moves it; GDATE and every file stamp read it. Not set on a BASENT restart: the
                ; date set in DOS must reach BASIC, as on the CF-3300.
                ld      hl, 1461
                call    sd_store            ; (and A = 0)
                                            ; MSX-DOS not booted (the CF-3300's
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

; BDOS $27 (Random Block Read) scratch, transient within one RDBLK call, in free page-3 RAM. Only the
; DOS-boot path (on a real-BIOS host) calls $27, so this never collides with the zerobas-BASIC host
; buffers (which use the standard DSKIO path, not bdos_entry). (disk/PROVENANCE.md §BDOS interface)
; The block read's cells are the block write's (disk/equates.inc): both are per call, and no call does both.
RDBLK_DONE      equ     WRBLK_CNT       ; records delivered so far (word; = HL on return)
RDBLK_CNT       equ     WRBLK_PREVCLUS  ; bytes left in the current record (word)
RDBLK_BUFPOS    equ     WRBLK_KEEPCNT   ; byte offset into SECTOR_BUF (word, 0..512); WRRND's too
RDBLK_REQ       equ     WRBLK_REQ       ; records requested (HL on entry) (word)
RDBLK_DST       equ     BDOS_DTA        ; the running transfer address (word)
; page-1 transfer bounce scratch (a3 §8.35)
; XFER: where the transfer block (xb_blk, disk/kernel-dirsearch.asm) runs for a buffer in pages 0-1: the start of
; the 512 bytes both references rewrite per call with their own transfer code. Evidence: evidence/AE_pagecase_ram.out.
XFER            equ     $F0A0   ; $F0A0..$F118, the transfer block's copy (xb_inst), per call: in the per-call transfer area
                                ; ($EF95 to $F194), past every cell kept there (the BASIC statements' cells, SLOT6_CTRL) and
                                ; below what two later disk ROMs claim ($F119..$F194, disk/far.asm)
P1_BLIT         equ     $F1D9   ; the page-1 mover and the page switches (48 B), resident in the fixed area where both references
                                ; keep the routine that moves a partial sector's bytes (all pages RAM, PC $F1DD),
                                ; installed at INIT. Evidence: evidence/AE_pagecase_bytes.out.
; The maskable-interrupt handler must live in always-mapped memory (tier2-a3-spec.md): $0038 fires
; after COMMAND.COM reclaims page 1 as RAM (wa_seg_ram), so a page-1 handler would be unmapped exactly
; when needed and the boot would storm ($0038->$FF rst-loop). We install int_h_hiram_tmpl into page-3
; high RAM and point $0038 at it. $DDAE is the stock's own handler address (oracle data point: where,
; not how), above MSXDOS.SYS's landing and COMMAND.COM's stack, observed $FF and untouched across the
; whole boot.
INT_H_HIRAM     equ     $DDAE
; It lies $A0 above the work area $4030 returns, wherever that is: when a program lowers the reserved top (RESV_TOP), the block goes down
; with MSX-DOS, and what the program keeps above it stays whole. The handler's stack grows down from the handler into that work area,
; as on the references: during MSX-DOS both write $DD62..$DDAD from the main ROM, the disk ROM
; and RAM (docs/ram-atlas.md, writer and moment only), and no machine writes $DCB5..$DD61 below it.
; KEYINT, H.KEYI and H.TIMI (the disk ROM through RST 30) run on it.
; BR_BASE: install_bridges (disk/runtime.asm).
BR_BASE         equ     $8A00   ; NOT-A-CELL: the address the block is assembled for; $8A and $8B are no other byte in it
NO_RAM          equ     $40     ; NOT-A-CELL: RAMAD0 or RAMAD1 when no slot has RAM in that page
SLTTBL          equ     $FCC5   ; SLTTBL base: per-primary mirror of the secondary-slot regs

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
; Evidence: evidence/AE_drvtbl.out.
DOS_RESV_TOP    equ     $DF93   ; top-of-reserved-RAM advertised in DRVTBL+1 (not the lever)
CTRL_TOP        equ     DOS_RESV_TOP + $600     ; NOT-A-CELL: the same with CTRL held at power-on, one drive: below the FAT image's cell
    IF CTRL_TOP > IMG_ST
                db      CTRL_TOP_OVERLAPS_THE_FAT_IMAGE
    ENDIF
boot_disk:                              ; (BASENT is tested in init_p2)
                call    cart_basic
                ret     nz              ; a cartridge starts, not the disk
boot_disk_go:
                call    boot_rd         ; drive A's sector 0 -> $C000, its signature
                jp      c, bd_ask_date  ; no disk / read error -> the date, then BASIC
                                        ; (the CF-3300 and the VG-8020 + NMS 1200 both ask it then)
                jp      nz, boot_date    ; not a boot disk -> the date, then BASIC
                                        ; (Z: falls into boot_sig_ok, A / F as before)
boot_sig_ok:
                ; The boot sector is entered on a stack right behind it, as on every reference: SP = $C1FC with
                ; Cy = 0, $C1FE with Cy = 1. They keep only its first 256 bytes; the stack has the other 256.
                ; Evidence: evidence/bootsp_ref.out.
                ld      (BOOT_SP), sp
                ld      sp, BOOT_LOAD + $1FE
                call    boot_call0      ; step 5, Cy = 0, under the DOS_TRY mark
                pop     af              ; SP = $C200
                ; --- step 6: stand up the page-0 MSX-DOS environment ----------
                ; Switch RAM into page 0 (the page-0 BIOS ROM, incl. the inter-slot primitives,
                ; vanishes) and lay the JP-vector set the boot code + MSXDOS.SYS dereference there
                ; (RDSLT/CALSLT/ENASLT/CALLF + the int vector) as our own page-1 handlers. Interrupts
                ; stay off throughout: while page 0 is RAM the $0038 cell is not yet the BIOS handler.
                ; (provider-oracle-scope.md §8.4/§8.6)
                di
                ; --- hand the drive-A DPB pointer to MSXDOS.SYS in IX (§8.31) ---
                ; The boot procedure must enter MSXDOS.SYS with IX = the drive-A DPB pointer;
                ; MSXDOS.SYS keeps it (it CALLs $4030/$50A9, which preserve IX, §8.13/§8.26) and
                ; dereferences it to read the directory + COMMAND.COM. Black-box: stock MSXDOS.SYS
                ; entry ($0200) has IX=$F195; a junk IX makes the kernel compute a garbage DPB pointer
                ; and bail to "Insert DOS disk" (§8.30). The boot sector preserves IX from $C01E to
                ; the MSXDOS.SYS jump (measured), so setting it here propagates to entry. The DPB is
                ; built by build_resident before boot_disk runs.
                ; --- step 7: CY-set $C01E -- "load the system" -----------------
                ; A real DOS disk's boot code now loads MSXDOS.SYS at $0100 and JPs in (no return). A
                ; non-system / data disk's $1E stub (D0 C9) takes the C9 RET on CY set and returns
                ; here, so the environment must be torn down before BASIC: this runs in every host's
                ; INIT, incl. the C-BIOS_*_BASIC_DISK regression on test720.dsk (sig $EB, stub D0 C9).
                ; --- dos_clear_screen: blank the SCREEN-1 name table and home the cursor -----
                ; (tier2-oi3-spec.md §2) Stock's DOS boot handoff clears the leftover BASIC power-on banner before the DOS
                ; sign-on with a direct name-table fill of spaces (characterised black-box: 0 CHPUT form-feeds, no mode
                ; switch) and homes the cursor (stock's CSRY/CSRX = $01/$01 at COMMAND.COM $0100), so A> lands at ROW09 as
                ; on stock.
                ;   (i) FILVRM ($0056): A=byte, BC=length, HL=VRAM addr -> VRAM[$1800..$1AFF] := $20 (768 = 32*24 SCREEN-1
                ;       name-table cells; base $1800 as on both machines). Page 0 is still the main BIOS here: INIT calls this
                ;       before dos_go maps RAM in.
                ;   (ii) cursor-home: CSRY ($F3DC) := 1, CSRX ($F3DD) := 1 (documented work-area sysvars).
                ; CLEAN-ROOM: FILVRM $0056 + the $1800/768 SCREEN-1 name-table geometry + CSRY/CSRX
                ; $F3DC/$F3DD are all documented MSX BIOS ABI / work-area sysvars (cited, not decoded).
                ld      a, $20              ; A = space
                ld      bc, $0300           ; BC = 768 = 32*24 name-table cells
                ld      hl, $1800           ; HL = SCREEN-1 name-table base
                call    $0056               ; FILVRM: VRAM[$1800..$1AFF] := $20
                ld      hl, $0101           ; one word store
                ld      ($F3DC), hl         ; CSRY := 1, CSRX := 1 (home row/col, 1-based)
                call    dos_go
                call    boot_back
                ld      sp, (BOOT_SP)
                jp      bd_step7        ; the date, then H.RUNC's caller -> BASIC

; set_ramad -- the cells other programs and MSX-DOS read of the disk system: RAMAD0-3 ($F341-4), the slot of the RAM in each page as
; F000SSPP (disk/docs/overview/boot-and-init.md, "INIT"), the drive table, $F37D's stub. On every host: the BIOS leaves them alone.
; Sources: MSX2 TH work area (RAMAD0-3, EXPTBL) + MSX2 TH ch.2 slot handling. No
; disk-ROM/MSX-DOS code is read; the disk-ROM-INIT responsibility + the read are
; black-box oracle observations.
set_ramad:
                ; $F340 := 0 (below, with DSK_CURDRV): MSXDOS.SYS reads it right after $4030; zero is the normal cold start, anything else
                ; a COMMAND.COM that skips its banner, the date prompt and AUTOEXEC.BAT. This routine never runs when COMMAND.COM is
                ; entered again.
                ; CURDRV ($F247, the current drive) and DRVCNT ($F347, the number of drives) are read by MSX-DOS on any host: a leftover
                ; there would give LOGIN phantom drives. Our own count is looked at once, at INIT (install_basic_hooks).
                ; RES_PRINT ($F1C9) is the $-string print routine the kernel calls for BDOS $09; it is laid after HOOK_SLOT is set, as it
                ; also fills our entry of the drive table.
                call    install_f37d        ; $F37D's stub (and P1_BLIT, every host)
                ; DRVTBL+0 ($F348), the master disk ROM's slot, is set on every host (HOOK_SLOT is
                ; DRVTBL+0; INIT's first store put the slot there). The CF-3300 holds its disk ROM's
                ; slot there ($87, 3-1) from the Disk BASIC prompt on, and MemMan's installer CALLSLTs
                ; that slot's $4022.
                ; Evidence: evidence/masters_cells.out, evidence/slotcalls_nowaste.out.
                ; res_print_tmpl -- body for the resident $-string print routine, relocated to RES_PRINT ($F1C9) by
                ; put_block (§9.2/§9.3(ii)). The kernel CALLs $F1C9 with DE -> a '$'-terminated string. Emits each
                ; char via conout_body (the $5454 CONOUT path) before advancing. conout_body preserves BC/DE/HL/IX/IY, but E
                ; is overwritten with the char before the call, so DE (the string pointer) is saved/restored around it.
                ; Straight-line + one PC-relative jr, so a plain LDIR relocates it verbatim.
                ; CLEAN-ROOM: derives from the published func-9 STROUT contract ('$'-terminated
                ; string at DE) + our own conout_body; no stock bytes (docs/tier2-m15-spec.md §5/§9).
                ; The RAM part only puts the disk ROM in page 1 ($F368) and jumps to the loop, rp_rom (disk/driver.asm): MSX-DOS's
                ; disk-error handler, entered with every page RAM, prints through $F1C9 too, and the CF-3300's $F1C9 returns with
                ; the disk ROM in page 1 whichever page 1 it was entered with (black box: the secondary slot register at its entries
                ; and at the $F36B / $F368 it calls). Under BASIC $F368 is a RET. The RAM part stays within the 13 bytes the fixed
                ; area has always given it: a longer one broke a block-function run (xbblk4.asm, no reading) through bytes past
                ; $F1D5 that nothing here declares.
                ; Evidence: evidence/DSKERR_ownhandler.out.
                ;   in:  DE -> '$'-terminated string ; out: DE past the '$', A=$24, others as Z80 CP; page 1 on the disk ROM
                ; DRVINT ($FB21 drives on interface 1, $FB22 its slot): the CF-3300 holds 2 / $87 from the prompt
                ; on (black-box probe); with C-BIOS's 0 / 0 a program that finds the disk ROM through them would
                ; call DSKIO / DSKCHG / GETDPB direct, CALSLT slot 0. INIT has stored the count (install_basic_hooks); it stays for
                ; a restart, where DRVCNT ($F347) holds the drives of the whole machine.
                ; Evidence: evidence/dskent_drvtbl.out, evidence/dosbasic_name_probe.py.
                ld      a, (HOOK_SLOT)      ; our slot
                ld      ($FB22), a
                call    drv_count           ; and with a later disk ROM's drives, DRVCNT for the whole machine
                call    put_block
                dw      res_print_end - res_print_tmpl, RES_PRINT
res_print_tmpl:
                call    WA_JMPTAB       ; $F368: page 1 to the disk ROM
                jp      rp_rom
res_print_end:
                                            ; which needs HOOK_SLOT and the count set first
                xor     a                   ; the drive holds A: at power-on,
                ld      (CURDRV_CELL), a    ; $F247 current drive = A: ($00)
                ld      h, a
                ld      l, a
                ld      (DSK_CURDRV), hl    ; $F340 := 0 (above) with it; and no drive is requested yet: DISK_FCB is
                ld      (HOLD_F), a         ; no console key held
                call    rh_init             ; no MSX-DOS 2 kernel, and no WRSEQ sector held (power-on
                                            ; RAM is garbage); rh_init is in disk/kernel.asm
                ld      (DK_FCB_DRV), a     ; power-on RAM until BASIC parses a name; a boot
                                            ; loader that mounts before then must not meet a
                                            ; stray 2 there and wait for a key
                ld      (IMG_STB), a        ; no FAT image (power-on RAM) --
                ld      (IMG_ST), a         ;
                                            ; before INIT's getdpb, whose mount must not skip
                ; --- RAMAD0-3 -------------------------------------------------
                ; Software that finds RAM through these cells (MemMan's installer, DOS programs) reads them in plain Disk BASIC too.
                ; Pages 2 and 3: the slots they are in, the RAM the BIOS chose. Pages 0 and 1: for each the lowest slot, then
                ; subslot, that has RAM there, as on the references, whichever slot page 3 is in (ram_low_tmpl, disk/runtime.asm).
                ; Evidence: evidence/ramslots_ref.out.
                ; Not when BASIC starts again: the cells hold it all, and the block's place can be memory a program has reserved (dos_top).
                call    basent_pending
                jr      z, sr_top_kept
                ld      de, INT_H_HIRAM - (int_h_hiram_tmpl - p0_env_tab)
                call    install_bridges
                ld      b, 3
                call    INT_H_HIRAM + (bc_slot_tmpl - int_h_hiram_tmpl)
                ld      d, c
                dec     b
                call    INT_H_HIRAM + (bc_slot_tmpl - int_h_hiram_tmpl)
                ld      e, c
                ld      (RAMAD0 + 2), de
                ld      de, 256 * NO_RAM + NO_RAM
                ld      a, 15               ; slot 3-3
                call    INT_H_HIRAM + (ram_low_tmpl - int_h_hiram_tmpl) ; (from RAM: it switches page 1)
                ; --- the $F348 DRVTBL +1..+15 on every host -----------------------
                ; The CF-3300's own values: +1 the reserved top, +3 the $4030 work area, +5 / +7 / +9
                ; its three buffers ($EF95 / $ED95 / $EB95), +11 0. zerobas has cells of its own
                ; at $EF95, so +5 is WBUF too: a later disk ROM's driver reads a sector there (its DSKCHG, a transfer to
                ; page 1), and nothing of a drive that is not ours stays in WBUF from one call to the next. +7 / +9 are SECTOR_BUF / WBUF (+9 is DSKBUF_PTR; H.RUNC sets
                ; it to the same WBUF). +13 and +15 (the DPB list: drive A's, drive B's) are ig_dpb's.
                call    put_block
                dw      8, DRVTBL + 5               ; +5..+12 (+3 is CLAIM_D, stored by init_gate; +13 the DPB pointer)
                ; from +5: +1 (the reserved top) and +3 (CLAIM_D) are stored by code
                dw      WBUF                ; +5  the driver's own sector buffer (the CF's $EF95)
                dw      SECTOR_BUF          ; +7  the file-data buffer (the CF's $ED95)
                dw      WBUF                ; +9  the directory / FAT buffer, $EB95 (= DSKBUF_PTR)
                dw      0                   ; +11 unused (stock = $0000)
                ; +13 is not copied: it is $F355, the drive-A DPB pointer, published by init_gate's
                ; ig_dpb (the stock's +13 = $F195), and so is +15, drive B's ($F1AA).
                ; +1, the reserved top, follows a foreign claim of N bytes as +3 does ($DD0E - N on the CF-3300).
                ; A restart of BASIC through $4022 keeps the top it finds there: MemMan takes its memory by
                ; lowering this word first, and the references build BASIC's memory below it. With CTRL held at power-on it is
                ; higher, as HIMEM is (CTRL_TOP); MSX-DOS starts below DOS_RESV_TOP all the same (dos_top).
                ; Evidence: evidence/AE_wasize.md, evidence/basent_return_probe.py@75c35e018, evidence/ctrltop_ref.out.
                ld      hl, (CLAIM_D)       ; GETWRK_AREA - N
                ld      de, DOS_RESV_TOP - GETWRK_AREA
                ld      a, (DRVCNT)
                dec     a
                jr      nz, sr_top
                ld      d, high (CTRL_TOP - GETWRK_AREA)    ; the low byte is the same
sr_top:         add     hl, de
                ld      (RESV_TOP), hl
sr_top_kept:
                ; $F365: the slot register read. MSX-DOS's output loop calls this fixed address (observed black-box: the
                ; reader's PC is $F365 itself).
                ; CLEAN-ROOM: IN A,(n) reading port $A8 is the documented i8255 PPI primary-slot-
                ; select register (MSX2 TH ch.2 / i8255 PPI datasheet, docs/allowed-sources.md class
                ; A) -- our own encoding of a public 2-instruction sequence, not read from the ROM.
                ;   out: A = the primary-slot register; other registers preserved
                ; Evidence: evidence/sdatemem.out.
                call    put_block
                dw      f365_iord_end - f365_iord_tmpl, F365_STUB
f365_iord_tmpl:
                in      a, ($A8)
                ret
f365_iord_end:
                ; The disk system's jump table $F365-$F37C, on every host and from INIT on, as the references fill it: a later
                ; disk ROM's INIT needs it already. $F365 reads the slot register; the others are
                ; a RET until MSX-DOS starts (p0_env_tab lays $F368 and $F36B: page 1 the disk ROM, page 1 the RAM), but for
                ; $F36E, the block copy with page 1 the RAM, which init_p2 points at P1_BLIT.
                ld      hl, WA_JMPTAB
                ld      a, $C9              ; RET
                ld      bc, 20
                call    fill
WA_JMPTAB       equ     $F368   ; disk-work-area resident jump table ($F368-$F37C, 7 slots)
; build_resident -- install the disk system's resident RAM routines the kernel CALLs from fixed
; work-area addresses (a3 §8.28). After $50A9 the kernel CALLs $F1C9, a $-terminated string-print
; helper the genuine disk ROM relocates into the work area (behaviour: walks the string, emitting each
; byte through the work-area output path via the $F368/$F36B segment-switch hooks until the '$').
; Absent it ($FF) the CALL slides through RST 38h. We install our own clean-room body (never the stock
; bytes) into page-3 RAM (always mapped, no slot juggling); it emits each char via conout_body, the
; same CONOUT path func-2/conin_line_body use. Runs on every host.
build_resident:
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
                ld      c, RES_STUBS_END - RES_STUBS - 1 ; A = RET still, B = 0 (put_block)
                call    fill
                ld      hl, HOKVLD
                call    ext_bio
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
                ld      b, $F9                  ; both drives' DPBs for a 720 KB disk first: a direct sector
                                                ; read does not mount, and there may be no disk now
                call    dpb_mnt
                call    dpb_boot_b
                ld      hl, (DPBLIST)           ; the DPB's published address ($F195 / $F194)
                call    getdpb                  ; GETDPB: HL = DPB base (fills base+1 on)
                ret     c
                jp      dpb_boot_b          ; and drive B's at $F1AA, as the CF-3300
RES_STUBS       equ     $F24E   ; no-op segment-hook stub table base (§8.29)
RES_STUBS_END   equ     $F2B8   ; one past the last stub ($F2B7); $F2B8+ = kernel data (§8.61)
DRVA_DPB        equ     $F195   ; drive-A DPB base (id byte + 18-byte DPB, §8.30)
DRVTBL          equ     $F348   ; MSX-DOS-1 disk-driver table, $F348..$F357 (§8.22;
                                ; the builder below writes +0 byte, +1/+3/+5/+7/+9/
                                ; +11 words; ig_dpb the +13/+15 DPB list -- 17 B in all)
DRVCNT          equ     $F347   ; DRVTBL-1: logical-drive count ($02); read by $50D5 (M17) (1 B)
CURDRV_CELL     equ     $F247   ; current-drive index ($00=A:); read by $50C4 (M18) (1 B)
RES_PRINT       equ     $F1C9   ; resident $-string print routine the kernel CALLs (§8.28)
F365_STUB       equ     $F365   ; fixed disk-work-area slot-read stub (IN A,($A8);RET; M15 §7.1)

