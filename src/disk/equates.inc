; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
; Part of zerobas-disk, included by disk.asm (build with `pasmo -I disk`).
; shared equates: work-area / scratch / constant addresses
; CLEAN-ROOM: every constant, address and algorithm here traces to a public source
; or a black-box oracle probe; nothing is derived from disassembly. See zerobas's disk/PROVENANCE.md.

; --- System addresses (disk/PROVENANCE.md §INIT / §BDOS) -------------------
; Sources: MSX2 Technical Handbook, work area.
SYSTEM          equ     $F37D   ; SYSTEM sysvar: BDOS entry-point word
; RAMAD0-3: the RAM slot address for each of the four pages (the standard MSX
; work-area cells the disk ROM's INIT populates so MSX-DOS can re-page RAM into
; page 0). MSX2 TH work area; that INIT populates them is confirmed by a
; black-box differential (provider-oracle-scope.md §8.8/§8.16). EXPTBL flags which
; primary slots are expanded (also declared in basic/sysvars.inc, same address).
DOS_SIG         equ     'S'*256+'D' ; in BASENT_REQ, 'D','S' = MSX-DOS was booted (MSXDOS.SYS's $50A9 call sets it)
DOS_TRY         equ     'T'*256+'D' ; in BASENT_REQ, 'D','T' = a boot code is being run (dos_handoff), MSX-DOS not yet; a $4022 now is the boot loader's fallback, not A>BASIC
BASENT_REQ      equ     $F33D   ; 'B','S' while BASENT restarts BASIC from MSX-DOS, 'B','T' from a boot loader's fallback, 'B','B' from a program: disk INIT then keeps the DOS date and skips the DOS boot; 'BT' asks the date and leaves 0 in the first byte, and so does hrunc_tail in the end (2 B; a signature, so power-on RAM cannot match)
DATE_DAYS       equ     $F33B   ; the DOS date: a day count since 1980-01-01, where the CF-3300 keeps it (1461 = 1984-01-01 from boot) (2 B)
DOS_F340        equ     $F340   ; disk work-area flag the kernel reads at init (§8.33); $00 = ok (1 B)
DOS_F346        equ     $F346   ; disk work area: MSX-DOS has been booted -- CALL SYSTEM's gate (1 B)
RAMAD0          equ     $F341   ; RAM-slot id per page ($F341-$F344), MSX2 TH work area
HOKVLD          equ     $FB20   ; bit 0: the EXTBIO hook ($FFCA) is valid, MSX2 TH work area (1 B)
EXTBIO          equ     $FFCA   ; the extended BIOS's hook, and DISINT ($FFCF) and ENAINT ($FFD4) behind it, MSX2 TH (15 B)
EXPTBL          equ     $FCC1   ; expanded-slot flags, 1 byte/primary, bit 7 = expanded
JIFFY           equ     $FC9E   ; MSX software clock, bumped by the timer ISR (MSX2 TH work area)
; FILES/LFILES emit from this ROM, so it needs the list-device entry beside CHPUT
; ($00A2, disk/init.asm) and the two SCREEN cells the wrap decision reads. All three
; are published MSX constants, so re-declaring them here cannot drift.
; A BIOS entry is reachable by a plain `call` from a hook handler: page 0 holds
; the main ROM while BASIC runs (`calbak`'s `jp CALSLT` ($001C) relies on the same).
; Under MSX-DOS page 0 is RAM and lstout_body has to page the BIOS in (disk/kernel.asm).
LPTOUT          equ     $00A5   ; MSX BIOS: send the character in A to the list
                                ; device (MSX2 TH; same class as CHPUT $00A2)
TTYPOS          equ     $F661   ; the column, from 0 (MSX standard work area)
LINLEN          equ     $F3B0   ; current line length = the active width (ditto)
; --- D-DISKVERB: the call-back route out of this ROM into main PAGE 1 -------
; CALSLT is the BIOS's own inter-slot call (MSX2 TH). Page 0 is never swapped
; (spec-diskbasic-hook-rearchitecture.md §2), so it stays mapped while it
; switches page 1 from this ROM to main and back. Cost: 7 B per call site and
; 0.156 ms per call.
CALSLT          equ     $001C   ; inter-slot call: IX = target, IYh = slot id
; Protocol constants duplicated from basic/sysvars.inc; the two must agree:
; main's kill_status decodes the status this selector produces. Same hazard
; class as the H_* hook equates (`make hook-equate-check` polices those, nothing
; polices these).
DISKOP_SEL_KILL equ     0       ; dirverb: KILL's fat_delete loop (sysvars.inc)
DISKOP_SEL_NAME_STAMP equ 1     ; dirverb: NAME's read+overwrite+write (sysvars.inc)
DISKOP_SEL_COPY equ     7       ; dirverb: COPY's body, sector by sector (sysvars.inc)
; TO_TOKEN is the crunched `TO`, which the VG-8020 produces inside a COPY line
; too. Read straight out of the program text here, as NAME reads `AS`.
TO_TOKEN        equ     $D9     ; basic/sysvars.inc
; FILES and LFILES share ONE hook cell, so the handler reads the verb's own
; token back out of the program text to tell them apart. Both are single-byte.
; basic/sysvars.inc; oracle-locked (basic/kwtable.inc).
FILES_TOKEN     equ     $B7
LFILES_TOKEN    equ     $BB
COLON           equ     $3A     ; ':' statement separator (basic/sysvars.inc)

; --- Standard hook + entry addresses (disk/PROVENANCE.md §INIT) -------------
; HPHYD is the standard PHYDIO hook a disk ROM installs so a host's physical disk
; I/O reaches the in-slot DSKIO. Source: public MSX hook table
; (fms.komkon.org/MSX/Docs/Hooks.txt) + disk/docs/overview/boot-and-init.md
; (CF-3300 black-box trace: after boot $FFA7 held an RST 30h / slot $87 / RET).
HPHYD           equ     $FFA7   ; PHYDIO hook (5 RAM bytes, default C9)
; DSKIO entry: this ROM base ($4000) + standard disk-ROM offset +$10 (MSX2 TH,
; disk ROM interface). The HPHYD CALLF targets it cross-slot.
DSKIO_ENTRY     equ     $4010   ; our DSKIO ($4000 + $10)

; --- BASIC-extension hooks (disk/docs/overview/basic-hooks.md) ----------
; On real MSX the main ROM owns the disk keywords' table and the disk ROM supplies
; their implementation through these hooks, which is why a diskless machine
; tokenises `MKI$` and then answers `Illegal function call`. Every disk verb here is
; implemented BASIC-side, so the diskless build claims the same hooks to match.
; Addresses: the MSX2 Technical Handbook hook table (grade B, docs/allowed-sources.md),
; corroborated by a black-box diff of the hook region between the VG-8020 (no disk)
; and the CF-3300 (disk): 35 slots carry an `F7 87 <addr> C9` stub there.
; The conversion and verb hooks below are among those 35 slots; the hookrow table
; (disk/kernel-rdblk.asm) lists everything this ROM claims.
; Evidence: probes/basic/basic_probe_nodisk.py, disk/docs/overview/basic-hooks.md.
SLTATR          equ     $FCC9               ; MSX2 TH work area: a byte for each page of each slot
H_STKE          equ     $FEDA   ; BASIC's start-up is over, and each reset of its stack
H_DSKF          equ     $FE12   ; DSKF
H_MKI           equ     $FE30   ; MKI$
H_MKS           equ     $FE35   ; MKS$
H_MKD           equ     $FE3A   ; MKD$
H_CVI           equ     $FE3F   ; CVI
H_CVS           equ     $FE44   ; CVS
H_CVD           equ     $FE49   ; CVD
H_NAME          equ     $FDF9   ; NAME    (channel verbs)
H_KILL          equ     $FDFE   ; KILL
H_DSKO          equ     $FDEF   ; DSKO$. Black-box on the CF-3300: un-claiming $FDEF
                                ; flips `DSKO$ 0,0` from ERR 70 to ERR 5, un-claiming $FDF4
                                ; changes nothing. Defined twice, here and in
                                ; basic/sysvars.inc, and the two must agree: the
                                ; BASIC side consults the cell and the disk side claims it,
                                ; so a split makes our own build refuse a verb it can do.
                                ; `tools/check_hook_equates.py` refuses a divergence.
H_DSKI          equ     $FE17   ; DSKI$
H_COPY          equ     $FE08   ; COPY
H_ERRP          equ     $FEFD   ; error-print hook: this ROM prints ERR 60..71
DISKVE          equ     $F323   ; word -> a cell holding the disk-error handler's address
BREAKV          equ     $F325   ; word -> a cell holding the Ctrl-C break handler's address (MSX-DOS sets both)
KEY_GETPNT      equ     $F3FA   ; MSX work area GETPNT: the key buffer's get pointer (word); con_chk reads the
                                ; pending key through it without taking it
PRN_ECHO        equ     $F23B   ; (1 B) the printer-echo flag: Ctrl-P 1, Ctrl-N 0
ED_LINE         equ     $F459   ; BUFIN builds the line here (in KBUF, idle under MSX-DOS), as the CF-3300 (evidence/AE_buftmpl_watch.out); 255 B max, to BUF $F55E
SECBUF          equ     $F34D   ; PUBLISHED: word -> the first disk ROM's sector buffer (ours: FAT_MBUF), a driver's to use (2 B)
WA_BLOCK        equ     $F36E   ; NOT-A-CELL: its block copy, an LDIR with page 1 the RAM (ours: P1_BLIT)
DSKBUF_PTR      equ     $F351   ; word -> the DSKI$/DSKO$ sector buffer; the disk ROM writes it
                                ; at init (basic/sysvars.inc has the same cell and the reading)
; FSECTOR_BUF is not mirrored here: it arrives through disk/basic-resident-abi.inc,
; generated per build from build/basic-reloc.sym and verified by
; `make diskrom-abi-check`, so there is one definition and no drift.
; `DSKBUF_PTR` above is a hand copy of basic/sysvars.inc's value and can drift.
; field.asm's three verbs. Addresses measured on the CF-3300 by un-claiming
; each cell and seeing which verb starts answering ERR 5; consecutive, 5 apart,
; the shape a hook table has.
; Evidence: evidence/hookid_probe.py.
H_LSET          equ     $FE21   ; LSET
H_RSET          equ     $FE26   ; RSET
H_FIELD         equ     $FE2B   ; FIELD
H_FILE          equ     $FE7B
H_FORM          equ     $FFAC   ; the BIOS FORMAT hook: H.FORM, MSX2 TH hook table;
                                ; in the 35-cell census (disk/docs/overview/basic-hooks.md)
H_RUNC          equ     $FECB   ; BASIC clears its program state (NEW / a typed line / RUN / the cold start):
                                ; this ROM's phase 2 and DOS boot run from it (MSX2 TH hook table)
H_GETP          equ     $FE4E   ; MS-BASIC: the file block's address and mode
H_NODE          equ     $FEB7   ; MS-BASIC: the device of a name without one
MOTOR_CNT       equ     $F1BF   ; (1 B) interrupts left until the motor goes off, 0 = none counting (ms_timi);
                                ; the CF-3300 counts in this cell (evidence/AE_motorram.out)
DSKCHG_CNT      equ     $F1C0   ; (1 B) interrupts left in which DSKCHG answers "unchanged": fdc_prep sets DSKCHG_FRAMES at every sector
                                ; command, ms_timi counts down to 0; the references' cell and value (evidence/doscells.out)
BOOT_SP         equ     $F31B   ; the caller's stack pointer while a boot sector runs on the one below it (2 B)
; The drives' cells, where the two-drive National disk ROMs keep the same (evidence/twodrives_ref.out)
DRV_SEL         equ     $F1C2   ; the drive the controller has selected, 0 or 1; always 0 with one drive (1 B)
DRV_TRACK       equ     $F1C3   ; the track of each drive, kept when the other one is selected (2 B)
DRV_TRACK_AB    equ     (DRV_TRACK & $FF) XOR ((DRV_TRACK + 1) & $FF) ; NOT-A-CELL: from the low byte of one to the other's
DRV_NUM         equ     $F1C8   ; the drives found at the start, 1 or 2 (1 B)
DRVINT          equ     $FB29   ; PUBLISHED: four entries, slot and address of the timer routine that was in H.TIMI before
                                ; a disk ROM took it (3 B each); slot 0: none
; As a later disk ROM (guest.asm) this ROM takes its memory below HIMEM: two DPBs and the cells $F1BF - $F1C8.
DEVICE          equ     $FD99   ; PUBLISHED: the disk ROMs started so far in the ROM scan
DRVTBL_S        equ     $FB21   ; PUBLISHED: four pairs, a disk ROM's drives and its slot
G_DRV           equ     $F1C5   ; guest: the drive in the mechanism, 0 A:, 1 B: (1 B)
DSKCHG_FRAMES   equ     60      ; DSKCHG's "unchanged" after a sector command, in interrupts, as the references
MOTOR_FRAMES    equ     120     ; the motor's run-on after a transfer, in interrupts: the CF-3300's constant (2.0 s at
                                ; its 60 Hz, 2.4 s at 50 Hz; evidence/AE_motorram.out). The NMS 1200 fixes 150 the
                                ; same way, whatever the frequency (evidence/AE_motor60.out)
H_TIMI          equ     $FD9F   ; the timer interrupt: the motor's switch-off (ms_timi), then the earlier claim
H_POSD          equ     $FEBC   ; MS-BASIC: a name that starts with `*` (the NMS 1200 writes `inc sp / inc sp / jp $6F1D` here)
H_NULO          equ     $FE5D   ; MS-BASIC: open the file at the block (E = the mode)
H_NTFL          equ     $FE62   ; MS-BASIC: close the file at the block
H_BINL          equ     $FE76   ; MS-BASIC: LOAD of a tokenised file
H_INDS          equ     $FE8A   ; MS-BASIC: the next byte of an input file
H_BAKU          equ     $FEAD   ; MS-BASIC: give one byte back to an input file (C), HL = the block
H_FILO          equ     $FE85   ; MS-BASIC: one byte to an output file (the byte in the AF it pushed)
H_NOFO          equ     $FE58   ; MS-BASIC: OPEN's mode known (C), the text after `AS n` at HL
SAVEND          equ     $F87D   ; PUBLISHED: BSAVE / BLOAD's end address
SAVENT          equ     $FCBF   ; PUBLISHED: BSAVE / BLOAD's execution address
NLONLY          equ     $F87C   ; PUBLISHED: not 0 while a program is loaded
FLBMEM          equ     $FCAE   ; PUBLISHED: 0 at a BLOAD, and at a BSAVE from RAM
RUNBNF          equ     $FCBE   ; PUBLISHED: BLOAD's ,R: its letter, else 0
H_PARD          equ     $FEB2   ; MS-BASIC: a file name's device prefix
H_BINS          equ     $FE71   ; MS-BASIC: SAVE of the program, tokenised
H_LOC           equ     $FE99   ; MS-BASIC: LOC(n), the block at HL
H_LOF           equ     $FE9E   ; MS-BASIC: LOF(n)
H_EOF           equ     $FEA3   ; MS-BASIC: EOF(n)

HIMEM           equ     $FC4A   ; the published BASIC ceiling (MSX2 Technical Handbook work area); lowered at init
PROCNM          equ     $FD89   ; PUBLISHED: a CALL statement's name, 0-terminated (expansion-ROM STATEMENT handler)
STREND          equ     $F6C6   ; PUBLISHED: the arrays' end -- CALL FORMAT's work area starts here
FRETOP          equ     $F69B   ; the string heap's low boundary -- the work area ends below it
; MS-BASIC's published layout cells, which a disk ROM rebuilds under each
; HIMEM it claims (disk/docs/overview/boot-and-init.md, "INIT"; MSX2 TH work-area map)
MEMSIZ          equ     $F672   ; PUBLISHED: top of string space
TEMPPT          equ     $F678   ; PUBLISHED: the next free temporary string descriptor
ARG             equ     $F847   ; PUBLISHED: the math pack's second operand (8 B)
DSCTMP          equ     $F698   ; PUBLISHED: the descriptor STRINI ($6627) fills, [length, address]
STKTOP          equ     $F674   ; PUBLISHED: top of BASIC's stack
CNSDFG          equ     $F3DE   ; PUBLISHED (MSX2 TH): the function-key row shown (non-zero)
CURLIN          equ     $F41C   ; PUBLISHED (MSX2 TH): the line being run, $FFFF in direct mode
CALBAS          equ     $0159   ; PUBLISHED BIOS (MSX2 TH): inter-slot call into the BASIC ROM, IX = the address
ENASLT          equ     $0024   ; PUBLISHED BIOS (MSX2 TH): A = the slot, H = an address in the page; all registers changed
HO_VERLINE      equ     $7D31   ; MEASURED, NOT PUBLISHED (one host-BASIC target): the host BASIC's version line
                                ; (+ "Bytes free" on MSX1), returns -- the same on the VG-8020, the CF-2000 and the
                                ; NMS 8250
HO_RUNBUF       equ     $4173   ; MEASURED, NOT PUBLISHED: the host BASIC runs the line after HL
                                ; (= BUF+9), reached by a JP with the stack empty
HO_BSAVE_RET    equ     $6E95   ; MEASURED, NOT PUBLISHED (Joost's ruling): the word BSAVE's name parse returns to,
                                ; H.PARD's stack slot 3 (evidence/AE_pardret_ref.out)
HO_BLOAD_RET    equ     $6EC9   ; MEASURED, NOT PUBLISHED (Joost's ruling): the same for BLOAD
SAVSTK          equ     $F6B1   ; PUBLISHED: BASIC's saved stack pointer
FILTAB          equ     $F860   ; PUBLISHED: -> the file pointer table (its next word: NULBUF)
MAXFIL          equ     $F85F   ; PUBLISHED: the highest file number (MAXFILES)
NULBUF          equ     $F862   ; PUBLISHED: -> file #0's buffer
PRTFLG          equ     $F416   ; PUBLISHED: OUTDO prints on the printer (not 0) or the screen
PTRFIL          equ     $F864   ; PUBLISHED: -> the block of the file in use, 0 = none
FILNAM          equ     $F866   ; PUBLISHED: the 11-byte name BASIC parsed (8.3, blank-padded)
VARTAB          equ     $F6C2   ; PUBLISHED: the program text's end, the simple variables' start
BUF             equ     $F55E   ; PUBLISHED: BASIC's line buffer
; The file blocks of a disk statement in BUF, where six reference machines have them (evidence/diskbasic_cells_ref.out).
; The typed name's own block is DISK_FCB_NAME - 1, $F568 (basic/sysvars.inc).
NAM_NEW         equ     $F578   ; MEASURED: NAME's new name, drive first: +16 of the old name's block (12 B)
REC_NEW         equ     $F576   ; OPEN's LEN=, from H.NOFO to H.NULO: +14, the record size, of the name's block (2 B)
COPY_DST        equ     $F58D   ; MEASURED: COPY's destination as typed, drive first (12 B)
FND_FCB         equ     $F5B2   ; MEASURED: the entry a search found; COPY's source FCB (37 B)
COPY_DFCB       equ     $F5D7   ; MEASURED: COPY's destination FCB (37 B)
SLTWRK          equ     $FD09   ; PUBLISHED: 2 B per slot x page, a ROM's work-area pointer (MSX2 TH work area)
; Our slot's page-1 entry holds the work-area base the references publish
; there: the CF-3300 $F1BF (3-1), the HBD-F1 $F1C0 (1-0), each = its INIT
; HIMEM + $2A, and N lower under a foreign claim of N (measured on both references).
; Evidence: evidence/AE_wasize_ref.out.
SLTWRK_BASE     equ     INIT_HIMEM + $2A   ; NOT-A-CELL: $F1BF, the CF-3300's value at N = 0
RDSLT           equ     $000C   ; MSX BIOS: A = the byte at HL in slot A (MSX2 TH)
STARTUP_WORD    equ     $7D2F   ; main ROM: the word naming the machine's start-up-screen routine
INIT_HIMEM      equ     $F195   ; INIT's (first) claim: the CF-3300's HIMEM at its H.RUNC entry,
                                ; = DRVA_DPB, our lowest cell above it
                                ; Evidence: disk/docs/overview/boot-and-init.md.

DISKOP_SEL_DSKO equ     4       ; mirror of basic/sysvars.inc's -- main
                                ; passes it in A on DSKO$'s second crossing of
                                ; H_DSKO / H_DSKI (DSKI$ passes DISKOP_SEL_DSKI, 5;
                                ; the gate crossing passes 0)
H_DGET          equ     $FE80   ; MS-BASIC: GET / PUT's record I/O, the block at HL

; --- Disk scratch RAM (disk/PROVENANCE.md §Scratch RAM) --------------------
; (GETDPB writes the 18-byte DPB into the CALLER's buffer per MSX2 TH, so the disk
; ROM reserves no local DPB area.)
;
; the $F37D door, the current drive and the FDC driver state, placed outside the CF-3300's buffer spans
F37D_DOOR       equ     $F331   ; the $F37D target, a 5-byte CALLF door -- the CF-3300's place (5 B)
HOLD_F          equ     $F336   ; the console's held key: $FF while one is held, else 0 -- the CF-3300's place (1 B)
HOLD_K          equ     $F337   ; the held key (CONST, or console output, took it from the BIOS buffer) (1 B)
CLK_FOUND       equ     $F338   ; $FF: the clock chip is there, 0: not (1 B). The references' cell and values;
                                ; COMMAND.COM reads it: 0 asks the date at its start.
                                ; Evidence: evidence/AE_xclkflag_ref.out.
; The clock chip (RP5C01, MSX2 Technical Handbook): its register number and its data; the highest register of the date
; and of the time in block 0, two digits a number.
CLK_REG         equ     $B4     ; NOT-A-CELL: an I/O port
CLK_DATA        equ     $B5     ; NOT-A-CELL: an I/O port
CLK_YEAR        equ     12      ; NOT-A-CELL: year 12 / 11, month 10 / 9, day 8 / 7
CLK_HOUR        equ     5       ; NOT-A-CELL: hour 5 / 4, minute 3 / 2, second 1 / 0
DSK_CURDRV      equ     $F33F   ; the logical drive the one physical drive holds now -- 0 A:, 1 B: (1 B)
                                ; the CF-3300's own current-drive cell -- 00 -> 01 -> 00
                                ; with its A: / B: prompts
; A transfer's state (dskio, disk/pageenv.asm) has no cells, as on the references: it is in a frame on the stack, at IX. FORMAT,
; whose IX is its work area, has DF_IFF there.
DF_MEDIA        equ     0       ; NOT-A-CELL: the media ID it seats sectors by (bit 0 two sides, bit 1 8 a track) (byte)
DF_CNT          equ     1       ; NOT-A-CELL: the sectors left (byte)
DF_LSEC         equ     2       ; NOT-A-CELL: the logical sector (word)
DF_DEST         equ     4       ; NOT-A-CELL: its buffer (word)
DF_DIR          equ     6       ; NOT-A-CELL: bit 0 set: a write (byte)
DF_IFF          equ     7       ; NOT-A-CELL: 0 the caller had interrupts off, 1 on, more: windows spent (fdc_xfer) (byte)
DBUF_TAG        equ     $F23F   ; the logical sector SECTOR_BUF holds, set only by SEQREAD's
                                ; own load; $FFxx = nothing -- the CF-3300's data-buffer tag cell (2 B)
KANJ_TAB        equ     $F30F   ; the first halves of a kanji: from one byte up to before the next, twice; zeros but in the kanji mode, where CALL KANJI writes them (4 B)
DOSVER          equ     $F313   ; PUBLISHED: the version of an MSX-DOS 2 kernel, 0 without one (1 B)
                                ; programs read it to know whether they have MSX-DOS 2. Evidence: evidence/filecells_probe.py.

; Sector buffer (512 bytes), the data sector. It is main's FSECTOR_BUF, and WBUF below is main's
; FWBUF; why sharing them is safe: disk/docs/overview/ram-sharing.md. disk.asm asserts both
; equalities at build time. Placed at the CF-3300's file-data buffer (its DRVTBL +7).
; Evidence: evidence/bufaudit.py@75c35e018.
SECTOR_BUF      equ     $ED95   ; 512-byte sector buffer ($ED95..$EF94) = main FSECTOR_BUF

; --- FAT12 geometry + iterator state (disk/PROVENANCE.md §Scratch RAM) ------
; DIR_LAST is the CF-3300's own cell for it: the directory index where the last search stopped, carried between
; calls (a device FCB's +25 is it), $FF after a failed mount (evidence/DLOC_run.out, evidence/MSTATE_cf.out).
; The disk's layout has no cells: it is read from the drive's DPB (dpb_w), as on the references. fat_mount fills the DPB in
; from the media ID; the file iterator walks the cluster chain with it.
DIR_LAST        equ     $F2B8   ; the carried directory index (byte)
; DIR_FREE, the references' own cell too: the first free entry a search passed, for FMAKE; $FF = none.
; Evidence: evidence/doscells.out.
DIR_FREE        equ     $F2FE   ; its index (byte)
; The offsets of the published DPB that dpb_w is given.
DPB_MEDIA       equ     1       ; NOT-A-CELL: the media ID (byte)
DPB_CLUMSK      equ     6       ; NOT-A-CELL: sectors per cluster - 1 (byte)
DPB_FIRFAT      equ     8       ; NOT-A-CELL: the first FAT sector (word)
DPB_FATCNT      equ     10      ; NOT-A-CELL: the number of FAT copies (byte)
DPB_FIRREC      equ     12      ; NOT-A-CELL: the first data sector (word)
DPB_MAXCLUS     equ     14      ; NOT-A-CELL: clusters + 1 (word)
DPB_FATSIZ      equ     16      ; NOT-A-CELL: sectors per FAT copy (byte)
DPB_FIRDIR      equ     17      ; NOT-A-CELL: the first sector of the root directory (word)
; Both where the references keep the same (evidence/diskcells_list.md).
FAT_CURCLUS     equ     $F2EC   ; current cluster in the open file's chain (word)
FAT_CLUSSEC     equ     $F2DD   ; sector index within current cluster (byte)
; The file's first cluster and size have no cells, as on the references: they are in the FCB (+26, +16) and the directory entry.
; This ROM's own slot byte, captured from A at INIT entry (disk/PROVENANCE.md
; §INIT) and used to build the HPHYD CALLF operand, H.RUNC's and the $F37D
; bridge's inter-slot calls. It lies inside the RAM INIT claims ($F195 up,
; INIT_HIMEM), so a cartridge scanned after ours cannot write over it before H.RUNC.
; Both references use the whole of $F195-$F37F as the disk ROM's own work area
; (measured on the CF-3300 and HBD-F1), so the cell is ours to arrange.
; HOOK_SLOT and CLAIM_D stay clear of $F1C5-$F1C8, which a foreign
; claim of 440..473 B covers (the CF-3300 installs up to 473 and keeps nothing fixed
; below $F1C9). Both are copies of published DRVTBL cells.
; Evidence: evidence/AE_claim473_1.out, evidence/claimuse_probe.py.
HOOK_SLOT       equ     $F348   ; our slot byte = DRVTBL+0 itself (INIT copies it there) (1)
; CLAIM_D: a cartridge scanned before ours that claimed N bytes (HIMEM = $F380 - N
; at our INIT) moves every number the references publish by -N and leaves every
; cell where it is. init_gate stores the claim here as the value $4030 hands
; MSX-DOS, GETWRK_AREA - N (N = 0: $DD0E), so $4030 stays `ld hl,(CLAIM_D) / ret`;
; each claim step's HIMEM is an offset from GETWRK_AREA to which it
; adds this cell. It is the published DRVTBL+3 ($F34B, the same value INIT puts
; there), inside the fixed area, which no claim takes from us.
; Evidence: evidence/AE_schemeD.md, evidence/AE_wasize.md.
RESV_TOP        equ     $F349   ; the reserved top = DRVTBL+1 itself: the lowest address the disk system uses; BASIC and MSX-DOS stay below it (2 B)
CLAIM_D         equ     $F34B   ; $4030's work-area value, GETWRK_AREA - N = DRVTBL+3 itself (2 B)
VERIFY_F        equ     $F30D   ; (1 B) BDOS VERIFY: 0 off, else on, where the references keep it (evidence/doscells.out) -- verify_body
                                ; stores E, INIT clears it, DSKIO's write reads each sector back while set
CLAIM_NMAX      equ     473     ; NOT-A-CELL: the largest foreign claim followed -- the CF-3300's
DPBLIST         equ     $F355   ; (2 B) the published DPB-pointer list's drive-A word (the CF-3300 has
                                ; its DPB's address there at every N)
; BDOS_SRCHIDX -- persistent root-directory search cursor for the runtime
; SFIRST ($11) / SNEXT ($12) dir-search entries. Absolute 0-based
; index of the NEXT root-dir entry to examine: SFIRST sets it to (first-match+1),
; each SNEXT resumes there and updates it to (its-match+1). SNEXT reconstructs the
; sector cursor from this index alone (>>4 = sector, &15 = entry-in-sector) so no
; sector number is kept between calls. Word (rootEnts <= 254; a word keeps the >>4
; sector math clean).
; DOS-phase-only (dead during BASIC/loader); SFIRST always seeds it before any
; SNEXT reads it, so no init-time build is needed. See disk/PROVENANCE.md §BDOS.
; Where the references keep it, and with their value (evidence/diskcells_list.md).
; Evidence: evidence/AE_drvswap.out.
SRCH_FCB        equ     $F307   ; word -> the FCB of the last SFIRST through $F37D, the search SNEXT goes on with (2 B)
BDOS_SRCHIDX    equ     $F30B   ; the directory index where SFIRST / SNEXT stopped; the next one goes on behind it ($FF: from the start) (1 B)
; The runtime DTA base (where SFIRST/SNEXT write the found 32-byte dir image) is
; the disk work-area's current-DTA cache at the fixed address $F23D. The stock
; SETDTA-time routine ($5058) writes the new DTA pointer there and stock's SFIRST
; reads it back; on ours the $5058 veneer (setdta_cache_body) caches DE there and
; SFIRST/SNEXT read it fresh each call. Black-box pinned (entry DE=DTA, write-target
; $F23D); no stock code decoded. See disk/kernel-console.asm setdta_cache_body /
; docs/tier2-m19-spec.md.
DOS_DTAPTR      equ     $F23D   ; disk work-area current-DTA cache (word, LE)
; FAT12 working scratch (transient within a single call)
; An FAT entry is addressed in the image, FAT_IMG + cluster * 3 / 2; $F2EF is free.
; DIR_TAG -- the logical sector FAT_MBUF holds as read from the disk, so a root-directory read of the same
; sector is skipped, as both references skip it; $FFxx = none. Set by rs_mbuf; cleared by every other
; writer of FAT_MBUF and a failed read or write through it; trusted only while IMG_ST bit 0 holds.
; Evidence: evidence/AE_dirtag.out, evidence/AE_closedir.out.
DIR_TAG         equ     $F245   ; (1 B) $FF = none
; FAT_IMG -- the mounted disk's whole FAT (copy 0, or copy 1 when that cannot be read), read by fat_mount (img_load) at every mount: the CF-3300's
; drive-A image place, sized for its largest FAT, 3 sectors; no format has more. Every FAT read and patch is here. A patch marks the image dirty
; (IMG_ST bit 7) and img_flush writes the whole image to every copy at the
; operation's end (the CF-3300's write-back). Drive B's FAT goes to its own image, FAT_IMG_B, as on the CF-3300 (img_base picks by DSK_CURDRV;
; an image is loaded again at the first mount after a change of the drive, unless it waits to be written).
FAT_IMG         equ     $E595   ; drive A's FAT image ($E595..$EB94, 1536 B)
FAT_IMG_B       equ     $DF94   ; drive B's FAT image ($DF94..$E593, 1536 B): the CF-3300's place, above the two-drive
                                ; HIMEM ($DF93); with CTRL held there is no B: and BASIC's file slots may cover it
; IMG_ST, IMG_STB -- the state of each image, in the CF-3300's own cells just under them (img_st gives the current drive's).
; Bit 0: the image holds its disk's FAT, loaded by a full mount (img_load) and not invalidated since. Cleared (mk_full) at a change of
; the drive, at the start of every full mount, by FORMAT, WRABS, DSKO$, a write through the $4010 entry, and by a failed DSKIO in
; bdos_dskio; 0 at INIT. Read by fat_mount's skip (mnt_keep) and mnt_if.
; Bit 7 = DIRTY -- the image holds FAT patches the disk does not (set by fat_write_fat_entry; cleared by img_flush). It stays when the
; other drive is used, until this drive's file is closed or the disk system is reset. img_inval writes a dirty image back before it
; clears the byte; mnt_keep's full mount and a failed transfer clear bit 0 only, so a dirty image is never read over.
; With CTRL held FCB slot 6 covers A's, as it covers the image; B's is the program's memory then, and no B: exists.
IMG_STB         equ     $DF93   ; drive B's FAT image state (C: and D: too): bit 0 = loaded and valid, bit 7 = dirty (1 B)
IMG_ST          equ     $E594   ; drive A's FAT image state: bit 0 = loaded and valid, bit 7 = dirty (1 B)
SRCH_NAME       equ     $F2B9   ; the 8.3 name a directory search looks for (11 B)

; --- BDOS / FCB layer (disk/PROVENANCE.md §BDOS interface) ------------------
; CP/M-compatible FCB file access reached through the SYSTEM-sysvar vector
; INIT installed. Call number in C, FCB pointer in DE; result in A (MSX2 TH,
; MSX-DOS BDOS call conventions). Names in the FCB are an 11-byte 8.3 field at
; +1 (8 name + 3 ext, space-padded, upper-case) — exactly the layout fat_find
; consumes. The DTA defaults to $0080 (page 0) but is settable via BDOS $1A —
; BLOAD points it at a writable page-3 buffer (page 0 is BIOS ROM under Disk
; BASIC, so the $0080 default would silently fail there).
BDOS_F_STROUT   equ     $09     ; '$'-terminated string output (MSX2 TH, MSX-DOS BDOS table)
BDOS_F_OPEN     equ     $0F     ; FCB Open           (MSX2 TH, MSX-DOS BDOS table)
BDOS_F_SFIRST   equ     $11     ; FCB Search First   (MSX2 TH, MSX-DOS BDOS table)
BDOS_F_SNEXT    equ     $12     ; FCB Search Next    (MSX2 TH, MSX-DOS BDOS table)
BDOS_F_CLOSE    equ     $10     ; FCB Close          (MSX2 TH, MSX-DOS BDOS table)
BDOS_F_SEQRD    equ     $14     ; FCB Sequential Read(MSX2 TH, MSX-DOS BDOS table)
BDOS_F_SEQWR    equ     $15     ; FCB Sequential Write (MSX2 TH, MSX-DOS BDOS table)
BDOS_F_CREATE   equ     $16     ; FCB Create file    (MSX2 TH, MSX-DOS BDOS table)
BDOS_F_SETDTA   equ     $1A     ; Set DTA Address (DE=new DTA) (MSX2 TH, MSX-DOS BDOS table)
BDOS_F_RDBLK    equ     $27     ; Random Block Read (RDBLK) (MSX-DOS BDOS table; the
                                ; MSX-DOS-1 boot loads MSXDOS.SYS through this — a3 §8.9)
DTA_DEFAULT     equ     $0080   ; default Disk Transfer Area (MSX2 TH, BDOS conv.)
RECSIZE         equ     128     ; sequential-read record size (MSX2 TH, FCB seq I/O)
; Settable DTA pointer (BDOS call $1A). Under MSX-DOS the default DTA is page-0
; RAM at $0080; under the combined Disk-BASIC machine page 0 is BIOS ROM, so a
; SeqRead to $0080 silently fails. BDOS $1A lets the caller (BLOAD) point the
; record transfer at a writable buffer it controls. Default preserves MSX-DOS
; compatibility. Where the references keep the running address (evidence/diskcells_list.md).
; See disk/PROVENANCE.md §BDOS interface.
BDOS_DTA        equ     $F2E2   ; the running transfer address, from DOS_DTAPTR at each transfer (word)

; --- D-FATENG: the FAT engine's BUFFER BASES, held in RAM ---------------------
; One FAT12 engine serves BDOS and Disk BASIC with different buffers (the owner's
; ruling (b), disk/docs/overview/fat-engine.md); the bases are bound per ROM by
; equate (FAT_DBUF / FAT_MBUF below), not held in a RAM pointer.

; --- the shared FAT body's names, bound to THIS ROM's cells -
; disk/docs/overview/fat-engine.md. The FAT bodies under basic/ spell their
; buffers and write state in neutral names; this ROM, the only one that
; assembles them, binds the names to its own cells with an EQU (zero bytes).
; BDOS and Disk BASIC share the one engine and so the same buffers.
; The body must not spell basic-core's `FSECTOR_BUF`: disk/basic-resident-abi.inc
; already binds it to basic-core's file buffer, because hk_lrset walks BASIC's field
; buffer across the slot, so re-pointing it would break LSET/RSET (the assembler
; reports a redefinition). The body uses
; FAT_DBUF / FAT_MBUF, and each ROM binds those to its own cells.
FAT_DBUF        equ     SECTOR_BUF      ; the body's data/sector buffer
FAT_MBUF        equ     WBUF            ; the body's FAT/dir metadata buffer

; A SECOND 512-byte sector buffer used by the WRITE-BACK FAT/dir helpers. The
; data being accumulated for a Sequential Write lives in SECTOR_BUF; allocating a
; cluster (FAT scan) or stamping the directory entry must read/write OTHER sectors
; without disturbing that in-flight data, so the write-back metadata path uses
; this independent buffer. Own-choice free page-3 RAM.
; It is main's FWBUF. This ROM's cells lie clear of both buffers (disk.asm asserts
; the block disjoint from them), because a buffer fill of our own would otherwise
; overwrite our own state.
; Placed at the CF-3300's directory / FAT sector buffer (its DRVTBL +9 publishes
; it; DSKBUF_PTR, which points here, reads the CF's own $EB95).
WBUF            equ     $EB95   ; write-back FAT/dir sector buffer ($EB95..$ED94) = main FWBUF
; "Not yet on disk" is IMG_ST bit 7 for the whole image, written back by img_flush at an
; operation's end; nothing defers or holds.
; The data buffer's header, the CF-3300's (evidence/WSEQHELD_cf.out): DBUF_TAG names the sector FAT_DBUF ($ED95)
; holds, DBUF_DRV its drive, DBUF_HELD = 1 while that sector is written there but not yet on the disk (a WRSEQ,
; WRRND or part-sector WRBLK record). The CF-3300 keeps it held until a write moves to another sector, or FCLOSE,
; DSKRST or a WRBLK of it writes it; directory work and RDABS leave it. dbuf_hold sets all three; INIT (rh_init)
; and $50A9 clear DBUF_HELD.
; Evidence: evidence/AE_wpfile_flushpts.out.
DBUF_DRV        equ     $F241   ; (1 B) the drive of the sector DBUF_TAG names
DBUF_HELD       equ     $F242   ; (1 B) 1 = held unwritten, 2 = its write failed, 0 = nothing held
; BSAVE / BLOAD (disk/kernel-binio.asm): H.PARD sends the statement back to this ROM after the name.
; Both cells are spent when the statement's own work begins: its addresses go on the stack and into SAVEND / SAVENT.
BSV_STUB        equ     $F5B2   ; the CALLF stub to bsv_go the name's parse returns through (5 B), in BUF
BSV_VERB        equ     $F5B7   ; bit 7 = BSAVE, else BLOAD (1 B), in BUF
BSV_DRV         equ     $F5B8   ; the drive (1 B), in BUF. Not yet in the name's block: the statement's text may stand there

; Random-record ($21/$22) positioning scratch — transient within a single
; rrnd_position / rrnd_sector call (no cross-call lifetime, no init needed).
; MUST be RAM: these stash a value across a register-clobbering seek/multiply
; loop, and ROM `db` cells would silently drop their stores (writes to
; the read-only $4000-$7FFF ROM image), forcing record-in-sector to 0 -> wrong
; record. Own-choice free page-3 RAM (PROVENANCE §Scratch RAM).

; $26 WRBLK (tier2-m28-blockrandom-spec.md) 24-bit positioning scratch --
; transient within a single wrblk_body call (no cross-call lifetime, no init needed).
; CONIN's own buffer state is dead whenever a BDOS FCB call (WRBLK included) is
; running, the same lifetime-disjoint reuse as RRND_RECSEC/RRND_CLUSSEC above.
; The disk ROM's per-call cells (WRBLK_* / RDBLK_* here and in disk/init.asm, the FAT
; engine's transients, BOOT_SV_*, BDOS_DTA) sit in
; the CF-3300's kernel working cells $F2C4-$F2FC; the DPSAVE_SP alias is kept.
; $F2C4-$F2EB is below INIT's SP ($F2EC): none of these is live during INIT.
; Evidence: evidence/copyslow_overlay_plan.md.
WRBLK_REC       equ     $F2F4   ; the 24-bit BYTE offset of the next write (3 bytes)
WRBLK_RECSEC    equ     $F2DC   ; wrblk_seek's sector-in-cluster (1 B)
WRBLK_CNT       equ     $F2DE   ; BYTES still to write this call (word, counts down to 0)
WRBLK_REQ       equ     $F2E8   ; the ORIGINAL requested count (word; WRBLK returns HL = requested,
                                ; not actual)
WRBLK_PREVCLUS  equ     $F2E0   ; cluster before the current step's advance/allocate (word);
                                ; needed to link a freshly-allocated cluster onto the true
                                ; last-good cluster (fat_advance may leave FAT_CURCLUS on a
                                ; stale EOC/free value once the chain is exhausted)
WRBLK_KEEPCNT   equ     $F2E6   ; shrink path: clusters-to-keep walk countdown (word)
; Incremental position cursor (tier2-m29-wrblk-position-cursor-spec.md) --
; persists wrblk_position_ext's iterator ACROSS calls within one wrblk_body loop
; (WRBLK_REC is strictly non-decreasing, kernel-wrblk.asm `wrblk_loop`) so a same-sector or
; next-sector call can skip the walk from the head. Cross-call lifetime
; WITHIN a single wrblk_body invocation only -- wrblk_body sets CURSEC to $FFFF once
; before wrblk_loop.
WRBLK_CURSEC    equ     $F2EE   ; word: sector-in-file the iterator currently sits
                                ; on; $FFFF = none yet in this call
; FAT allocator: allocation starts from the caller's last cluster, as the CF-3300's,
; so there is no allocation-hint cell (fat_alloc_cluster is reached from
; WRBLK/WRSEQ/create-then-write).
; The one-shot RR*RS size multiply (wrblk_mul_rr_rs) keeps its product in WBUF's tail: no
; fat_alloc_cluster / fat_write_fat_entry call happens during the multiply, and the multiply
; drops the held-sector tag first (dtag_clr), so the next directory read of that sector reads it.
WRBLK_MULACC    equ     WBUF + 500  ; 32-bit product accumulator (LE)

; FCB / directory-entry field offsets (Microsoft FAT spec §3.4; MSX2 TH FCB).
DIRENT_FIRSTCLUS equ    26      ; first-cluster word (LE) within a dir entry
DIRENT_FILESIZE equ     28      ; file-size dword (LE) within a dir entry
EOC             equ     $0FFF   ; end-of-chain marker we write (Microsoft FAT spec §3.2)

; --- BPB field offsets within the boot sector (Microsoft FAT spec §3.1) -----
BPB_BYTSPERSEC  equ     11      ; bytes per sector (word LE)
BPB_SECPERCLUS  equ     13      ; sectors per cluster (byte)
BPB_RSVDSECCNT  equ     14      ; reserved sectors incl. boot (word LE)
BPB_NUMFATS     equ     16      ; number of FAT copies (byte)
BPB_ROOTENTCNT  equ     17      ; max root-directory entries (word LE)
BPB_FATSZ16     equ     22      ; sectors per FAT copy (word LE)

; --- FDC: National-style memory-mapped WD2793 (disk/PROVENANCE.md §FDC) -----
; Register addresses + drive-latch bit map: openMSX src/fdc/NationalFDC.cc (GPL,
; allowed for hardware register maps). Status/command bits: WD2793 datasheet.
; The registers are memory-mapped into ROM page 1 at the canonical $7FB8 window;
; the driver runs here (slot 3-1, $4000-$7FFF) and addresses them directly.
; The registers are mirrored across $7F80-$7FBF (disk/docs/overview/hardware-and-driver.md),
; so no ROM code or data may live there: runtime.asm's tail refuses to assemble code that reaches FDC_WIN_LO, and
; tools/check_disk_walls.py refuses an image with a non-zero byte in the window.
FDC_WIN_LO      equ     $7F80   ; the window's first byte: code below it must end here
FDC_WIN_HI      equ     $7FC0   ; the first byte above it
FDC_STATUS      equ     $7FB8   ; read = status, write = command
FDC_TRACK       equ     $7FB9   ; track register: read by fdc_seek to skip a seek to the track it is on
FDC_SECTOR      equ     $7FBA   ; sector register
FDC_DATA        equ     $7FBB   ; data register
FDC_CTRL        equ     $7FBC   ; write = drive/side/motor latch; read = IRQ/!DRQ

; Control-latch write bits (NationalFDC.cc writeMem).
CTRL_DRIVE_A    equ     $01     ; select drive 0 (A)
CTRL_DRIVE_B    equ     $02     ; select drive 1 (B), when there is one
CTRL_SIDE       equ     $04     ; side select (0 = side 0, 1 = side 1)
CTRL_MOTOR      equ     $08     ; motor on

; WD2793 status-register bits (WD2793 datasheet). BUSY (bit 0) and DRQ (bit 1)
; are polled with literal `bit 0,a` / `bit 1,a` in the transfer loops (a `bit`
; index cannot take a mask), so only the error-mask bits below need symbols.
ST_LOST         equ     $04     ; lost data (Type II)
ST_TRACK0       equ     $04     ; the head is at track 0 (Type I)
; An MSX1's interrupt windows, 4.4 ms each, while a re-issued Type II command waits for its first DRQ: 140 ms of the 200 that a
; turn of the disk takes. DF_IFF: 0 a masked caller, 1 windows, 3 re-issued.
FDC_REWIN       equ     32
ST_CRC          equ     $08     ; CRC error
ST_RNF          equ     $10     ; record not found (Type II)
ST_WP           equ     $40     ; write protect / write fault
ST_NOTRDY       equ     $80     ; drive not ready

; WD2793 commands. Type I flags: head-load $08 + verify $04, step-rate 0 = 6 ms.
CMD_RESTORE     equ     $0C     ; restore to track 0  ($00 + headload + verify)
CMD_STEP_OUT    equ     $60     ; one track out, the track register as it was, 6 ms
CMD_SEEK        equ     $1C     ; seek to (Data reg)  ($10 + headload + verify)
CMD_READ        equ     $80     ; read sector, single record
CMD_WRITE       equ     $A0     ; write sector, single record (Type II, $A0 base)
; ($D0 = force interrupt / abort — unused: no command is ever aborted mid-flight.)

; The disk machine's boot HIMEM -- the CF-3300's, measured.
; disk/kernel-rdblk.asm install_basic_hooks.
; Evidence: evidence/clearmax_run.out.
DISK_HIMEM      equ     $DE77
; The CF-3300's boot HIMEM with CTRL held -- one drive, a smaller disk work
; area (measured). disk/init.asm set_ramad.
; Evidence: evidence/bootkeys_run.out.
CTRL_HIMEM      equ     $E48D   ; NOT-A-CELL: a HIMEM value, stored at boot

; Disk file #6's FCB on a CTRL boot.
; The CF's slot 6 there ($E584-$E5A8) overlaps the FAT image ($E595); $F01B-$F03F is written by nothing else
; in zerobas -- the CF's media-buffer span, which zerobas does not use.
SLOT6_CTRL      equ     $F01B   ; CTRL boot: disk file #6's FCB, $F01B..$F03F
