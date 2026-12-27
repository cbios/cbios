; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; sysvars.inc -- BASIC's equates: BIOS entry points, the MSX work-area cells, zerobas's own RAM cells and their
; layout, token and error codes. It contains almost no code; the few `db` lines are assembly-time checks.
;
; CLEAN-ROOM: every address below is traced to an allowed source (see
; PROVENANCE.md). No value is taken from any MSX-BASIC / GW-BASIC disassembly
; or from a reference ROM disassembly.

; The standard MSX names (work area, hooks, I/O ports) are C-BIOS's definitions (cbios/src/hardware.asm, systemvars.asm,
; hooks.asm), which the merged build has included already.

; What the standard cells C-BIOS defines are to BASIC, one "; NAME: ..." line each;
; tools/ram_map.py reads these with C-BIOS's address.
; CSRX: cursor column (1-based); C-BIOS sysvars / PRINT comma zones
; CSRY: cursor row (1-based); the CSRLIN pseudo-variable reads it
; CRTCNT: number of text rows on the screen (MSX work area)
; SCNCNT: key-scan countdown: the interrupt scans the keyboard when it reaches 0 (MSX work area)
; NAMBAS: name-table base of the current text mode (MSX work area)
; LINTTB: per-row continuation table, one byte per row: 0 = the row
;    continues onto the next (MSX work area; C-BIOS keeps it)
; INSFLG: published insert-mode flag: $FF on, 0 off (1 B)
; VDP_DATA: VDP VRAM data port (write = store+autoinc; read = fetch+autoinc)
; VDP_ADDR: VDP address/register port; READ = status S#0 (the ISR reads
;    this every VBLANK, which resets the addr latch flip-flop --
;    the race the 2-byte-latch DI guard closes)
; GXPOS: pending plot X (int16 LE)
; GYPOS: pending plot Y (int16 LE)
; GRPACX: last-referenced point X (int16 LE)
; GRPACY: last-referenced point Y (int16 LE)
; CLOC: computed VRAM byte address of the current pixel (2)
; GRPCGP: SCREEN 2's pattern table VRAM address (2)
; MLTCGP: SCREEN 3's pattern table VRAM address (2)
; CMASK: MSB-first bit mask of the current pixel (1)
; ATRBYT: current graphics attribute / plot colour (1)
; EXPTBL: expanded-slot flags, 1 byte/primary, bit7 = expanded
; LINL40: text columns for SCREEN 0 (WIDTH default)
; LINL32: text columns for SCREEN 1 (WIDTH default)
; LINLEN: current line length (active width)
; CLMLST: PRINT's last comma-zone column: LINLEN - LINLEN MOD 14 - 14,
;    floored at 0 (kept by SCREEN / WIDTH, 14 at boot)
; CURLIN: the number of the line that runs, $FFFF for a typed one and at the prompt
;    (also kwtime's "the program ended" signal). The run loop's only record of the line.
; FORCLR: foreground colour
; BAKCLR: background colour
; BDRCLR: border colour
; SCRMOD: current screen mode (0..3)
; TXTNAM: SCREEN 0 name table base (2 B)
; TXTCGP: SCREEN 0 pattern generator base (2 B)
; T32NAM: SCREEN 1 name table base (2 B)
; T32CGP: SCREEN 1 pattern generator base (2 B)
; CLIKSW: keyboard click: 0 = off, nonzero = on (1)
; CSRSW: cursor display: 0 = off, 1 = on
; CSAVEA: published: SCANR's run start, the CLOC of its first pixel (2 B)
; CSAVEM: published: SCANR's run start, its CMASK (1 B)
; PATBAS: the sprite pattern table's VRAM address (2)
; ATRBAS: the sprite attribute table's VRAM address (2)
; RG1SAV: VDP register 1 mirror; bits 1..0 = SCREEN's sprite-size
;    argument (bit1 = 16x16, bit0 = magnify), which
;    PERSISTS across later SCREEN statements
; RG0SAV: VDP register 0..7 mirrors ($F3DF..$F3E6); RG1SAV = +1
; STATFL: VDP status-register copy kept by the frame ISR
; ASPCT1: published: the aspect ratio's 1st word -- $100 at the prompt (2)
; ASPCT2: published: the aspect ratio's 2nd word -- $100 at the prompt (2)
; KBFMIN: TOKBUF-1; a `:`, the byte before the direct-mode statement that SAVTXT names (1)
; VARTAB: published: the program's end = where the variables begin (2 B)
; ARYTAB: published: scalar-region end == array base (2 B)
; STREND: published: the first free byte above the arrays (2 B)
; SAVSTK: 2 B: SP anchor for the trap unwind (the reference's SAVSTK)
;    Written by run_prog / dispatch_line's direct-exec path before any statement runs; raise_error's trap
;    branch does `ld sp,(SAVSTK)` to drop to a clean run-loop depth before jumping to the handler line, since the
;    trap fires from arbitrary call depth. No cold init: written before read.
; ERRFLG: 1 B: last error's MSX ERR code (0 = none yet).
;    Set by raise_error; read by the ERR function.
; ERRLIN: 2 B: last error's line number, or 65535 if it
;    happened in direct mode. Set by record_errline; read by the ERL function.
; DOT: 2 B: the line `.` names. Cold value 0 (init).
;    Published address and name.
; ONELIN: 2 B: ON ERROR handler line's LINK address (the
;    find_line_bc value, not the token body); 0 = no handler armed. Written by ex_on_error;
;    read by raise_error's trap decision.
;    A handler is disarmed exactly when the variable table is cleared: RUN, NEW, CLEAR (direct-mode and in-run, so
;    MAXFILES too) and every program edit. The zero is in vars_reset (basic/arrays.asm), which all of those funnel
;    through, plus init for cold boot; not clear_vars, which a program edit never reaches.
; ONEFLG: 1 B: $FF = currently inside a handler (no RESUME
;    yet) -- a second error while set is a forced abort with the inner message (real-MSX nested-error semantics,
;    via raise_error_forced / rerr_report).
;    Unlike ONELIN's re-entry hooks, it is also cleared on the way out:
;    * any abort, run-mode and direct-mode, even while a run is only suspended (fre_abort_low, basic/arrays.asm);
;    * any run termination: END (ex_end) and running off the end of the program.
;    It is kept across a STOP/Ctrl-STOP suspension, so CONT can resume inside the handler and its RESUME still works;
;    clearing it anywhere that also catches a STOP breaks that.
;    Evidence: probes/basic/basic_probe_error_trap.py.
; SAVTXT: 2 B: the current statement, as MS-BASIC keeps it: the `:` before it (es_sep), or
;    the line before's end byte at a line's start (rp_ran); a THEN / ELSE clause
;    keeps its IF's. A disk ROM finds the statement's token from it. The only source for the erroring statement's start (raise_error fires
;    from arbitrary call depth). No cold init: written before any raise_error reads it.
; INTVAL: 2 B, published: the INTERVAL period in frames (ON INTERVAL=n)
; INTCNT: 2 B, published: the interrupt's count to the next INTERVAL event; it counts every
;    frame and starts over from INTVAL at 0 (C-BIOS keyint)
; FNKFLG: 10 B, published: FNKFLG(n) = 1 while KEY(n) is ON, else 0 (OFF and
;    STOP). The BIOS scan diverts F-key n while it is non-zero and a program runs; cleared with ONGSBF at RUN.
; CNSDFG: function-key display flag: $FF = shown, 0 = hidden
; TTYPOS: BASIC's 0-based print column (1)
; FNKSWI: function-key set shown: 1 = F1..F5 (1)
; FRETOP: heap low boundary; heap occupies (2 B)
;    [FRETOP,C), grows DOWN as strings alloc. Reset to the ceiling C at cold start / NEW / RUN / CLEAR (heap_reset,
;    str-engine.asm), called from clear_vars and from vars_reset (basic/arrays.asm), so it also runs on a bare relink
;    (store_line edit / CLOAD without a full clear_vars): the scalar descriptors are wiped by the same call, so nothing
;    valid can still reference the heap after it runs, and reclaiming it there is correct.
; TEMPPT: published cursor: next free slot (2 B)
; TXTTAB: sysvar: pointer to the BASIC text base
; HIMEM: highest RAM address BASIC may use (2 bytes)
; USRTAB: 20 B total, 10 USR jump vectors of 2 B each.
;    The total leads: ram_map reads the first width it
;    finds, and "2 bytes each" first would print 2.
; PROCNM: PUBLISHED: a CALL statement's name, 0-terminated, for an expansion ROM (16)
;    the reference's DRVINF+1 (the interface's slot)
; LPTPOS: printer head column, 0-based (1)
; PRTFLG: PUBLISHED: 1 while LPRINT or LLIST writes to the printer, else 0 (1)
; QUETAB: 4 x 6-byte ring descriptors (3 voice + 1 RS232)
; QUEUES: (2) the queue table's address: QUETAB as the boot leaves it
; VOICAQ: voice-0 packet buffer (128 B)
; VOICBQ: voice-1 packet buffer (128 B)
; VOICCQ: voice-2 packet buffer (128 B)
; VOICEN: voice currently being parsed (0..2)
; MCLPTR: address of the MML string being parsed (source cursor)
; QUEUEN: active queue # scratch (0..2)
; MUSICF: bitmask: bit v = voice v queue active (SET LAST)
; PLYCNT: count of PLAY statements parsed, not yet executed
; VCBA: Voice Control Block, voice 0 (37 B)
; VCBB: Voice Control Block, voice 1
; VCBC: Voice Control Block, voice 2
; H_READ: prompt printed ("Ok" / ZB)
; H_STKE: BASIC reset its stack (MSX2 TH hook list)
; MEMSIZ: MS-BASIC: top of string space = HIMEM - ((MAXF+1)*267 + 2), set by mem_set (basic/main.asm) (2)
; STKTOP: MS-BASIC: top of BASIC's stack = MEMSIZ - the string space, set by mem_set (2)
; FILTAB: MS-BASIC: file-table pointer = MEMSIZ + 2; its next word (NULBUF) FILTAB + 2*(MAXF+1) + 9, kept live (heap_cells) (4)
; H_RUNC: BASIC clears its program state: NEW / a typed line / RUN / the cold start
; H_MAIN: about to read a line at command level
; H_TIMI: timer-interrupt hook, 5-byte inter-slot call area
; H_DSKF: DSKF handler
; H_CVI: CVI handler
; H_CVS: CVS handler
; H_CVD: CVD handler
; H_NAME: NAME handler
; H_KILL: KILL handler
; H_LSET: LSET handler
; H_RSET: RSET handler
; H_FILE:
; H_DGET: GET / PUT handler
; H_NOFO: OPEN's mode known: C = the mode, A = the file number, HL = the text after `AS n`
; H_NULO: open the file at the block HL: A = the drive, E = the mode, FILNAM = the name
; H_NTFL: close the file at the block HL (= PTRFIL)
; H_INDS: the next byte of the input file at the block HL; BASIC pushed HL, DE, BC
; H_BAKU: give one byte (C) back to the input file at the block HL
; H_EOF: EOF of the file at the block HL, into DAC
; H_LOC: LOC of the file at the block HL, into DAC
; H_FILO: one byte to the output file at the block HL; BASIC pushed HL, DE, BC, AF (the byte)
; H_PARD: a file name's device prefix: HL = the name, A = E = its length
; H_NODE: the device of a name without one: A = $FF in, the device out
; H_POSD: a name that starts with `*`: a disk ROM goes on at $6F1D, else Bad file name
; H_MERG: LOAD / RUN / MERGE's name parsed: A = D = the drive, E = 1, HL = the text past it
; H_SAVE: SAVE's name parsed: as H_MERG
; H_BINS: SAVE of the program tokenised, to the file at PTRFIL that NULO opened ($80)
; H_BINL: a tokenised program from the file at PTRFIL, opened by NULO; never returns
; FILNAM: MS-BASIC: the 11-byte name BASIC parsed (8.3, blank-padded)
; PTRFIL: PUBLISHED: the block of the file in use (2), 0 = none
; H_DSKO: DSKO$ handler -- the CF-3300 claims $FDEF and does
;    NOT claim $FDF4 (un-claiming $FDEF on it flips
;    `DSKO$ 0,0` from ERR 70 to ERR 5; un-claiming
;    $FDF4 changes nothing; docs/archive/disk/expansion-protocol.md
;    section 2). Our disk ROM claims whatever this equate
;    says, so a wrong address would read `ok` on every
;    nodisk side yet leave a foreign disk ROM's DSKO$
;    consulting an unclaimed cell.
;    The other six verb hooks were verified the same way:
;    FILE $FE7B, KILL $FDFE, NAME $FDF9, COPY $FE08,
;    DSKI $FE17, DSKF $FE12.
; H_DSKI: DSKI$ handler
; H_COPY: COPY handler (the standard slot)
; H_ERRP: error-print hook
; H_ERRO: PUBLISHED error hook: called on EVERY
;    error, before ERR is stored, with E = the code; the code
;    is RE-READ from E afterwards, so a hook may rewrite it.
;    RET by default.
; NEWKEY: key matrix snapshot, 11 B (row 6 bit 0 = SHIFT)
; INTFLG: STOP / CTRL-STOP latch (1)
; OLDKEY: the key matrix as of the last scan, 11 B, active low (1)
; PUTPNT: the key buffer's put pointer (2)
; GETPNT: the key buffer's get pointer (2)
; BASROM: != 0: a protected ROM BASIC, not breakable (1)
; AUTFLG: the standard AUTO-mode flag: with it set INLIN reads the line from column 1 ; AUTO: the character shown behind the number (1)
; DAC: = FAC; published decimal accumulator (FAC lives there)
; FBUFFR: published: number-conversion buffer (43 B)
; H_CHRG: published hook CHRGTR calls first (MSX2 TH hook table)
; H_OUTD: published hook OUTDO calls first (MSX2 TH hook table)
; GRPHED: published: 1 = the previous character was a graphic header (1 B)
; CGPNT: published: the font's slot (1 B) then address (2 B)
; RNDX: published 8 B seed; byte 0 reads 00 (1)
; DEFTBL: per-letter default-type map, A..Z (26) --
;    the published address ($F6CA..$F6E3)
; JIFFY: MSX software clock, bumped by the timer ISR (MSX2 TH work area)
; EXBRSA:
; NTMSXP:

; --- Screen / console BIOS entry points ------------------------------------
; Source: MSX Assembly Page BIOS call list / MSX2 Technical Handbook.
CHGMOD          equ     $005F   ; switch screen mode; A = mode 0..3 (SCREEN n)
WRTVDP          equ     $0047   ; write VDP register C with value B (and update RGnSAV)
SETWRT          equ     $0053   ; set the VDP address HL for writing
FILVRM          equ     $0056   ; fill BC bytes of VRAM from HL with A
GSPSIZ          equ     $008A   ; A := the sprite size (8 / 32), C set for 16 x 16
CHGCLR          equ     $0062   ; apply FORCLR/BAKCLR/BDRCLR; A = screen mode (COLOR)
INITXT          equ     $006C   ; init SCREEN 0 (TEXT1) and enable the display
INIT32          equ     $006F   ; init SCREEN 1 (TEXT2), LINLEN := LINL32 (published BIOS)
ENASLT          equ     $0024   ; map slot A into the page of address H (published BIOS)
TOTEXT          equ     $00D2   ; to the last text mode (OLDSCR) if SCRMOD >= 2, else nothing
CHSNS           equ     $009C   ; test the keyboard buffer -> Z if empty, NZ if a key waits
CHGET           equ     $009F   ; wait for a character from the keyboard -> A
CHPUT           equ     $00A2   ; output the character in A at the cursor
PINLIN          equ     $00AE   ; the screen editor: a line from column 1 -> BUF; CF = Ctrl-C, Ctrl-STOP
INLIN           equ     $00B1   ; the same from the cursor's column (AUTFLG set: from column 1)
QINLIN          equ     $00B4   ; `? `, then INLIN
LPTOUT          equ     $00A5   ; print the character in A to the printer (Centronics);
CLS             equ     $00C3   ; clear the screen; zero flag must be set on entry
CNVCHR          equ     $00AB   ; a character code behind its graphic header -> A, C and Z
BEEP            equ     $00C0   ; the beep, then GICINI
FNKSB           equ     $00C9   ; draw the function-key line if it is on
ERAFNK          equ     $00CC   ; erase the function-key display line (KEY OFF)
DSPFNK          equ     $00CF   ; display the function-key line (KEY ON)
; BREAKX tests Ctrl-STOP by scanning keyboard matrix row 6 directly (no side effects,
; no ISR dependency); CF set on return = held. Source: MSX Assembly Page BIOS call
; list / MSX2 Technical Handbook; behaves as the VG-8020 on C-BIOS_MSX1.
BREAKX          equ     $00B7   ; check Ctrl-STOP via keyboard matrix; CF set = pressed
KILBUF          equ     $0156   ; empty the keyboard buffer

; --- input-device BIOS entry points (STICK / STRIG) ------------------------
; docs/spec-basic-input-devices.md §6. Published BIOS jump-table entries (MSX
; Assembly Page BIOS call list / MSX Technical Data Book), real in C-BIOS (keyboard
; row-8 scan + PSG joystick-port read) and matching the VG-8020, so STICK/STRIG are
; thin wrappers over them. Called from resident context (page 0 = BIOS).
; Evidence: evidence/i1_input_notes.md.
GTSTCK          equ     $00D5   ; A = device (0 cursors, 1/2 joystick port) -> A = 0..8
GTTRIG          equ     $00D8   ; A = trigger (0 space, 1..4 buttons) -> A = $00 or $FF
GTPAD           equ     $00DB   ; A = 4*device+sub -> A = touch-panel read
GTPDL           equ     $00DE   ; A = paddle 1..12 -> A = 0..255 dial

; --- VDP VRAM access BIOS entry points (VPOKE / VPEEK) ---------------------
; Source: MSX Assembly Page BIOS call list / MSX2 Technical Handbook, VDP I/O.
WRTVRM          equ     $004D   ; write A to VRAM address HL (VPOKE)
LDIRMV          equ     $0059   ; copy BC bytes of VRAM at HL to DE
LDIRVM          equ     $005C   ; copy BC bytes at HL to VRAM at DE
CALPAT          equ     $0084   ; HL := sprite pattern A's place in VRAM, A := its size (8 / 32)
RDVRM           equ     $004A   ; read VRAM address HL -> A (VPEEK)
CALATR          equ     $0087   ; HL := the place of sprite A's four bytes: y, x, pattern, colour
CLRSPR          equ     $0069   ; the sprites cleared, VDP register 1 from RG1SAV
SETTXT          equ     $0078   ; the VDP to SCREEN 0, with its addresses from BASETAB
SETGRP          equ     $007E   ; to SCREEN 2
SETMLT          equ     $0081   ; to SCREEN 3

; --- Graphics arc (SCREEN 2 geometry engine; docs/spec-basic-graphics.md) ----
; SCREEN 2 (GRAPHIC-2) VRAM base tables (black-box, as BASE(10..14) reads them): pattern
; generator @ $0000, color @ $2000. (docs/spec-basic-graphics.md §11.2)
; Pixel byte addr = (y>>3)*256 + (x>>3)*8 + (y&7); color byte = pattern + $2000.
; Graphics work-area cells, at the published MSX2-TH work-area addresses.
; GXPOS/GYPOS = pending pixel target; GRPACX/GRPACY = the last-referenced point for
; LINE -(x,y)/STEP; CLOC/CMASK = computed VRAM addr+mask.
; ATRBYT: the shared graphics attribute (published work-area cell). Every graphics
; statement given an explicit colour stamps it, every colourless one stamps FORCLR,
; and DRAW reads it (writing only on `C n`). So `LINE ..,4 : DRAW"BM..R8"` draws in 4
; while `DRAW"C6.." : LINE ..` (colourless) draws in FORCLR. (docs/spec-basic-graphics-g6.md §6)

; --- Slot access BIOS entry points + work area (extension-ROM INIT scan) ----
; Source: MSX Assembly Page BIOS call list / MSX2 Technical Handbook. The
; slot-id byte format is the MSX2 TH slot architecture convention: bit 7 = slot
; expanded, bits 3-2 = secondary slot, bits 1-0 = primary slot. RDSLT destroys
; AF/BC/DE and preserves HL/IX/IY; CALSLT performs the inter-slot call.
RDSLT           equ     $000C   ; A = byte at (slot=A, addr=HL); reads any slot
CALSLT          equ     $001C   ; inter-slot call (slot=IYh, addr=IX)
PSLTREG         equ     $A8     ; I/O port: primary slot select (page-1 field = bits 3-2)

; --- Screen work-area system variables (C-BIOS; allowed) -------------------
; Source: C-BIOS system variables (BSD 2-clause), cross-checked against the MSX2
; Technical Handbook work-area appendix / MSX Assembly Page. CHGCLR reads the
; three colour bytes; CHGMOD/INITXT read the per-mode line lengths; SCRMOD holds
; the current screen mode (CHGMOD writes it).
SNSMAT          equ     $0141   ; BIOS: A = keyboard row A's bits (0 = down) -- published (MSX2 TH)
; PUBLISHED screen-table bases (MSX work area; C-BIOS maintains all four):

; --- Cassette BIOS entry points -------------------------------------------
; Source: MSX Assembly Page BIOS call list / MSX2 Technical Handbook,
;         cassette I/O chapter.
TAPION          equ     $00E1   ; read tape header (motor on); CF set = fail
TAPIN           equ     $00E4   ; read one byte -> A;           CF set = fail
TAPIOF          equ     $00E7   ; stop the tape motor
; The cassette write entry points all clobber every register (A,BC,DE,HL,IX etc.),
; so state must live in RAM across every TAPOUT call.
TAPOON          equ     $00EA   ; write tape header; A=0 short, A!=0 long; CF=fail
TAPOUT          equ     $00ED   ; write one byte (A); all registers clobbered; CF=fail
TAPOOF          equ     $00F0   ; flush carrier + motor off

; Cassette-write baud selection work area (MSX2 TH cassette chapter; addresses
; also in docs/archive/tape/PROVENANCE.md + docs/archive/tape/docs/spec-cassette.md). Choosing a baud copies a
; reference LOW-signal-length word, CS120 (1200) or CS240 (2400), into the active
; slot; the tape write path's cas_baud reads the active slot to pick the rate.
; CSAVE"n",speed does that same copy.
CS120_LOW       equ     $F3FC   ; 1200-baud reference low-signal length word
CS240_LOW       equ     $F401   ; 2400-baud reference low-signal length word
ACT_LOW         equ     $F406   ; active low-signal length word (the live baud)
; Reference low-signal-length values, the ones the VG-8020 holds (captured black-box
; from work-area RAM; SCREEN,,,1 -> active LOW = 53 5C, SCREEN,,,2 -> 25 2D).
; CSAVE"n",speed seeds CS120/CS240 itself before selecting, so it does not rely on the
; BIOS having seeded them (C-BIOS does, at boot). cas_baud only compares the active word to these
; for equality, so they need only be distinct.
; Evidence: probes/tape/cas_baud_oracle.py.
CAS_LOW_1200    equ     $5C53   ; CS120 active-LOW word (bytes 53 5C)
CAS_LOW_2400    equ     $2D25   ; CS240 active-LOW word (bytes 25 2D)

; --- Cassette file identifiers --------------------------------------------
; Source: MSX2 Technical Handbook, cassette file format: the 10-byte file-type
; block before the filename selects the file kind. Binary (BSAVE) = $D0 x10;
; tokenised BASIC = $D3 x10; ASCII = $EA x10. zerobas reads $D0 (BLOAD), $D3
; (CLOAD / LOAD"CAS:") and $EA (CLOAD / LOAD"CAS:" ASCII). The device half
; (TAPION/TAPIN) is byte-stream agnostic; the interpreter half interprets this id.
BINARY_ID       equ     $D0     ; BSAVE binary image
BASIC_ID        equ     $D3     ; tokenised BASIC program (CLOAD / LOAD"CAS:")
ASCII_ID        equ     $EA     ; ASCII program, SAVE"CAS:",A (CLOAD / LOAD"CAS:")

; --- Tokeniser / executor --------------------------------------------------
; Keyword tokens. Each value was observed in the reference's crunch buffer (KBUF)
; and cross-checked against the MSX Assembly Page token table / MSX2 TH Table 2.20.
; A $FF-prefixed function token is the prefix plus a selector byte; its selector may
; equal a single-byte statement token's value (SGN/DATA, INT/INPUT, FIX/ELSE,
; CDBL/WIDTH, ABS/DIM, CHR$/WAIT, ...) without collision, since the prefix
; disambiguates.
; Source: spec-tokenise.md (BLOAD) and spec-tokens-statements.md (REM/POKE/PEEK).
BLOAD_TOKEN     equ     $CF     ; spec-tokenise.md
; Cassette program-load keywords: single-byte statement tokens, the quoted
; filename kept verbatim like BLOAD's argument.
CLOAD_TOKEN     equ     $9B     ; CLOAD ["filename"] (cassette tokenised-BASIC load)
; CSAVE is adjacent to CLOAD ($9B), single-byte, filename kept verbatim ASCII.
CSAVE_TOKEN     equ     $9A     ; CSAVE "filename" (cassette tokenised-BASIC save)
LOAD_TOKEN      equ     $B5     ; LOAD "CAS:filename" (unified tape load)
; SAVE / BSAVE are single-byte statement tokens, not $FF-prefixed (PROVENANCE.md
; "SAVE / BSAVE statement tokens"). BSAVE_TOKEN ($D0) equals the cassette binary-file
; id BINARY_ID ($D0) by numeric coincidence only: one is a keyword token in the crunch
; stream, the other a cassette header byte, so they are separately named constants.
SAVE_TOKEN      equ     $BA     ; SAVE "device:name"[,A]   (statement)
BSAVE_TOKEN     equ     $D0     ; BSAVE "device:name",start,end[,exec] (statement)
; Disk BASIC file-channel verbs, matching the National CF-3300 Disk BASIC crunch.
; The handler lives in basic/files.asm.
FILES_TOKEN     equ     $B7     ; FILES ["filespec"] — list the directory (statement)
MERGE_TOKEN     equ     $B6     ; MERGE "name" — merge an ASCII program from disk (stmt)
; Sequential file-channel verbs (VG-8020 crunch). "AS" and "#" are not tokenised
; (kept verbatim ASCII). Handlers live in basic/files.asm.
OPEN_TOKEN      equ     $B0     ; OPEN "name" FOR INPUT AS #n           (statement)
INPUT_TOKEN     equ     $85     ; INPUT #n,var$ (file form) / LINE INPUT (statement)
LINE_TOKEN      equ     $AF     ; LINE (only "LINE INPUT #n" supported in Phase 2)
CLOSE_TOKEN     equ     $B4     ; CLOSE [#n]                            (statement)
; PUT token: the 2nd half of "OUTPUT" (OUT $9C + PUT $B3, two reserved words) and
; the random-access PUT statement (write a record). (MSX2 TH Table 2.20)
PUT_TOKEN       equ     $B3     ; PUT — OUTPUT's 2nd half + random-access PUT statement
; Random-access record verbs. FIELD partitions a channel's record buffer into named
; slices; LSET/RSET write a string left/right-justified into a slice; GET/PUT
; read/write record N (byte offset (N-1)*256) of the file into/from that buffer.
; "AS" is kept verbatim ASCII. Handlers live in basic/field.asm.
FIELD_TOKEN     equ     $B1     ; FIELD #f, w AS v$[,...] — define record fields (stmt)
GET_TOKEN       equ     $B2     ; GET [#f][,rec] — read a record into the buffer (slice 2)
LSET_TOKEN      equ     $B8     ; LSET v$ = s$ — left-justify s$ into fielded v$ (stmt)
RSET_TOKEN      equ     $B9     ; RSET v$ = s$ — right-justify s$ into fielded v$ (stmt)
; File-info FUNCTIONS: $FF-prefixed function tokens (selector byte after PEEK_PREFIX).
; Evaluated in basic/expr.asm ev_f_ff. (VG-8020 crunch; MSX2 TH Table 2.20)
EOF_TOKEN       equ     $AB     ; EOF(#n)  -> -1 at end of the input file, else 0
LOF_TOKEN       equ     $AD     ; LOF(#n)  -> length of the open file in bytes
FPOS_TOKEN      equ     $A7     ; FPOS(n)  -> only a cartridge's device has an answer (basic/extdev.asm)
LOC_TOKEN       equ     $AC     ; LOC(#n)  -> record number of the last GET/PUT on a
                                ; RANDOM channel; the file size on a sequential
                                ; one. $FF $AC.
DSKF_TOKEN      equ     $A6     ; DSKF(d)  -> free clusters on the drive (=free KB)
; Random-access conversion functions ($FF-prefixed). MKI$(n) packs a 16-bit int into
; a 2-byte little-endian string; CVI(s$) is the inverse. MKI$ is evaluated in
; basic/strvar.asm (string result); CVI in basic/expr.asm ev_f_ff (numeric result,
; string argument). (VG-8020 crunch; MSX2 TH Table 2.20)
MKI_TOKEN       equ     $AE     ; MKI$(n)  -> 2-byte LE string of integer n
CVI_TOKEN       equ     $A8     ; CVI(s$)  -> integer from the first 2 bytes of s$
; The float siblings (docs/spec-basic-mksd.md), also $FF-prefixed.
MKS_TOKEN       equ     $AF     ; MKS$(n)  -> 4-byte string: the SINGLE-precision bytes
MKD_TOKEN       equ     $B0     ; MKD$(n)  -> 8-byte string: the DOUBLE-precision bytes
CVS_TOKEN       equ     $A9     ; CVS(s$)  -> single from the first 4 bytes of s$
CVD_TOKEN       equ     $AA     ; CVD(s$)  -> double from the first 8 bytes of s$
; File/directory management. The handlers live in basic/files.asm. (VG-8020 crunch; MSX2 TH Table 2.20)
KILL_TOKEN      equ     $D4     ; KILL "name" — delete a file (statement)
; MAXFILES is crunched as two reserved words, MAX ($CD) + FILES ($B7), like
; OUTPUT = OUT+PUT. The statement is dispatched on $CD, which then requires $B7.
MAX_TOKEN       equ     $CD     ; MAX — 1st half of MAXFILES (statement: MAX FILES = n)
; NAME has the same value as BASIC_ID ($D3) but a different namespace: this is a
; keyword token in the crunch stream, BASIC_ID a cassette file-format byte.
NAME_TOKEN      equ     $D3     ; NAME "old" AS "new" — rename a file (statement)
; Statements an extension adds through H.SETS, H.IPL and H.CMD. Without one each is Illegal function call, whatever follows;
; from the MSX2 on SET has statements of its own. Evidence: evidence/hookadd_probe.out, evidence/donothing_probe.py.
SET_TOKEN       equ     $D2
IPL_TOKEN       equ     $D5
CMD_TOKEN       equ     $D7
; --- D-ATTRFN: ATTR$ (2026-09-08) -------------------------------------------
; The fourth do-nothing word, a function rather than a statement, so it is an arm in
; `ev_f` (basic/expr.asm). `PRINT ATTR$`, `A$=ATTR$` and `A$=ATTR$(0)` raise ERR 5;
; `ATTR$="Z"` raises ERR 2 (a token is not an l-value), because the assignment
; reaches exec_stmt with a leading token that is in no stmt_table row. (measured on both references)
; Evidence: evidence/attr_probe.py.
ATTR_TOKEN      equ     $E9     ; ATTR$ — an extension's; without one Illegal function call
DSKI_TOKEN      equ     $EA     ; DSKI$(d,s): read sector s into the buffer at (DSKBUF_PTR);
                                ; the VALUE is the empty string
DSKO_TOKEN      equ     $D1     ; DSKO$ d,s: write that buffer to sector s (statement only)
COPY_TOKEN      equ     $D6     ; COPY "src" TO "dst"
REM_TOKEN       equ     $8F     ; spec-tokens-statements.md; swallows rest of line
POKE_TOKEN      equ     $98     ; spec-tokens-statements.md
; PEEK is a *function* token: a $FF prefix followed by a second byte.
PEEK_PREFIX     equ     $FF     ; spec-tokens-statements.md (function-token prefix)
PEEK_TOKEN      equ     $97     ; spec-tokens-statements.md
; LEN is a $FF-prefixed function token too (used here only as the OPEN..AS #n LEN=
; record-size clause keyword, not the string LEN() function). Its suffix sits 5 slots
; before PEEK ($97) in the function table (...STR$ $93, LEN $92, VAL $94...); the
; LEN= gate (test_open_len / diskbasic-acceptance) types a real LEN= line, so a wrong
; suffix fails the parse.
LEN_TOKEN       equ     $92     ; LEN function-token suffix (after PEEK_PREFIX)
; String-engine function tokens: $FF-prefixed suffixes from the same contiguous
; function table as LEN/STR$/VAL above (e.g. `a$=left$("hi",1)` -> ...EF FF 81 28...).
; The `$` in a keyword is part of the name (like MKI$); the equate drops it (...D).
; These crunch entries land in kwtable. (docs/spec-basic-string-engine.md; VG-8020 crunch; MSX2 TH Table 2.20)
LEFTD_TOKEN     equ     $81     ; LEFT$(a$,n)  -> $FF $81
RIGHTD_TOKEN    equ     $82     ; RIGHT$(a$,n) -> $FF $82
MIDD_TOKEN      equ     $83     ; MID$(a$,p,n) -> $FF $83
STRD_TOKEN      equ     $93     ; STR$(n)      -> $FF $93
VAL_TOKEN       equ     $94     ; VAL(a$)      -> $FF $94
ASC_TOKEN       equ     $95     ; ASC(a$)      -> $FF $95
CHRD_TOKEN      equ     $96     ; CHR$(n)      -> $FF $96
; HEX$/OCT$/SPACE$ are $FF-prefixed function tokens (same table as above);
; STRING$/INSTR are single-byte reserved-word tokens (not $FF-prefixed), like VARPTR/
; BASE. (docs/spec-basic-string-functions.md; VG-8020 crunch; MSX2 TH Table 2.20)
HEXD_TOKEN      equ     $9B     ; HEX$(n)      -> $FF $9B
OCTD_TOKEN      equ     $9A     ; OCT$(n)      -> $FF $9A
BIND_TOKEN      equ     $9D     ; BIN$(n)      -> $FF $9D
FRE_TOKEN       equ     $8F     ; FRE(n)/FRE(s$) -> $FF $8F
SPACED_TOKEN    equ     $99     ; SPACE$(n)    -> $FF $99
STRING_TOKEN    equ     $E3     ; STRING$(n,c) -> $E3   (single-byte, reserved word)
INSTR_TOKEN     equ     $E5     ; INSTR([p,]a$,b$) -> $E5 (single-byte, reserved word)
INKEY_TOKEN     equ     $EC     ; INKEY$ -> $EC (single-byte reserved word; '$' part of
                                ; the keyword)
; Single/double float-literal tokens (MSX2 TH Table 2.20 lists $1D/$1F alongside the
; $11-$1C int forms; e.g. `a=1.5` -> 1D 41 15.., `a=1#` -> 1F 41 10..).
; Evidence: docs/concepts/numbers.md; VG-8020 crunch.
SNG_TOKEN       equ     $1D     ; single-precision float literal: token + 4 value bytes
DBL_TOKEN       equ     $1F     ; double-precision float literal: token + 8 value bytes
; Math functions (docs/spec-basic-math-pack.md): ABS/SGN/INT/FIX/CINT/CSNG/CDBL are
; $FF-prefixed function tokens from the same table as LEN/VAL/HEX$ above.
; Evidence: docs/spec-basic-math-pack.md §9.3; VG-8020 crunch; MSX2 TH Table 2.20.
; Evidence: probes/basic/basic_probe_math_conv.py.
ABS_TOKEN       equ     $86     ; ABS(x)  -> $FF $86
SGN_TOKEN       equ     $84     ; SGN(x)  -> $FF $84
INT_TOKEN       equ     $85     ; INT(x)  -> $FF $85
FIX_TOKEN       equ     $A1     ; FIX(x)  -> $FF $A1
CINT_TOKEN      equ     $9E     ; CINT(x) -> $FF $9E
CSNG_TOKEN      equ     $9F     ; CSNG(x) -> $FF $9F
CDBL_TOKEN      equ     $A0     ; CDBL(x) -> $FF $A0
; SQR/ATN/EXP/LOG/SIN/COS/TAN/RND: the same $FF-prefixed function-token table.
; The selectors interleave: RND $88 . SIN $89 . LOG $8A . EXP $8B . COS $8C .
; TAN $8D . ATN $8E.
; Evidence: docs/spec-basic-math-pack.md §10.1
;           docs/mathpack.md §2; VG-8020 crunch; MSX2 TH Table 2.20.
SQR_TOKEN       equ     $87     ; SQR(x) -> $FF $87
ATN_TOKEN       equ     $8E     ; ATN(x) -> $FF $8E
EXP_TOKEN       equ     $8B     ; EXP(x) -> $FF $8B
LOG_TOKEN       equ     $8A     ; LOG(x) -> $FF $8A
SIN_TOKEN       equ     $89     ; SIN(x) -> $FF $89
COS_TOKEN       equ     $8C     ; COS(x) -> $FF $8C
TAN_TOKEN       equ     $8D     ; TAN(x) -> $FF $8D
RND_TOKEN       equ     $88     ; RND(x) -> $FF $88
; DIM is a single-byte STATEMENT token (not $FF-prefixed; "DIM A(5)" -> 86 20 41 28
; 16 29 00). Its value equals ABS_TOKEN ($86, a $FF-prefixed function token): a bare
; exec_stmt dispatch byte is never confused with a $FF-prefixed selector, as with
; SAVE_TOKEN/BINARY_ID and NAME_TOKEN/BASIC_ID above.
; Evidence: docs/archive/spec-basic-arrays.md §5; docs/spec-basic-arrays-slice2-erase.md §2 (ERASE)
;           VG-8020 crunch; MSX2 TH Table 2.20.
DIM_TOKEN       equ     $86     ; DIM A(n)[,B(n1,n2)...] (statement)
ERASE_TOKEN     equ     $A5     ; ERASE <name>[,<name>...] (statement)
; Memory / I-O access tokens (PROVENANCE.md). VPOKE / OUT are one-byte statement
; tokens; VPEEK / INP are $FF-prefixed two-byte function tokens (like PEEK); VARPTR /
; BASE are single-byte function tokens (no $FF prefix).
VPOKE_TOKEN     equ     $C6     ; VPOKE addr,value (statement)
WAIT_TOKEN      equ     $96     ; WAIT port,mask[,xor]  (statement). The reference crunches
                                ; `wait 0,0` to 96 20 11 2C 11 00: a BARE $96, not
                                ; $FF $96. CHRD_TOKEN is also $96 and does not collide:
                                ; it is a two-byte function token, always preceded by
                                ; PEEK_PREFIX.
OUT_TOKEN       equ     $9C     ; OUT port,value   (statement)
VPEEK_TOKEN     equ     $98     ; VPEEK(addr) -> $FF $98 (function)
INP_TOKEN       equ     $90     ; INP(port)   -> $FF $90 (function)
VARPTR_TOKEN    equ     $E7     ; VARPTR(var) (single-byte function token)
BASE_TOKEN      equ     $C9     ; BASE(n)     (single-byte function token)
; Audio (docs/spec-basic-audio-play.md): SOUND and PLAY are single-byte statement
; tokens ("sound 1,255" -> C4 20 12 2C 0F FF 00). (VG-8020 crunch; MSX2 TH Table 2.20)
SOUND_TOKEN     equ     $C4     ; SOUND reg,value (statement)
PLAY_TOKEN      equ     $C1     ; PLAY "mml"[,..] (statement; play.asm)
BEEP_TOKEN      equ     $C0     ; BEEP (statement, no args; sound.asm).
                                ; "beep" -> C0 00; "beep:beep" -> C0 3A C0 00.
                                ; See spec-basic-audio-beep.md.
; Graphics (docs/spec-basic-graphics-g2.md): single-byte tokens ("PSET(0,0)" -> C2 28
; 11 2C 11 29 00; "PRESET(0,0)" -> C3 ...; "X=POINT(0,0)" -> 58 EF ED ...). POINT=$ED
; is a FUNCTION token (dispatched in expr.asm like BASE/VARPTR). (VG-8020 stored-line crunch)
PSET_TOKEN      equ     $C2     ; PSET (x,y)[,c]      (statement, basic/graphics.asm)
PRESET_TOKEN    equ     $C3     ; PRESET (x,y)[,c]    (statement)
POINT_TOKEN     equ     $ED     ; POINT(x,y)          (function -> pixel colour / -1)
; CIRCLE is a single-byte STATEMENT token ("CIRCLE(30,30),10" -> BC 28 ... 29 ... 00).
; Evidence: docs/spec-basic-graphics-g4.md §7/§11.1.
CIRCLE_TOKEN    equ     $BC     ; CIRCLE (x,y),r[,c[,start[,end[,aspect]]]] (statement)
; PAINT is a single-byte STATEMENT token. (docs/archive/spec-basic-graphics-g5.md §7; black-box crunch)
; Evidence: evidence/g5_paint_notes.md.
PAINT_TOKEN     equ     $BF     ; PAINT [STEP](x,y)[,[c][,[b]]] (statement)
; The keyboard-click switch, SCREEN's third argument (published work-area cell, measured on both references). It
; is stored RAW: `SCREEN ,,0` leaves 0, `,,1` leaves 1 and `,,2` leaves 2, so the
; handler writes it through without normalising. (MSX2 TH work-area table)
; Evidence: evidence/clicksw_probe.py.
; The cursor-display switch, LOCATE's third argument (published work-area cell, measured on both references). It is
; NORMALISED, unlike CLIKSW: `LOCATE ,,0` -> 0, `,,1` -> 1, `,,2` -> 1.
; Evidence: evidence/csrsw_probe.py.
; BASIC's error numbers, by the name of the fault. A string body that does not fit is Out of string
; space when the space `CLEAR n` sized is its own. An array that does
; not fit ran out of VARIABLE space and stays Out of memory, also for a string array: the split is by
; the site that failed, never by the array's type (docs/aryoos-msx1-characterization.md).
ERRNO_STROOM    equ     14      ; Out of string space
ERRNO_MISSOP    equ     24      ; Missing operand: a factor was required and the statement ended
ERRNO_STRLONG   equ     15      ; String too long: a concatenation past STRMAX
ERRNO_TYPEMM    equ     13      ; Type mismatch
ERRNO_OOM       equ     7       ; Out of memory
STICK_TOKEN     equ     $A2     ; STICK(n) -> 0..8 direction (0 = centred)
STRIG_TOKEN     equ     $A3     ; STRIG(n) -> 0 / -1 trigger state
PDL_TOKEN       equ     $A4     ; PDL(n)   -> 0..255 paddle dial (input devices, I2)
PAD_TOKEN       equ     $A5     ; PAD(n)   -> touch-panel read (input devices, I2)
VDP_TOKEN       equ     $C8     ; VDP(n)      (single-byte function token)
SPRITE_TOKEN    equ     $C7     ; SPRITE (statement + string function + PUT SPRITE)
DRAW_TOKEN      equ     $BE     ; DRAW <string> (statement; graphics G6) -- crunch of
                                ; `DRAW"u10"` on the reference is BE 22 75 31 30 22
; ASCII bytes the tokeniser / evaluator treat specially (all public ASCII).
; Evidence: evidence/g6_draw_notes.md.
COLON           equ     $3A     ; ':' statement separator
QUOTE_REM       equ     $27     ; "'" — apostrophe comment, treated as REM
APOS_MARK       equ     $E6     ; "remark-quote" marker emitted after `'`'s REM token

; STARTUP_SCREEN: the routine BASIC's start-up screen comes from, a locale choice.
; MSX1 disk ROMs read the word at main ROM $7D2F from their H.RUNC handler and CALSLT
; it; on the reference it re-initialises the start-up screen: text with LINLEN 37 on
; the European / Korean machines (VG-8020, FC-200), SCREEN 1 with LINLEN 29 on the
; Japanese ones (CF-2700 / CF-3000 / CF-3300) (docs/concepts/disk-rom-host.md item 4).
; Ours follows the country in the same way. From MSX2 on it is the screen SET SCREEN keeps in the clock chip
; (startup_screen, basic/interp.asm).
; Evidence: evidence/AE_dosref_msx1.out, evidence/bootorder_probe.out.
STARTUP_SCREEN  defl    INITXT
    IF DEFINED LOCALE_BASIC
    IF LOCALE_BASIC = LOCAL_BASIC_JP
STARTUP_SCREEN  defl    $006F           ; INIT32
    ENDIF
    ENDIF

; --- Step A: byte-identical constant + operator tokens --------------------
; Captured byte-exact from the reference (spec-tokens-statements.md §3/§4). The
; tokeniser emits these exact tokens so a crunched line matches a real ROM's KBUF.
INT_DIGIT_BASE  equ     $11     ; digits 0..9 -> $11+n (one byte, no value byte)
INT1_TOKEN      equ     $0F     ; one-byte int 10..255: $0F, <value>
INT2_TOKEN      equ     $1C     ; two-byte int 256..32767: $1C, <value LE>
HEX_TOKEN       equ     $0C     ; &H constant: $0C, <value16 LE>  (full 0..FFFF)
EQ_TOKEN        equ     $EF     ; '='
PLUS_TOKEN      equ     $F1     ; '+'
MINUS_TOKEN     equ     $F2     ; '-'
STAR_TOKEN      equ     $F3     ; '*'

; --- RAM scratch (page-3 RAM; NOT part of the ROM image) -------------------
; zerobas's own choice of free RAM (see PROVENANCE.md).
; PAINT's and CIRCLE's work cells are the BIOS's published ones, LOHMSK ($F949) to RTPROG ($F955) and ASPECT ($F931)
; to CSCLXY ($F941); CIRCLE's radius is in GXPOS.
LINEBUF         equ     $F55E   ; ASCII input line = the reference's BUF (LINEMAX B) (1 B)
BUFTX           equ     LINEBUF + 9         ; NOT-A-CELL: $F567, the statement-exclusive host (57 B)
WSTX            equ     LINEBUF + 256   ; NOT-A-CELL: $F65E, the statement-exclusive slot (2 B)
; VDP(n) / BASE(n) (docs/spec-basic-graphics-g8.md). The TMS9918's registers are
; write-only, so every MSX reads them back through RAM mirrors: RG0SAV..RG7SAV are
; what `VDP(0..7)` returns, and STATFL (the frame ISR's status copy) is what `VDP(8)`
; returns, not a live port read. BASETAB is the 20-word per-mode table-base map
; `BASE(n)` reads and `BASE(n)=` writes; the C-BIOS runtime maintains it as the
; reference does in every mode.
BASETAB         equ     $F3B3   ; BASE(0..19): 20 LE words, 4 groups of 5 (name, colour,
                                ; pattern generator, sprite attribute, sprite pattern),
                                ; group g describing SCREEN g

; --- Phase 2: MAXFILES multi-channel control ---
; FCH_CEIL channels can be open at once. The ceiling is RAM-bounded (each channel is
; a 50-byte state save + a 512-byte data buffer); real MSX MAXFILES is RAM-bounded
; too, to a larger value (documented divergence). See basic/files.asm §channel
; manager + PROVENANCE.md §MAXFILES.
; MAXF is MAXFIL, the published work-area cell: the VG-8020 keeps MAXFILES there
; (1 at boot, 3 after MAXFILES=3).
; Evidence: evidence/officialcell_probe.out.
MAXF            equ     $F85F   ; = MAXFIL: current MAXFILES ceiling (0..FCH_CEIL); default 1 (1)
MRG_PTR         equ     $F7B4   ; MERGE: write cursor into LINEBUF for the current line (2)
; Random-access (FIELD/LSET/RSET) transient parse/store scratch, dead outside a
; single FIELD or LSET/RSET statement. See basic/field.asm + PROVENANCE.md §random-access
; records.
FLD_CUROFF      equ     $EFCF   ; DISK-ONLY: FIELD: the next field's first byte, in the channel's record at block+9 (2)
                                ; An ADDRESS, which FIELD writes into each variable's
                                ; descriptor. FIELD bounds the list by FLD_END.
LRSET_JUST      equ     $EFD1   ; DISK-ONLY: LSET/RSET: the verb's token, bit 0 = right-justify (1)
; --- The line buffers (D-LINEMAX, docs/spec-basic-linemax.md) ---------------
; LINEBUF is the reference's own BUF ($F55E, 258 B), where a typed line is read: up to 254 characters plus the 0 end
; at $F65C. A longer line has its tail dropped and is stored, with no error (as the VG-8020). A
; line of a text file may have 255 (file_line, basic/filestmt.asm). The readers compare
; only the low byte of the cap, for equality, so no page alignment is needed. (docs/linemax-vg8020-characterization.md §1)
; WSTX is BUF's last two bytes ($F65E-$F65F): a cell held across ONE statement's own evaluation lives here (MID$'s /
; LSET's target, COLOR's pair, LOCATE's, LET's LHS type, OPEN's device type). No expression reaches them: STRSCR
; staging ends at $F65D. Statements never run inside one another, so they share the slot.
; NOT-A-CELL: the slot's base; its tenants are the aliases.
; Evidence: evidence/refwork_probe.out.
LINEMAX         equ     255     ; 254 chars + the 0 terminator (the reference's ceiling)
; The largest storable line number; a larger one is refused at line entry with `Syntax error` (ERR 2) on both the
; VG-8020 and the CF-3300 (65529 stores; 65530 and 99999 store nothing). A ceiling, not a mask.
; Evidence: docs/lnblank-msx1-characterization.md §4.
LINENO_CEIL     equ     65529
; The same ceiling bounds a line-number reference inside a statement, with a different response: a leading number
; past it is refused when typed (in a text file its last digits begin the line's body), a reference past it is split
; (the digit that would overflow starts a fresh $0E). lineno_read (basic/vars.asm) tests the number before it takes a digit, so
; the bound is the smallest value that may not take one:
;   v*10 + d > LINENO_CEIL  <=>  v >= (LINENO_CEIL/10)+1   for d <= 9
; = 6553. `GOTO 65529` is one reference; `GOTO 65530` is 6553 then 0.
; Evidence: docs/spec-basic-lnref.md §2; docs/lnref-msx1-characterization.md §2 (measured on both references).
LINENO_ACC_STOP equ     (LINENO_CEIL/10)+1
; TOKBUF is the crunch destination: the reference's own KBUF ($F41F, 318 long). Crunching expands (`0#` is two source
; characters and nine bytes) and tk_loop looks at the length once for each piece of the line, so the buffer only has to absorb the worst
; single pass: the accepted body (TOKMAX_BODY, 314) plus one step plus the terminator, at most 572 in all. No second
; bound is needed, because of the layout:
;   * KBUF (318) + BUFMIN (1) + BUF (258) are contiguous, 577 in all, so an overshoot past KBUF runs into BUF;
;   * BUF is LINEBUF, the crunch's source, 319 above TOKBUF: a write at TOKBUF+d lands on LINEBUF+(d-319) while
;     the read cursor is LINEBUF+s. Write minus read stays below 319, so an overshoot only overwrites source
;     already read, of a line that is refused anyway (ERR 25, nothing stored, nothing executed).
; The two IF checks below assert that gap and the end of BUF.
; Evidence: evidence/tokovf_probe.out.
TOKBUF          equ     $F41F   ; crunch buffer = the reference's KBUF (318 B)
    IF KBFMIN != TOKBUF-1
                db      KBFMIN_MUST_BE_THE_BYTE_BEFORE_TOKBUF
    ENDIF
TOKBUFSZ        equ     576     ; the reach of one over-long pass (into BUFMIN/BUF, above)
    IF LINEBUF - TOKBUF != 319
                db      TOKBUF_LINEBUF_GAP_NOT_319__THE_NO_SECOND_BOUND_PROOF_IS_VOID
    ENDIF
    IF TOKBUF + TOKBUFSZ > LINEBUF + 258
                db      TOKBUF_OVERSHOOT_PASSES_THE_END_OF_BUF
    ENDIF
TOKMAX_BODY     equ     314     ; logical ceiling: a longer body is refused (ERR 25)
; --- the $E1C0..$E240 window: HISTORY, and what actually lives there --------
; The fixed variable table that was here is gone: numeric scalars live in the contiguous chain (program text ->
; scalars -> arrays -> free -> string heap) in the [VARTAB, FRETOP) region. The cells once homed in this window
; are at their published addresses, given on each cell below. (docs/sysvar-rehoming-decisions.md)
;
; The published chain TXTTAB <= VARTAB <= ARYTAB <= STREND is honoured as a whole, because a consumer computes
; array space as STREND-ARYTAB. ARYTAB is the end of the scalar region and the base of the
; array region; STREND is the first free byte above it, with no end mark (as on the VG-8020 in every swept state).
; ARYTAB is an equate; vars_reset starts them at VARTAB (on RUN, NEW, CLEAR, MAXFILES,
; a program edit), ARYTAB and STREND also by whatever makes or erases a variable or an array.
; Evidence: docs/sysvar-msx1-coverage.md, evidence/ptrchain_probe.py.
; SAVSTK is written where a frame comes or goes (FOR, NEXT, gosub_push, RETURN) and by ctl_reset;
; Evidence: docs/sysvar-rehoming-decisions.md §3; docs/spec-basic-error-handling-s2b-packet.md §3.
; every reset through it abandons the running statement (unwind)
; --- Re-homing decision (docs/sysvar-rehoming-decisions.md) ---------------------
; ERRFLG / ERRLIN are the published ERR / ERL variables, at their published addresses. `ERR` reads $F414, so
; POKE &HF414 is visible to it: the cell must be the published one, not a mirror.
; Evidence: docs/spec-basic-error-handling.md §5.5.
; --- `.`, the current-line pseudo-line-number --------------------------------
; The line `.` names in LIST / DELETE (and AUTO / RENUM / EDIT). `.` is not crunched: it reaches every statement as
; the literal $2E, and prg_num (basic/linerange.asm) reads it.
; PEEK shows its cold value and NEW's non-reset; `LIST .` cannot (the program is empty).
; Evidence: docs/spec-basic-dotline.md; docs/dotline-msx1-characterization.md.
;
; Four writers:
;   (a) storing a line (insert, replace, bare-number delete) records the number typed, even when the line is removed;
;   (b) the LIST walk records the last line it printed, and a walk that prints nothing writes nothing. The walk is
;       shared, so an ASCII SAVE writes it too and a tokenised SAVE does not;
;   (c) an error in a stored line records that line (record_errline's run-mode arm only). A direct-mode error
;       writes nothing, unlike ERRLIN's 65535 sentinel, so the write may not move to a shared tail;
;   (d) RESUME, any form, records the line it is in.
; Not writers: RUN, STOP/break, CONT, CLEAR, NEW, the DELETE verb, a direct-mode statement, GOTO, GOSUB, ON ERROR
; GOTO, a direct-mode error, a tokenised SAVE. NEW does not reset it: do not add a zero to new_prog.
; ONELIN moves when a handler is armed (not only when one fires), unlike ONEFLG / ERRFLG / ERRLIN.
; Evidence: docs/spec-basic-oneflg-reset-scope.md.
; ONEFLG stores $FF (the reference's value, not 1) inside a handler; its readers test it with `or a`.
; The event-trap table ZTRAP is the published TRPTBL ($FC4C-$FC99, 78 B, 3 B an entry) in the reference's layout and
; bits; C-BIOS's interrupt and keyboard scan raise SPRITE, INTERVAL, STRIG and KEY events in it, BASIC the rest.
; trap_init zero-fills it at cold boot and RUN.
; Evidence: docs/spec-basic-interrupt-traps.md §3; docs/concepts/interrupts-and-traps.md;
;           evidence/AE_trapref.out .. AE_trapref3.out (the bits, and which side raises what).
ZTRAP           equ     $FC4C   ; 18 entries * 3 B = 54 B ($FC4C..$FC81). Each entry =
                                ; [state:1][handler_line_link:2]. State bit 0 = ON, bit 1 = STOPPED or in the handler (so ON + STOP and
                                ; SERVICING are both 11, as on the reference), bit 2 = the event. handler_line_link = the find_line_bc-shaped
                                ; LINK address (0 = no handler armed). Entry order is the reference's TRPTBL:
                                ;   0..9   KEY 1..10   10     STOP       11     SPRITE
                                ;   12..16 STRIG 0..4  17     INTERVAL
ZTRAP_ENTSZ     equ     3       ; bytes per entry
ZTI_KEY1        equ     0       ; entry index: KEY n -> n-1, n=1..10 (the reference's order;
                                ; ct_find scans DESCENDING, so KEY 3 -> 2 -> 1 in one frame)
ZTI_STOP        equ     10      ; entry index: STOP
ZTI_SPRITE      equ     11      ; entry index: SPRITE
ZTI_STRIG0      equ     12      ; entry index: STRIG 0 (STRIG n -> 12+n, n=0..4)
ZTI_INTERVAL    equ     17      ; entry index: INTERVAL
ZTRAP_NENT      equ     18      ; total entries
; trap state field bit values
ZTS_OFF         equ     0       ; disabled (OFF clears PENDING too)
ZTS_ON          equ     1       ; enabled — the only state the dispatcher fires
ZTS_STOP        equ     2       ; STOP: bit 1, added to the state (from ON: 3, the event still latches)
ZTS_SERVICING   equ     3       ; auto-suspended while its handler runs
ZTS_STATE_MASK  equ     3       ; bits 1-0
ZTS_PENDING     equ     $04     ; bit 2 = an event occurred, awaiting dispatch
TRAPPEND        equ     $FBD8   ; 1 B = ONGSBF, the published "a trap is pending" cell: 1 = an event came in on an entry that
                                ; is ON (the BIOS sets it, or BASIC for STOP and at ON / RETURN). Gates the run-loop check_traps;
                                ; cleared once nothing is firable.
; --- TRON/TROFF (docs/spec-basic-missing-class.md §3.4) ---------------------
; Nonzero = decorate each stored line with `[<lineno>]` before it runs. RUN does not reset it, END does not clear it,
; a line carrying TROFF is itself traced, and a TRON typed at the prompt does trace a subsequent RUN. Only NEW
; clears it, so new_prog is the single writer besides the two statements. It is TRCFLG, the published cell, with
; its value: 175 under TRON (in every context), 0 under TROFF.
TRACEFLAG       equ     $F7C4   ; = TRCFLG: TRON state, 175 = TRON / 0 = TROFF (1 B)
; --- $F6BC (2 B): TEMP2, the published cell ------------------------------------
; Where the text goes on while HL is needed: behind the last operand (basic/expr.asm), and behind a string argument
; (str_arg, basic/filename.asm). The references keep it there too: evidence/evalcell_probe.out.
; LOCATE parses all three arguments and applies them only when all three are valid. Both cells are seeded from the
; live cursor, so an omitted axis is re-applied unchanged and needs no present-flag of its own.
; --- Phase 1: minimal string-variable store (own-design; see PROVENANCE.md) --
; String variables are keyed by the same 2-character name as numeric ones and live in the unified scalar chain
; [VARTAB, ARYTAB) beside the numeric scalars (basic/varfind.asm). STRMAX is a build-wide knob, consulted by string-heap body allocation.
; Evidence: docs/spec-basic-arrays-slice4c-string-scalar-unification.md §5.
STRMAX          equ     255     ; string heap

; There is no stored expression value-type cell: the reference's VALTYP ($F663) reads a constant $03 at every point a
; PEEK can run, and USR passes its integer argument in HL and leaves DAC/VALTYP untouched (the reference passes it
; in DAC+2..3 with VALTYP=$02), a deliberate divergence (basic/usr.asm).
; Evidence: measured on both references; docs/sysvar-rehoming-decisions.md §3; docs/valtyp-coldram-notes.md.
STRPTR          equ     $FD0E   ; pointer to the [len][bytes] descriptor (2 bytes)
                                ; Lives in SLTWRK, our own slot 0's page-2 entry (the reference never writes $FCC9-$FFFE). The references point
                                ; at the current string result's descriptor from DAC+2, inside the numeric accumulator, not in the VG-8020's PAINT
                                ; scratch ($F94A-$F955); zerobas's FAC is DAC with a different STRPTR lifetime, so that is not adopted.
; Where PRINT goes is PRTFLG (the printer) and PTRFIL (the block of the file in use), MS-BASIC's own cells: `pchar`.
; --- string HEAP RAM (arrays slice-4a, spec-basic-arrays- -----
; The string heap occupies [FRETOP,C) and grows down from the ceiling C. FRETOP is its own literal cell and the
; published FRETOP: an allocation pointer, which falls by the string's length on both references and zerobas (their
; absolute values differ because their string spaces begin in different places). The equ chain below is the
; authority for addresses. (docs/sysvar-rehoming-decisions.md §3)
; Evidence: tools/ws_shift.py.
RVDESC          equ     $F698               ; [len:1][ptr:2] scratch descriptor (3 B)
                                            ; the reference's DSCTMP; TEMPBASE is the temp pool's exclusive top, never a slot. For a value whose body is not
                                            ; in the heap (a token-stream literal / STRSCR): excluded from GC roots by construction (ptr never lands in
                                            ; [FRETOP,C)); reused by the string literals, MKI$, INPUT$, READ and INPUT. Safe as a
                                            ; single shared cell because each producer's content is consumed (copied into a heap temp or a variable's heap
                                            ; body) before the next string sub-expression can reuse it.
; STRSCR is the reference's BUF: staging for INPUT$, file names and KEY (the string engine itself builds in the heap). A typed
; line and an item of a file stand in BUF too, as text with a 0 behind it (basic/input.asm, basic/fileitem.asm).
; Evidence: evidence/strscr_census.out, evidence/strscr_probe.out.
STRSCR          equ     LINEBUF             ; = BUF ($F55E): [len][bytes:STRMAX] staging (256 B)
; BUFTX, BUF $F567-$F59F (57 B): cells a statement holds across its own evaluation (PRINT
; USING's format copy and field state, DRAW's command copy and X-frame stack). No expression writes BUF past
; STRSCR+8 (MKI$/MKS$/MKD$ write STRSCR+0..8, DSKI$ STRSCR+0; the render window and WSTX are above). BUFTX (defined above the
; graphics cells, which live in it) is not a heap root: fixed RAM outside [FRETOP,C), like a literal.
; Temp-descriptor stack: [len:1][ptr:2] entries. The cursor is the published TEMPPT and the pool grows up, as the
; reference's: TEMPPT points at the next free slot (TEMPPOOL when empty); a push takes the slot at TEMPPT and
; advances it by 3; the newest entry is TEMPPT-3; the GC walks [TEMPPOOL, TEMPPT). Reset at every statement
; boundary (exec_stmt) and at cold start.
; The pool is the published TEMPST: 10 descriptors of 3 B at $F67A..$F697, the same [len][ptr] entry format. The
; VG-8020 takes 10 pending temporaries and raises `String formula too complex` at the 11th (nested
; `MID$(A$,1)+(...)`), with no limit on flat chains, LEN sums, PRINT items or comparisons; zerobas releases consumed
; temporaries at every consumer to match.
; Evidence: evidence/tempst_probe.py.
TEMPD           equ     10                  ; temp-descriptor stack depth (TEMPST's)
TEMPPOOL        equ     $F67A               ; TEMPST: low (deepest-push) address
TEMPBASE        equ     TEMPPOOL + TEMPD*3  ; $F698: high boundary (the pool's exclusive top)
STRENG_SPARE    equ     $ECFC               ; NOT-A-CELL: $ECFC: 1 B free
; Basic-core RAM (the graphics union, DRAW's state and the persistent cells) sits above
; disk.rom's cell block; its ceiling is basic's own FAT block, FAT_SECPERCLUS (below in this file).
BASIC_WS_CEIL   equ     $EDFD  ; NOT-A-CELL: basic-core RAM stays below basic's FAT block
; --- DRAW (basic/mcl.asm) ---------------------------------------------------------
GFX_DEXP        equ     BUFTX           ; $F567: the variable behind `=` or X in a DRAW or PLAY string, for the evaluator (40 B)
;
; The persistent pair DRWSCL / DRWANG: S and A survive RUN, NEW,
; CLEAR, CLS, COLOR and SCREEN; only a power-on resets them. They therefore cannot
; live in the LINEBUF region G3/G4/G5 use for marshalling (the keyboard line
; editor overwrites it between statements) nor in any aliased window, and nothing
; else may write them, including disk.rom's FAT cells. Cold-boot init only
; (interp.asm `init`).
; --- the target of LET / FOR / READ / INPUT / MID$: where its value stands, a variable's or an element's.
; tgt_parse (basic/vars.asm) writes it, the stores read it. docs/spec-basic-arylv.md §4.3.
TGT_ADDR        equ     $F667           ; $F667: the value's address (2)
;
; (The host-fit guards are at the end of this file.)

; --- Step B: stored-program text area (numbered lines) ---------------------
; Numbered lines are stored in the real MSX line-link format at the real text
; base, so a stored program's bytes match a reference ROM's: each line is
; [link:2 LE][lineno:2 LE][tokens...][00], and the program ends with a link word
; of $0000.
; Source: TXTTAB sysvar $F676 and its post-boot value $8001 are oracle-confirmed
; (basic/docs/spec-bload-r.md §4); the line-link layout is MSX2 Technical
; Handbook / MSX Assembly Page (allowed), the same provenance as the BIOS and
; token constants used elsewhere here.
TXTBASE         equ     $8001   ; text base (oracle: TXTTAB value after boot)
; --- The page-2 buffer window, $B700..$BFFF (D-LINEMAX §3) ------------------
; No buffers live here: the program may use it.
; TXTMAX, the program-text ceiling (OUT OF MEMORY threshold) on the disk build: the
; start of drive A's FAT image (FAT_IMG, disk/equates.inc). The disk ROM trusts
; that image across statements, so a CLEAR that raised HIMEM above it, or a LOAD
; bounded by TXTMAX + 1 (hdl_direct), would overwrite the FAT the next write-back
; puts on disk. TXTMAX is emitted as an immediate (`ld de,TXTMAX` in program.asm /
; cload.asm), hence per-build. The MSX-DOS area ($C000 up) is free for BASIC
; because BASIC and DOS never co-exist: a DOS boot replaces BASIC wholesale, and
; a program that BLOADs high must CLEAR/HIMEM down first.
TXTMAX          equ     $E595   ; NOT-A-CELL: the text ceiling (= the workspace floor)
DOSVER          equ     $F313   ; PUBLISHED, DISK-ONLY: the version of the MSX-DOS 2 kernel, 0 without one (1)
; mem_layout (basic/main.asm) takes TXTMAX when a disk ROM without MSX-DOS 2 is there (H.PHYD is no RET, DOSVER 0),
; else TXTMAX_NODISK; the disk ROM uses the constant.
; The diskless ceiling is the reference's, $F380 (C-BIOS's HIMEM, which boot
; keeps). What still sits between TXTMAX and it is disk-only or boot-only and is
; never written on a diskless machine after boot.
; Evidence: probes/basic/basic_probe_wszero.py.
TXTMAX_NODISK   equ     $F380  ; NOT-A-CELL: the diskless build's text ceiling
; A tape's file goes through its own block, as on the references: +6 the position in the buffer behind the header (cas_get,
; cas_wbyte). CASPRV holds a byte that was read and given back.
; --- Variables and arrays (basic/varfind.asm, basic/files.asm; docs/concepts/variables.md)
; The number of subscripts is not limited: they are collected on the stack, as the reference does (ERR=0 at 120
; subscripts). Evidence: docs/spec-basic-arrdim-c.md; docs/arrdim-c-vg8020-characterization.md §1.
; While an array is looked for, DIMFLG ($F662) is not 0 for DIM, as on the references.

; --- Phase 1: CLEAR memory-top sysvar --------------------------------------
; HIMEM is where CLEAR [<strings>][,<himem>] stores "the highest RAM address BASIC
; may use".
; Source: C-BIOS system variables (BSD 2-clause; address $FC4A), cross-checked
; against the MSX2 Technical Handbook work-area appendix / MSX Assembly Page.
; --- D-HIMRANGE: CLEAR memory-ceiling range-check bounds --------------------
; The <memory-top> argument's accepted band, measured identical on the VG-8020 and
; the CF-3300 (docs/spec-basic-himdom.md §5/§6). value > CLR_HIMEM_TOP or < $8000
; -> ERR 5; no room (CLR_ROOM) -> ERR 7 (Out of memory); else accepted and HIMEM moves. Used by clr_himem (basic/clear.asm).
; CLR_HIMEM_TOP is a CONSTANT on both machines despite their boot HIMEMs differing
; (62336 vs 56951): CLEAR reads a fixed top, NOT live HIMEM, so the ceiling can be
; raised back up to $F380 after lowering it. $F380 is the documented top of
; BASIC-usable RAM (below the BIOS work area).
; Evidence: evidence/himdom_probe.py.
CLR_HIMEM_TOP    equ    $F380   ; 62336: highest address CLEAR accepts
; The room CLEAR and MAXFILES ask for from the program's end to the new STKTOP; the
; VG-8020's to the byte, at every MAXFILES and string space tried. Variables do not count:
; both wipe them.
; Evidence: probes/basic/basic_probe_memedge.py.
CLR_ROOM        equ     160
MAXF_ROOM       equ     139
; USRTAB: the 10 DEF USR vectors (USR0..USR9), 2 bytes each, $F39A..$F3AD.
; Source: C-BIOS system variables (BSD 2-clause). On C-BIOS (no BASIC) this is
; unused work-area RAM, so DEF USR writing it is safe and observable.

; --- Step B control flow: keyword tokens + line-number references ----------
; Keyword tokens from MSX2 Technical Handbook Table 2.20; the line-number
; identification codes from Figure 2.12. See basic-spec/docs/spec-controlflow.md.
; Every value that overlaps an existing oracle token (POKE/BLOAD/PEEK/REM/= + - *)
; matches it.
GOTO_TOKEN      equ     $89
GOSUB_TOKEN     equ     $8D
RETURN_TOKEN    equ     $8E
IF_TOKEN        equ     $8B
THEN_TOKEN      equ     $DA
ELSE_TOKEN      equ     $A1     ; in the stream ELSE is COLON,$A1 (like REM = $3A $8F)
FOR_TOKEN       equ     $82
TO_TOKEN        equ     $D9
STEP_TOKEN      equ     $DC
; PRINT USING formatted output. USING is a reserved word ($E4; as the VG-8020
; crunch: `print using"###";5` -> 91 20 E4 22 23 23 23 22 3B 16, and `a$=using` ->
; ... EF E4). The format string is kept verbatim ASCII in its quotes. Handled in
; basic/printusing.asm (reached from ex_print on the USING token).
USING_TOKEN     equ     $E4     ; USING (PRINT USING "fmt"; values)
; CALL: extended-statement dispatch (CALL <name> or the '_' abbreviation). CALL is
; a reserved word ($CA; `call format` -> CA 20 46 4F 52 4D 41 54, the name kept
; verbatim ASCII; `_format` -> 5F 46 ... i.e. '_' is a literal, not a token).
; basic/format.asm hands the name to the disk ROM's STATEMENT entry through PROCNM.
CALL_TOKEN      equ     $CA     ; CALL <name>  (extended statement)
NEXT_TOKEN      equ     $83
DATA_TOKEN      equ     $84
READ_TOKEN      equ     $87
RESTORE_TOKEN   equ     $8C
RUN_TOKEN       equ     $8A
NEW_TOKEN       equ     $94
END_TOKEN       equ     $81
STOP_TOKEN      equ     $90
ON_TOKEN        equ     $95
; Tokens pinned on the VG-8020 (probes/basic/basic_probe_pin_errtokens.py):
; `ERROR` -> $A6 statement token; `a=err` -> ...EF E2, `a=erl` -> ...EF E1 -- both
; single-byte value tokens (expr.asm). (docs/spec-basic-error-handling-s2a-packet.md §1; MSX2 TH Table 2.20)
ERROR_TOKEN     equ     $A6     ; ERROR n  (also ON ERROR GOTO)
ERR_TOKEN       equ     $E2     ; ERR function (last error's MSX code)
ERL_TOKEN       equ     $E1     ; ERL function (last error's line, 65535=direct)
TIME_TOKEN      equ     $CB     ; TIME -- the software-clock pseudo-variable, a single-byte
                                ; reserved word that is BOTH a factor and an lvalue
                                ; (docs/spec-basic-time.md §1.1, pinned on the
                                ; VG-8020). It shares no prefix with another entry,
                                ; so its kwtable position is free.
; --- the MISSING class (docs/spec-basic-missing-class.md §3.1) ---------------
; All five are single-byte statement tokens, as the VG-8020 tokeniser emits them
; (`10 LOCATE 5,3` -> d8 20 16 2c 14 00, `10 TRON` -> a2 00). MOTOR ON/OFF crunch
; to the existing ON_TOKEN ($95) / OFF_TOKEN ($EB).
;
; $A2/$A3/$A4 are also STICK/STRIG/PDL, which are $FF-prefixed FUNCTION tokens
; (same byte value, different namespace, as ASC_TOKEN $95 / ON_TOKEN $95). The
; tokeniser is safe (match_kw is full-keyword); LIST must keep the two
; apart in both directions.
LOCATE_TOKEN    equ     $D8     ; LOCATE [col][,[row][,cursor]]
SWAP_TOKEN      equ     $A4     ; SWAP a,b   (== PDL_TOKEN's byte, other namespace)
TRON_TOKEN      equ     $A2     ; TRON       (== STICK_TOKEN's byte, other namespace)
TROFF_TOKEN     equ     $A3     ; TROFF      (== STRIG_TOKEN's byte, other namespace)
MOTOR_TOKEN     equ     $CE     ; MOTOR | MOTOR ON | MOTOR OFF
STMOTR          equ     $00F3   ; BIOS: cassette motor. A=0 stop, $FF toggle,
                                ; else start.
; RESUME (docs/spec-basic-error-handling-s2b-packet.md §2): `resume next` -> A7 20 83,
; `resume 0` -> A7 20 0E 00 00.
RESUME_TOKEN    equ     $A7     ; RESUME / RESUME 0 / RESUME NEXT / RESUME <line>
CONT_TOKEN      equ     $99     ; CONT (resume a STOPped/broken program)
PRINT_TOKEN     equ     $91
LET_TOKEN       equ     $88
CLEAR_TOKEN     equ     $92     ; Table 2.20 (cross-checks MSX Assembly Page token table)
; Phase 1 statement / function tokens (MSX2 Technical Handbook Table 2.20).
DEF_TOKEN       equ     $97     ; DEF (statement; PEEK's $97 is the 2nd byte after $FF)
USR_TOKEN       equ     $DD     ; USR (function token, single byte; DEF USR target)
; FN is one token, the byte after USR's; the NAME is plain ASCII after it
; (`FNA` -> $DE 'A'), arbitrary length, read at run time like any identifier.
; Evidence: measured on both references; docs/deffn-scout-2026-08-22.md §2.
; There is no definition table in the crunch.
FN_TOKEN        equ     $DE     ; FN (function token, single byte; DEF FN target)
; DEFINT has its own single-byte statement token (`20 DEFINT 10` -> <AC> <0F><0A>,
; docs/lnref-msx1-characterization.md §4), not DEF_TOKEN + "INT".
DEFINT_TOKEN    equ     $AC     ; DEFINT (statement, single byte -- NOT DEF_TOKEN+"INT")
; DEFINT's siblings. ex_deftype's type-code lookup indexes off their being
; contiguous with DEFINT_TOKEN ($AB..$AE -> 0..3): do not reorder or space them.
DEFSTR_TOKEN    equ     $AB     ; DEFSTR  (= DEFINT_TOKEN-1; keep adjacent)
DEFSNG_TOKEN    equ     $AD     ; DEFSNG  (= DEFINT_TOKEN+1; keep adjacent)
DEFDBL_TOKEN    equ     $AE     ; DEFDBL  (= DEFINT_TOKEN+2; keep adjacent)
LIST_TOKEN      equ     $93     ; LIST
; The four editor verbs (docs/spec-basic-kwgap4.md §2). All four arm line-number
; mode, so branch_lineno needs a test for each; without it `DELETE 10` crunches to
; `<A8> <0F><0A>`. All are dispatched (stmt_table rows; ex_llist shares ex_list's
; body).
; Evidence: docs/spec-basic-delete.md, docs/spec-basic-editverb.md.
; None of these bytes is equated in either namespace, so there is no
; same-value-different-alphabet hazard here (unlike TRON/STICK).
LLIST_TOKEN     equ     $9E     ; LLIST                 (arms line-number mode)
DELETE_TOKEN    equ     $A8     ; DELETE <line>[-<line>] (arms)
AUTO_TOKEN      equ     $A9     ; AUTO [<start>][,<inc>] (arms -- and the INCREMENT
                                ; is stored as $0E too, so it is a MODE, not a
                                ; typed argument)
RENUM_TOKEN     equ     $AA     ; RENUM [<new>][,[<old>][,<inc>]] (arms)
; The rest of the printer surface (docs/lnref-msx1-characterization.md §4). None
; of the three arms line-number mode.
;
; Both new tokens collide by value with an equate in the other alphabet; safe
; only because the two namespaces are dispatched by different tables:
;   LPRINT $9D  (statement)  vs  BIND_TOKEN $9D  = BIN$, an $FF-prefixed FUNCTION
;   LPOS $FF,$9C (function)  vs  OUT_TOKEN  $9C  = OUT, a bare STATEMENT
; LPOS is in `ev_optab` (basic/str-engine.asm), LPRINT in `stmt_table` (basic/interp.asm).
LPRINT_TOKEN    equ     $9D     ; LPRINT [<items>]      (statement; PRINT to LPT)
LFILES_TOKEN    equ     $BB     ; LFILES ["<filespec>"] (statement; Disk BASIC)
CLS_TOKEN       equ     $9F     ; CLS
SCREEN_TOKEN    equ     $C5     ; SCREEN
COLOR_TOKEN     equ     $BD     ; COLOR
WIDTH_TOKEN     equ     $A0     ; WIDTH
KEY_TOKEN       equ     $CC     ; KEY
OFF_TOKEN       equ     $EB     ; OFF (KEY OFF)
LINENO_TOKEN    equ     $0E     ; line number reference (before RUN): $0E,<lineno LE>
LINEADDR_TOKEN  equ     $0D     ; line number reference (after RUN): $0D,<addr LE>
OCT_TOKEN       equ     $0B     ; &O constant: $0B,<value16 LE>
; Relational operators. '=' is EQ_TOKEN ($EF) above; compound forms (<=, >=, <>)
; are two consecutive operator tokens, combined by the evaluator.
GT_TOKEN        equ     $EE     ; '>'
LT_TOKEN        equ     $F0     ; '<'
; Division + logical/bitwise operators (MSX2 TH Table 2.20).
DIV_TOKEN       equ     $F4     ; '/'  (real division; zerobas approximates with int divide)
IDIV_TOKEN      equ     $FC     ; '\'  integer division
; `^` (POW): single-byte operator token, same family as STAR_TOKEN/IDIV_TOKEN.
; Evidence: docs/mathpack.md §2; VG-8020 crunch; MSX2 TH Table 2.20.
POW_TOKEN       equ     $F5     ; '^'  power (binds above * / and unary minus)
MOD_TOKEN       equ     $FB     ; MOD  remainder
AND_TOKEN       equ     $F6     ; AND  (bitwise)
OR_TOKEN        equ     $F7     ; OR   (bitwise)
XOR_TOKEN       equ     $F8     ; XOR  (bitwise)
; EQV/IMP fill the $F9/$FA hole between XOR and MOD. (VG-8020 crunch emission, docs/kwsweep-msx1-coverage.md)
EQV_TOKEN       equ     $F9     ; EQV  (bitwise equivalence, = NOT (a XOR b))
IMP_TOKEN       equ     $FA     ; IMP  (bitwise implication, = (NOT a) OR b)
NOT_TOKEN       equ     $E0     ; NOT  (bitwise complement, unary)
; Cursor / PRINT-positioning cluster. TAB( and SPC( include the '(' in the
; keyword, which keeps a variable named TAB a variable. (VG-8020 crunch emission, docs/kwsweep-msx1-coverage.md)
CSRLIN_TOKEN    equ     $E8     ; CSRLIN — bare pseudo-variable, 0-based cursor ROW
POS_TOKEN       equ     $91     ; POS(n) — $FF-prefixed; 0-based COLUMN, arg discarded
; LPOS(n) is POS(n)'s printer twin: same $FF alphabet, dummy argument and required
; parentheses, but it reads the printer column LPTPOS, not the screen's CSRX. (docs/lptverb-msx1-characterization.md)
; $9C is also OUT_TOKEN in the STATEMENT alphabet (see LPRINT_TOKEN).
LPOS_TOKEN      equ     $9C     ; LPOS(n) — $FF-prefixed; 0-based PRINTER column
TAB_TOKEN       equ     $DB     ; TAB(n) — PRINT item, ABSOLUTE column
SPC_TOKEN       equ     $DF     ; SPC(n) — PRINT item, RELATIVE n spaces
; Runtime control-flow state (page $E0).
; CURLIN, SAVTXT, ERRLIN, ERRTXT, OLDLIN and OLDTXT are the published cells and hold what MS-BASIC keeps there:
; a line is its number ($FFFF = a typed line), a place in the text is the separator before the statement (a `:`,
; or the end byte of the line before). OLDTXT = 0 is "Can't CONTINUE". Evidence: evidence/runcells_probe.out.
; Disk filename scratch. The FAT12 engine (basic/fat.asm)
; takes the 11-byte 8.3 NAME field directly (8 name + 3 ext, space-padded, upper
; case); the drive is in front of it.
; Evidence: basic/PROVENANCE.md §disk-BLOAD scratch FCB.
DISK_FCB        equ     $EF9B   ; DISK-ONLY: scratch name block (12 bytes)
DISK_FCB_DRV    equ     DISK_FCB        ; +0: the drive (0 = default, 1 = A, 2 = B)
EXT_DRV         equ     9               ; a device's number from here on is no drive (basic/extdev.asm)
DISK_FCB_NAME   equ     DISK_FCB + 1    ; DISK-ONLY: +1..+11: 8.3 name field (11 bytes)
; The disk ROM's slot id, which its INIT records, so the disk verbs can CALSLT the disk ROM's standard DSKIO ($4010)
; across slots (basic/fat.asm dskio_calslt). Unambiguous because the machine has
; exactly one external AB ROM. DISKSLOT_OK nonzero = a slot was recorded. (PROVENANCE.md §disk-ROM slot capture)
DISKSLOT        equ     $FB22   ; disk ROM slot id for CALSLT (1)
DISKSLOT_OK     equ     $FB21   ; nonzero = DISKSLOT valid (1 B; the disk ROM's drive count once INIT ran)
                                ; the reference's DRVINF (drive count; every reader tests nonzero)
; BSAVE/BLOAD ",S" VRAM select; dead outside a BSAVE/BLOAD. 1 = ",S" was given: the
; data bytes stream to/from VRAM (RDVRM/WRTVRM) instead of RAM, and the $FE header
; start/end/exec are VRAM addresses. Cleared at the top of every BSAVE/BLOAD parse.
VRAM_FLAG       equ     $F664   ; 1 = ",S" VRAM save/load (1) -- published DORES, idle
; SAVE / BSAVE program-image source-walk pointers; dead outside a SAVE/BSAVE. They
; drive do_save's source walk and disk_putword's word-emit.
DSV_PTR         equ     $EFE6   ; DISK-ONLY: SAVE: current source byte pointer (2)
DSV_END         equ     $EFE8   ; DISK-ONLY: SAVE/BSAVE: last source byte addr, inclusive (2)
SCAN_K          equ     FILNAM+1 ; SCANR's last SCREEN 2 run (2), FILNAM+1 $F867 as the VG-8020 keeps it
; Disk BASIC FILES scratch; dead outside a FILES listing. The disk ROM's own cell, inside
; its claim: under MS-BASIC the selector must not sit in a system variable ($FCAC is
; KANAST under Microsoft's BIOS, and a Japanese MSX typed kana after FILES).
FILES_OP        equ     $EFEB   ; DISK-ONLY: FILES: DISKOP_SEL_FILES / DISKOP_SEL_LFILES, from hkf_run to the end (1)
; An open file's state is in its block (FILTAB).
; Disk BSAVE on-disk binary-file header (MSX-BASIC file formats): 7 bytes, then raw
; data: [$FE][start:2 LE][end:2 LE][exec:2 LE]. Different from the cassette header
; (10x $D0 + 6-char name + addresses); the filename lives in the directory entry.
; Data bytes run start..end inclusive.
BSAVE_DISK_ID   equ     $FE     ; on-disk BSAVE binary-file marker
; On-disk TOKENISED-BASIC marker: a program SAVEd in the default (tokenised,
; non-",A") form is a single leading $FF followed by the in-memory program image
; (the line-link chain: [link:2 LE][lineno:2 LE][tokens...][00]
; per line, ending in a $0000 link word). Distinct from BSAVE's $FE. LOAD"filename"
; looks at it. (basic/PROVENANCE.md §disk LOAD)
BASIC_DISK_ID   equ     $FF     ; on-disk tokenised-BASIC program marker

; --- Phase 1.5: loader-side FAT12 engine over the STANDARD DSKIO ($4010) ----
; basic/fat.asm runs the FAT12 read+write engine host-side, driving the in-slot
; disk ROM's standard physical-sector entry DSKIO at $4010 across slots (CALSLT),
; so any standard MSX1 disk ROM (our own or a foreign one, e.g. the National
; CF-3300) services the loader unchanged. See basic/fat.asm. (basic/PROVENANCE.md §disk DSKIO host engine)
;
; DSKIO_ENTRY: the disk-ROM interface table's DSKIO offset. The standard MSX disk
; ROM header is 16 bytes, so the six fixed JP entries start at base+$10 (DSKIO),
; +$13 (DSKCHG), +$16 (GETDPB)... -- MSX2 Technical Handbook §5, disk-ROM interface
; (black-box CF-3300 cross-check, docs/archive/disk/expansion-protocol.md §3). Base $4000 for a page-1 disk ROM, so DSKIO
; sits at $4010. The loader needs only DSKIO + the on-disk BPB (no GETDPB).
DSKIO_ENTRY     equ     $4010   ; standard DSKIO entry (ROM base $4000 + $10)
; BPB field offsets within the boot sector (Microsoft FAT spec §3.1).
BPB_BYTSPERSEC  equ     11      ; bytes per sector (word LE)
BPB_SECPERCLUS  equ     13      ; sectors per cluster (byte)
BPB_RSVDSECCNT  equ     14      ; reserved sectors incl. boot (word LE)
BPB_NUMFATS     equ     16      ; number of FAT copies (byte)
BPB_ROOTENTCNT  equ     17      ; max root-directory entries (word LE)
BPB_FATSZ16     equ     22      ; sectors per FAT copy (word LE)
; FAT directory-entry field offsets + the end-of-chain marker (Microsoft FAT spec
; §3.2/§3.4).
DIRENT_FIRSTCLUS equ    26      ; first-cluster word (LE) within a dir entry
DIRENT_FILESIZE equ     28      ; file-size dword (LE) within a dir entry
EOC             equ     $0FFF   ; end-of-chain marker we write (Microsoft FAT §3.2)
;
; Scratch RAM (page-3 RAM, not part of the ROM image). The host buffers below sit
; at the diskless floor, $E36A..$E769: between TXTMAX (the disk build's text
; ceiling) and TXTMAX_NODISK, which is program RAM on a diskless machine. So they
; carry DISK-ONLY and `make ram-map-check` refuses any untagged cell there.
; disk.rom's own cell block sits on the floor directly above them, and basic-core
; RAM above that, capped at BASIC_WS_CEIL.
;
; CROSS-COMPONENT SHARING INVARIANT (read before moving any address here).
; zerobas-disk's SECTOR_BUF and WBUF are these two buffers: disk/disk.asm asserts
; SECTOR_BUF = FSECTOR_BUF and WBUF = FWBUF at build time. That is safe because
; no channel's data is held in either buffer between crossings: each disk.rom
; handler fills what it needs from the channel's FCB row (WRSEQ's held sector is
; tagged by the data buffer's header (DBUF_HELD / DBUF_TAG) and checked before every sector read). No channel's
; record is held in FSECTOR_BUF (RANDOM's lives at its block's +9, like every other
; mode's). A new crossing that can reach a buffer must take the full gate. BDOS
; ($F37D) and PHYDIO called from a user's machine code while a file is open are
; not bracketed and are outside the contract.
; disk.rom's own cells stay out of both buffers, directly above them on the
; diskless floor ($E76A.., under TXTMAX_NODISK); disk.asm asserts both edges.
; A foreign disk ROM's DSKIO scratch is outside our control and could in principle
; collide with this region; the CF-3300 keeps its work area in the $F2xx-$F3xx (MSX2 TH work area)
; sysvar block, clear of it, but that is an observed property of that ROM, not a
; guarantee.
;
; Two independent 512-byte sector buffers: FSECTOR_BUF holds the file's in-flight
; READ sector OR the data being accumulated for a WRITE; FWBUF is used by the
; FAT/dir metadata helpers (alloc / link / dir create/update) so a cluster scan or
; dir stamp never disturbs FSECTOR_BUF's in-flight data (as disk.asm's
; SECTOR_BUF/WBUF split).
; Evidence: evidence/bufaudit.py.
FSECTOR_BUF     equ     $ED95   ; DISK-ONLY: file data / read sector buffer ($ED95..$EF94; the CF-3300's)
; The word a program reads to find DSKI$'s sector: the MSX idiom
; PEEK(&HF351)+256*PEEK(&HF352). It names FWBUF and is written once by the disk
; ROM's install_basic_hooks (disk/kernel.asm), so a diskless build never touches
; it. It must not name FSECTOR_BUF, which is the open channel's staged data sector:
; a raw-sector verb and an open file would share one buffer (`DSKO$ 0,0` with a file
; open would write the file's records over sector 0). The reference's $EB95 is its
; directory/raw buffer, disjoint from its file-data buffer at $ED95, as here.
; $F34D..$F358 is idle on the machine and lies below the sysvar sweep's $F380 floor. (docs/spec-basic-dskio.md)
DSKBUF_PTR      equ     $F351   ; DISK-ONLY: word -> the DSKI$/DSKO$ sector buffer (2)
FWBUF           equ     $EB95   ; DISK-ONLY: FAT/dir metadata sector buffer ($EB95..$ED94; the CF-3300's)

; The shared FAT body (basic/fat-prim-body.inc) is assembled into the main ROM AND
; disk.rom and must not spell either ROM's private names, so it says FAT_DBUF /
; FAT_MBUF and each ROM binds them. Zero bytes (EQU).
FAT_DBUF        equ     FSECTOR_BUF     ; the body's data/sector buffer
FAT_MBUF        equ     FWBUF           ; the body's FAT/dir metadata buffer
; disk.rom keeps "the FAT image is dirty" in IMG_ST bit 7, inside its FAT image span.
; FAT12 geometry, filled by fat_mount from the on-disk BPB.
; FAT12 working scratch (transient within a single call).
; Read and write byte-stream state (fat_io_*): nothing in main or sub uses the read
; side; BLOAD's disk load and INPUT channels are disk.rom's own.

; --- D-LPTVERB: the printer column ------------------------------------------
; LPOS(n)'s source, and LPRINT's flush condition. 0-based: 0 = the printer head
; is at the start of a line.
;
; Maintained where the byte goes out (odl_put), not the statement: `LPRINT TAB(10);` leaves LPOS
; reading 10, and that padding is emitted through pchar by the PRINT item loop, so
; a counter incremented in the statement head would read 0 there. It is not CSRX:
; on a fresh machine the screen column and the printer column are both 0.
;
; Zeroed on CR ($0D). A lone LF is unmeasured: LF is simply not counted as an
; advance here (zero-on-CR-only and zero-on-CR-or-LF agree after CR/LF).
; LPTPOS is the reference's cell (C-BIOS's LPTOUT zeroes it on an abort, as the reference).

; PLAY (basic/mcl.asm) works in the published cells only: the voice blocks at VCBA and the cells in front of them. What it uses
; of a voice block:
PLV_LEN         equ     2
PLV_PACKET      equ     8
PLV_OCT         equ     15
PLV_NOTEL       equ     16
PLV_TEMPO       equ     17
PLV_VOL         equ     18
PLV_ENV         equ     19
PLV_IX          equ     PLV_LEN + 3         ; IX stands behind the string's cells
PL_X_KEPT       equ     2                   ; so many X may a voice be in when it has to wait
; and for DRAW and PLAY both:
MCL_LFTQ        equ     $00F6
MCL_PUTQ        equ     $00F9
MCL_STRTMS      equ     $0099
MCL_BREAKX      equ     $00B7
MCL_SETATR      equ     $011A
MCL_GETVC2      equ     $0153
MCL_NAME_MAX    equ     40                  ; a variable behind = or X, with the ; behind it
PL_ROOM         equ     8                   ; free bytes in its queue that a voice wants before each command
; H.TIMI ($FD9F) timer-interrupt hook: BASIC never writes it (hooks are for extensions);
; the music and the traps are C-BIOS's own interrupt work.
; The two prompt hooks, as the VG-8020 calls them: H.READ once the prompt is
; printed, H.MAIN before every line is read. openMSX's tape autorun waits on both.
; Unclaimed (a bare RET) on all four machines.
; Evidence: evidence/autorun_cell_probe.out, evidence/autorun_order_probe.out.
; --- BASIC-extension hooks the DISK ROM claims (D-MKHOOK) -------------------
; docs/archive/spec-basic-nodisk.md. On real MSX the main ROM owns the disk keywords' table
; and the disk ROM supplies their implementation through these, which is why a
; diskless machine tokenises `MKI$` and then answers Illegal function call.
; Unclaimed, the slot is C-BIOS's `ret` (its hook-area init $C9-fills
; $FD9A..$FFE7) and leaves CF as the caller set it, so "CF=0 -> no disk ROM" is a
; sound test.
H_MKI           equ     $FE30   ; MKI$ handler (disk/kernel-date.asm hk_mki)
H_MKS           equ     $FE35   ; MKS$ handler
H_MKD           equ     $FE3A   ; MKD$ handler
; field.asm's three verbs; addresses measured on the CF-3300 by un-claiming each
; cell and seeing which verb starts answering ERR 5 (consecutive, 5 apart).
; Evidence: evidence/hookid_probe.py.
H_FIELD         equ     $FE2B   ; FIELD handler
; GET / PUT's record I/O. $FE80 is the cell the CF-3300's disk ROM claims and its
; main ROM enters once per GET / PUT, after its own "File not OPEN" check. Our
; contract: A = 0 GET / 1 PUT, C = the channel, TEMP2 = the cursor past `#n`;
; the handler (disk/kernel-chanrand.asm hk_dget) parses `,r` itself, as there.
; Evidence: evidence/getputhook_run.out.
; MS-BASIC's channel hooks, called as BASIC calls them (docs/archive/disk/disk-basic-hooks.md)
H_LOF           equ     $FE9E   ; LOF of the file at the block HL, into DAC

; H_ERRP: called for every error that is reported, with E = the code and HL = the list of texts (basic/errtext.asm);
; the disk ROM prints the text of its own codes, 60..71, through it.
; H_ERRF: called next, and for a break, with HL = the text about to be printed.
; NEWKEY ($FBE5): the published MSX key-matrix work area, 11 rows, ACTIVE LOW
; (0 = pressed; C-BIOS seeds it $FF at boot). Row 6 bit 0 is SHIFT. The KEY trap
; itself needs no hook: the BIOS keyboard scan diverts a trapped function key on
; the published cells (docs/concepts/interrupts-and-traps.md).
; Evidence: evidence/herro2_run.out.
; INTFLG / BASROM -- published work-area cells ISCNTC reads.
; INTFLG is a latch the keyboard interrupt sets, on both machines: 4 = STOP, 3 =
; CTRL-STOP, still set ten frames after the release.
; Evidence: evidence/intflg_isr_run6.out.

; --- Phase 2: MAXFILES per-channel context blocks --------------------------
; A channel's disk-engine state is an MSX-DOS FCB in disk.rom: OUTPUT / APPEND,
; RANDOM and INPUT each keep one in the channel's 37-byte FCB slot, at the CF-3300's
; place in the disk work area (disk.rom's dout_row), and LOF / LOC ask disk.rom.
; Main and sub keep no per-channel engine state.
; A context block is just the 9-byte FCB header and the record, no data-buffer
; save copy: the reference charges 267 B per channel (less than one sector), so it
; treats the shared sector buffer as a cache (docs/chancost-cf3300-characterization.md).
;
; The file table is MS-BASIC's file area: FILTAB = MEMSIZ + 2 =
; min(HIMEM,the text ceiling) - (MAXF+1)*267, above the string space. FILTAB's table holds each
; block's address (filtab_fill, ms_blk).
FCH_CEIL        equ     15      ; the reference's MEASURED ceiling (exactly 15)
; The record must travel with the channel: basic/field.asm relies on a field's
; bytes living in the channel's context. fat_restage_channel handles mode 1 (INPUT)
; and 2 (OUTPUT) and returns for everything else, and fat_detach_channel flushes
; only mode 2, so a RANDOM channel is outside both; without the record in the block,
; `F$` on #1 returned #2's record and `LSET F$` + `PUT #1` wrote #2's bytes into
; #1's FILE.
; The cost is the reference's own: both references charge exactly -267 B per
; channel at every MAXFILES step (the VG-8020 even when diskless), reserved up
; front and not sized by LEN=. OPEN adds only 11 B. 267 = 256 + 11.
FCH_RECMAX      equ     256     ; the largest record (the OPEN LEN= domain is 1..256)
; The block is the reference's shape: a 9-byte header and the 256-byte record, 265 B (docs/spec-fcbshape.md §7)
; (the `VARPTR(#n+1) - VARPTR(#n)` stride both references measure); MAXFILES
; charges 267 a channel (the 2 extra bytes are the FILTAB word the references keep
; per channel; zerobas reserves them above the blocks, contents not yet kept).
FL_DEV          equ     4       ; a block's device byte
FCH_HDRSZ       equ     9       ; the FCB header: mode +0, device +4, position +6
FCH_BLKSZ       equ     FCH_HDRSZ + FCH_RECMAX      ; 265: the block, and the stride
FCH_CTXSZ       equ     FCH_BLKSZ + 2               ; 267: what MAXFILES charges
; --- Phase 2c slice 1: random-access FIELD table + fielded-read scratch -----
; A FIELDed string variable's own [len][ptr] descriptor points into the channel's record
; buffer (block+9+offset): FIELD writes the descriptor, a read is an ordinary variable
; read, and LSET / RSET write through it in place. No side table or read scratch is
; needed; only FLD_END remains. (PROVENANCE.md §random-access records)
; Evidence: evidence/clearmax_run.out, evidence/fieldram_run.out.
FLD_END         equ     $F019   ; DISK-ONLY: FIELD: the end of the channel's record, block+9+reclen -- ERR 50's bound (2)
; --- Phase 2c slice 2: GET/PUT random-record I/O scratch -------------------
; Transient scratch for one GET/PUT statement (one runs at a time, so it is not
; per-channel). The disk-position walk keeps its loop state here because
; read_sector/CALSLT clobber every register. Only disk.rom's record engine (hk_dget)
; uses these, through the generated disk/basic-resident-abi.inc; they are declared here
; so the RAM map has one owner.
GP_SEC          equ     $F07B   ; DISK-ONLY: file logical-sector index of the record (2)
GP_WITHIN       equ     $F07D   ; DISK-ONLY: byte offset of the record within its sector (0/256, 2) (2 B)
GP_CLUS         equ     $F07F   ; DISK-ONLY: current cluster during the chain walk (2)
GP_CLIDX        equ     $F081   ; DISK-ONLY: cluster steps still to walk (2)
GP_SECINCL      equ     $F083   ; DISK-ONLY: sector index within the final cluster (1)
GP_PHYS         equ     $F084   ; DISK-ONLY: resolved absolute physical sector (2)
GP_FLAGS        equ     $F088   ; DISK-ONLY: bit0 = extend (PUT allocates; GET does not) (1)
; --- Phase 2c: random-record LEN= (OPEN..AS #n LEN=r) ----------------------
; The random record length, per channel. FCH_RECLENS is a per-channel word array
; [0..FCH_CEIL] (a channel opened without LEN= defaults to 256); GP_RECLEN is the active
; channel's value, loaded from FCH_RECLENS[the file] at the start of each GET/PUT
; record calc. The length is parsed and validated at OPEN (basic/files.asm).
FCH_RECLENS     equ     $EFA7   ; DISK-ONLY: 32 B ($EFA7..$EFC6)
GP_RECNO        equ     $EFCB   ; DISK-ONLY: 4 B ($EFCB..$EFCE): GET / PUT's record number,
                                ; 1-based, 32 bits (the CF-3300's record is 1 .. 2^32-1).
                                ; Written by disk.rom's rnd_parse / hk_dget, read nowhere else.
GP_RECLEN       equ     $F09A   ; DISK-ONLY: active channel's record length (word), loaded per calc
FILES_HIT       equ     $F09D   ; DISK-ONLY: FILES: 0 none matched / 1 some / 2 a disk error (1)
; --- Tier-3 cassette name-matching (CLOAD"name" / LOAD"CAS:name" / RUN"CAS:" /
; MERGE"CAS:"): docs/archive/tape/docs/spec-cas-tier3-cload.md Item A.
; The control stack is one descending pool; frames are GOSUB_FRAME and FOR_FRAME bytes.
; The pool runs DOWN from STKTOP and collides with the variable/array region at STREND, so the
; reachable depth responds to CLEAR and to HIMEM. (docs/control-stack.md §1)
;
;   [VARTAB .. STREND)  variables + arrays, growing UP
;        [ the free gap ]
;                            control frames, growing DOWN   <- SAVSTK
;   STKTOP
;   (STKTOP .. MEMSIZ]      the string space
;   [FILTAB .. C)           the file blocks          C = min(HIMEM,the text ceiling)
;
; SAVSTK (published) is the newest frame, and the stack of a statement starts under it, as on the references. Each frame
; starts with its token, so a search walks up from there: NEXT over FOR frames only, RETURN over them to the first GOSUB.
; The zero word under STKTOP ends it. Evidence: evidence/frames_probe.out.
; A FOR frame, from its token up: the address of the variable's value (a scalar does not move), the comparison of variable and
; limit that ends the loop (0 none), the variable's type, the step and the limit (8 bytes each), CURLIN of the FOR and the text
; behind it. An integer loop's step and limit are the last four of the sixteen bytes, as on the references.
FOR_FRAME       equ     25
FOR_INT         equ     12
; --- CTL_STACK_MARGIN: what the pool leaves for the MACHINE STACK ------------
; SP descends from the pool's frontier, so the frontier cannot be allowed down to STREND:
; the next expression the evaluator parses would run below it and into the arrays.
; A language-visible constant: it is the difference between the GOSUB depth this reports
; and the depth the references report (4051 on the VG-8020, 3282 on the CF-3300, against
; ~26-32 KB of gap), so it costs about 130 frames out of several thousand. Sized against the
; deepest expression the battery drives -- `parennest` at 32 nested parentheses and
; 16 nested string functions -- with room to spare, because too small a reserve fails as
; silent memory corruption, not an error.
; STK_EVAL_RESERVE is the evaluator's reserve (basic/expr.asm stk_guard), a different
; quantity: it only has to hold what runs below a factor that already passed the guard
; (the deepest leaf and an interrupt), not a whole statement's stack under a frame push.
; Its safety floor is the deepest write below any passing test (76 B, in the string GC)
; plus 8. It is set to the VG-8020's absolute edge: right after an edge DIM, shapes such as
; `A%(X)=12345` and `PRINT"[";"OK";"]"` fit exactly where the VG-8020 fits them (never
; refuse what the VG-8020 completes), and a PRINT of numeric items is the residual slope.
; Gated to the byte by dimedge-acceptance rows eval-p4-* / eval-p5-*. (docs/spec-basic-deepexpr-guard.md §4)
; Evidence: evidence/deepctl_edge_probe.py, evidence/flatedge_probe.py, evidence/guardattr_probe.py,
;   evidence/stackcorrupt_run.out.
STK_EVAL_RESERVE equ   119    ; see stk_guard; checked by stackcorrupt's leaf rows
; What a FOR and a GOSUB (or a trap) want free between the variables and SAVSTK, their
; own frame of FOR_FRAME / GOSUB_FRAME bytes included: the VG-8020's to the byte, at every
; depth. What is left below the frame, 125 and 127 bytes, is more than STK_EVAL_RESERVE and
; STK_ALLOC_RESERVE ask. On a refusal the pool is emptied (out_of_memory).
; Evidence: probes/basic/basic_probe_memedge.py.
FOR_ROOM        equ     148
GOSUB_ROOM      equ     132
; --- STK_ALLOC_RESERVE: what a new variable or array leaves under the live stack ----
; var_room (basic/varfind.asm) refuses a table that would end less than this below SP. It has to hold what
; runs without a passing stk_guard; the deepest such path is the line editor in direct mode, 92 B below the
; pool's top with PLAY running.
; The value is the VG-8020's to the byte. One rule gives both of its edges: `DIM A%(X)` as a statement fits
; from FRE(0) - 108 / - 107 (the two parities), and an array made in the middle of an expression
; (`Z#(1,1)` in 0 / 5 / 15 / 30 parentheses) from 1106 / 1136 / 1196 / 1286. One less or one more moves the first.
; Evidence: evidence/autodim_edge_probe.py, evidence/dimedge2_probe.py, evidence/dimedge2_run.out.
STK_ALLOC_RESERVE equ   110
; --- STK_STORE_RESERVE: what the LINE STORE leaves (D-DIMRESERVE S3) ----------
; Measured to the reference's own edge, which is safe because it is above
; STK_ALLOC_RESERVE: after lnblank's crf shrink (`CLEAR 300,TXTTAB+1000`, then
; `99 REM Z`) the VG-8020 stores `20 REM` + 13 B and refuses + 14.
; Evidence: evidence/storeedge_after.out, evidence/storeedge_probe.py.
STK_STORE_RESERVE equ   135
GOSUB_FRAME     equ     7       ; [GOSUB token][the trap's entry in ZTRAP, or 0:2][CURLIN:2][where to go on:2]
; COPY "src" TO "dst" keeps the source's drive (disk/equates.inc COPY_SRCDRV, the byte before) and name while the
; destination's take DISK_FCB: the head of the FCB its search reads.
COPY_SRC        equ     $EFD6   ; DISK-ONLY: the source's 11-byte 8.3 name field
; The MSX ERR code of the LAST DSKIO failure, mapped by dskio_calslt (2 not ready -> 70,
; 0 write protected -> 68, else 69), cleared by every successful DSKIO and at every disk
; statement; the disk ROM raises it. (docs/spec-basic-diskerr.md)
DISKOP_ERR      equ     $FC9A   ; DISK-ONLY: ERR code of the last DSKIO failure, 0 = none (1)
; --- D-STRADDLE: the random-record PASS cursor (2026-09-06) -----------------
; A record whose span crosses a 512-byte sector boundary is written in TWO passes, and
; these two words are the state that has to survive `frnd_locate`, `read_sector` and
; `write_sector`, which clobber every register.
GP_SRC          equ     $EFC7   ; DISK-ONLY: pass cursor into FSECTOR_BUF (2)
GP_LEFT         equ     $EFC9   ; DISK-ONLY: record bytes still to move (2 B)
; --- DEF FN: the running call's formals ---------------------------------------
; They live in PARM1 ($F6E8), not in the variable table: `X=5 : P=VARPTR(X) : DEF FNA(X)=PEEK(P)` reads 5 on both
; references. PRMSTK ($F6E4), PRMLEN ($F6E6), PRMLN2 ($F74E) and PARM2 ($F750) are used as there too
; (basic/deffn.asm). Both areas are 100 bytes, which is 9 of the longest formals: a tenth is ERR 5 at the call.
; A formal is shaped as a variable's entry, so one search serves both (basic/varwalk.inc).
FN_ENTRY        equ     12              ; an argument waiting on the stack: [type][name:2][value:8][its number]
FN_MAXP         equ     9
; DATA / READ / RESTORE state. The reference stores DATA items as verbatim ASCII text
; (`data 5,6` -> $84 $20 '5' ',' '6'), so READ parses ASCII from the stored program at
; run time and walks the $84-tagged statements.
; Its whole state is the published pair (cbios/src/systemvars.asm), with the VG-8020's contents:
;   DATPTR  where READ goes on: the last item's end, or the zero in front of a line
;   DATLIN  the number of the line the last item was found in
; Evidence: evidence/datlin_probe.py.

; --- Math float pack, slice F1 RAM ----------------------
; Own-choice RAM for the float pack: transient scratch, dead between uses.
FACTYP          equ     $F663   ; 2=int / 4=single / 8=double (1)
                                  ; the reference's VALTYP (the same 2/4/8 code; = VALTYP_PUB)
; FAC is the published DAC: the 8 bytes are the same MSX BCD layout as the tokenised
; literal and as DAC. Every FAC user is offset-internal (FAC+0..+6) and FACTYP is
; addressed on its own (cl_shift, dac_dbl), so nothing depends on FAC
; sitting after FACTYP.
FAC             equ     $F7F6   ; float accumulator = DAC: value bytes as tokenised (8)
    IF DAC != FAC
                db      DAC_MUST_BE_FAC
    ENDIF
; The published accumulator and type byte, as USR machine code sees them
; (probes/basic/basic_probe_usr.py): an integer argument at DAC+2..3 with VALTYP 2, a
; float as the whole DAC with VALTYP 4/8, HL = DAC and A = VALTYP on entry; the RESULT is
; read back from DAC per VALTYP. zerobas's own private `VALTYP` ($E0C8) is a different
; variable (numeric vs string), hence the _PUB name.
; Evidence: evidence/usrdac_probe.py.
VALTYP_PUB      equ     $F663   ; published value type: 2 int / 4 single / 8 double (1)
; MS-BASIC's second math-pack operand, where a disk ROM hands one to the math entries
; (basic/mathpub.asm). The float operations use it the same way:
; they are read on entry, before any of it runs.
; (ARG, cbios/src/systemvars.asm: a double, and one byte behind it for its guard digit.)
; The formatter's output lives in the published FBUFFR, one byte in: the VG-8020 keeps a
; 00 at FBUFFR+0 and the text from FBUFFR+1, so FOUTBUF = FBUFFR+1 puts a formatted
; float's digits exactly where the reference's are.
; The math functions' scratch (MATH_T, MATH_A, MATH_X) is on it too, as the reference
; also uses FBUFFR as scratch during SIN. (docs/spec-basic-addr29.md)
; Evidence: evidence/fbuffr_probe.py, evidence/fbuffr_run.out.
FOUTBUF         equ     FBUFFR+1 ; HEX$, OCT$ and BIN$ make their digits here; the maths' three doubles (24)
; --- The float operations' scratch --------------------------------------------
; docs/mathpack.md. The operands are DAC and ARG, packed doubles with a guard digit behind
; each (basic/dacmath.asm).
; HOLD8 (cbios/src/systemvars.asm): fp_mul's multiples (32) and product (15), fp_div's quotient
; (8, where the product is).
MP_T            equ     HOLD8   ; fp_mul: DAC's digits times 1, 2, 4 and 8, packed (4 x 8)
MP_ACC          equ     MP_T+32 ; fp_mul: the 28-digit product, packed, MSD first (14, and one for the shift)
FO_DIG          equ     HOLD8   ; basic/numtext.asm: the digits, one a byte (14), the format byte and the exponent
FPD_N           equ     $F7DE   ; fp_div: how many of the eight bytes take part (1)
; Small general scratch cells, grouped so each use is documented once (float-arith.asm
; headers name which routine owns which cell).
MULCAND         equ     $F82A   ; mul16x16_32: multiplicand operand (2)
MULTPLR         equ     $F82C   ; mul16x16_32: multiplier operand, shifted in place (2)
MUL32           equ     $F82E   ; mul16x16_32: 32-bit unsigned product, LE
                                ; (low16 then high16) (4)
                                ; $FD09, slot 0's own SLTWRK page-0 entry (MSX2 TH ch.5 sec.7: a ROM's own work cell), is the MSX2's
                                ; RAM disk's: MEM_SLOT, cbios/src/basic_ramdisk.asm. Its second byte is ours:
ZB_HOST         equ     $FD0A   ; ZB_HOST_SIG while zerobas BASIC hosts the disk ROM, written at the start before the cartridge scan (1 B)
ZB_HOST_SIG     equ     $42     ; NOT-A-CELL: "B"
SUBSLOT2        equ     $FD0B   ; unused: no code reads or writes it (1 B)
GRP_HDR         equ     GRPHED  ; 1 = a CHR$(1) header is pending on the GRP: channel (the next byte draws
                                ; glyph byte-64), or held back by OUTDLP for a non-MSX printer. Cleared by OPEN
                                ; "GRP:"; GRPPRT and bios_outdlp keep it. One flag, shared with CHPUT's
                                ; CNVCHR, as on the VG-8020 and CF-3300 (1 B)
                                ; Evidence: evidence/GRPHDR_run1.out.
; --- Math pack slice 2e RND_SEED (docs/spec-basic- -------
; mathpack-slice2.md §15.3. The RND generator's persistent 14-digit LCG state, packed BCD (2 digits/byte,
; MSD-first, as a double's digits), 7 bytes. It must survive
; arbitrary statements between calls, so it cannot reuse transient math scratch. It is the published RNDX+1
; (below). Reset to packed(S0) by clear_vars (basic/vars.asm): NEW / CLEAR / RUN and cold boot.
; Evidence: evidence/rndx_probe.py.
RND_SEED        equ     RNDX+1  ; packed BCD, MSD-first, 7 bytes ($F858..$F85E)
; --- Math float pack, slice F3 S3a RAM ------------------
; docs/concepts/variables.md.
VARTYPE         equ     $F87C   ; var_name_key: the resolved type (2/4/8) of the just-parsed name's suffix
                                ; (unsuffixed -> the per-letter default type, DEFTBL). Read by ev_f/
                                ; ev_f_varptr/ex_let right after var_name_key. Over NLONLY (idle on zerobas and
                                ; C-BIOS) (1)
; --- Math float pack, slice F3 S3b RAM ------------------
; docs/concepts/variables.md. The per-letter DEFTBL: a 26-byte map (index name0-'A', A..Z)
; holding the default type of an unsuffixed name starting with that letter: 2 int / 4 single / 8 double /
; 3 string (DEFTBL_STR). Written by DEFINT/DEFSNG/DEFDBL/DEFSTR ranges (ex_deftype, usr.asm); read by
; var_name_key. Reset to all-8 (double) by
; clear_vars at INIT/RUN.
; It sits at the published address and uses the references' encoding (a float type code), so
; PEEK($F6CA + letter) reads a variable's default type. (docs/spec-basic-deftbl-strcode.md)
; --- DEFTBL_STR: the DEFtbl's STRING code ----------------------
; 2 int / 3 string / 4 single / 8 double: what PEEK($F6CA+letter) reads, and also the type
; byte of a variable's entry (ARY_TYPE), where it is the size of the value.
; A string name must not reach code that stores a number: DEFSTR I:FOR I=1 TO 3 would write
; a byte of FAC over a string entry's descriptor. Each place checks:
;   ev_f_name  -> ev_f_svar for a string name; the other names keep a number type
;   FOR/NEXT   -> ex_for's `cp DEFTBL_STR` (basic/program.asm), at parse time as the
;                 references do (`DEFSTR A` / `FOR AB=1 TO 3` is ERR 13)
;   var_name_key's table vnk_types gives DEFTBL_STR for an explicit `$` suffix, so
;                 `B=1+A$` is Type mismatch as on the references.
DEFTBL_STR      equ     3       ; an unsuffixed name of this letter is a string
                                ; var. A namespace-P code: never hand it to the chain (ARY_TYPE) or to a `ldir` count.
; --- Math pack slice 1a RAM ------------------------------
; docs/spec-basic-math-pack.md §9.2.
; --- The math functions' scratch (docs/mathpack.md §2) -----------------------------
; SQR ATN EXP LOG ^ SIN COS TAN never run at the same time, and nothing evaluates or formats while one
; does, so three doubles share the formatter's output buffer. The small cells are behind it, with fp_div's.
MATH_T          equ     FOUTBUF         ; a passing double; the polynomials' variable (8)
MATH_A          equ     FOUTBUF+8       ; the reduced argument (8)
MATH_X          equ     FOUTBUF+16      ; SQR's argument, TAN's other half, ^'s y while LOG runs (8)
MATH_N          equ     FPD_N+12        ; ^'s exponent (int16); the sign of ATN's argument (2)
MATH_J          equ     FPD_N+14        ; a polynomial's coefficients left, ^'s mode (1)
; EXBRSA ($FAF8): the published MSX2 work-area cell for the MSX2 SUB-ROM slot id. C-BIOS writes it on an MSX2;
; both MSX1 references leave it 0. Kept as a documented address (MSX2 TH work-area map).
; Evidence: evidence/subsig_probe.out.

; --- D-WSZERO S11 (2026-10-15): the host-fit guards ---------------------------
; Transient cells moved into idle published bytes. Each guest's last byte must stay below its host's next
; neighbour; a widening that runs into the reference's next cell fails the build here.
; Evidence: evidence/s11_plan.md.
    IF BUFTX < STRSCR + 9 || GFX_DEXP + 40 > BUFTX + 57
                db      S14D_BUFTX_GUESTS_OUTSIDE_THEIR_57_BYTES
    ENDIF
; --- D-WSZERO S12: the overlay-fit guards --------------------------------------
; Transient cells overlay four hosts whose own users provably never run while they are live: BUF (the graphics
; draw-phase cells DRAW never touches), the DEF FN shadow slots (statement-only cells with no
; expression evaluation in their live range), the float operations' scratch (leaf routines that never nest),
; and FBUFFR's idle bytes. Each guard pins a layout fact one of those proofs relies on.
; Evidence: evidence/s12_plan.md.
; co-live pairs (one routine holds both): they may NOT share a byte
    IF MATH_X + 8 > FOUTBUF + 24 || FPD_N < FOUTBUF + 24 || MATH_N < FPD_N + 1 || MATH_J + 1 > DAC
                db      THE_MATH_SCRATCH_OUTSIDE_ITS_HOSTS
    ENDIF
; --- D-WSZERO S14a (2026-10-16): the overlay-fit guards ------------------------
    IF RVDESC != TEMPBASE || TEMPBASE + 3 != FRETOP
                db      S14A_RVDESC_MUST_BE_DSCTMP_AT_THE_TEMP_POOLS_TOP
    ENDIF


; --- D-WSZERO S14c (2026-10-16): the WSTX guards ---------------------------------
    IF LINEBUF + 1 + STRMAX != WSTX
                db      S14C_SOMETHING_AN_EXPRESSION_RUNS_NOW_REACHES_WSTX
    ENDIF
; --- D-WSZERO S14d (2026-10-16): the BUFTX guards --------------------------------


