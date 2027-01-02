# Changelog

All notable changes to C-BIOS are listed here, one line per change. The
format follows [Keep a Changelog](https://keepachangelog.com/en/1.1.0/).
Every pull request that changes behaviour adds its line under
**Unreleased**; at release time that section gets the version number and
date.

## [Unreleased]

## [0.40a] - 2027-01-02

### Added
- A user manual in doc/manual: machines and ROM files, BASIC, disks and drive letters, MSX-DOS, tape, music, kanji and Arabic, and known limits

### Changed
- doc/cbios.txt has the full notice of Pubdic+, the source of the kanji dictionary's words

## [0.40] - 2027-01-01

### Added
- Typing kanji on the MSX2+ and turbo R machines: after CALL KANJI, CTRL+SPACE opens an input line that turns sounds into kanji, with a dictionary that remembers choices. It is a new ROM, cbios_kanji_dict.rom, in slot 0-3, and programs can use it through MSX-JE. The words are from Pubdic+
- Arabic MSX1 and MSX2 machines: a ROM with joined Arabic letters, text from right to left, typing with the CODE key and 13 CALL statements such as ARB1 and LATIN
- The turbo R machines have an MSX-DOS 2 ROM of their own, cbios_dos2_msxtr.rom, which does as version 2.31 of the FS-A1GT. The cartridge stays 2.20
- Nextor 2.1 and 3.0 start: the keyboard entry at `$0D89` that they call ([#28]), and our disk ROMs give way to a newer kernel

### Changed
- openMSX: slot 0 of the MSX2+ machines is expanded, with the main ROM in 0-0
- CLS and CLRSPR on an MSX1, and CLRSPR on MSX2 and up, take as long as on real machines. They were faster, and a few cartridges stopped there
- VERIFY ON costs less time: a write of 16 KB takes 1.7 seconds instead of 7.3. VERIFY OFF works under MSX-DOS 2
- Deleting several files writes each directory sector once, and a write-protected disk asks once

### Fixed
- **One drive as A: and B:, under MSX-DOS: `DEL B:*.*` could empty the disk of A:. A Y and Enter typed ahead also answered the question for the disk of B:**
- **Two drives: a write error on the drive that was not in use said nothing, and the data was lost**
- **BSAVE said nothing when its first sector could not be written: the file was damaged**
- **MSX-DOS 2: LSET and RSET on a text constant changed the program**
- **MSX-DOS 2: OPEN ":" FOR OUTPUT could overwrite the file that the statement before had named**
- **MSX-DOS 2: a file whose name begins with character 229 was lost as soon as it was made**
- **MSX-DOS 2: after Abort at a disk error, closing a new file could write over another file's directory entry, and other files could stay in use**
- **CALL SYSTEM in the kanji mode or after CALL MUSIC broke MSX-DOS**
- A disk with an unreadable sector in the first copy of its FAT works, from the second copy. MSX-DOS 2 also saves a file when only the second copy cannot be written
- Disk errors come from the statement or call that causes them, with the right drive. After a SAVE, BSAVE or COPY that fails, the next one works and no half file looks whole
- Two drives: DEL of a long file on B: took over two minutes
- One drive as A: and B:: CLOSE asked for more disks than it needed
- FMAKE refuses a name that no file can have, such as `A+B`; COPY and REN no longer make a file NUL
- PRINT# went to the printer after LFILES under MSX-DOS 2
- RESUME NEXT goes on after a SAVE that failed
- MSX-DOS 2: BSAVE and BLOAD with ,S are five times faster. COPY of a picture takes a path
- Beside another maker's disk ROM: LSET and RSET no longer hang, programs in text load after MAXFILES, CLEAR or CLOSE, RUN with ,R keeps the files open, and FIELD gives the right error
- The system disk of the FS-A1GT starts on an MSX1
- SHIFT held at the start counts for the first disk ROM only, and MSX-DOS 2 beeps for it too
- Kanji mode: GRAPH and KANA, PRINT and the key line on graphics screens, file names with kanji, PRINT USING, and LPRINT to a kanji printer
- MSX2 and up: calls that set a screen mode or a page wait for the end of the picture, and a cartridge starts at the moment it does on a real machine. Eight cartridges did not start
- CALSLT leaves the flags in AF' that programs count on
- Calls of addresses inside the BIOS and BASIC that cartridges make: `$0115`, `$0171`, `$0800`, `$1504`, and the integer routines at `$3193`, `$31E6` and `$323A`
- STOP pressed during INPUT$ or at "Insert diskette" left BASIC paused
- X-BASIC's PAINT with a border colour above 15
- INT of a number between -1 and 0 is an integer, a number with a line feed in it is read by INPUT#, and a number out of range gives its error before a missing bracket does

## [0.39] - 2026-12-31

### Added
- Japanese keyboard: KANA, with its lamp, and GRAPH; kana typed in Latin letters on MSX2 and up. International keyboard: GRAPH, CODE and the accent key
- The CAPS key works, with its lamp, and a key clicks when it is pressed
- Machines whose BIOS, RAM, sub-ROM or disk ROM are together in one expanded slot start, with MSX-DOS too
- More fixed addresses of the BASIC ROM that games, compilers and X-BASIC call

### Changed
- The start goes straight from the logo to BASIC. The page with the version of C-BIOS is gone
- The question for the date at the start has the order of the machine's country: day, month or year first
- A machine with a disk drive beeps once as it starts
- CLEAR gives a program the memory up to &HF37F on a machine with a disk drive. A program that takes the disk's own part gets Disk offline from disk statements
- MSX-DOS 2: files are copied up to three times as fast
- COPY of a picture from or to a disk file is three times as fast on MSX2 and up
- openMSX: the MSX2+ and turbo R machines have the AY8910 sound chip type

### Fixed
- **Tapes written by C-BIOS did not load on other MSX machines**
- **Two disk drives with files open on both: a sector of A: could be taken for one of B:, read wrong, and written back**
- **Two disk drives with disks of different formats and files open on both: the disk in B: was damaged**
- **KILL and NAME with a quote or CHR$(0) in the name worked on another file: KILL "A"+CHR$(34)+"B" deleted A**
- **After the error for KILL, NAME or COPY of an open file, the data written to that file was lost**
- **LSET and RSET on a text constant changed the program**
- A program that leaves a FOR loop with GOTO and starts it again ran out of memory after about 900 times
- SAVE, OPEN, COPY and BSAVE on a disk with a full directory said nothing
- A disk that is taken out or cannot be read in the middle of file work: the right error, and no records lost; Ignore under MSX-DOS loses only the bad sector
- A file cannot get the name of a device, such as CON
- MSX-DOS programs get the minutes of the time on machines with a clock chip
- An MSX-DOS disk no longer hangs a machine with less than 64 KB
- BASIC again from MSX-DOS, CALL SYSTEM, and MSX-DOS disks on the turbo R: several hangs and restarts
- MSX-DOS 2: old data showing up as directory entries, paths of more than 63 characters, a bad sector in the first FAT, and which error a wrong file name gives
- OPEN "GRP:", "CRT:" and "LPT:" beside another maker's disk ROM were Bad file name
- Error handlers and traps: their order, RESUME NEXT behind every kind of statement, and CLEAR in a handler
- CTRL+STOP ends WAIT, INPUT$ and a waiting PLAY
- INPUT#, PRINT USING, IF, RENUM, STRING$, DEF FN, and PRINT to files and the printer: many details
- PAINT, DRAW, CIRCLE, PUT SPRITE, COPY and SCREEN 10 to 12: many details. COPY SCREEN works, and so do X-BASIC's PAINT in SCREEN 5 and up and its ON SPRITE GOSUB
- The screen editor, also the kanji screen's: graphic characters, insert mode, CTRL+N, CTRL+F and CTRL+B, and the cursor when the key line comes on
- KEY ON with a wrong value at &HF3B1 crashed the MSX1
- Long fills and CLS in SCREEN 2 and 4 kept the interrupts off: the music stood still
- FM music: CALL VOICE with an array, notes shorter than 1/64 on the turbo R, and which strings are errors
- BEEP on the turbo R lasts as long as it should
- ENASLT with a sub-slot of slot 0, 1 or 2 switched slot 3's sub-slots
- GTPAD 8 to 19 and CHGMDP lost IX; INITXT, INIT32, INIGRP, INIMLT and CHGMOD leave the registers that games count on

## [0.38] - 2026-12-28

### Fixed
- Disk BASIC: a program could open disk files with number 7 and higher. That could make the machine restart and damage the disk in drive B:. It is Bad file number now, as on a real machine
- make.bat builds the MSX-DOS 2 ROM

## [0.37] - 2026-12-27

### Added
- BASIC, in every machine: C-BIOS BASIC version 1.0 on MSX1, 2.0 on MSX2, 3.0 on MSX2+ and 4.0 on MSX turbo R, from zerobas. It has every statement and function of the MSX BASIC of that generation, the RAM disk on MSX2 and up, and works with cartridges that need the BASIC ROM. The source is in src/basic
- Disk BASIC on every machine with a disk drive
- MSX-DOS 2 with Disk BASIC 2 on the MSX turbo R, in cbios_dos2.rom, and as a cartridge for MSX2 and MSX2+: the C-BIOS_MSX-DOS2 openMSX extension. The files of the MSX-DOS disk are not included; zerobas-dos (https://github.com/andete/zerobas-dos) has free ones
- FM music in BASIC: CALL MUSIC and the other statements, in every music ROM
- CALL KANJI with the kanji text screen, PUT KANJI and the kanji string statements on MSX2+ and turbo R, in cbios_kanji_driver.rom; typing kanji by their sound is not there
- CALL PAUSE, PCMPLAY and PCMREC on the turbo R
- MSX turbo R machines for Europe and Brazil and an international one, next to the Japanese one
- Two disk drives, A: and B:, without changing disks: on the MSX2 machines with a disk drive, and in the C-BIOS_Disk_2drives openMSX extension
- The kanji font on every MSX2+ and turbo R, also outside Japan

### Changed
- A machine without a cartridge starts BASIC; the "No cartridge found." screen is gone
- The start-up logo slides in on MSX2+ and turbo R, and the turbo R's says so
- The disk ROM is zerobas's next one: it works as the second disk ROM beside an MSX-DOS 2 cartridge, drives two disk drives, takes no interrupts between the sectors of a transfer, edits the line of the start-up's date question, and has the entry $4029, which stops the motors
- The openMSX machines start with the RAM contents of a real machine after power-on, not all $FF: some cartridges crash on that

### Fixed
- A cartridge starts with the stack, the interrupt mode and the moment in the frame of a real machine; some games stopped or showed nothing
- An interrupt during a sub-ROM routine used 8 bytes more stack than needed: Gakuen Monogatari, which keeps code right below a small stack, could crash
- $016B returns on an MSX1, where 1942 calls it
- Tape: CTRL+STOP ends a load at once, a saved block is on the tape as a real machine writes it, and tapes with gaps between the blocks load
- The turbo R switches its sound on when it starts
- The logo left bytes behind in video memory that a game could show
- CHPUT, PINLIN, INLIN and QINLIN: the cursor's column for the printer, lines of 254 characters and graphic characters as on a real machine
- A disk error in the sub-ROM's block transfers reaches BASIC's error handler, also from a cartridge
- GTPAD no longer takes two readings of the pen that are far apart for equal
- CHGMOD and the INI calls on MSX2 and up return when a line interrupt was left switched on
- CLS in the sub-ROM keeps FORCLR and BAKCLR in SCREEN 2-4
- KYKLOK and PUTCHR leave interrupts off on machines that are not Japanese; SDFSCR leaves them on after a change to 80 columns
- The main ROM's VRAM calls treat ACPAGE in SCREEN 0-4 as MSX2 machines do; EOL clears in the first 16 KB in every mode
- SCREEN 10: SCANR and SCANL paint with 4 bits of ATRBYT, and the main ROM's SETATR takes colours above 15

## [0.36] - 2026-12-24

### Added
- TRIGHT and TLEFTC in the sub-ROM
- DSPFNK in the sub-ROM
- DOGRPH in the sub-ROM draws a line; SCALXY there scales SCREEN 2 and 4
- SCANR and SCANL in the main ROM work in SCREEN 5-8
- CLRTXT in the sub-ROM
- DELLNO and INSLNO in the sub-ROM
- PUTVRM in the sub-ROM
- KYKLOK and PUTCHR in the sub-ROM, on Japanese machines
- BEEP on MSX2 and MSX2+ plays the sound and volume of SET BEEP
- An MSX2 or MSX2+ whose clock chip holds no valid settings gets default ones at start-up
- An MSX2 or MSX2+ starts with the clock chip's settings: screen position, mode, width and colours
- PROMPT, SDFSCR and SETSCR in the sub-ROM
- BLTVD, BLTDV, BLTMD and BLTDM in the sub-ROM, with a disk ROM
- KNJPRT in the sub-ROM draws a character of the kanji ROM
- cbios_kanji.rom, a 16x16 kanji font from the public domain Shinonome font, for the Japanese MSX2 (JIS level 1) and MSX2+ (levels 1 and 2) machines
- The FM BIOS of MSX-MUSIC on the MSX2+ works: WRTOPL, INIOPL, MSTART, MSTOP, RDDATA, OPLDRV and TSTBGM; the 64 voices are C-BIOS's own and sound different from other makers'
- The C-BIOS_MSX-MUSIC openMSX extension: an FM music cartridge with C-BIOS's FM BIOS, for machines without MSX-MUSIC, and 8 KB of SRAM for games that save to an FM-PAC
- The auto-fire slider (Ren-Sha Turbo) on the Japanese MSX2+ machines, in openMSX: `set renshaturbo 0` (off) to `100`
- MSX turbo R, experimental: the openMSX machine C-BIOS_MSXturboR_JP, with a disk drive. It has CHGCPU, GETCPU, PCMPLY, PCMREC, the FM BIOS, the kanji font, the auto-fire slider and MSX-MIDI's interrupt hooks. Tried in openMSX only; it has no MSX-DOS 2

### Changed
- cbios_disk.rom is zerobas tag cbios-disk-rom-9: on MSX2 and newer the clock chip gives the date and time; with one drive, PHYDIO, DSKIO and DSKFMT ask for the right disk, and an open file stays on its own disk
- BLTVM and BLTMV in the sub-ROM are faster
- The sub-ROM is now two files: cbios_sub_msx2.rom and cbios_sub_msx2+.rom replace cbios_sub.rom; a machine file of your own needs the new name
- The "No cartridge found." screen says that C-BIOS starts disks too when there is a disk drive
- The MSX1 main ROMs hold no MSX2 code, and their start-up no longer writes VDP register 8, which an MSX1 does not have

### Fixed
- SCANR and SCANL on the MSX2 and up drew the wrong thing in SCREEN 0 and 1, and in SCREEN 3 on page 0 instead of the active page
- READC on the MSX2 and up gave the wrong colour in SCREEN 0 and 1, ignored the active page in SCREEN 3, and changed IX in SCREEN 5-8
- SETC on the MSX2 and up ignored the active page in SCREEN 3
- NSETCX on the MSX2 and up drew the wrong thing in SCREEN 0 and 1
- DSPFNK on the MSX2 and up ignored the active page when the cursor was on the function key line's row: it scrolled page 0
- Xak did not find an FM-PAC and played no FM music through it
- The start-up wrote RET instructions past the end of the hooks, up to $FFE7 instead of $FFD8; an MSX1 no longer writes anything above the hooks
- The start-up's RAM search left $F0 in the first byte of every RAM page; a disk's boot loader that ran through empty RAM reset the machine
- GTPAD could give a wrong touch pad position when the pen was lifted or moved during the read
- PHYDIO returned HL changed after a disk access
- CALLF gave the called routine a stray flags byte in IY instead of the caller's
- ISFLIO did not call its hook H.ISFL
- The MSX2 and MSX2+ start-up logo overwrote the RAM at $C000-$EA7F, which a program may keep across a reset
- A _DISK machine without a disk crashed after MSX-DOS's date question; it shows "No cartridge found." now
- With a disk that does not hold MSX-DOS, such as a data disk or a game in BASIC, a machine with a disk drive restarted over and over; it shows "No cartridge found." now, also after MSX-DOS's BASIC command
- The disk ROM could hang the machine at start-up when a timer interrupt came while it wrote its timer hook
- With Microsoft's BASIC, OPEN and SAVE on the C-BIOS_Disk extension took file names that a disk ROM refuses, such as A+B
- SCANR and SCANL in the sub-ROM did nothing in SCREEN 5-8 and scanned SCREEN 2 and 4 in the wrong unit; below SCREEN 5 they ignored ACPAGE
- REDCLK and WRTCLK could read or write the wrong block of the clock chip
- NVBXLN drew a wrong box unless the corners came in top-left, bottom-right order
- NVBXFL did not clip its corners, and returned before the VDP had finished
- BLTMV lost the last byte of a block
- BLTVM shifted the rows of a block that crosses the edge of the screen
- GRPPRT in SCREEN 5-8 drew control codes as characters and never wrapped at the right edge
- CLS in SCREEN 5-7 used a wrong fill colour for some values of BAKCLR and left out the function key line
- CHGCLR in the sub-ROM set wrong colours for values above 15
- WRTVDP in the MSX2+ sub-ROM kept no copies of R#25-R#27
- WRTVDP did not pass on a change of R#0's external video bit to R#9 and the AV control port
- CHPUT saved the cursor column in TTYPOS counted from 1 instead of 0
- SETPAG set the VDP's table registers wrongly in every mode but SCREEN 7
- NRDVRM and NWRVRM in the sub-ROM ignored the active page in SCREEN 0-4
- CHGMOD 4 did not go back to page 0
- The graphics cursor calls in the sub-ROM used one bit per pixel in SCREEN 2 and 4, and SETC ignored the logical operation
- CHGMOD and the INI calls coming from SCREEN 7 or 8 wrote part of the tables to a wrong place in VRAM
- CLRSPR ignored the active page in SCREEN 1, and wrote to VRAM in SCREEN 0 on MSX2+
- CLS in the sub-ROM ignored the active page in SCREEN 0-4, and did not set the border colour in SCREEN 2-4
- The palette calls used the wrong palette table in SCREEN 0 with 40 columns, and GETPLT could return a wrong colour
- EOL on MSX2, and ESC K, cleared far too much when the column was past the end of the row
- After SCREEN 10-12 on MSX2+ the next screen mode was still shown in YJK colours, and it kept the horizontal scroll
- The text modes loaded C-BIOS's own font instead of the one CGPNT points at
- Drawing in SCREEN 10 used SCREEN 8's colours and damaged the picture around it
- The VRAM calls that follow ACPAGE wrote once too often to the VDP when it was not 0 in SCREEN 0-4, which spoiled the caller's next register write
- CLS on MSX2 always cleared page 0 in SCREEN 0-4, and did not set the border colour in SCREEN 2-4
- CHKNEW changed A, VDPSTA turned interrupts on, and GTPAD and NEWPAD read the mouse port for function numbers above 19
- VDP registers 20-22, the colour burst, were not set at start-up on MSX2 and MSX2+

## [0.35] - 2026-12-20

### Changed
- cbios_disk.rom is zerobas tag cbios-disk-rom-7: MSX-DOS writes runs of sectors at once, keeps its last sector and the root sector between calls, and gains console, FCB and disk-error fixes

### Fixed
- The C-BIOS_Disk extension installed nothing on an MSX2 with Microsoft's BIOS: the disk ROM took its slot from A instead of C
- CHGET showed no cursor while it waited with CSRSW = 0, so MSX-DOS's prompts had none

## [0.34] - 2026-12-12

### Added
- openMSX extension C-BIOS_Disk: C-BIOS's disk ROM as a disk drive cartridge for any machine: MSX-DOS 1, and Disk BASIC on a machine with MSX BASIC
- The interrupt routine raises BASIC's SPRITE, INTERVAL and STRIG traps, and counts INTCNT down every frame

### Changed
- cbios_disk.rom is zerobas tag cbios-disk-rom-4: the drive motor stays on between disk accesses and stops 2 s after the last one, instead of stopping after every access

### Fixed
- The sub-ROM's DCOMPR returned A from CP instead of the difference, unlike the main ROM's
- A 32 KB COPY from a disk whose interface sits in a non-expanded slot wrote 16 KB wrong (cbios-disk-rom-4)
- CALSLT and CALLF leave 3 words on the stack under the called routine, 7 for an expanded slot, which Disk BASIC's function hooks count on
- TAPOUT returns with interrupts on or off as they were on entry

## [0.33] - 2026-12-03

### Added
- openMSX configurations with a disk drive: a C-BIOS_*_DISK machine beside each of the 12 others

### Changed
- cbios_disk.rom is now zerobas's disk ROM, which boots MSX-DOS 1 on a WD2793 disk interface, instead of a stub; it builds with pasmo only

### Fixed
- The tape and music source files carried another licence (0BSD) than the rest of C-BIOS
- CLRSPR changed D, and returned HL at the start of the sprite table instead of just past it
- PUTQ on a full queue returned other values in B and HL
- TUPC stopped with the graphics cursor far below the screen, as if it were at the top; on MSX1, TUPC and TDOWNC in SCREEN 3 found the edges from a moved pattern table
- A key typed during the boot logo reached the cartridge or BASIC as typed input
- A function key with KEY(n) ON was typed while a BASIC program ran, instead of being trapped through FNKFLG and TRPTBL
- A ROM's INIT got the VDP status in A instead of its own slot, so a disk ROM that installs its hooks from A failed every BDOS call
- DSPFNK in SCREEN 0 and 1 kept GRPHED, so a pending graphic header survived the key line
- INLIN, PINLIN and QINLIN returned A = 0 after Enter instead of the Enter ($0D)
- DSPFNK and ERAFNK in SCREEN 2 and up returned HL changed
- A cartridge's INIT ran on a stack inside the RAM a disk ROM claims above STKTOP; the boot stack now starts at $F0A0
- On MSX1, a disk interface cartridge (Sony HBD-F1, Philips NMS 1200) restarted C-BIOS in a loop: the start-up-screen word at $7D2F called the MSX2 sub-ROM; it now names INITXT (INIT32 in the JP build), and the HBD-F1 boots MSX-DOS
- MEMSIZ, STKTOP, SAVSTK, FRETOP, FILTAB and NULBUF were 0 (STKTOP $F380) at a cartridge's INIT, so a disk ROM rebuilt MS-BASIC's memory layout from them wrongly
- MAXFIL was 0 after the boot and the two file blocks did not start closed; now MAXFIL is 1, as the layout under HIMEM assumes

## [0.32] - 2026-11-22

### Fixed
- INITIO set PSG registers 11 and 15 to other values
- The tape timing tables (CS120, CS240 and the current speed at $F406) were 0 after power-on
- TAPION, TAPIN and TAPIOF were stubs: reading from tape always failed; they now read tapes at any rate (1200 and 2400 baud, and .cas files in openMSX)
- TAPOON, TAPOUT and TAPOOF were stubs: writing to tape always failed; they now write at the rate of the current speed, 1200 or 2400 baud
- STMOTR did nothing for 2-$7E and toggled only for $FF: now 0 stops the motor, any other value without bit 7 starts it and any with bit 7 toggles it; it also returned other values in A and F
- GICINI changed registers A, E and F
- GICINI did not reset the PLAY queues, MUSICF, PLYCNT or the voice buffers
- BEEP, and so CHPUT's BEL (CTRL+G), made no sound; BEEP now sounds a short tone and then resets the sound system as GICINI does
- The function keys typed nothing: FNKSTR was empty after power-on, and INIFNK did not write the default key texts
- SHIFT+F1 to F5 typed the texts of F1 to F5 instead of F6 to F10
- DSPFNK, ERAFNK and FNKSB did nothing; they now draw and erase the function key line, scrolling the text up first when the cursor is on its row
- INITXT, INIT32 and CHGMOD did not draw the function key line when it was on
- With the function key line on, CHPUT and INLIN ran onto its row: LF, wraps, cursor down and ESC B, J, L and M now stop on the row above it
- CLS, and so CHPUT's CLS, ESC E and ESC j, left the function key line off the screen when it was on
- STRTMS did nothing; it now starts the queued PLAY music in MUSICF, PLYCNT and the voice buffers
- Queued PLAY music (PUTQ, then STRTMS) never sounded: there was no background music player; the timer interrupt now plays the three voices' queues
- CALBAS printed an error and never returned; it now calls the routine at IX in the main ROM's slot
- CALSLT, CALLF and CALBAS always returned with interrupts off; they now leave them as the called routine left them
- CHRGTR returned the character at HL instead of the next one, skipped no LF, and returned other flags
- SYNCHR was a stub: it returned without checking the character and ran its inline byte as code; it now checks it and goes on as CHRGTR, and a mismatch is a Syntax error
- GICINI, and so INITIO, set up the PLAY queues at their default place even when QUEUES pointed elsewhere
- GTTRIG read the space bar for 5 and up; now 5 to $80 read a joystick trigger (button B, port 1 for odd values, port 2 for even ones) and $81 to $FF the space bar
- GTSTCK read joystick port 2 for every value from 3 up; now 3 to $80 read port 1 and $81 to $FF the cursor keys
- OUTDLP and OUTDO sent the graphic header and graphic characters as they are to a printer that is not an MSX printer; they now hold back the header and send a space for the graphic character, and return LPTOUT's flags
- GETYPR was a stub: it now returns the type of the value in DAC
- GICINI, and so INITIO, turned the tones on before silencing the three voices
- On MSX1, SCREEN 0 at a width over 40 placed text as if the screen had 80 columns, so the function key line could land past the screen's name table
- CHPUT's cursor right from the last column of the function key line's row went to the last column of the bottom text row instead of its first column
- INITIO returned other values in A, E and F
- LPTSTT returned other flags
- CNVCHR returned the Z flag the wrong way round
- CHSNS did not return the number of keys waiting in A
- CHGET could return with interrupts disabled
- CHGET returned other flags
- CHGET did not end a STOP pause (INTFLG 4)
- Clearing a text screen left other values in LINTTB
- POSIT accepted a column or row outside the screen
- POSIT moved the text cursor in graphic screen modes
- On MSX1, RDVRM returned the H flag cleared
- FILVRM returned other flags
- LDIRMV and LDIRVM returned other flags in SCREEN 0-3
- CALPAT returned other flags
- CHGCLR wrote the border colour instead of the text colours when SCRMOD held an invalid value from $81 to $FF
- The screen mode calls set wrong VDP base registers for table addresses that are not a multiple of the table size
- On MSX1, the screen mode calls kept other bits of VDP register 0
- On MSX1, WRTVDP with bit 7 of the register number set updated RG0SAV-RG7SAV
- On MSX2, WRTVDP with bit 7 of the register number set updated the register's copy in RAM
- On MSX2, changing screen mode kept bits 7 and 5 of RG1SAV instead of clearing bit 7 and turning the VDP interrupt on
- On MSX1, INIGRP and INIMLT overwrote NAMBAS and CGPBAS, the text modes' table addresses
- INITXT overwrote PATBAS and ATRBAS, the sprite table addresses
- KILBUF emptied the key buffer at the wrong end
- PINLIN, INLIN and QINLIN never returned; Enter now returns the line from the screen in BUF, and BS, DEL, INS and CTRL+B/E/F/N/U edit it; CTRL+STOP ends it with an empty line
- PNTINI did nothing; it now sets the colour PAINT stops at, BRDATR
- ISFLIO tested only the low byte of PTRFIL, and returned the H flag set
- OUTDO printed to the screen whatever PRTFLG said, and the H_OUTD hook held a jump to CHPUT instead of a RET
- OUTDLP printed nothing; it now sends to the printer, with TAB as spaces and the column in LPTPOS
- ISCNTC and CKCNTC returned other values in A and F, and left interrupts off
- The SELECT key produced no character
- BREAKX did not empty the key buffer or mark STOP in OLDKEY when it found CTRL+STOP
- SNSMAT returned other values in C and F
- GTTRIG returned other flags
- CHGCAP returned other values in A and F
- TRGFLG reported the joystick triggers as pressed
- CHGSND returned the H flag cleared when switching the click off
- GETVCP and GETVC2 returned other flags for voices 1-3
- LFTQ miscounted queues whose size is not a power of two minus one, and returned other values in B and C
- PUTQ stored the byte one place early, and could overfill a queue at the end of its buffer
- CHPUT: DEL blanked the character under the cursor instead of the one to its left, did nothing at the start of a row, and scrolled the screen in the bottom-right corner
- CHPUT: ESC l moved the cursor to the start of the line
- CHPUT: ESC Y put the cursor off the screen for a row or column out of range
- CHPUT: rows blanked by ESC K, l, J, L, M or a scroll got other values in LINTTB
- Clearing SCREEN 2 cleared the patterns from GRPCGP rounded down to a multiple of 256
- SETC in SCREEN 2 used only the low 4 bits of ATRBYT to recognise the background colour and to make it the background colour
- On MSX1, MAPXYC took X and Y as pixels in every mode but SCREEN 3, instead of as SCREEN 3 blocks in every mode but SCREEN 2
- SETC and NSETCX in SCREEN 3 masked ATRBYT with CMASK instead of ORing it in whole
- CLRSPR did nothing in SCREEN 0
- CLRSPR did not write RG1SAV to VDP register 1
- CLRSPR cleared the sprite patterns after the attributes, wiping attributes that overlap the pattern table
- On MSX1, CLRSPR set up sprite mode 2 when SCRMOD held 4 or more
- SCREEN 4 to 8 left the sprite colour table as it was, and SCREEN 4 set up its sprites as in SCREEN 1 to 3 with ATRBAS at $1B00 instead of $1E00
- INIGRP, INIMLT, CLS and (on MSX1) INIT32 wrote their VRAM tables in another order, which shows when the tables overlap
- Clearing SCREEN 3 also cleared the 512 bytes of VRAM after its pattern table
- Clearing SCREEN 3 used only the low 4 bits of BAKCLR for its fill byte
- SCREEN 0 was 39 columns wide by default instead of 37
- TOTEXT switched to SCREEN 1 whenever OLDSCR was not 0, instead of to the screen mode in OLDSCR
- On MSX1, CHGMOD ignored a screen mode above 3 instead of switching to SCREEN 3 (4 to 128) or SCREEN 0 (129 to 255)
- Clearing SCREEN 0 also cleared the VRAM after the 40-column screen: on MSX1 at any width above 39, on MSX2 at width 40
- SCANR did nothing; it now skips the PAINT border and counts and paints the run after it, in SCREEN 2, 3 and 4
- SCANL did nothing; it now counts the pixels left of the cursor up to the PAINT border and paints them together with SCANR's run, in SCREEN 2, 3 and 4
- On MSX1, SETC, READC, NSETCX and the graphics cursor moves handled SCREEN 0 and 1 partly as SCREEN 2; they now use 4x4 blocks there, as MAPXYC does
- GRPPRT drew nothing in SCREEN 3, where each glyph pixel is a 4x4 block, and did not move GRPACX in SCREEN 0, 1 and 3
- GRPPRT in SCREEN 2 (and SCREEN 4 on MSX2) drew lines and colours that differ from SETC's, wrote colours for empty glyph lines, drew past the right edge into the next row, drew nothing in SCREEN 4, and did not wrap to the next line at the right edge or ignore a start outside the screen
- GRPPRT: CR moved down 8 pixels in every screen mode instead of 32 in SCREEN 0, 1 and 3, did not wrap to the top below the screen, cleared the high byte of GRPACX, and changed F

## [0.31a] - 2026-11-12

### Changed
- connect the PSG as in openMSX 19 and newer

## [0.31] - 2026-11-11

### Added
- Paddle support (GTPDL)
- Touch pad support (GTPAD)
- Mouse and trackball support on MSX2 and MSX2+ (GTPAD, NEWPAD)
- STOREC, and MAPXYC in the sub-ROM
- Graphics cursor moves: RIGHTC, LEFTC, UPC, DOWNC, TUPC and TDOWNC
- SCALXY and GTASPC
- SETATR, READC and SETC
- NSETCX

### Changed
- The keyboard scan takes less than half the time

### Fixed
- STOP and CTRL+STOP had no effect
- Register values after RDSLT and WRSLT
- Cartridges in later slots did not start when an earlier cartridge's init routine returned
- CHGCAP switched the CAPS lamp the wrong way round
- On MSX1, SCREEN 0 left three VDP registers as the previous screen mode had set them
- Clearing the sprites (CLRSPR, and changing screen mode) also reset each sprite's X position
- MAPXYC put the graphics cursor in the wrong place, and only handled SCREEN 2

## [0.30] - 2026-11-10

### Added
- Keyboard scan entry at `$0D12`, as in the MSX1 BIOS; Buzz Off and Shark Hunter call it ([#21])
- Region and localization info in the openMSX machine configs

### Changed
- Keyboard scan and auto-repeat timing follow real machines: MSX1, MSX2/2+ at 50 Hz and at 60 Hz ([#11])
- More free ROM space below the font: MSX1 245 → 339, MSX2 48 → 156, MSX2+ 40 → 148 bytes ([#6], [#16], [#23])
- Boot screen and docs point to the new website, cbios.github.io, instead of SourceForge ([#24])

### Fixed
- INS and DEL produce their control codes ([#7])
- HOME produces `$0B`; SHIFT+HOME clears the screen ([#8])
- CTRL+key produces control codes; JP builds keep digits and punctuation, as Japanese machines do ([#9])
- Keys pressed in the first 5 seconds after power-on were lost ([#10])
- Keys could come out twice when typing fast ([#12])
- JP layout: `_` needs SHIFT, and SHIFT+0 gives no character ([#22])
- Wrapped lines stay joined when a line is deleted or the screen scrolls ([#13])
- Wrapped lines stay joined when a line is inserted (ESC L) ([#14])
- SCREEN 0 used the border colour as background colour ([#15])
- CALPAT returns the pattern offset in DE; fixes Demonia's title sprites ([#17])
- CALATR keeps A, the sprite number; fixes Demonia ([#18])
- LDIRVM and LDIRMV return BC and DE as on real MSX ([#19])
- DCOMPR returns the difference in A ([#20])

## [0.29a] - 2018-09-23

### Fixed
- Metadata in the openMSX configs for EU machines

## [0.29] - 2018-02-18

### Changed
- Generic international ROM config is 60 Hz; new EU variant at 50 Hz

### Removed
- NLMSX configs

Older releases are described in `doc/cbios.txt` and `doc/changelog-old.txt`.

[Unreleased]: https://github.com/cbios/cbios/compare/v0.40a...master
[0.40a]: https://github.com/cbios/cbios/compare/v0.40...v0.40a
[0.40]: https://github.com/cbios/cbios/compare/v0.39...v0.40
[0.39]: https://github.com/cbios/cbios/compare/v0.38...v0.39
[0.38]: https://github.com/cbios/cbios/compare/v0.37...v0.38
[0.37]: https://github.com/cbios/cbios/compare/v0.36...v0.37
[0.36]: https://github.com/cbios/cbios/compare/v0.35...v0.36
[0.35]: https://github.com/cbios/cbios/compare/v0.34...v0.35
[0.34]: https://github.com/cbios/cbios/compare/v0.33...v0.34
[0.33]: https://github.com/cbios/cbios/compare/v0.32...v0.33
[0.32]: https://github.com/cbios/cbios/compare/v0.31a...v0.32
[0.31a]: https://github.com/cbios/cbios/compare/v0.31...v0.31a
[0.31]: https://github.com/cbios/cbios/compare/v0.30...v0.31
[0.30]: https://github.com/cbios/cbios/compare/v0.29a...v0.30
[0.29a]: https://github.com/cbios/cbios/compare/v0.29...v0.29a
[0.29]: https://github.com/cbios/cbios/releases/tag/v0.29
[#6]: https://github.com/cbios/cbios/pull/6
[#7]: https://github.com/cbios/cbios/pull/7
[#8]: https://github.com/cbios/cbios/pull/8
[#9]: https://github.com/cbios/cbios/pull/9
[#10]: https://github.com/cbios/cbios/pull/10
[#11]: https://github.com/cbios/cbios/pull/11
[#12]: https://github.com/cbios/cbios/pull/12
[#13]: https://github.com/cbios/cbios/pull/13
[#14]: https://github.com/cbios/cbios/pull/14
[#15]: https://github.com/cbios/cbios/pull/15
[#16]: https://github.com/cbios/cbios/pull/16
[#17]: https://github.com/cbios/cbios/pull/17
[#18]: https://github.com/cbios/cbios/pull/18
[#19]: https://github.com/cbios/cbios/pull/19
[#20]: https://github.com/cbios/cbios/pull/20
[#21]: https://github.com/cbios/cbios/pull/21
[#22]: https://github.com/cbios/cbios/pull/22
[#23]: https://github.com/cbios/cbios/pull/23
[#24]: https://github.com/cbios/cbios/pull/24
[#28]: https://github.com/cbios/cbios/issues/28
