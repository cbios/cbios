C-BIOS machine configurations for openMSX
=========================================

Note: these configurations will only work in openMSX 19.0 or later.

Installation instructions:
1. Copy "C-BIOS_*" files to "share/machines" in the openMSX
   installation directory or the openMSX user directory.
2. Copy "cbios_*.rom" to the openMSX ROM pool ("share/systemroms").
3. Optionally, copy "extensions/C-BIOS_Disk.xml" to "share/extensions": a
   disk drive cartridge with C-BIOS's disk ROM, for an MSX machine
   without a disk drive of its own: MSX-DOS 1, and Disk BASIC on a
   machine with MSX BASIC (tested under MSX1 BASIC). The cartridge in
   "extensions/C-BIOS_Disk_2drives.xml" is the same with two drives.
   "extensions/C-BIOS_MSX-DOS2.xml" is MSX-DOS 2 as a cartridge, for an
   MSX2 or MSX2+ with a disk drive and 128 KB of RAM or more. The turbo R
   has it built in.
4. Optionally, copy "extensions/C-BIOS_MSX-MUSIC.xml" there too: an FM
   music cartridge with C-BIOS's FM BIOS, for an MSX machine without
   MSX-MUSIC, and 8 KB of SRAM for games that save to an FM-PAC. It has
   the BASIC statements too (CALL MUSIC and the others).
