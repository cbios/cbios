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
   machine with MSX BASIC (tested under MSX1 BASIC).
4. Optionally, copy "extensions/C-BIOS_MSX-MUSIC.xml" there too: an FM
   music cartridge with C-BIOS's FM BIOS, for an MSX machine without
   MSX-MUSIC, and 8 KB of SRAM for games that save to an FM-PAC. It has
   no BASIC statements (CALL MUSIC).
