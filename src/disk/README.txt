zerobas's disk ROM (BSD-2-Clause, see each file's header), built as
cbios_disk.rom. These 25 files are a verbatim copy of zerobas tag
cbios-disk-rom-9 (64dfc6bd5); basic/ (beside disk/ in zerobas) holds disk-ROM
sources shared with zerobas's BASIC, not a BASIC. The build must give 16384
bytes with SHA-1 6ad0146c1db1d0c7ce8e1963ea0ba77681c30177. Pasmo only.
The disk interface is a WD2793, National style, and must answer in pages 1
and 2 (openMSX: <mem base="0x4000" size="0x8000"/>): MSX-DOS transfers to
pages 0-1 go through the register mirror at $BFB8-$BFBF.
