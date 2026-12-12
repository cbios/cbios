zerobas's disk ROM (BSD-2-Clause, see each file's header), built as
cbios_disk.rom. These 26 files are a verbatim copy of zerobas tag
cbios-disk-rom-4 (8e3c68c95); basic/ (beside disk/ in zerobas) holds disk-ROM
sources shared with zerobas's BASIC, not a BASIC. The build must give 16384
bytes with SHA-1 d2e7c4ec699d3bbc7622525a768013c485482adf. Pasmo only.
The disk interface is a WD2793, National style, and must answer in pages 1
and 2 (openMSX: <mem base="0x4000" size="0x8000"/>): MSX-DOS transfers to
pages 0-1 go through the register mirror at $BFB8-$BFBF.
