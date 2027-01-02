zerobas's MSX-DOS 2 ROM (BSD-2-Clause, see each file's header), built as
cbios_dos2.rom for the cartridge, which does as kernel 2.20, and as
cbios_dos2_msxtr.rom for the turbo R, as its kernel 2.31: four banks of 16 KB.
These files are a verbatim copy of disk2/ at zerobas tag cbios-handover-5 (241a36f54).
Pasmo only.
places/ and places_msxtr/ are made by zerobas's disk2/build.py: the version,
the addresses of the two pieces that move to RAM at the start, and the list of
the words that hold one.
Changing a source here makes them wrong: change it in zerobas, and copy again.
