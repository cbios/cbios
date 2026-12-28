zerobas's MSX-DOS 2 ROM (BSD-2-Clause, see each file's header), built as
cbios_dos2.rom: four banks of 16 KB. These files are a verbatim copy of disk2/
at zerobas tag cbios-handover-2 (73a6865b8). Pasmo only.
places/ is made by zerobas's disk2/build.py: the addresses of the two pieces
that move to RAM at the start, and the list of the words that hold one.
Changing a source here makes them wrong: change it in zerobas, and copy again.
