# Known limits

← [C-BIOS manual](README.md)

C-BIOS was written without using the code of the original ROMs. It does the same things, but inside it is different, and some things are not there.

## Programs that don't work

- **Programs that jump into the middle of the original ROM.** The official addresses work, and the unofficial ones that we know programs use. Most programs need no others, but a few do.
- **Programs that check for the original ROM,** by looking at bytes in the ROM itself. C-BIOS has other bytes there.
- **Programs that read the shape of the letters from the ROM.** C-BIOS has its own letters, so such a program can show the wrong ones.

If a program does not work, try this first:

1. another generation: an old game may want an MSX1;
2. 50 Hz or 60 Hz: a machine with or without `_EU`;
3. a machine without a disk drive, or SHIFT held at the start;
4. for a cartridge image, another mapper type in openMSX.

If it works on an original machine in the same emulator and not with C-BIOS, please [report it](https://github.com/cbios/cbios/issues), with the name of the program,
the machine you used, and what you see.

## Not in C-BIOS

- The files of MSX-DOS: see [Getting a system disk](msx-dos.md#getting-a-system-disk).
- The programs built into some machines, such as word processors and the menu of an Arabic MSX.
- Statements of other extensions, such as MSX-AUDIO, RS-232 or MIDI. A cartridge that has such statements brings its own ROM.
- ROMs for disk controllers other than the WD2793 as National connects it. An interface with another controller works with its own ROM.

## Different from a real MSX

- The title says `C-BIOS BASIC`, and the date question at the start is always in English.
- The built-in FM instruments [sound a little different](music.md#fm-music).
- Some calculations differ in the last digit.
- Where the original ROMs have a mistake that damages files or hangs the machine, C-BIOS often does not.

The full list is in zerobas: [what you can see](https://github.com/andete/zerobas/blob/cbios-handover-5/docs/known-differences.md), with the differences for programs in machine code.
