# MSX-DOS 1 and 2

← [C-BIOS manual](README.md)

MSX-DOS is a system with a command line, which starts from a disk. C-BIOS has the part that is in ROM. The rest is on the system disk, and is not part of C-BIOS.

## Getting a system disk

[zerobas-dos](https://github.com/andete/zerobas-dos/releases) has free ones, as disk images that you can use at once. Original disks work too.

| You want | You need | Files on the disk |
|---|---|---|
| MSX-DOS 1 | any machine with a disk drive | `MSXDOS.SYS`, `COMMAND.COM` |
| MSX-DOS 2 | a turbo R, or an MSX2 or MSX2+ with a drive and the extension `C-BIOS_MSX-DOS2` | `MSXDOS2.SYS`, `COMMAND2.COM` |

    openmsx -machine C-BIOS_MSX2_DISK -diska msxdos1.dsk
    openmsx -machine C-BIOS_MSXturboR -diska msxdos2.dsk

You get the prompt `A>`. Type `DIR` to see the files, and the name of a program to start it.

## From MSX-DOS to BASIC and back

| Type | Where | What happens |
|---|---|---|
| `BASIC` | MSX-DOS | you are in BASIC |
| `BASIC GAME.BAS` | MSX-DOS | BASIC starts and runs that program |
| `CALL SYSTEM` | BASIC | back to MSX-DOS. The program in memory is gone, so save it first |

### To MSX-DOS without a reset

If the machine was not started from a system disk, `CALL SYSTEM` is an `Illegal function call`. A `POKE` gets you there without starting again. Put the system disk in and type:

    FILES
    POKE &HF346,1
    CALL SYSTEM

At `&HF346` the disk ROM keeps whether MSX-DOS has been started, and the 1 says yes. Don't leave out `FILES`: it makes C-BIOS notice that there is another disk in the drive. Without it
`CALL SYSTEM` can end in a `Syntax error`.

If the title says `Disk BASIC version 2.01`, you don't need the `POKE`: put an MSX-DOS 2 disk in and type `CALL SYSTEM`.

## MSX-DOS 2

MSX-DOS 2 has directories, and its Disk BASIC can use them too:

    CALL MKDIR("GAMES")
    CALL CHDIR("GAMES")
    SAVE "TEST.BAS"
    FILES

At the MSX-DOS 2 prompt, `SET PROMPT ON` shows the directory you are in: `A:\GAMES>` in place of `A>`. On a Japanese machine the `\` is a `¥`.

`CALL RAMDISK(100)` makes a RAM disk of about 100 KB, as drive H:. It is empty again after the machine was off.

When a program does not work with MSX-DOS 2, start the turbo R with an MSX-DOS 1 disk, or hold the 1 key at the start. On an MSX2 or MSX2+, leave the extension out.

## Formatting a disk

Type `CALL FORMAT` in BASIC or `FORMAT` in MSX-DOS. Everything on the disk is lost.

1. Give the letter of the drive.
2. Choose the kind of disk. MSX-DOS 1 asks with a list: 4 is the usual disk of 720 KB, 3 is one of 360 KB with one side.
3. Press a key. `Format complete` tells you that it is done.

## More detail

Drive letters, keys at the start, and MSX-DOS 2 together with Nextor: [Disks and drive letters](disks.md).
For programmers: [the calls of MSX-DOS 1](https://github.com/andete/zerobas/blob/cbios-handover-5/disk/docs/README.md) and [MSX-DOS 2](https://github.com/andete/zerobas/blob/cbios-handover-5/disk2/docs/README.md).
