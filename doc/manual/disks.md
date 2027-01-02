# Disks and drive letters

← [C-BIOS manual](README.md)

C-BIOS has its own disk ROM, with Disk BASIC and what MSX-DOS needs to start. This page is about which drive gets which letter, what happens
when you add more disk interfaces, and how C-BIOS works together with MSX-DOS 2 and Nextor.

## Which machine has a drive

| openMSX machine or extension | Drives |
|---|---|
| a machine with `_DISK` in its name | one; the MSX2 ones have two |
| `C-BIOS_MSXturboR` and the other turbo R machines | one, always |
| extension `C-BIOS_Disk` | one |
| extension `C-BIOS_Disk_2drives` | two |

The drives take the usual MSX disks of 720 KB, and the smaller formats of 180 and 360 KB.

Put a disk in and switch the machine on. If MSX-DOS is on the disk, it starts. If there is an `AUTOEXEC.BAS`, BASIC runs that. Otherwise you get BASIC, and
`FILES` shows what is on the disk. On an MSX1 you may be asked for the date first; just press Enter.

The MSX-DOS files are not part of C-BIOS. You can download free ones at [zerobas-dos](https://github.com/andete/zerobas-dos/releases), or use an original MSX-DOS disk.

## Drive letters

**One drive is both A: and B:.** You can copy from one disk to another with it. When the other disk is needed, the machine asks:

    Insert diskette for drive B:
    and strike a key when ready

Change the disk and press a key.

**A disk interface in a cartridge slot comes before the built-in drive.** The cartridge gets A: and B:, and the built-in drive becomes C: and D:. With two cartridges
it becomes E: and F:. Each interface gets at least two letters, also when it has only one drive.

| Machine | A: and B: | C: and D: | E: and F: |
|---|---|---|---|
| `C-BIOS_MSX1_DISK` | its own drive | | |
| the same with `C-BIOS_Disk` | the cartridge | its own drive | |
| `C-BIOS_MSXturboR` with a Philips NMS 1200 and a Sony HBD-F1 | the Philips | the Sony | its own drive |

**Which disk goes where in openMSX.** openMSX gives its own names to the drives, in the order they were added: the built-in drive first, then the cartridges. The letters on the MSX
are chosen later, by the disk ROMs. So with `C-BIOS_Disk` in a machine that has one drive, a disk in `diskb` is A: on the MSX, and a disk in `diska` is C:.

You can mix interfaces of different makers. There is room for eight letters, A: to H:, from at most four interfaces.

## Keys to hold at the start

Hold the key while the machine starts.

| Key | What it does |
|---|---|
| CTRL | every drive gets one letter. With one drive there is no B:, no question to change the disk, and BASIC has about 1.5 KB more memory |
| SHIFT | no disk drives at all, for programs that need the memory |
| 1, on a turbo R | starts with Disk BASIC 1.0 and MSX-DOS 1, on the Z80 |

## MSX-DOS 2

MSX-DOS 2 has directories, and a RAM disk as drive H:.

- **The turbo R machines** have it built in. If you start with an MSX-DOS 1 disk in the drive, the machine works as MSX-DOS 1 instead.
- **An MSX2 or MSX2+** needs the extension `C-BIOS_MSX-DOS2`, a disk drive and at least 128 KB of memory. The extension has no drive of its own, so the letters stay the same.
- **An MSX1** cannot use it. The extension does nothing there.

The line below BASIC's title tells you which one you have: `Disk BASIC version 1.0` or `Disk BASIC version 2.01`.

## Nextor

[Nextor](https://github.com/Konamiman/Nextor) is a newer system based on MSX-DOS 2, for hard disks and memory cards. It works with C-BIOS: we tried versions 2.1.1 and 3.0.1, in openMSX.

- **Nextor takes over.** It is newer, so C-BIOS's MSX-DOS 2 steps aside, also the one built into the turbo R. The title then says `Nextor`.
- **C-BIOS's drives keep working.** The disks of the Nextor cartridge come first and the built-in drive follows, for example as C:. If the cartridge has no disks of its own,
  the built-in drive is A:.
- **To start from a disk,** use the system files that belong to your version of Nextor. With other files you end up in BASIC, as on other MSX machines.
- **With an MSX-DOS 1 disk in the drive** Nextor starts in its own MSX-DOS 1 mode.

On the turbo R, Nextor starts with VERIFY off, where it is on with a Panasonic FS-A1GT. Type `VERIFY ON` at the `A:\>` prompt if you want everything that is written to be checked.

## When two systems meet

Only one system can be in charge. The others lend it their drives.

1. The newest system of the MSX-DOS 2 family wins: Nextor, then the turbo R's MSX-DOS 2, then the MSX-DOS 2 cartridge. The slot doesn't matter.
2. Without one of those, the first disk ROM is in charge. Cartridge slot 1 comes first, then slot 2, then the built-in one.

## If something is wrong

| You see | What to do |
|---|---|
| `Illegal function call` after `FILES` | the machine has no drive, or SHIFT was down at the start |
| `Bad drive name` | that letter does not exist. Look at the table of letters above |
| `Disk offline` | there is no disk in that drive. With a disk cartridge, a disk in openMSX's `diska` may be C: |

## More detail

How all this works inside is described in zerobas, where C-BIOS's disk ROMs are made:
[starting and sharing drives](https://github.com/andete/zerobas/blob/cbios-handover-5/disk/docs/overview/boot-and-init.md) and
[MSX-DOS 2 beside other disk ROMs](https://github.com/andete/zerobas/blob/cbios-handover-5/disk2/docs/start.md#beside-other-disk-roms).
