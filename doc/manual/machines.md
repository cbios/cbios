# Machines and ROM files

← [C-BIOS manual](README.md)

## Which machine to choose

| openMSX machine | Generation | Memory | Disk drives | Also |
|---|---|---|---|---|
| `C-BIOS_MSX1` | MSX1 | 64 KB | none | |
| `C-BIOS_MSX2` | MSX2 | 512 KB | none | |
| `C-BIOS_MSX2+` | MSX2+ | 512 KB | none | FM music, kanji |
| `C-BIOS_MSXturboR` | turbo R | 512 KB | one | FM music, kanji, MSX-DOS 2, the fast R800 processor |

If a game does not say what it needs, try the MSX2+ first. It runs most MSX1 and MSX2 games too.

Letters behind the name choose a country and a disk drive:

| In the name | What changes |
|---|---|
| nothing | international keyboard, 60 Hz |
| `_EU` | international keyboard, 50 Hz, as in Europe |
| `_JP` | Japanese keyboard and characters, 60 Hz |
| `_BR` | some Brazilian characters, 60 Hz |
| `_AR` | MSX1 and MSX2 only: [Arabic letters](kanji-arabic.md#arabic), 50 Hz |
| `_DISK` at the end | a disk drive, or two on an MSX2. The turbo R always has one |

So `C-BIOS_MSX2_EU_DISK` is a European MSX2 with two disk drives. Many European games were made for 50 Hz and play too fast at 60 Hz. Many Japanese games are
too slow at 50 Hz.

## Starting a program

    openmsx -machine C-BIOS_MSX2+ -cart game.rom
    openmsx -machine C-BIOS_MSX2+_DISK -diska disk.dsk

Without a cartridge or a disk you get BASIC after the logo.

## Extensions

| Extension | What it adds |
|---|---|
| `C-BIOS_Disk` | [a disk drive](disks.md), for a machine without one |
| `C-BIOS_Disk_2drives` | two drives |
| `C-BIOS_MSX-DOS2` | [MSX-DOS 2](msx-dos.md#msx-dos-2), for an MSX2 or MSX2+ with a drive |
| `C-BIOS_MSX-MUSIC` | [FM music](music.md#fm-music), for an MSX1 or MSX2 |

    openmsx -machine C-BIOS_MSX2_DISK -ext C-BIOS_MSX-DOS2

## Keys an MSX has and your keyboard hasn't

This is how openMSX places them.

| MSX key | On a PC | On a Mac |
|---|---|---|
| GRAPH | left Alt | left Option |
| CODE, or KANA on a Japanese MSX | right Alt | right Option |
| SELECT | F7 | F7 |
| STOP | F8 | F8 |
| INS | Insert | Cmd+I |

CTRL+STOP ends a BASIC program, so that is CTRL+F8.

## The ROM files

You need this table only to set up C-BIOS in an emulator that does not know it yet. The address is where the ROM starts.

| File | What it is | Where |
|---|---|---|
| `cbios_main_*.rom` | BIOS and BASIC, one for each generation and country | slot 0, `$0000` |
| `cbios_logo_*.rom` | the logo at the start | slot 0, `$8000` |
| `cbios_sub_*.rom` | the rest of the BIOS, from MSX2 on | `$0000`, in a slot of its own |
| `cbios_disk.rom` | Disk BASIC and MSX-DOS 1, for a WD2793 disk controller at `$7FB8`, as National connects it | `$4000` |
| `cbios_dos2.rom` | MSX-DOS 2 as a cartridge | `$4000`, four banks of 16 KB |
| `cbios_dos2_msxtr.rom` | the same for the turbo R | `$4000`, four banks |
| `cbios_music.rom`, `cbios_music_msxtr.rom` | FM music, built in | `$4000` |
| `cbios_music_cart.rom`, `cbios_music_cart_64k.rom` | FM music as a cartridge | `$4000` |
| `cbios_kanji_driver.rom` | the kanji statements | `$4000`, in the slot of the sub-ROM |
| `cbios_kanji.rom` | the kanji font | I/O ports |
| `cbios_kanji_dict.rom` | the dictionary for typing kanji, with 8 KB of battery memory | `$4000`, ASCII 8K mapper with SRAM |
| `cbios_arabic.rom` | the Arabic letters and statements | `$4000`, slot 0-1 |
| `cbios_msxtr*.rom` | the turbo R's system ROM of 512 KB | the turbo R's ROM mapper |

The machine files in `configs/openMSX` show a complete set for every machine.
