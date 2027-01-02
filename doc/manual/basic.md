# BASIC

← [C-BIOS manual](README.md)

C-BIOS has a BASIC of its own, written to do what MSX BASIC does. Programs for MSX BASIC, listings from books and magazines included, can be typed in or loaded as they are.

## First steps

    10 FOR I=1 TO 5
    20 PRINT "HELLO";I
    30 NEXT

| Type | What happens |
|---|---|
| `RUN` | the program runs |
| `LIST` | you see the program. Change a line on the screen and press Enter on it |
| `NEW` | the program is gone |
| CTRL+STOP | stops a running program (CTRL+F8 in openMSX) |

With openMSX you can also paste a listing from the clipboard.

## Saving and loading

| Where | Save | Load |
|---|---|---|
| disk | `SAVE "GAME.BAS"` | `LOAD "GAME.BAS"`, or `RUN "GAME.BAS"` |
| tape | `CSAVE "GAME"` | `CLOAD "GAME"`, see [Tape](tape.md) |
| memory, MSX2 and up | `SAVE "MEM:GAME"`, after `CALL MEMINI` | `LOAD "MEM:GAME"` |

`FILES` shows what is on the disk. A program named `AUTOEXEC.BAS` runs by itself when the machine starts with that disk. What is in `MEM:` is lost at a reset.

## What each generation has

The title tells you which BASIC you have.

| Title | Machine | New in it |
|---|---|---|
| `C-BIOS BASIC version 1.0` | MSX1 | |
| `version 2.0` | MSX2 | `SCREEN 4` to 8, `COPY` of pictures, `SET` and `GET` for clock and screen, `CALL MEMINI` |
| `version 3.0` | MSX2+ | `SCREEN 10` to 12, `SET SCROLL`, [`CALL MUSIC`](music.md#fm-music), [`CALL KANJI`](kanji-arabic.md#kanji) |
| `version 4.0` | turbo R | [`CALL PAUSE`, `PCMPLAY` and `PCMREC`](music.md#sound-samples-on-the-turbo-r) |

## Memory

BASIC has 28815 bytes free on a machine without a disk drive and 23430 with one. Some big programs need the larger number:
hold SHIFT at the start and the disk drive stays off ([keys at the start](disks.md#keys-to-hold-at-the-start)).

## More detail

Every word has a page with examples and errors in zerobas, where C-BIOS's BASIC is made: [all BASIC words](https://github.com/andete/zerobas/blob/cbios-handover-5/docs/keywords/README.md).
What the same program does on different generations and in different countries is under [Generations and countries](https://github.com/andete/zerobas/blob/cbios-handover-5/docs/concepts/generations.md).
