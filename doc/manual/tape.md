# Tape

← [C-BIOS manual](README.md)

The MSX1, MSX2 and MSX2+ machines have a cassette port. The turbo R has none, as the real one.

## Loading a game from tape

Put the tape image in and type the command that came with the game. Usually it is one of these:

| Type | For |
|---|---|
| `RUN "CAS:"` | a BASIC program saved as text |
| `BLOAD "CAS:",R` | a program in machine code |
| `CLOAD`, then `RUN` | a BASIC program saved with `CSAVE` |

In openMSX you put the tape in like this:

    openmsx -machine C-BIOS_MSX1_EU -cassetteplayer game.cas

BASIC shows `Found:` and the name when it comes to the program, and `Skip :` for another one that it passes.

## Recording your own

Open openMSX's console with F10 and make a new tape:

    cassetteplayer new mytape.wav

Then in BASIC:

    10 PRINT "HELLO"
    CSAVE "TEST"

Rewind the tape in the console, which also ends the recording:

    cassetteplayer rewind

And load it again:

    NEW
    CLOAD "TEST"
    Found:TEST
    Ok

## If something is wrong

| You see | What to do |
|---|---|
| nothing happens after `CLOAD` | BASIC searches until the program comes by, also past the end of the tape. Press CTRL+STOP, rewind, and check the command in the table above |
| `Device I/O error` | the tape could not be read, or you pressed CTRL+STOP |
| `Syntax error` after `CLOAD` | the machine is a turbo R |
| the game loads, but does not start | many tape games are for an MSX1 and do not expect a disk drive. Use `C-BIOS_MSX1_EU`, or hold SHIFT at the start |

## More detail

[Files on tape](https://github.com/andete/zerobas/blob/cbios-handover-5/docs/concepts/cassette.md) describes the signal and the file types.
