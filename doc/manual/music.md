# Music and sound

← [C-BIOS manual](README.md)

## `PLAY`

Every MSX has a sound chip with three voices. `PLAY` takes one string of notes for each:

    PLAY "T120O4CDEFG","O3CEC"

[The page about PLAY](https://github.com/andete/zerobas/blob/cbios-handover-5/docs/keywords/PLAY.md) has all the letters.

## FM music

FM music, or MSX-MUSIC, adds nine voices, or six and drums.

| Machine | FM music |
|---|---|
| MSX2+, turbo R | built in |
| MSX1, MSX2 | with the extension `C-BIOS_MSX-MUSIC` |

Games find it by themselves. In BASIC it starts with `CALL MUSIC`:

    10 CALL MUSIC
    20 CALL VOICE(@0,@6)
    30 PLAY #2,"T120L4O4CDEF","L2O3CG"

`PLAY #2` plays on the FM chip, `PLAY` alone still on the ordinary one. `CALL MUSIC` clears the variables, so put it at the beginning of the program.

The extension also has the 8 KB of memory in which some games save, as an FM-PAC has.

**The instruments** are C-BIOS's own, because the original ones are copyrighted. The fifteen in the chip itself sound as on every MSX. Games that bring their own instruments
sound right too. [FM music in BASIC](https://github.com/andete/zerobas/blob/cbios-handover-5/docs/concepts/fm-music.md) has all the statements.

## Sound samples on the turbo R

The turbo R can record and play sound:

    10 DEFINT A: DIM A(8000)
    20 PRINT "Speak": CALL PCMREC(A,,3)
    30 CALL PCMPLAY(A,,3)

See [the statements of the turbo R](https://github.com/andete/zerobas/blob/cbios-handover-5/docs/concepts/turbor-statements.md).

The turbo R also has MSX-MIDI, for programs that use it. BASIC has no statements for it.
