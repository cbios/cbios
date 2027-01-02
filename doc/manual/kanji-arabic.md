# Kanji and Arabic

← [C-BIOS manual](README.md)

## Kanji

The MSX2+ and turbo R machines can show Japanese text. Choose one with `_JP` for a Japanese keyboard.

| Type | What it does |
|---|---|
| `CALL KANJI` | the screen can show kanji from now on |
| `CALL KANJI1` | the same with narrow letters, more on a line |
| `CALL KANJI2`, `CALL KANJI3` | the same two with more lines |
| `CALL CLS` | clears the screen. `CLS` does not work here |
| `CALL ANK` | back to the ordinary screen |

The first `CALL KANJI` clears the variables.

### Typing kanji

After `CALL KANJI`, press CTRL+SPACE. An input line opens at the bottom of the screen.

1. Type the sound of a word in Latin letters: `nihongo`. You see にほんご.
2. Press the space bar. It becomes 日本語. Press again for other ways to write it.
3. Press Enter, and the word goes to BASIC.
4. Press CTRL+SPACE to close the line.

For ん at the end of a word, type `nn`: `nihonn` gives にほん.

| Key | On the input line |
|---|---|
| ESC | from kanji back to にほんご |
| F1 | wide Latin letters, and back |
| F2 | katakana |
| F3 | narrow katakana |
| F5 | accept everything |

It remembers the words you choose, also when the machine is off. It works in MSX-DOS too, if you gave `CALL KANJI` before `CALL SYSTEM`.

An MSX2 has no `CALL KANJI`. `C-BIOS_MSX2_JP` can draw single kanji on a graphics screen, with `PUT KANJI`.

## Arabic

`C-BIOS_MSX1_AR` and `C-BIOS_MSX2_AR`, and the same with `_DISK`, have Arabic letters, and text from right to left.

| Type | What it does |
|---|---|
| `CALL ARB0`, `ARB1` or `ARB2` | text from right to left, with narrow, normal or tall letters |
| `CALL LATIN` | back to left to right |
| the CODE key | switches the keyboard between Arabic and Latin. In openMSX that is the right Alt or Option key |

    10 CALL ARB1
    20 PRINT CHR$(229);CHR$(234);CHR$(210);CHR$(199);CHR$(230)
    30 INPUT A$
    40 CALL LATIN

Line 20 writes ميزان. At line 30 you can type Arabic right away.

Not there yet: the built-in programs of these machines (`CALL MENU`), Arabic letters on a printer, and the statements `GPRINT`, `ASTR`, `ESTR`, `PRESORT`, `PRESEND`, `COMPRESS`,
`HCOPY`, `CHCOPY` and `SPAINT`.

## More detail

[Kanji](https://github.com/andete/zerobas/blob/cbios-handover-5/docs/concepts/kanji.md), with the statements for strings and graphics screens, and [Arabic MSX machines](https://github.com/andete/zerobas/blob/cbios-handover-5/docs/concepts/arabic-msx.md).
