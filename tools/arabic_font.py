#!/usr/bin/env python3
# Copyright (c) 2026 Joost Yervante Damad
# SPDX-License-Identifier: BSD-2-Clause
# CLEAN-ROOM: every letter is our own drawing, below. No font of any machine is read.
"""The letters of the Arabic ROM (src/arabic.asm).

    python3 tools/arabic_font.py write            write src/arabic_font.bin from the drawings below
    python3 tools/arabic_font.py show FILE.png    all three fonts and a line of text in each, as a picture
    python3 tools/arabic_font.py --selftest       src/arabic_font.bin is what the drawings give

src/arabic_font.bin holds, 8 bytes for each character:
  2048 bytes  the font of 8x8 dots, codes 0 to 255; the Latin half is C-BIOS's own (src/font_us.asm)
  1016 bytes  codes $80 to $FE in 6x8 dots, for SCREEN 0, where a character shows 6 dots wide
  1016 bytes  codes $80 to $FE in 8x16 dots, the upper halves
   144 bytes  the lower halves of those: codes $00 to $0F, $1E and $1F

A letter has up to four shapes: alone, and joined to the letter on its left, on its right, or on both sides. They meet on the
base line, row 5 of the small fonts and row 6 of the tall one, at the edge of the cell.
"""
import os
import re
import sys

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
OUT = os.path.join(ROOT, "src", "arabic_font.bin")
LOWER = list(range(16)) + [0x1E, 0x1F]

# The bodies of the letters without their dots, 8x8: the first row, then the rows
BODY = {
    "beh_i": (3, "....#... ....#... ########"), "beh": (3, "#......# #......# .#######"),
    "jeem_i": (2, ".###.... ...##... .....#.. ########"), "jeem": (3, ".####... ...###.. ..#...## .#...... ..####.."),
    "dal": (2, "....#... .....#.. .....#.. .#######"), "reh": (4, ".....#.. .....### ....#... .###...."),
    "seen_i": (3, "..#.#..# ..#.#..# ########"), "seen": (3, "....#.#. #...#.#. #...#### #...#... .###...."),
    "sad_i": (3, ".#..###. .#.#...# ########"), "sad": (3, ".....##. #..##..# #..##### #..#.... .##....."),
    "tah": (1, "..#..... ..#..... ..#.###. ..##...# ########"),
    "ain_i": (2, "..###... .#...... ..##.... ########"), "ain_m": (3, "..####.. ...##... ########"),
    "ain": (2, "..###... .#...... ..###... .#...... #....... .#####.."), "ain_f": (3, "..####.. ...##... ..#..### .#...... ..####.."),
    "feh_i": (2, "...##... ..#..#.. ...###.. ########"), "feh": (2, "....##.. ...#..#. #...###. .#######"),
    "qaf": (3, "....##.. ...#..#. #...#### #....#.. .####..."),
    "kaf_i": (1, ".....##. ...##... ..#..... ...##... ########"), "kaf": (0, "......#. ......#. ..##..#. ..#...#. #.##..#. .#######"),
    "lam_i": (0, "....#... ....#... ....#... ....#... ....#... ########"),
    "lam": (0, ".....#.. .....#.. .....#.. .....#.. #....#.. #....### #....#.. .####..."),
    "meem_i": (3, "...##... ..#..#.. ######## ...##..."), "meem": (3, "...##... ..#..#.. ..###### ..#..... ..#....."),
    "noon": (3, "......#. #.....#. #.....## #....#.. .####..."),
    "heh_i": (3, "..###... .#.#.#.. ######## ..##...."), "heh": (2, "...#.... ..#.#... ..#..#.. ...#####"),
    "waw": (3, "...##... ..#..#.. ...##### ....#... .###...."),
    "yeh": (2, ".....##. ....#... #....##. #......# #.....#. .#####.."), "yeh_f": (4, "#....... #...#### #....#.. .####..."),
    "yeh_d": (1, ".....##. ....#... #....##. #.....#. .#####.."), "yeh_fd": (3, "#....... #...##.. .###..##"),
    "alef": (0, "...#.... ...#.... ...#.... ...#.... ...#.... ...#...."), "alef_f": (0, "...#.... ...#.... ...#.... ...#.... ...#.... ...#####"),
    "alef_s": (3, "...#.... ...#.... ...#...."), "alef_sf": (3, "...#.... ...#.... ...#####"),
    "lamalef": (0, "#....#.. #....#.. .#..#... ..##.... ..##.... .#######"), "lamalef_h": (0, ".##..... ##...#.. .....#.. #...#... .#.#.... .#######"),
    "lamalef_m": (0, ".#.#.... #.#..#.. .....#.. #...#... .#.#.... .#######"), "tatweel": (5, "########"), "hamza": (2, "..###... .#...... ..##.... .####..."),
}
# The tall ones: the rows down to 6, the base line, or 7 where a part hangs; the rest is in TAIL
TALL = {
    "beh_i": (3, "....#... ....#... ....#... ########"), "beh": (3, "#....... #......# #......# .#######"),
    "jeem_i": (2, ".###.... ...##... .....#.. .....#.. ########"), "jeem": (3, ".####... ....###. ...#.... ..#...## .#......"),
    "dal": (2, "...#.... ....#... .....#.. .....#.. .#######"), "reh": (4, ".....#.. .....#.. .....### .....#.."),
    "seen_i": (4, "..#.#..# ..#.#..# ########"), "seen": (4, "....#.#. #...#.#. #...#### #...#..."),
    "sad_i": (3, ".....##. .#..#..# .#.#...# ########"), "sad": (3, ".....##. ....#..# #..#...# #...#### #...#..."),
    "tah": (0, "..#..... ..#..... ..#..... ..#..##. ..#.#..# ..##...# ########"),
    "ain_i": (2, "..###... .#...... .#...... ..##.... ########"), "ain_m": (4, "..####.. ...##... ########"),
    "ain": (2, "...##... ..#..... ..#..... ...###.. ..#..... .#......"), "ain_f": (4, "..####.. ...##... ..#..### .#......"),
    "feh_i": (2, "...##... ..#..#.. ..#..#.. ...###.. ########"), "feh": (2, "....##.. ...#..#. #..#..#. #...###. .#######"),
    "qaf": (3, "....##.. ...#..#. ...#..#. #...#### #....#.."),
    "kaf_i": (1, ".....##. ...##... ..#..... ...##... .....#.. ########"),
    "kaf": (0, "......#. ......#. ..##..#. ..#...#. ...#..#. #.##..#. .#######"),
    "lam_i": (0, "....#... ....#... ....#... ....#... ....#... ....#... ########"),
    "lam": (0, ".....#.. .....#.. .....#.. .....#.. .....#.. #....#.. #....### #....#.."),
    "meem_i": (4, "...##... ..#..#.. ######## ..#..#.."), "meem": (4, "...##... ..#..#.. ..###### ..#....."),
    "noon": (5, "#....#.. #....### #....#.."), "heh_i": (3, "..##.... .#..#... .#.#.#.. ######## ..#.#..."),
    "heh": (2, "...#.... ..#.#... .#...#.. .#...#.. ..######"), "waw": (4, "...##... ..#..#.. ...##### .....#.."),
    "yeh": (3, ".....##. ....#... ....##.. #.....#. #.....#."), "yeh_f": (5, "#....... #....### #.....#."),
    "alef": (0, "...#.... ...#.... ...#.... ...#.... ...#.... ...#.... ...#...."),
    "alef_f": (0, "...#.... ...#.... ...#.... ...#.... ...#.... ...#.... ...#####"),
    "alef_s": (3, "...#.... ...#.... ...#.... ...#...."), "alef_sf": (3, "...#.... ...#.... ...#.... ...#####"),
    "lamalef": (0, "#....#.. #....#.. .#...#.. .#..#... ..#.#... ...#.... ..#.#### .#..#..."),
    "lamalef_h": (0, ".##..... ##...#.. .....#.. #....#.. .#..#... ..#.#... ..##.### .#..#..."),
    "lamalef_m": (0, ".#.#.... #.#..#.. .....#.. #....#.. .#..#... ..#.#... ..##.### .#..#..."), "tatweel": (6, "########"),
    "hamza": (2, "..###... .#...... .#...... ..##.... .####..."),
}
# What hangs below, from row 8 on: the code of the lower half -> its rows
TAIL = {
    0x00: "#....... #..#.... #....... .#...##. ..###...", 0x01: "...##...", 0x02: "..#..... ..#..... ..#..... ..#.....",
    0x03: "........ ........ ...#.#..", 0x04: "#....##. .####...", 0x05: "#....##. .####...", 0x06: "....#... .###....",
    0x07: "........ ...##... ..#..... ...##... ..#.....", 0x08: "#....... #....... #....... .#...##. ..###...",
    0x09: "#...#... .###....", 0x0A: "#....#.. .####...", 0x0B: "#....#.. .####...", 0x0C: "..##....",
    0x0D: "........ ........ ....#...", 0x0E: "#....##. .####... ........ ..#.#...", 0x0F: "..##.... ........ ...##... ..#..... ...##... ..#.....",
    0x1E: "........ ...##... .##..... ...##... .##.....", 0x1F: "........ ...##... .##.....",
}
MARK = {"1": "#", "2": "#.#", "3": ".#. #.#", "hamza": ".## ##.", "madda": ".#.# #.#."}
# What the cell of each shape shows: code: (body, body of the tall font or None for the same, marks as (mark, column, row, row in the tall font), lower half)
G = {}


def letter(code, body, marks=(), low=None, tall=None):
    G[code] = (body, tall or body, marks, low)


def pair(code, init, final, mi=(), mf=(), li=None, lf=None):
    """a letter with two shapes: code is joined to the left, code + 1 is not"""
    letter(code, init, mi, li)
    letter(code + 1, final, mf, lf)


pair(0xA1, "beh_i", "yeh_f", [("hamza", 3, 0, 0)], [("hamza", 3, 1, 2)], None, 0x05)
pair(0xA3, "beh_i", "beh", [("1", 4, 7, None)], [("1", 4, 7, None)], 0x0D, 0x0D)
pair(0xA5, "beh_i", "beh", [("2", 3, 1, 1)], [("2", 3, 2, 2)])
pair(0xA7, "beh_i", "beh", [("3", 3, 0, 0)], [("3", 3, 1, 1)])
pair(0xA9, "jeem_i", "jeem", [("1", 4, 7, None)], [("1", 4, 6, None)], 0x0D, 0x00)
pair(0xAB, "jeem_i", "jeem", lf=0x08)
pair(0xAD, "jeem_i", "jeem", [("1", 4, 0, 0)], [("1", 3, 1, 1)], None, 0x08)
pair(0xAF, "seen_i", "seen", lf=0x09)
pair(0xB1, "seen_i", "seen", [("3", 3, 0, 1)], [("3", 4, 0, 1)], None, 0x09)
pair(0xB3, "sad_i", "sad", lf=0x09)
pair(0xB5, "sad_i", "sad", [("1", 5, 1, 1)], [("1", 5, 1, 1)], None, 0x09)
letter(0xB7, "tah")
letter(0xB8, "tah", [("1", 5, 1, 1)])
letter(0xB9, "ain_i")
letter(0xBA, "ain", (), 0x08)
letter(0xC0, "ain_m")
letter(0xC1, "ain_f", (), 0x08)
letter(0xC2, "ain_i", [("1", 3, 0, 0)])
letter(0xC3, "ain", [("1", 3, 0, 0)], 0x08)
letter(0xC4, "ain_m", [("1", 4, 1, 2)])
letter(0xC5, "ain_f", [("1", 4, 1, 2)], 0x08)
pair(0xC6, "feh_i", "feh", [("1", 4, 0, 0)], [("1", 5, 0, 0)])
pair(0xC8, "feh_i", "qaf", [("2", 3, 0, 0)], [("2", 4, 1, 1)], None, 0x0A)
pair(0xCA, "kaf_i", "kaf")
pair(0xCC, "lam_i", "lam", lf=0x0B)
pair(0xCE, "meem_i", "meem", li=0x01, lf=0x02)
pair(0xD0, "beh_i", "noon", [("1", 4, 1, 1)], [("1", 3, 2, 3)], None, 0x0B)
pair(0xD2, "heh_i", "heh")
letter(0xD4, "beh_i", [("2", 3, 7, None)], 0x03)
letter(0xD5, "yeh_d", [("2", 2, 7, None)], 0x0E, "yeh")
letter(0xD6, "yeh_fd", [("2", 2, 7, None)], 0x0E, "yeh_f")
pair(0xD7, "alef_s", "alef_sf", [("madda", 2, 0, 0)], [("madda", 2, 0, 0)])
pair(0xD9, "alef_s", "alef_sf", [("hamza", 2, 0, 0)], [("hamza", 2, 0, 0)])
letter(0xDF, "waw", [("hamza", 3, 0, 1)], 0x06)
pair(0xE0, "alef", "alef_f", [("hamza", 2, 6, None)], [("hamza", 2, 6, None)], 0x07, 0x07)
pair(0xE2, "alef", "alef_f")
letter(0xE4, "heh", [("2", 2, 0, 0)])
letter(0xE5, "dal")
letter(0xE6, "dal", [("1", 3, 0, 0)])
letter(0xE7, "reh", (), 0x06)
letter(0xE8, "reh", [("1", 5, 2, 2)], 0x06)
letter(0xE9, "waw", (), 0x06)
letter(0xEA, "yeh", (), 0x04)
letter(0xEB, "yeh_f", (), 0x05)
letter(0xEC, "lamalef", (), 0x0C)
letter(0xED, "lamalef_h", (), 0x0C)
letter(0xEE, "lamalef_m", (), 0x0C)
letter(0xEF, "lamalef", [("hamza", 2, 6, None)], 0x0F)
letter(0xF0, "hamza")
letter(0xF1, "tatweel")
# The vowel signs: alone, and on the line that joins two letters. (rows from the top), code, code on the line, lower half
SIGN = {0xF2: ("...##... .##..... ...##... .##.....", 0), 0xF3: (".##.##.. .##.##.. ..#..#.. .#..#...", 0), 0xF4: ("", 0x1E), 0xF5: ("...##... .##.....", 1),
        0xF7: ("...##... ...##... ....#... ...#....", 1), 0xF9: ("", 0x1F), 0xFB: (".#.#.#.. .#.#.#.. ..#.#...", 1), 0xFD: ("...#.... ..#.#... ...#....", 1)}
DIGIT = ["........ ........ ...#.... ..###... ...#....", "..#..... ..#..... ..#..... ..#..... ..#..... ..#..... ..#.....",
         ".#..#... .####... .#...... .#...... .#...... .#...... .#......", "#.#.#... #.#.#... .####... .#...... .#...... .#...... .#......",
         "...##... ..#..... .#...... ..##.... .#...... #....... .####...", "..#..... .#.#.... #...#... #...#... #...#... #...#... .###....",
         "#####... ....#... ....#... ...#.... ...#.... ...#.... ...#....", "#...#... #...#... .#.#.... .#.#.... .#.#.... ..#..... ..#.....",
         "..#..... ..#..... .#.#.... .#.#.... .#.#.... #...#... #...#...", ".###.... #...#... #...#... .####... ....#... ....#... ....#..."]
OTHER = {0x84: "........ #...#... .###.... .#.#.... .###.... #...#...", 0x8C: "........ ........ ........ ..##.... .#...... .##..... .##.....",
         0x9B: "..#..... .#...... .##..... ........ .##..... .##.....", 0x9F: ".###.... #...#... #....... .#...... ..#..... ........ ..#....."}
TURNED = dict(zip("()<>[]{}", ")(><][}{"))         # these open and close the other way round


def rows(text, first=0, n=8):
    out = [0] * n
    for i, r in enumerate(text.split()):
        out[first + i] = int(r.ljust(8, ".").replace(".", "0").replace("#", "1"), 2)
    return out


def put(cell, mark, x, y):
    for i, r in enumerate(MARK[mark].split()):
        for j, c in enumerate(r):
            if c == "#" and 0 <= x + j < 8:
                cell[y + i] |= 0x80 >> (x + j)


def narrow(cell):
    """8 columns to 6: the two columns go whose loss changes the least, a column like its neighbour first"""
    cols = [[r >> (7 - x) & 1 for r in cell] for x in range(8)]
    for _ in range(2):
        x = min(range(1, len(cols) - 1), key=lambda i: (sum(a != b for a, b in zip(cols[i], cols[i + 1])) + (0.5 if i in (1, len(cols) - 2) else 0), i))
        keep = [a | (b if sum(cols[x]) else 0) for a, b in zip(cols[x + 1], cols[x])] if cols[x + 1] != cols[x] and sum(cols[x]) > 1 else cols[x + 1]
        cols[x:x + 2] = [keep]
    return [sum(cols[x][y] << (7 - x) for x in range(len(cols))) for y in range(8)]


def latin():
    text = open(os.path.join(ROOT, "src", "font_us.asm")).read()
    got = [[int(x, 16) for x in re.findall(r"\$([0-9A-F]{2})", m)] for m in re.findall(r"^\s+db((?:\s*,?\$[0-9A-F]{2}){8})", text, re.M)]
    assert len(got) == 256, len(got)
    return got


def fonts():
    base = latin()
    small, tall = {}, {}
    for c in range(0x80, 0xFF):
        ascii_ = chr(c - 0x80) if c < 0xA0 else {0xA0: "@", **{0xBB + i: x for i, x in enumerate("[\\]^_")}, **{0xDB + i: x for i, x in enumerate("{|}~")}}.get(c)
        cell = None
        if 0x90 <= c <= 0x99:
            cell = rows(DIGIT[c - 0x90])
        elif c in OTHER:
            cell = rows(OTHER[c])
        elif c < 0xA0:
            cell = base[ord(TURNED.get(chr(c - 0x60), chr(c - 0x60)))]
        elif ascii_:
            cell = base[ord(TURNED.get(ascii_, ascii_))]
        if cell:
            small[c] = tall[c] = list(cell)
            continue
        for s, (text, k) in SIGN.items():
            if c in (s, s + 1) and (c == s or k):
                small[c], tall[c] = rows(text), rows(text, 1 if text else 0)
                if k in (0x1E, 0x1F):
                    small[c] = rows(TAIL[k].replace("........ ", ""), 6 if k == 0x1F else 4) if k == 0x1F else rows("...##... .##.....  ...##...", 5)
                if c != s:
                    small[c][5], tall[c][6] = 255, 255
        if c in G:
            body, body16, marks, low = G[c]
            small[c], tall[c] = rows(BODY[body][1], BODY[body][0]), rows(TALL[body16][1], TALL[body16][0])
            for m, x, y, y16 in marks:
                put(small[c], m, x, y)
                if y16 is not None:
                    put(tall[c], m, x, y16)
        if c not in small:
            raise SystemExit(f"no drawing for {c:02X}")
    lower = {k: rows(TAIL[k]) for k in LOWER}
    full = [[0] * 8 if c < 0x10 or c in (0x1E, 0x1F, 0x20, 0x7F, 0xFF) else base[c] if c < 0x80 else small[c] for c in range(256)]
    six = {c: narrow(v) if c in G or c in SIGN or c - 1 in SIGN else v for c, v in small.items()}
    return full, six, tall, lower


def data():
    full, six, tall, lower = fonts()
    return bytes(b for v in full for b in v) + bytes(b for f in (six, tall) for c in range(0x80, 0xFF) for b in f[c]) + bytes(b for k in LOWER for b in lower[k])


# "Bismillah al-rahman al-rahim, madrasa" and "a green meadow, or a red lamp", as screen codes from left to right
WORDS = [[int(x, 16) for x in "E4 AF E7 E5 CE 20 CF D4 AB E7 CC E2 20 D1 CE AB E7 CC E2 20 D3 CC CC E2 20 CF AF A3".split()],
         [int(x, 16) for x in "D1 ED 20 E7 CE AB D9 20 CD D4 E5 D0 C8 20 E9 D9 20 E7 B5 AD D9 20 AA E7 CE".split()]]


def show(path):
    from PIL import Image
    full, six, tall, lower = fonts()
    z, img = 4, Image.new("L", (1100, 1080), 255)

    def cell(v, x, y, w=8):
        for j, r in enumerate(v):
            for i in range(w):
                if r >> (7 - i) & 1:
                    img.paste(0, (x + i * z, y + j * z, x + i * z + z, y + j * z + z))
    low = {c: G[c][3] for c in G if G[c][3] is not None}
    low.update({0xF4: 0x1E, 0xF9: 0x1F, 0xFA: 0x1F})
    for n, (f, w) in enumerate(((full, 8), (six, 6), (tall, 8))):
        for c in range(0x80, 0xFF):
            x, y = 10 + (c % 32) * 33, 10 + n * 170 + (c // 32 - 4) * (40 if n < 2 else 70)
            cell(f[c], x, y, w)
            if n == 2 and c in low:
                cell(lower[low[c]], x, y + 8 * z, w)
    y = 640
    for f, w, s in ((full, 8, 40), (six, 6, 40), (tall, 8, 80)):
        for line in WORDS:
            for i, c in enumerate(line):
                cell(f[c] if c >= 0x80 else full[c], 10 + i * w * z, y, w)
                if f is tall and c in low:
                    cell(lower[low[c]], 10 + i * w * z, y + 8 * z, w)
            y += s
        y += 10
    img.save(path)


def main():
    a = sys.argv[1:]
    if a == ["write"]:
        open(OUT, "wb").write(data())
    elif len(a) == 2 and a[0] == "show":
        show(a[1])
    elif a == ["--selftest"]:
        if open(OUT, "rb").read() != data():
            raise SystemExit("arabic_font: src/arabic_font.bin is not what the drawings give: python3 tools/arabic_font.py write")
        print("arabic_font: src/arabic_font.bin is current")
    else:
        raise SystemExit(__doc__)


if __name__ == "__main__":
    main()
