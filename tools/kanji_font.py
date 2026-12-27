#!/usr/bin/env python3
# Copyright (c) 2026 Joost Yervante Damad
# SPDX-License-Identifier: BSD-2-Clause
# CLEAN-ROOM: the characters are the public-domain Shinonome font's and our own drawings; no kanji ROM of any machine is read.
"""The 16x16 kanji font ROM of the Japanese C-BIOS machines.

    python3 tools/kanji_font.py show CODE [CODE ...]     characters as text (JIS codes in hex, or the characters themselves)
    python3 tools/kanji_font.py import GOTHIC.bdf MINCHO.bdf    write src/kanji16.bin from Shinonome's two BDF files
    python3 tools/kanji_font.py half HALF.bdf     write src/kanji8.bin, the letters of the kanji text mode, from Shinonome's shnm8x16r.bdf
    python3 tools/kanji_font.py --selftest

src/kanji16.bin is the finished ROM: 256 KB, JIS level 1, then level 2. A build only copies it; this tool is for a change of the font.
Shinonome took 107 symbols from X11's jiskan16, which is used by permission and is not public domain (Shinonome's AUTHORS
file lists them). They are left out: 32 are line-drawing characters, which the ROM has no place for, one kana comes from
Shinonome's own Mincho face, and symbols() below draws the other 74.

A character's place: number (row - $20) * 96 + column - $20, 512 less from row $30 on; 32 bytes
each, the upper left, upper right, lower left and lower right 8x8 cells."""
import os
import sys

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
FONT = os.path.join(ROOT, "src", "kanji16.bin")
FROM_JISKAN = [int(x, 16) for x in """2124 2125 2126 212F 2131 2132 213D 213E 213F 2140 2142 2143 2144 2145 2146 2147 2148 2149
214C 214D 214E 214F 2156 2157 2158 2159 215A 215B 215D 215F 2160 2161 2162 2165 2166 2168 2169 216A 216B 216C 216D 2174 217A
217B 217C 217D 217E 2221 2222 2223 2228 223A 223B 223C 223D 224C 224D 224E 2250 225C 225D 2261 2262 2266 2267 2268 2269 226A
2274 2276 2278 227E 2570 262E 2725""".split()] + list(range(0x2821, 0x2841))
WI = 0x2570                                     # the kana taken from the Mincho face


class Dots:
    """A 16x16 drawing; symbols are centred on (7, 7), so column and row 15 stay free between characters."""

    def __init__(self, dots=()):
        self.d = set(dots)

    def line(self, *pts):
        """a line through the points given"""
        for (x, y), (x1, y1) in zip(pts, pts[1:]):
            n = max(abs(x1 - x), abs(y1 - y), 1)
            self.d |= {(int(x + (x1 - x) * i / n + .5), int(y + (y1 - y) * i / n + .5)) for i in range(n + 1)}
        return self

    def box(self, x, y, x1, y1):
        self.d |= {(i, j) for i in range(x, x1 + 1) for j in range(y, y1 + 1)}
        return self

    def disc(self, x, y, r):
        self.d |= {(i, j) for i in range(16) for j in range(16) if (i - x) ** 2 + (j - y) ** 2 <= r * r + r * .6}
        return self

    def ring(self, x, y, r):
        """the edge of a disc: its dots with a neighbour outside it"""
        d = Dots().disc(x, y, r).d
        self.d |= {(i, j) for i, j in d if {(i + 1, j), (i - 1, j), (i, j + 1), (i, j - 1)} - d}
        return self

    def flip(self):
        return Dots((14 - x, y) for x, y in self.d)

    def turn(self):
        return Dots((14 - x, 14 - y) for x, y in self.d)

    def move(self, dx, dy=0):
        return Dots((x + dx, y + dy) for x, y in self.d)

    def __add__(self, o):
        return Dots(self.d | o.d)

    def rows(self):
        assert all(0 <= x < 16 and 0 <= y < 16 for x, y in self.d)
        return [sum(0x8000 >> x for x, y in self.d if y == j) for j in range(16)]


def symbols():
    """{JIS code: rows}: our own drawings"""
    D = Dots
    s = {}
    s[0x2124] = D().box(2, 11, 3, 12).line((3, 13), (2, 14))
    s[0x2125] = D().box(2, 12, 3, 13)
    s[0x2126] = D().box(6, 6, 8, 8)
    s[0x212F] = D().box(4, 1, 5, 2).box(9, 1, 10, 2)
    s[0x2131] = D().line((0, 0), (15, 0))
    s[0x2132] = D().line((0, 14), (15, 14))
    s[0x213D] = D().line((0, 7), (15, 7))
    s[0x213E] = D().line((4, 7), (10, 7))
    s[0x213F] = D().line((14, 0), (0, 14))
    s[0x2140] = s[0x213F].flip()
    s[0x2142] = D().line((5, 0), (5, 15)).line((9, 0), (9, 15))
    s[0x2143] = D().line((7, 0), (7, 15))
    s[0x2144] = D().box(1, 7, 2, 8).box(6, 7, 7, 8).box(11, 7, 12, 8)
    s[0x2145] = D().box(3, 7, 4, 8).box(10, 7, 11, 8)
    s[0x2147] = D().box(1, 1, 2, 2).line((2, 3), (1, 4))
    s[0x2149] = s[0x2147] + s[0x2147].move(4)
    s[0x2146] = D().line((13, 1), (12, 2)).box(12, 3, 13, 4)
    s[0x2148] = s[0x2146] + s[0x2146].move(-4)
    s[0x214C] = D().line((13, 0), (9, 4), (9, 10), (13, 14))
    s[0x214E] = D().line((13, 0), (10, 0), (10, 14), (13, 14))
    s[0x2156] = D().line((14, 0), (9, 0), (9, 9))
    s[0x2158] = D().line((14, 0), (8, 0), (8, 10), (10, 10), (10, 2), (14, 2), (14, 0))
    s[0x215A] = D()
    for y in range(15):
        s[0x215A].line((8, y), (9 + abs(7 - y) * 5 // 7, y))
    for a, b in ((0x214C, 0x214D), (0x214E, 0x214F), (0x215A, 0x215B)):
        s[b] = s[a].flip()
    s[0x2157], s[0x2159] = s[0x2156].turn(), s[0x2158].turn()
    bar = lambda *ys: sum((D().line((1, y), (13, y)) for y in ys), D())     # noqa: E731
    s[0x215D] = bar(7)
    s[0x215F] = D().line((2, 2), (12, 12)).line((12, 2), (2, 12))
    s[0x2160] = bar(7).box(6, 2, 8, 3).box(6, 11, 8, 12)
    s[0x2161] = bar(5, 9)
    s[0x2162] = bar(5, 9).line((11, 1), (3, 13))
    s[0x2261] = bar(3, 7, 11)
    s[0x2262] = bar(5, 9).box(2, 1, 3, 2).box(11, 12, 12, 13)
    s[0x2165] = D().line((12, 0), (2, 4), (12, 8)).line((2, 10), (12, 10)).line((2, 13), (12, 13))
    s[0x2166] = s[0x2165].flip()
    s[0x2168] = D().box(6, 2, 7, 3).box(2, 10, 3, 11).box(10, 10, 11, 11)
    s[0x2268] = D().box(6, 10, 7, 11).box(2, 2, 3, 3).box(10, 2, 11, 3)
    s[0x2169] = D().ring(5, 9, 4).line((8, 6), (13, 1)).line((9, 1), (13, 1), (13, 5))
    s[0x216A] = D().ring(7, 4, 4).line((7, 8), (7, 14)).line((4, 11), (10, 11))
    s[0x216B] = D().ring(3, 3, 2)
    s[0x216C] = D().line((3, 0), (1, 4))
    s[0x216D] = D().line((3, 0), (1, 4)).line((7, 0), (5, 4))
    s[0x2174] = D().line((5, 1), (3, 13)).line((11, 1), (9, 13)).line((1, 5), (13, 5)).line((1, 9), (13, 9))
    s[0x217A] = D()                                 # each row from its left edge to the same distance from the right one
    for y, xs in enumerate(((7,), (7,), (6,), (6,), (5,), (0,), (1,), (3,), (4,), (4,), (3,), (3,), (2, 6), (2, 4), (1, 3))):
        s[0x217A].line((xs[0], y), (xs[1] if len(xs) > 1 else 14 - xs[0], y))
        s[0x217A].line((14 - xs[0], y), (14 - xs[1] if len(xs) > 1 else xs[0], y))
    s[0x217B], s[0x217C], s[0x217D] = D().ring(7, 7, 6), D().disc(7, 7, 6), D().ring(7, 7, 6).ring(7, 7, 3)
    s[0x227E] = D().ring(7, 7, 7)
    s[0x217E] = D().line((7, 0), (14, 7), (7, 14), (0, 7), (7, 0))
    s[0x2221] = D((x, y) for x in range(15) for y in range(15) if abs(x - 7) + abs(y - 7) <= 7)
    s[0x2222] = D().line((1, 1), (13, 1), (13, 13), (1, 13), (1, 1))
    s[0x2223] = D().box(1, 1, 13, 13)
    s[0x2228] = D().line((1, 1), (13, 13)).line((13, 1), (1, 13)).box(6, 1, 8, 2).box(6, 12, 8, 13).box(
        1, 6, 2, 8).box(12, 6, 13, 8)
    s[0x223A] = D().line((12, 2), (5, 2), (2, 5), (2, 9), (5, 12), (12, 12)).line((2, 7), (12, 7))
    s[0x223C] = D().line((12, 1), (4, 1), (2, 3), (2, 7), (4, 9), (12, 9)).line((2, 12), (12, 12))
    s[0x223B], s[0x223D] = s[0x223A].flip(), s[0x223C].flip()
    s[0x224C] = D().line((1, 6), (12, 6), (12, 10))
    s[0x224D] = D().line((1, 5), (11, 5)).line((1, 9), (11, 9)).line((8, 1), (14, 7), (8, 13))
    s[0x224E] = D().line((3, 5), (11, 5)).line((3, 9), (11, 9)).line((5, 2), (0, 7), (5, 12)).line((9, 2), (14, 7), (9, 12))
    s[0x2250] = D().line((2, 1), (12, 1), (12, 13), (2, 13)).line((3, 7), (12, 7))
    s[0x225C] = D().line((11, 1), (1, 12), (13, 12))
    s[0x225D] = D().line((7, 1), (7, 12)).line((1, 12), (13, 12))
    s[0x2266] = D().line((1, 6), (1, 8), (3, 10), (5, 10), (9, 4), (11, 4), (13, 6), (13, 8))
    s[0x2267] = D().line((13, 4), (11, 4), (6, 10), (3, 10), (1, 8), (1, 6), (3, 4), (6, 4), (11, 10), (13, 10))
    s[0x2269] = D().line((10, 2), (9, 0), (8, 1), (7, 3), (7, 11), (6, 13), (5, 14), (4, 12))
    s[0x226A] = s[0x2269].move(-3) + s[0x2269].move(3)
    s[0x2274] = D().line((5, 2), (5, 14)).line((9, 0), (9, 12)).line((2, 6), (12, 4)).line((2, 7), (12, 5)).line((2, 10), (12, 8)).line(
        (2, 11), (12, 9))
    s[0x2276] = D().line((8, 0), (8, 11)).line((8, 1), (12, 5), (12, 8)).box(5, 10, 8, 10).box(4, 11, 8, 12).box(5, 13, 7, 13)
    s[0x2278] = D().line((7, 0), (7, 14)).line((3, 4), (11, 4)).line((3, 10), (11, 10))
    s[0x262E] = D().line((2, 1), (12, 1)).line((4, 7), (10, 7)).line((2, 13), (12, 13))
    s[0x2725] = D().line((11, 11), (11, 1), (4, 1), (4, 6), (2, 11)).line((1, 14), (1, 11), (13, 11), (13, 14))
    return {k: v.rows() for k, v in s.items()}


def read_bdf(path, width=16):
    out, code, rows = {}, None, None
    for ln in open(path, encoding="latin-1"):
        w = ln.split()
        if w[:1] == ["ENCODING"]:
            code = int(w[1])
        elif w[:1] == ["BBX"] and w[1:] != [str(width), "16", "0", "-2"]:
            sys.exit(f"{path}: {code:04X} is not {width}x16")
        elif w[:1] == ["BITMAP"]:
            rows = []
        elif w[:1] == ["ENDCHAR"]:
            out[code], rows = rows, None
        elif rows is not None:
            rows.append(int(w[0], 16))
    return out


def imported(gothic, mincho):
    g, m = read_bdf(gothic), read_bdf(mincho)
    keep = {k: v for k, v in g.items() if k not in FROM_JISKAN}
    keep[WI] = m[WI]
    return keep


# The letters of the kanji text mode, 8x16, 16 bytes each: $20-$7F, $80, $A1-$DF, $FD, $FE. The other bytes begin a kanji. Shinonome has all
# but $80, $FD and $FE (a spade and two pairs of triangles, as the Japanese MSX character set has there): those three are our own.
HALF = os.path.join(ROOT, "src", "kanji8.bin")
HALF_CODES = [*range(0x20, 0x81), *range(0xA1, 0xE0), 0xFD, 0xFE]
HALF_OWN = {0x80: [0, 0, 0x10, 0x10, 0x38, 0x38, 0x7C, 0x7C, 0xFE, 0xFE, 0xFE, 0x54, 0x10, 0x38, 0, 0],
            0xFD: [0, 0, 0, 0xFE, 0x7C, 0x7C, 0x38, 0x10, 0x10, 0x38, 0x7C, 0x7C, 0xFE, 0, 0, 0],
            0xFE: [0, 0, 0, 0, 0x82, 0xC6, 0xEE, 0xFE, 0xFE, 0xEE, 0xC6, 0x82, 0, 0, 0, 0]}


def half(path):
    g = {**read_bdf(path, 8), 0x7F: [0] * 16, **HALF_OWN}
    return bytes(b for c in HALF_CODES for b in g[c])


def number(code):
    row, col = code >> 8, code & 255
    return None if 0x28 <= row <= 0x2F else (row - 0x20) * 96 + col - 0x20 - (512 if row >= 0x30 else 0)


PLACES = {number(r << 8 | c): r << 8 | c for r in range(0x21, 0x75) for c in range(0x21, 0x7F) if not 0x28 <= r <= 0x2F}


def rom(chars):
    b = bytearray(0x40000)
    for k, rows in chars.items():
        n = number(k)
        b[32 * n:32 * n + 32] = bytes([r >> 8 for r in rows[:8]] + [r & 255 for r in rows[:8]] + [r >> 8 for r in rows[8:]]
                                      + [r & 255 for r in rows[8:]])
    return bytes(b)


def font(b=None):
    """the characters in the ROM: {JIS code: 16 rows}; the space is the only blank one"""
    b = b or open(FONT, "rb").read()
    out = {}
    for n, k in PLACES.items():
        c = b[32 * n:32 * n + 32]
        if any(c) or k == 0x2121:
            out[k] = [c[y] << 8 | c[y + 8] for y in (*range(8), *range(16, 24))]
    return out


def show(codes):
    f = font()
    for i in range(0, len(codes), 8):
        for y in range(16):
            print("  ".join("".join(".#"[f[c][y] >> 15 - x & 1] for x in range(16)) for c in codes[i:i + 8]))
        print()


def jis(text):
    if len(text) == 4 and text.isascii():
        return [int(text, 16)]
    return [(b[0] & 127) << 8 | b[1] & 127 for b in (c.encode("euc_jp") for c in text)]


def selftest():
    f, sym = font(), symbols()
    want = set()
    for r in range(0x21, 0x75):
        for c in range(0x21, 0x7F):
            try:
                bytes([r | 128, c | 128]).decode("euc_jp")
                want.add(r << 8 | c)
            except UnicodeDecodeError:
                pass
    lines = set(range(0x2821, 0x2841))
    r = rom(f)
    n = number(0x3021) * 32
    h = open(HALF, "rb").read()
    h = {c: h[16 * i:16 * i + 16] for i, c in enumerate(HALF_CODES)}
    checks = {
        "every JIS X 0208 character but the line-drawing ones is there": set(f) == want - lines,
        "the 74 symbols are exactly those left out of the import": set(sym) == set(FROM_JISKAN) - lines - {WI} and len(sym) == 74,
        "they are our drawings": all(f[k] == sym[k] for k in sym),
        "the file is these characters and nothing else": r == open(FONT, "rb").read(),
        "only the space is blank": [k for k in f if not any(f[k])] == [0x2121],
        "no two characters share a place": len({number(k) for k in f}) == len(f),
        "the ROM's cell order": bytes(x for y in range(8) for x in (r[n + y], r[n + 8 + y])) == b"".join(v.to_bytes(2, "big") for v in f[0x3021][:8]),
        "the letters of 8x16: all there, only the space and $7F blank": [c for c in h if len(h[c]) != 16 or not any(h[c])] == [0x20, 0x7F],
        "three of them are our drawings": all(list(h[c]) == HALF_OWN[c] for c in HALF_OWN),
        "level 2 starts at 128 KB": number(0x5021) * 32 == 0x20000 + 32 and any(r[0x20020:0x20040]),
    }
    for k, ok in checks.items():
        print(("ok   " if ok else "FAIL ") + k)
    return 0 if all(checks.values()) else 1


def main():
    a = sys.argv[1:]
    if a == ["--selftest"]:
        return selftest()
    if a[:1] == ["show"]:
        show(sum((jis(t) for t in a[1:]), []))
    elif a[:1] == ["import"] and len(a) == 3:
        with open(FONT, "wb") as f:
            f.write(rom({**imported(a[1], a[2]), **symbols()}))
    elif a[:1] == ["half"] and len(a) == 2:
        with open(HALF, "wb") as f:
            f.write(half(a[1]))
    else:
        sys.exit(__doc__)
    return 0


if __name__ == "__main__":
    sys.exit(main())
