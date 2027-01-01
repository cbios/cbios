#!/usr/bin/env python3
# Copyright (c) 2026 Joost Yervante Damad
# SPDX-License-Identifier: BSD-2-Clause
# CLEAN-ROOM: the words are the Pubdic Project's (src/kanji_words-license.txt), the table of endings is our own; no dictionary ROM of any machine is read.
"""The words of the kana-to-kanji dictionary, and the way it chooses them.

    python3 tools/kanji_words.py import PUBDIC.P       write src/kanji_words.bin from Pubdic+'s list
    python3 tools/kanji_words.py show READING ...      the words with that reading in src/kanji_words.bin
    python3 tools/kanji_words.py convert KANA ...      a sentence, as the ROM converts it
    python3 tools/kanji_words.py --selftest

A build only copies src/kanji_words.bin; this tool is for a change of the words or the endings. convert() is the example that src/kanji_dict.asm follows.

A kana is one byte, its place in KANA. The file has parts of 8 KB, as the ROM shows them:

  part 0      0: the version. 2: where the index is, 4: the number of blocks. $10: for each class of words two bytes, its first state and its cost.
              $50: words that are only grammar: kana, text (0 as it is, 1 for 来), state, cost; $FF ends them.
              $80: for each state the place of its rows. First 1 when a phrase may end there, else 0, and a state whose rows count too, or $FF. A row: the
              kana, bit 7 set on the last one, and the next state; in the order of their first kana. $FF ends them.
              The index: the first four kana of each block, 0 when there are fewer.
  the others  blocks of 512 bytes. A reading: the kana it shares with the one before * 16 + the number of its other kana, 15 when a byte with the number follows;
              those kana. Its words: counters, suffixes, numbers, then the others, each time the most used first: class * 8 + cost, then 1 for the reading itself, 2 for the reading in katakana, or the characters: a hiragana
              as $80 and up, others as JIS code with bit 7 of the second byte set on the last character; 0 ends a word that ends in hiragana.
              $FF ends a reading, $FE a block.
"""
import math
import os
import sys

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
FILE = os.path.join(ROOT, "src", "kanji_words.bin")
PART, BLOCK, INDEX = 8192, 512, 0x900
KANA = "\0ぁあぃいぅうぇえぉおかがきぎくぐけげこごさざしじすずせぜそぞただちぢっつづてでとどなにぬねのはばぱひびぴふぶぷへべぺほぼぽまみむめもゃやゅゆょよらりるれろゎわゐゑをんヴー"

# --- the endings: STATE: may a phrase end here?, rows of kana:next state
ENDINGS = {}
CLASSES = {}        # class: (first state, cost)


def state(name, end, *rows):
    ENDINGS[name] = (end, [tuple(r.split(":")) for row in rows for r in row.split()])


def verb(name, a, i, u, e, o, t):
    state(name, 0, f"{a}:MZ {i}:MASU {u}:PLAIN {e}ば:P {e}:V1 {o}:VO {t}")


def endings():
    noun = ("は:P が:P を:P に:NI へ:HE と:TO で:DE の:P も:P か:P から:KR まで:KR より:KR だけ:NP しか:P ほど:KR だ:DA だっ:TA だろう:MOD です:DESU でし:TA でしょう:MOD "
            "なら:NARA じゃ:DEWA であ:R5 なの:NANO な:NANOX ")
    state("NP", 1, noun)
    state("N", 1, "や:P など:NP ばかり:NP くらい:NP ぐらい:NP ごと:KR って:P ね:P さえ:KR こそ:KR のみ:NP でござ:MASU らし:ADJ っぽ:ADJ >NP")
    state("NA", 1, "な:NAEND に:NI だ:DA だっ:TA だろう:MOD です:DESU でし:TA でしょう:MOD で:DE なら:NARA じゃ:DEWA であ:R5 そう:NP さ:N と:P か:P なの:NANO")
    state("NAEND", 1, "の:NO")
    state("NANO", 1, "で:P に:P だ:DA です:DESU か:P は:P")
    state("NANOX", 0, "ので:P のに:P")
    state("P", 1)
    state("NI", 1, "は:P も:P")
    state("HE", 1, "の:P は:P も:P")
    state("TO", 1, "は:P も:P の:P か:P")
    state("DE", 1, "は:DEWA2 も:P の:P")
    state("DEWA2", 1, ">DEWA")
    state("DEWA", 0, "な:NAI あり:MASEN")
    state("KR", 1, "は:P が:P を:P に:NI の:P も:P で:DE だ:DA です:DESU")
    state("NARA", 1, "ば:P")
    state("NO", 1, "で:P に:P は:P が:P を:P も:P だ:DA です:DESU か:P")
    # the plain form, before a noun or at the end
    state("PLAIN", 1, "が:P けど:P けれど:KR から:KR ので:P のに:P と:TO か:P よ:YO ね:P な:P し:P まで:KR だろう:MOD でしょう:MOD らし:ADJ の:NO そう:SOU なら:NARA だけ:NP "
                      "ほど:KR より:KR べき:NP よう:YOU かも:P")
    state("PLAINA", 1, "です:DESU >PLAIN")
    state("YO", 1, "ね:P")
    state("SOU", 0, "だ:DA です:DESU")
    state("YOU", 0, "に:NI な:P だ:DA です:DESU で:P")
    state("DA", 1, "が:P けど:P から:P と:TO か:P よ:YO ね:P し:P")
    state("DESU", 1, "が:P けど:P から:P と:TO か:KA よ:YO ね:P し:P ので:P")
    state("KA", 1, "ら:P")
    state("MOD", 1, "か:P が:P から:P と:TO ね:P")
    # behind the stem for ta and te
    state("TA", 0, "た:PLAIN たら:P たり:P")
    state("TE", 0, "て:TEND ても:P ちゃ:P >TA")
    state("DD", 0, "だ:PLAIN だら:P だり:P で:TEND でも:P")
    state("TEND", 1, "は:P も:P い:V1 る:PLAIN た:PLAIN くださ:KUD ほし:ADJ み:V1 お:K5 しま:W5 き:TE くる:PLAIN い:IKU から:KR")
    state("KUD", 0, "い:P る:PLAIN っ:TE")
    state("IKU", 0, "く:PLAIN っ:TE き:MASU こ:VO か:MZ")
    # polite forms
    state("MASU", 1, "まし:MASI ます:DESU ません:MASEN2 ましょう:MOD た:TAI なが:NAGA そう:NP やす:ADJ にく:ADJ すぎ:V1 に:P なさ:NASA")
    state("MASI", 0, "た:PLAIN たら:P て:P")
    state("MASEN", 0, "ません:MASEN2")
    state("MASEN2", 1, "でし:TA か:P が:P から:P と:P ので:P よ:YO")
    state("NAGA", 0, "ら:P")
    state("NASA", 0, "い:P")
    state("TAI", 0, ">ADJ")
    # verbs
    state("V1", 1, "る:PLAIN れば:P ろ:P よう:VOE な:NAI ず:ZU られ:V1 させ:V1 >TEMASU")
    state("TEMASU", 1, "て:TEND ても:P ちゃ:P た:PLAIN たら:P たり:P >MASU")
    state("ZU", 1, "に:P")
    state("VO", 0, "う:VOE")
    state("VOE", 1, "と:TO か:P")
    state("MZ", 0, "な:NAI ず:ZU せ:V1 れ:V1 ざる:PLAIN")
    state("NAI", 0, "いで:P さそう:NP >ADJ")
    state("KU", 1, "て:TEND ても:P な:NAIR は:P も:P")
    state("NAIR", 0, "る:PLAIN っ:TE り:MASU >ADJ")
    state("KAT", 0, "っ:TE ろう:MOD")
    state("BA", 0, "ば:P")
    state("ADJ", 0, "い:PLAINA く:KU か:KAT けれ:BA さ:N そう:NP すぎ:V1 み:N")
    verb("K5", *"かきくけこ", "い:TE")
    verb("IK", *"かきくけこ", "っ:TE")
    verb("G5", *"がぎぐげご", "い:DD")
    verb("S5", *"さしすせそ", "し:TE")
    verb("T5", *"たちつてと", "っ:TE")
    verb("N5", *"なにぬねの", "ん:DD")
    verb("B5", *"ばびぶべぼ", "ん:DD")
    verb("M5", *"まみむめも", "ん:DD")
    verb("R5", *"らりるれろ", "っ:TE")
    verb("W5", *"わいうえお", "っ:TE")
    state("ZR", 0, "じ:V1 ずる:PLAIN")
    state("SA", 0, "する:PLAIN すれ:BA し:SI せず:ZU さ:SASE しろ:P せよ:P でき:V1 しよう:VOE")
    state("SI", 1, "な:NAI >TEMASU")
    state("SASE", 0, "せ:V1 れ:V1")
    state("SURU", 0, "る:PLAIN れ:BA")
    state("SEX", 0, "ず:ZU よ:P")
    state("SN", 1, "する:PLAIN すれ:BA し:SI せず:ZU さ:SASE しろ:P せよ:P でき:V1 しよう:VOE >N")
    state("NN", 1, "な:NAEND そう:NP さ:N >N")
    state("L5", 0, "い:P いま:MASU2 ら:MZ り:MASU る:PLAIN れば:P れ:P ろ:VO っ:TE")
    state("MASU2", 0, "す:DESU し:MASI せん:MASEN2")
    state("KURU", 0, "る:PLAIN れ:BA い:P よう:VOE な:NAI られ:V1 させ:V1 ず:ZU")
    state("OKX", 1, "に:P です:DESU くださ:L5 いたし:MASU でし:TA の:P は:P を:P が:P する:PLAIN し:SI でき:V1")
    state("KYU", 1, "ござ:L5 ぞんじ:V1")
    # the classes. PREFIX and SUFFIX words stand only before and behind a noun.
    for c, (s, cost) in enumerate([("P", 0), ("N", 0), ("SN", 0), ("NN", 0), ("ADJ", 0), ("V1", 0), ("K5", 0), ("G5", 0), ("S5", 0), ("T5", 0), ("N5", 0), ("B5", 0), ("M5", 0),
                                   ("R5", 0), ("W5", 0), ("ZR", 0), ("N", 5), ("N", 3), ("KYU", 0), ("P", 0), ("P", 0), ("P", 0), ("N", 10), ("N", 2), ("N", 6), ("N", 10),
                                   ("N", 16), ("P", 9), ("IK", 0), ("L5", 0), ("OKX", 3)]):
        CLASSES[c] = (s, cost)


NOUNS, VERBS, PREFIX, SUFFIX, COUNTER, NUMBER = (1, 2, 3, 16, 17, 23), (*range(4, 15), 28, 29), 24, (22, 25), 22, 23
MANY, FEW = 8, 2         # so many nouns of one reading are tried with suffixes, and so many suffixes with another suffix
RANGE = 40      # a word that costs so much more than the first is for the next group
NEXT = 10       # so much less for a number or a counter behind a number
GRAMMAR = [("す", 0, "SURU", 2), ("し", 0, "SI", 2), ("さ", 0, "SASE", 3), ("せ", 0, "SEX", 6), ("く", 1, "KURU", 3), ("こ", 1, "KURU", 4), ("き", 1, "TEMASU", 3),
           ("く", 0, "KURU", 6), ("こ", 0, "KURU", 7), ("き", 0, "TEMASU", 7)]
PHRASE, UNKNOWN, ONE = 16, 50, 6        # the cost of a phrase, of a kana that is in no word, and of a word of one kana that is no verb

# --- Pubdic+'s names of the classes
NAMES = {"名詞": 1, "サ行(する)&名詞": 2, "サ行(する)": 2, "サ行(する)&名詞化接尾語": 2, "形容動詞": 3, "形容動詞&名詞": 3, "形容動詞(たる)": 3, "形容動詞化接尾語": 3, "形容詞": 4,
         "一段": 5, "一段&名詞": 5, "一動幹": 5, "カ行五段": 6, "ガ行五段": 7, "サ行五段": 8, "タ行五段": 9, "ナ行五段": 10, "バ行五段": 11, "マ行五段": 12, "ラ行五段": 13, "ワ行五段": 14,
         "ザ行(ずる)": 15, "人名": 16, "地名": 17, "人名&地名": 17, "固有名詞": 1, "副詞": 21, "連体詞": 21, "接続詞,感動詞": 21, "助数詞": 22, "数詞": 23, "接頭語": 24, "接頭語(各)": 24,
         "接頭地名": 24, "接頭語(お),接頭語": 24, "接頭語(お)": 24, "接頭数詞": 24, "接尾語": 25, "接尾地名": 25, "接尾人名": 25, "接尾動詞": 25, "接頭助数詞": 25, "接尾助数詞": 25,
         "単漢字": 26, "記号": 27, "カ行(行く)": 28, "ラ行(下さい)": 29}
CODES = {"/#OKX/": 30, "/#KYU/": 18, "/#T30/": 1, "/#SUC/": 25, "/#KSr/": 5, "/#S5/": 8, "/#SX/": 8}
GONE = ("来", "為", "/#kx", "/#sx", "形容詞化接尾動詞", "/#N2", "//カ五", "/#T35/")     # GRAMMAR and the endings have these


def katakana(s):
    return "".join(chr(ord(c) + 96) if "ぁ" <= c <= "ん" else c for c in s)


def read_list(path):
    """Pubdic+'s list: {reading: [(cost, word, class)]}, the cheapest first"""
    seen = {}
    for line in open(path, encoding="euc_jp"):
        x = line.rstrip("\n").split(" ")
        if len(x) < 4 or x[2].startswith(GONE) or any(c not in KANA for c in x[0]):
            continue
        c = CODES.get(x[2]) or NAMES.get(x[2].split("/")[0], 21)
        seen[x[0], x[1], c] = max(int(x[3]), seen.get((x[0], x[1], c), 0))
    # what the same word says better in another class
    for r, w, c in list(seen):
        for d in {1: (2, 3), 26: (1, 2, 3, 25)}.get(c, ()):
            if (r, w, d) in seen and (r, w, c) in seen:
                seen[r, w, d] = max(seen[r, w, d], seen.pop((r, w, c)))
    for r, w, c in list(seen):          # a noun that is a suffix too (駅, 町): as frequent as that
        if c in (22, 25) and (r, w, 1) in seen:
            seen[r, w, 1] = max(seen[r, w, 1], seen[r, w, c])
    kanji = {(r, c) for r, w, c in seen if w != r and c in VERBS}
    words = {}
    for (r, w, c), f in seen.items():
        cost = min(7, max(0, 7 - int(math.log2(f + 1) * .75)))
        if w == r and (r, c) in kanji:
            cost = min(7, cost + 2)     # kana for a verb that has kanji
        words.setdefault(r, []).append((cost, -f, w, c))
    return {r: [(a, w, c) for a, _, w, c in sorted(x)] for r, x in words.items()}


def packed_word(r, w):
    if w == r:
        return b"\1"
    if w == katakana(r):
        return b"\2"
    out, end = bytearray(), False
    for ch in w:
        if "ぁ" <= ch <= "ん":
            out.append(0x80 + ord(ch) - 0x3041)
        else:
            e = ch.encode("euc_jp")
            if len(e) != 2 or e[0] == 0x8E:
                raise ValueError(ch)
            out += bytes((e[0] & 127, e[1] & 127))
        end = not "ぁ" <= ch <= "ん"
    if end:
        out[-1] |= 128
    else:
        out.append(0)
    return bytes(out)


def text_sum(text):
    """the ROM knows a candidate by this: 16 bits"""
    x = 0x5A5A
    for b in text.encode("shift_jis", "ignore"):
        x = x + b & 0xFFFF
        x = x + (x << 8) & 0xFFFF
        x = x >> 1 | (x & 1) << 15
    return x


def pack(words):
    endings()
    for r, x in words.items():
        texts = {w for _, w, _ in x} | {r, katakana(r)}
        if len({text_sum(w) for w in texts}) < len(texts):
            sys.exit(f"kanji_words: two words of {r} have the same sum: change text_sum, and SUM_NONE and sum in kanji_dict.asm")
    blocks, cur, prev, first = [], bytearray(), "", []
    code = {r: bytes(KANA.index(c) for c in r) for r in words}
    for r in sorted(words, key=code.get):
        body = bytearray()
        for cost, w, c in sorted(words[r], key=lambda x: {COUNTER: 0, 25: 1, NUMBER: 2}.get(x[2], 3)):
            try:
                body += bytes((c * 8 + cost,)) + packed_word(r, w)
            except (ValueError, UnicodeEncodeError):
                continue
        if not body:
            continue
        body.append(255)
        while True:
            p = 0
            while p < min(len(r), len(prev), 15) and r[p] == prev[p]:
                p += 1
            n = len(r) - p
            assert p < 15 or n < 14
            head = bytes((p << 4 | min(n, 15),)) + (bytes((n,)) if n >= 15 else b"") + code[r][p:]
            if len(cur) + len(head) + len(body) < BLOCK or not cur:
                break
            blocks.append(cur)
            cur, prev = bytearray(), ""
        if not cur:
            first.append(code[r][:4].ljust(4, b"\0"))
        cur += head + body
        prev = r
        assert len(cur) < BLOCK, r
    blocks.append(cur)
    names = list(ENDINGS)
    table = bytearray(PART)
    table[0:6] = bytes((1, 0)) + INDEX.to_bytes(2, "little") + len(blocks).to_bytes(2, "little")
    for c, (s, cost) in CLASSES.items():
        table[0x10 + 2 * c:0x12 + 2 * c] = bytes((names.index(s), cost))
    x = b"".join(bytes((KANA.index(k), t, names.index(s), c)) for k, t, s, c in GRAMMAR) + b"\xff"
    table[0x50:0x50 + len(x)] = x
    at = 0x80 + 2 * len(names)
    for i, (end, rows) in enumerate(ENDINGS.values()):
        table[0x80 + 2 * i:0x82 + 2 * i] = at.to_bytes(2, "little")
        more = [row[0][1:] for row in rows if row[0][0] == ">"]
        x = bytearray((end, names.index(more[0]) if more else 255))
        for row in sorted((row for row in rows if row[0][0] != ">"), key=lambda row: KANA.index(row[0][0])):
            k = bytearray(KANA.index(c) for c in row[0])
            k[-1] |= 128
            x += k + bytes((names.index(row[1]),))
        x.append(255)
        table[at:at + len(x)] = x
        at += len(x)
    assert at <= INDEX and INDEX + 4 * len(blocks) <= PART, (at, len(blocks))
    x = b"".join(first)
    table[INDEX:INDEX + len(x)] = x
    out = bytes(table) + b"".join(bytes(b + b"\xfe").ljust(BLOCK, b"\0") for b in blocks)
    return out.ljust((len(out) + PART - 1) // PART * PART, b"\xff")


def other(c):
    """the class of a character that is no kana"""
    return NUMBER if c in "０１２３４５６７８９" else 27 if c.encode("shift_jis", "replace")[0] == 0x81 else 16


class Dictionary:
    """src/kanji_words.bin, read as the ROM reads it"""

    def __init__(self, data):
        self.d = data
        self.index, self.blocks = (int.from_bytes(data[i:i + 2], "little") for i in (2, 4))

    def lookup(self, r):
        """The words of the reading r (bytes): [(class, cost, word)]; and whether longer readings begin with r."""
        lo, hi, key = 0, self.blocks, r[:4].ljust(4, b"\0")
        while hi - lo > 1:                      # the last block whose first reading is not behind r ...
            m = (lo + hi) // 2
            if self.d[self.index + 4 * m:self.index + 4 * m + 4] <= key:
                lo = m
            else:
                hi = m
        while lo and self.d[self.index + 4 * lo:self.index + 4 * lo + 4] == key and len(r) >= 4:
            lo -= 1                             # ... or more blocks when their first four kana are the same
        while lo < self.blocks:
            i, cur = PART + BLOCK * lo, b""
            while self.d[i] != 254:
                p, n = self.d[i] >> 4, self.d[i] & 15
                i += 1
                if n == 15:
                    n = self.d[i]
                    i += 1
                cur = cur[:p] + self.d[i:i + n]
                i += n
                if cur == r:
                    words, j = [], i
                    while self.d[j] != 255:
                        h, w, j = self.d[j], *self.word(j + 1, r)
                        words.append((h >> 3, h & 7, w))
                    return words, True
                if cur > r:
                    return [], cur[:len(r)] == r
                i = self.d.index(b"\xff", i) + 1
            lo += 1
        return [], False

    def word(self, i, r):
        if self.d[i] in (1, 2):
            s = "".join(KANA[c] for c in r)
            return (s if self.d[i] == 1 else katakana(s)), i + 1
        w = ""
        while self.d[i]:
            if self.d[i] & 128:
                w += chr(0x3041 + self.d[i] - 128)
                i += 1
            else:
                w += bytes((self.d[i] | 128, self.d[i + 1] | 128)).decode("euc_jp")
                i += 2
                if self.d[i - 1] & 128:
                    return w, i
        return w, i + 1

    def ends(self, state, t, i):
        """where a phrase can end that goes on with t[i:] in this state"""
        out, todo = set(), [(state, i)]
        while todo:
            s, i = todo.pop()
            if self.d[int.from_bytes(self.d[0x80 + 2 * s:0x82 + 2 * s], "little")]:
                out.add(i)
            while s != 255 and i < len(t):
                p = int.from_bytes(self.d[0x80 + 2 * s:0x82 + 2 * s], "little")
                s = self.d[p + 1]
                p += 2
                while self.d[p] & 127 <= t[i]:
                    q = i
                    while self.d[p] < 128 and t[q:q + 1] == self.d[p:p + 1]:
                        p, q = p + 1, q + 1
                    hit = self.d[p] >= 128 and t[q:q + 1] == bytes((self.d[p] & 127,))
                    while self.d[p] < 128:
                        p += 1
                    if hit:
                        todo.append((self.d[p + 1], q + 1))
                    p += 2
        return out

    def words_at(self, i, end):
        """every word that the text has at i: (its end, class, cost, word), and the words that are only grammar: class = 32 + state"""
        t = self.t
        if i == end:
            return
        if not t[i]:                    # characters that are no kana: digits are a word, and so are letters and signs together
            kind, j = other(self.s[i]), i + 1
            while j < end and not t[j] and (other(self.s[j]) == NUMBER) == (kind == NUMBER):
                j += 1
            yield j, kind, self.d[0x11 + 2 * kind] + (ONE if j - i == 1 else 0), self.s[i:j]
            return
        for j in range(i + 1, end + 1):
            if not t[j - 1]:
                break
            words, more = self.lookup(t[i:j])
            for c, cost, w in words:
                cost = 3 * cost + self.d[0x11 + 2 * c]
                if j - i == 1 and c not in VERBS + (PREFIX,) + SUFFIX:
                    cost += ONE
                yield j, c, cost, w
            if not more:
                break
        p = 0x50
        while self.d[p] != 255:
            if self.d[p] == t[i]:
                yield i + 1, 32 + self.d[p + 2], self.d[p + 3], "来" if self.d[p + 1] else KANA[t[i]]
            p += 4

    def first(self, c):
        return c - 32 if c >= 32 else self.d[0x10 + 2 * c]

    def phrases(self, i, end, last=-1, deep=2):
        """every phrase from i to end: (cost, text)"""
        tried = {}
        for j, c, k, w in self.words_at(i, end):
            if last == NUMBER and c in (COUNTER, NUMBER):
                k -= NEXT
            elif last == PREFIX and c not in (1, 2, 3) or last > 0 and last != PREFIX and c not in SUFFIX or last < 0 and c in SUFFIX:
                continue
            if c != PREFIX and end in self.ends(self.first(c), self.t, j):
                yield k, w + self.s[j:end]
            tried[j] = tried.get(j, 0) + (c in NOUNS + SUFFIX and c != NUMBER)
            if c in (PREFIX, NUMBER) or deep and c in NOUNS + SUFFIX and tried[j] <= (FEW if deep == 1 else MANY):
                for k2, w2 in self.phrases(j, end, c, deep - (c not in (PREFIX, NUMBER))):
                    yield k + k2, w + w2

    def read(self, text):
        """take a text"""
        self.s = text
        self.t = bytes(max(0, KANA.find(c)) for c in text)

    def split(self, begin=0):
        """The places where the phrases of the cheapest way begin. Each place of the text is looked at once: four lists hold the cost up to it and where its phrase began."""
        big, n = 4095, len(self.t)
        at, noun, num, pre = ([[big, 0] for _ in range(n + 1)] for _ in range(4))      # a new phrase begins here; inside one, behind a noun, a number, a prefix
        at[begin][0] = 0

        def better(x, i, cost, start):
            if cost < x[i][0] and (x is at or i - start < 16):
                x[i] = [cost, start]
        for i in range(begin, n):
            new = at[i][0] + PHRASE
            better(at, i + 1, new + UNKNOWN, i)
            for j, c, k, _ in self.words_at(i, n):
                base, start = new, i
                if c in SUFFIX:
                    base, start = noun[i]
                elif c in (1, 2, 3) and pre[i][0] < new:
                    base, start = pre[i]
                if c in (COUNTER, NUMBER) and num[i][0] <= base:
                    base, start = num[i][0] - NEXT, num[i][1]
                if base >= big - NEXT:
                    continue
                k += base
                if c == PREFIX:
                    better(pre, j, k, start)
                    continue
                if c in NOUNS + SUFFIX:
                    better(num if c == NUMBER else noun, j, k, start)
                for e in self.ends(self.first(c), self.t, j):
                    better(at, e, k - min(3, e - start), start)
        out, i = [], n
        while i > begin:
            i = at[i][1]
            out.append(i)
        return out[::-1]

    def candidates(self, a, b):
        """the first group of texts for one phrase, the cheapest first; the kana themselves and katakana are the last"""
        found = sorted((k, i, w) for i, (k, w) in enumerate(self.phrases(a, b)))
        found = [x for x in found if x[0] < found[0][0] + RANGE]
        return list(dict.fromkeys([w for _, _, w in found] + [self.s[a:b]] + [katakana(self.s[a:b])] * (len(found) > 0 or b - a > 1)))

    def convert(self, text):
        self.read(text)
        s = self.split() + [len(text)]
        return [self.candidates(a, b)[0] for a, b in zip(s, s[1:])]


def selftest():
    d = Dictionary(open(FILE, "rb").read())
    want = {"にほんごをべんきょうしています": "日本語を勉強しています", "ふぁいるをでぃすくにほぞんしてください": "ファイルをディスクに保存してください",
            "しごとがいそがしくてやすめない": "仕事が忙しくて休めない", "さくらいさんからでんわがありました": "桜井さんから電話がありました"}
    bad = [(a, d.convert(a)) for a, b in want.items() if "".join(d.convert(a)) != b]
    for a, b in bad:
        print("kanji_words:", a, "->", "|".join(b))
    print(f"kanji_words: {len(want) - len(bad)} of {len(want)} sentences, {len(d.d) // 1024} KB")
    return 1 if bad else 0


def main(argv):
    if argv[:1] == ["import"] and len(argv) == 2:
        data = pack(read_list(argv[1]))
        with open(FILE, "wb") as f:
            f.write(data)
        print(f"{FILE}: {len(data)} bytes, {Dictionary(data).blocks} blocks")
        return 0
    if argv[:1] == ["--selftest"]:
        return selftest()
    if argv[:1] in (["show"], ["convert"]) and len(argv) > 1:
        d = Dictionary(open(FILE, "rb").read())
        for a in argv[1:]:
            if argv[0] == "convert":
                print("|".join(d.convert(a)))
            else:
                print(a, *(f"{w}/{c}/{k}" for c, k, w in d.lookup(bytes(KANA.index(x) for x in a))[0]))
        return 0
    print(__doc__)
    return 2


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
