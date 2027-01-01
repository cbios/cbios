; C-BIOS kanji dictionary ROM: from kana to kanji, by the interface MSX-JE
;
; Copyright (c) 2026 Joost Yervante Damad.  All rights reserved.
;
; Redistribution and use in source and binary forms, with or without
; modification, are permitted provided that the following conditions
; are met:
; 1. Redistributions of source code must retain the above copyright
;    notice, this list of conditions and the following disclaimer.
; 2. Redistributions in binary form must reproduce the above copyright
;    notice, this list of conditions and the following disclaimer in the
;    documentation and/or other materials provided with the distribution.
;
; THIS SOFTWARE IS PROVIDED BY THE AUTHOR ``AS IS'' AND ANY EXPRESS OR
; IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE IMPLIED WARRANTIES
; OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE ARE DISCLAIMED.
; IN NO EVENT SHALL THE AUTHOR BE LIABLE FOR ANY DIRECT, INDIRECT,
; INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING, BUT
; NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES; LOSS OF USE,
; DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND ON ANY
; THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT
; (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE OF
; THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
;


; A ROM with parts of 8 KB behind a mapper as ASCII's (ASCII8), with 8 KB of
; battery memory. This is the first part, always at $4000. The words are behind
; it (src/kanji_words.bin); one part at a time is at $6000, WORDS.
; docs/concepts/msx-je.md has the interface. tools/kanji_words.py has the form
; of the words, and the same search in Python to compare with.
;
; The calls run in page 1, so the caller's work area and buffers are in page 2
; or 3. IX is the work area in all of this file; nothing else is kept in RAM.

WORDS:          equ     $6000
WORDS_PART:     equ     $6800           ; writes the part that is at WORDS
WORDS_BLOCKS:   equ     WORDS + 4       ; the first part: how many blocks
WORDS_CLASS:    equ     WORDS + $10     ; the state and the cost of a class
WORDS_GRAMMAR:  equ     WORDS + $50     ; the words that are only grammar
WORDS_STATE:    equ     WORDS + $80     ; where the endings of a state are
WORDS_INDEX:    equ     WORDS + $900    ; the first four kana of each block

; the costs, as in kanji_words.py
PHRASE:         equ     16              ; a phrase
UNKNOWN:        equ     50              ; a kana that is in no word
ONE:            equ     6               ; a word of one kana
NEXT:           equ     10              ; less for a counter behind a number
FAR:            equ     $0FFF           ; no way leads here

; what a class of words can do
GOES_ON:        equ     $01             ; a suffix can follow
VERB:           equ     $02
PREFIX:         equ     $04
SUFFIX:         equ     $08
COUNT:          equ     $10             ; a number or a counter
NUMBER:         equ     $20
PLAIN:          equ     $40             ; a prefix can go before it

; The work area. A position is a character of the reading, from 0.
W_MAX:          equ     0               ; how many characters fit
W_N:            equ     1               ; how many the reading has
W_FROM:         equ     2               ; the phrase that is looked at: begin
W_END:          equ     3               ; and end
W_FIRST:        equ     4               ; the first phrase ends here
W_FIRST0:       equ     5               ; and did so when the reading came
W_COUNT:        equ     6               ; candidates in this group
W_NOW:          equ     7               ; the candidate that was given last
W_LOW:          equ     8               ; cost and number of the last word of the group before: 3 bytes
W_REST:         equ     11              ; a bit for each position where a phrase begins: 4 bytes
W_MODE:         equ     15              ; see below
W_I:            equ     16              ; a word begins here
W_J:            equ     17              ; and ends here
W_LEN:          equ     18              ; its length
W_KEY:          equ     19              ; its first kana: 4 bytes
W_BLOCK:        equ     23              ; 2 bytes
W_PART:         equ     25              ; the part of its block
W_FLAGS:        equ     26              ; of its class
W_STATE:        equ     27
W_START:        equ     28              ; the phrase began here
W_K:            equ     29              ; the cost up to here: 2 bytes
W_NEW:          equ     31              ; the cost of a new phrase here: 2 bytes
W_DEAR:         equ     31              ; (only for one phrase) a word that makes it cost this or more is of no use
W_LEFT:         equ     29              ; (only for one phrase) not 0: a word was left out for that
W_SEEN:         equ     33              ; a bit for each class that was looked at: 4 bytes
W_CAN:          equ     37              ; and can end where it must: 4 bytes
W_LAST:         equ     41              ; the class in front, 255 for none
W_DEEP:         equ     42              ; how many suffixes may follow
W_SUM:          equ     43              ; the cost of the words in front
W_SEQ:          equ     44              ; number of a candidate in the order they are found: 2 bytes
W_SINK:         equ     46              ; where the text goes, or its sum: 2 bytes
W_ROOM:         equ     48              ; bytes that still fit
W_CAP:          equ     49              ; how many candidates the list can have
W_CNT:          equ     50              ; and has
W_MORE:         equ     51              ; there were more
W_STACK:        equ     52              ; 2 bytes
W_LIST:         equ     54              ; the list: 2 bytes
W_BEST:         equ     56              ; a list of one: 5 bytes
W_WANT:         equ     61              ; the sum of the candidate to write: 2 bytes
W_LETTERS:      equ     29              ; (typing) the letters in front of a vowel: 6 bytes
W_KANA:         equ     36              ; (typing) the kana for them: 4 bytes
W_KANAS:        equ     41              ; (typing) and how many
W_WORDS:        equ     63              ; candidates in this group without the reading itself
; What the terminal calls keep beside that. The text typed is where the reading is.
T_N:            equ     64              ; characters typed: the first W_N of them are the reading
T_CURSOR:       equ     65              ; the cursor is on this one
T_RUN:          equ     66              ; so many before it are Latin letters that can still become kana
T_MODE:         equ     67              ; what is shown: SHOW_...
T_GIVEN:        equ     68              ; what was accepted, for call 7: GIVEN_...
T_LATIN:        equ     69              ; 128: letters stay letters (F1); a bit of the status
T_SIZE:         equ     70              ; W_MAX for the calls from $40 on
W_CLASS:        equ     71              ; the class of the last word of the candidate that was written, 255: not one to remember
W_AT:           equ     72              ; where the last search ended, for one with a kana more: W_I, 255 for nowhere
W_AT_J:         equ     73              ; W_J
W_AT_HL:        equ     74              ; the place in the block, 2 bytes
W_AT_BC:        equ     76              ; kana that are left in that reading, and that are the same: 2 bytes
W_ALONE:        equ     78              ; 1: the group is one candidate that was accepted before; 2: after that group
W_KNOWN:        equ     80              ; the last searches, 8 times 4 bytes: W_I * 8 + the length - 1, or 255; HL and what was found; the part
W_CODES:        equ     112             ; the reading as codes, 0 for what is no kana, and a 0
;                                       ; then the reading itself, W_MAX * 2 bytes, then the lists

; T_MODE
SHOW_TYPED:     equ     0
SHOW_WORDS:     equ     1               ; the conversion of what is in front of the cursor
SHOW_HALF:      equ     2               ; that part in half width
SHOW_KATAKANA:  equ     3               ; a conversion, its first phrase in katakana
SHOW_HIRAGANA:  equ     4               ; the same in hiragana

; T_GIVEN
GIVEN_PHRASE:   equ     1               ; the first phrase
GIVEN_ALL:      equ     2               ; everything
GIVEN_TYPED:    equ     3               ; what was typed, up to the cursor
GIVEN_WORDS:    equ     4               ; the conversion, and more was typed behind it

T_MAX:          equ     14              ; characters that can be typed: a window has 28 columns
T_OUT:          equ     135             ; what to draw or the text accepted: from the lists on
T_OUT_SIZE:     equ     66

LINE_COLOURS:   equ     31              ; what is typed
PHRASE_COLOURS: equ     245             ; the phrase that is chosen

PUTPNT:         equ     $F3F8           ; the keys that wait
GETPNT:         equ     $F3FA
KEYBUF:         equ     $FBF0
KEYBUF_END:     equ     $FC18

; W_MODE
M_WRITE:        equ     0               ; write a candidate, not only its sum
M_WORDS:        equ     1               ; look for one phrase, not for all
M_BEST:         equ     2               ; keep only the cheapest candidate

; A candidate in the list: cost, number (low, high), sum (low, high). The cost 254 stands for
; the reading itself and 255 for the reading in katakana.
AS_REMEMBERED:  equ     253             ; the cost of a candidate that was accepted before
AS_IS:          equ     254
MANY:           equ     8               ; so many nouns of one reading are tried with suffixes
FEW:            equ     2               ; and so many suffixes with another suffix
RANGE:          equ     40              ; a word that costs so much more than the first is for the next group
MOST:           equ     48              ; candidates in a group, without those two
CHEAP:          equ     100             ; the cost of no word at all: a number makes it less

                org     $4000

                db      "AB"
                dw      init
                dw      0,0,0
                db      "ZBJE",0,0      ; so the input line of CALL KANJI knows it

                ds      $4028 - $

; The one entry: the call's number in A, the work area in HL.
entry:          ei                      ; (a call to another slot switches interrupts off)
                push    hl
                pop     ix
                cp      11
                jr      c,entry1
                sub     $40 - 11
                cp      11
                jr      c,entry_none
                cp      (calls_end - calls) / 2
                jr      nc,entry_none
entry1:         push    de
                add     a,a
                ld      e,a
                ld      d,0
                ld      hl,calls
                add     hl,de
                ld      a,(hl)
                inc     hl
                ld      h,(hl)
                ld      l,a
                pop     de
                jp      (hl)
entry_none:     xor     a
                ret

calls:          dw      entry_none,call_sizes,call_start,call_close,call_forget,call_take_back
                dw      call_keys,call_text,call_readings,call_windows,call_other_key
                dw      call_full,call_half,call_typed_kata,call_typed_hira,call_hiragana,call_katakana
                dw      call_open,call_convert,call_next,call_previous,call_group,call_group_back
                dw      call_accept,call_phrase,call_close,call_add,call_delete
calls_end:

; ---------------------------------------------------------------- small things

; The first part of the words at WORDS. Keeps everything.
tables:         push    af
                ld      a,1
                ld      (WORDS_PART),a
                pop     af
                ret

code_at_i:      ld      a,(ix+W_I)
; A position -> HL = its code
code_at:        add     a,W_CODES
; HL = byte A of the work area
area:           push    ix
                pop     hl
                add     a,l
                ld      l,a
                ret     nc
                inc     h
                ret

; A position -> HL = its character
text_at:        add     a,a
                add     a,(ix+W_MAX)
                add     a,W_CODES + 1
                jr      area            ; at most 112 + 33 + 64

; HL = the lists behind the reading
lists:          ld      a,(ix+W_MAX)
                push    de
                ld      e,a
                add     a,a
                add     a,e
                add     a,W_CODES + 1
                pop     de
                jr      area

; A position -> HL = what is known of it, 9 bytes: cost and begin of the cheapest
; way to it, then cost (12 bits) and length of a phrase that is not complete there,
; behind a noun, a number and a prefix. Changes DE.
record:         ld      e,a
                ld      d,0
                call    lists
                add     hl,de
                ex      de,hl
                add     hl,hl
                add     hl,hl
                add     hl,hl
                add     hl,de
                ret

; A position -> HL = what the phrase that begins there costs, 255 when that is not known. Behind the first 120
; bytes of the lists (264 with 32 characters): the last records, of which split_back needs no more by then.
cost_at:        push    de
                ld      e,a
                ld      d,0
                call    lists
                add     hl,de
                ld      a,(ix+W_MAX)
                inc     a
                add     a,a
                add     a,a
                add     a,a
                ld      e,a
                rl      d
                add     hl,de
                pop     de
                ret

; bit A of the four bytes at HL: HL = its byte, A = its mask, Z when it is 0
bit_at:         push    bc
                ld      c,a
                rrca
                rrca
                rrca
                and     3
                add     a,l
                ld      l,a
                jr      nc,bit_at1
                inc     h
bit_at1:        ld      a,c
                and     7
                ld      b,a
                ld      a,1
                jr      z,bit_at3
bit_at2:        add     a,a
                djnz    bit_at2
bit_at3:        pop     bc
                push    af
                and     (hl)
                jr      z,bit_at4
                pop     af
                or      a
                ret
bit_at4:        pop     af
                cp      a
                ret

; ---------------------------------------------------------------- the words

; Look for the reading from W_I to W_J.
; A = 2: found, HL = its words; 1: longer readings begin with it; 0: none does
lookup:         ld      a,(ix+W_J)
                sub     (ix+W_I)
                ld      (ix+W_LEN),a
                dec     a
                cp      8
                jr      nc,search_word
; The same places are asked for again and again.
                ld      b,a
                ld      a,(ix+W_I)
                add     a,a
                add     a,a
                add     a,a
                or      b
                ld      c,a
                and     8
                add     a,a
                ld      l,a
                ld      a,b
                and     3
                add     a,a
                add     a,a
                or      l
                add     a,W_KNOWN
                call    area
                ld      a,(hl)
                cp      c
                jr      z,lookup_known
                push    hl
                push    bc
                call    search_word
                ex      de,hl
                pop     bc
                pop     hl
                ld      (hl),c
                inc     hl
                ld      (hl),e
                inc     hl
                ld      b,a
                rrca
                rrca
                rrca
                ld      c,a
                ld      a,d
                and     $1F
                or      c
                ld      (hl),a
                inc     hl
                ld      a,(ix+W_PART)
                ld      (hl),a
                ex      de,hl
                ld      a,b
                ret
lookup_known:   inc     hl
                ld      e,(hl)
                inc     hl
                ld      d,(hl)
                inc     hl
                ld      a,(hl)
                ld      (ix+W_PART),a
                ld      (WORDS_PART),a
                ld      (ix+W_AT),255
                ld      a,d
                and     $1F
                or      high (WORDS)
                ld      h,a
                ld      l,e
                ld      a,d
                rlca
                rlca
                rlca
                and     3
                ret

search_word:    ld      c,(ix+W_LEN)
                ld      a,(ix+W_AT)
                ld      (ix+W_AT),255
                cp      (ix+W_I)
                jr      nz,lookup1
                ld      a,(ix+W_AT_J)
                inc     a
                cp      (ix+W_J)
                jr      nz,lookup1
; Only a kana more than the last time: on from there, unless a later block begins with less than this.
                ld      a,c
                cp      5
                jp      nc,lookup_on
                call    tables
                ld      hl,(WORDS_BLOCKS)
                ld      e,(ix+W_BLOCK)
                ld      d,(ix+W_BLOCK+1)
                inc     de
                or      a
                sbc     hl,de
                jr      z,lookup_on
                ex      de,hl
                add     hl,hl
                add     hl,hl
                ld      de,WORDS_INDEX
                add     hl,de
                ex      de,hl
                call    code_at_i
                ld      b,c
lookup_later:   ld      a,(de)
                cp      (hl)
                jr      c,lookup1
                jr      nz,lookup_on
                inc     de
                inc     hl
                djnz    lookup_later
lookup1:        call    code_at_i
                ex      de,hl
                ld      a,W_KEY
                call    area
                ld      b,4
lookup_key:     ld      a,c
                or      a
                jr      z,lookup_key1
                dec     c
                ld      a,(de)
                inc     de
lookup_key1:    ld      (hl),a
                inc     hl
                djnz    lookup_key

; The last block whose first reading is not behind it; with four kana or more the
; last one that is before it, as more blocks can begin with those four.
                call    tables
                ld      de,0
                ld      hl,(WORDS_BLOCKS)
lookup_half:    push    hl
                or      a
                sbc     hl,de
                dec     hl
                ld      a,h
                or      l
                pop     hl
                jr      z,lookup_block  ; DE and HL are neighbours
                push    hl
                add     hl,de
                srl     h
                rr      l
                push    hl
                push    de
                add     hl,hl
                add     hl,hl
                ld      de,WORDS_INDEX
                add     hl,de
                ex      de,hl
                ld      a,W_KEY
                call    area
                ex      de,hl
                ld      b,4
lookup_cmp:     ld      a,(de)
                cp      (hl)
                jr      nz,lookup_cmp1
                inc     de
                inc     hl
                djnz    lookup_cmp
                ld      a,(ix+W_LEN)
                cp      4
                ccf
lookup_cmp1:    pop     de
                pop     bc
                pop     hl
                jr      c,lookup_low
                ld      d,b
                ld      e,c
                jr      lookup_half
lookup_low:     ld      h,b
                ld      l,c
                jr      lookup_half

lookup_on:      ld      a,(ix+W_PART)
                ld      (WORDS_PART),a
                ld      b,(ix+W_AT_BC+1)
                ld      c,(ix+W_AT_BC)
                ld      a,(ix+W_I)
                add     a,c
                call    code_at
                ex      de,hl
                ld      l,(ix+W_AT_HL)
                ld      h,(ix+W_AT_HL+1)
                inc     b
                djnz    look_kana
                jr      look_words

lookup_block:   ld      (ix+W_BLOCK),e
                ld      (ix+W_BLOCK+1),d
                ld      a,e
                and     15
                add     a,a
                add     a,high (WORDS)
                ld      h,a
                ld      l,0
                ld      a,e
                srl     d
                rra
                srl     d
                rra
                srl     d
                rra
                srl     d
                rra
                add     a,2
                ld      (ix+W_PART),a
                ld      (WORDS_PART),a
                ld      a,(ix+W_I)
                push    hl
                call    code_at
                ex      de,hl
                pop     hl
                ld      c,0             ; so many kana are the same; DE = the next one

look_next:      ld      a,(hl)
                inc     hl
                cp      $FE
                jr      z,look_block
                ld      b,a
                and     $F0
                rrca
                rrca
                rrca
                rrca
                cp      c
                jr      z,look_same
                jr      c,look_less
; It shares more with the one before than that shared with ours: also too low.
                call    look_new
look_over:      add     a,l
                ld      l,a
                jr      nc,look_words
                inc     h
look_words:     push    bc
                ld      a,$FF
                ld      bc,0
                cpir
                pop     bc
                jr      look_next

look_new:       ld      a,b
                and     15
                cp      15
                ret     nz
                ld      a,(hl)
                inc     hl
                ret

look_less:      cp      15              ; 15 stands for 15 or more
                jr      nz,look_none
                ld      c,a
                push    hl
                add     a,(ix+W_I)
                call    code_at
                ex      de,hl
                pop     hl
look_same:      call    look_new
                ld      b,a
look_kana:      ld      a,c
                cp      (ix+W_LEN)
                jr      z,look_longer
                ld      a,(de)
                cp      (hl)
                jr      nz,look_differs
                inc     de
                inc     hl
                inc     c
                djnz    look_kana
                ld      a,c
                cp      (ix+W_LEN)
                jr      nz,look_words
look_longer:    ld      (ix+W_AT_HL),l
                ld      (ix+W_AT_HL+1),h
                ld      (ix+W_AT_BC),c
                ld      (ix+W_AT_BC+1),b
                ld      a,(ix+W_I)
                ld      (ix+W_AT),a
                ld      a,(ix+W_J)
                ld      (ix+W_AT_J),a
                ld      a,b             ; B = 0 when all its kana are the same
                cp      1
                ld      a,1
                ret     nc
                inc     a
                ret
look_differs:   ld      a,b
                jr      nc,look_over    ; it is before ours
look_none:      xor     a
                ret

look_block:     call    tables
                ld      e,(ix+W_BLOCK)
                ld      d,(ix+W_BLOCK+1)
                inc     de
                ld      hl,(WORDS_BLOCKS)
                or      a
                sbc     hl,de
                jp      nz,lookup_block
                xor     a
                ret

; HL = a word behind its class -> HL = behind the word
skip_word:      ld      a,(hl)
                inc     hl
                cp      3
                ret     c
skip_word1:     or      a
                ret     z
                jp      m,skip_word2
                ld      a,(hl)
                inc     hl
                or      a
                ret     m
skip_word2:     ld      a,(hl)
                inc     hl
                jr      skip_word1

; A = class * 8 -> HL = the place of its flags, DE = the class
flags_of:       rrca
                rrca
                rrca
                and     31
                ld      e,a
                ld      d,0
                ld      hl,class_flags
                add     hl,de
                ret
; A = class * 8 + cost of a word from W_I to W_J -> W_STATE, W_FLAGS, A = its cost
word_cost:      ld      c,a
                call    flags_of
                ld      a,(hl)
                ld      (ix+W_FLAGS),a
                call    tables
                ld      hl,WORDS_CLASS
                add     hl,de
                add     hl,de
                ld      a,(hl)
                ld      (ix+W_STATE),a
                inc     hl
                ld      a,c
                and     7
                ld      c,a
                add     a,a
                add     a,c
                add     a,(hl)
                bit     6,(ix+W_PART)
                jr      z,word_cost2
                xor     a               ; one of the user's
word_cost2:     ld      c,a
                ld      a,(ix+W_FLAGS)
                and     VERB + PREFIX + SUFFIX
                jr      nz,word_cost1
                ld      a,(ix+W_J)
                sub     (ix+W_I)
                dec     a
                jr      nz,word_cost1
                ld      a,c
                add     a,ONE
                ret
word_cost1:     ld      a,c
                ret

class_flags:    db      0,GOES_ON + PLAIN,GOES_ON + PLAIN,GOES_ON + PLAIN
                ds      11,VERB         ; 4-14
                db      0,GOES_ON,GOES_ON,0,0,0,0
                db      GOES_ON + SUFFIX + COUNT,GOES_ON + COUNT + NUMBER,PREFIX,GOES_ON + SUFFIX
                db      0,0,VERB,VERB,0,0

; Characters that are no kana: digits are a word, and so are letters and signs together. With a sign first, digits, others.
other_words:    db      27 * 8,1,$FF
                db      23 * 8,1,$FF
                db      16 * 8,1,$FF

; W_I is such a character: W_J = behind the last one, at most A; HL = its word
other:          ld      (ix+W_PART),1
                ld      c,a
                ld      b,(ix+W_I)
                call    other_kind
                ld      e,a
other1:         inc     b
                ld      a,b
                cp      c
                jr      z,other2
                call    code_at
                ld      a,(hl)
                or      a
                jr      nz,other2
                call    other_kind
                xor     e
                rra                     ; carry: one is a digit and the other is not
                jr      nc,other1
other2:         ld      (ix+W_J),b
                ld      a,e
                add     a,a
                add     a,e
                ld      e,a
                ld      d,0
                ld      hl,other_words
                add     hl,de
                ret
; B = a position -> A = 0 for a sign, 1 for a digit, 2 for another character. Changes HL.
other_kind:     ld      a,b
                call    text_at
                ld      a,(hl)
                sub     $81
                ret     z
                dec     a
                jr      nz,other_kind1
                inc     hl
                ld      a,(hl)
                cp      $59
                ld      a,1
                ret     c
other_kind1:    ld      a,2
                ret

; ---------------------------------------------------------------- the endings

; Every place where a phrase can end that goes on at DE (a code) in state A:
; phrase_end for each. The tables must be at WORDS.
endings:        call    endings_of
                ld      a,(hl)
                or      a
                call    nz,phrase_end
endings_state:  inc     hl
                ld      c,(hl)          ; a state whose rows count too
                inc     hl
                ld      a,(de)          ; the rows are in the order of their first kana
                add     a,a
                ld      b,a
endings_row1:   ld      a,(hl)
                inc     hl
                add     a,a             ; carry: the row has only this kana
                jr      nc,endings_more
                cp      b
                jr      nc,endings_one
                inc     hl
                jr      endings_row1
endings_less:   bit     7,(hl)          ; to the next row
                inc     hl
                jr      z,endings_less
                inc     hl
                jr      endings_row1
endings_more:   cp      b
                jr      c,endings_less
                jr      nz,endings_on
                push    de
endings_kana:   inc     de
                ld      a,(de)
                xor     (hl)
                jr      nz,endings_last
                inc     hl
                jr      endings_kana
endings_last:   cp      $80             ; the last kana of the row, and the same
                jr      z,endings_hit
                pop     de
                jr      endings_less
endings_one:    jr      nz,endings_on
                push    de
                dec     hl
endings_hit:    inc     de
                inc     hl
                ld      a,(hl)
                inc     hl
                push    hl
                push    bc
                call    endings
                pop     bc
                pop     hl
                pop     de
                jr      endings_row1
endings_on:     ld      a,c
                inc     a
                ret     z
                ld      a,c
                call    endings_of
                jr      endings_state

; A state -> HL = what is known of it
endings_of:     ld      l,a
                ld      h,0
                add     hl,hl
                ld      bc,WORDS_STATE
                add     hl,bc
                ld      a,(hl)
                inc     hl
                ld      h,(hl)
                ld      l,a
                ld      bc,WORDS
                add     hl,bc
                ret

; A phrase can end at DE. Keeps DE and HL.
phrase_end:     push    hl
                ld      hl,-W_CODES
                add     hl,de
                push    ix
                pop     bc
                or      a
                sbc     hl,bc
                ld      a,l             ; the position
                bit     M_WORDS,(ix+W_MODE)
                jr      z,phrase_end1
                cp      (ix+W_END)
                jr      nz,phrase_end0
                ld      (ix+W_LEN),1    ; it can end where it must
phrase_end0:    pop     hl
                ret
phrase_end1:    push    de
                ld      c,a             ; a longer phrase costs a little less
                sub     (ix+W_START)
                cp      3
                jr      c,phrase_end2
                ld      a,3
phrase_end2:    ld      e,a
                ld      d,0
                ld      l,(ix+W_K)
                ld      h,(ix+W_K+1)
                or      a
                sbc     hl,de
                ex      de,hl
                ld      a,c
                call    way
                pop     de
                pop     hl
                ret

; ---------------------------------------------------------------- the phrases

; A way to position A for DE, from W_START: keep it when it is cheaper.
way:            push    de
                call    record
                pop     de
                ld      c,(hl)
                inc     hl
                ld      b,(hl)
                push    hl
                ld      h,b
                ld      l,c
                scf
                sbc     hl,de           ; carry: not cheaper
                pop     hl
                ret     c
                ld      (hl),d
                dec     hl
                ld      (hl),e
                inc     hl
                inc     hl
                ld      a,(ix+W_START)
                ld      (hl),a
                ret

; The same inside a phrase: cost W_K at W_J, C = 3 behind a noun, 5 a number, 7 a prefix.
way_inside:     ld      a,(ix+W_J)
                sub     (ix+W_START)
                cp      16
                ret     nc
                rrca
                rrca
                rrca
                rrca
                ld      b,a
                ld      a,(ix+W_J)
                push    bc
                call    record
                pop     bc
                ld      e,c
                ld      d,0
                add     hl,de
                ld      e,(hl)
                inc     hl
                ld      a,(hl)
                and     15
                ld      d,a
                push    hl
                ex      de,hl
                ld      e,(ix+W_K)
                ld      d,(ix+W_K+1)
                scf
                sbc     hl,de
                pop     hl
                ret     c
                ld      a,d
                or      b
                ld      (hl),a
                dec     hl
                ld      (hl),e
                ret

; Where the phrases of the cheapest way begin, from position A on: W_REST.
split:          ld      (ix+W_FROM),a
                ld      (ix+W_I),a
                res     M_WORDS,(ix+W_MODE)
                call    lists
                ld      a,(ix+W_N)
                inc     a
                ld      b,a
split_clear:    ld      (hl),low (FAR)
                inc     hl
                ld      (hl),high (FAR)
                inc     hl
                inc     hl
                ld      c,3
split_clear1:   ld      (hl),low (FAR)
                inc     hl
                ld      (hl),high (FAR)
                inc     hl
                dec     c
                jr      nz,split_clear1
                djnz    split_clear
                ld      a,(ix+W_FROM)
                call    record
                ld      (hl),0
                inc     hl
                ld      (hl),0

split_next:     ld      a,(ix+W_I)
                cp      (ix+W_N)
                jp      z,split_back
                call    record
                push    iy
                push    hl
                pop     iy              ; IY = what is known of W_I
                ld      e,(hl)
                inc     hl
                ld      d,(hl)
                ld      hl,PHRASE
                add     hl,de
                ld      (ix+W_NEW),l
                ld      (ix+W_NEW+1),h
                ld      de,UNKNOWN
                add     hl,de
                ex      de,hl
                ld      a,(ix+W_I)
                ld      (ix+W_START),a
                inc     a
                ld      (ix+W_J),a
                call    way

                call    code_at_i
                ld      a,(hl)
                or      a
                jr      nz,split_look
                ld      a,(ix+W_N)
                call    other
                call    split_words
                jr      split_done

split_look:     call    records_first
split_look1:    call    lookup
                or      a
                jr      z,split_grammar
                dec     a
                call    nz,split_words
                ld      a,(ix+W_J)
                cp      (ix+W_N)
                jr      z,split_grammar
                call    code_at
                ld      a,(hl)
                or      a
                jr      z,split_grammar
                inc     (ix+W_J)
                jr      split_look1

split_grammar:  call    grammar_first
split_gram1:    call    grammar_here
                jr      nz,split_gram2
                push    hl
                inc     hl
                inc     hl
                ld      a,(hl)
                ld      (ix+W_STATE),a
                inc     hl
                ld      a,(hl)
                ld      (ix+W_FLAGS),VERB
                call    split_word
                pop     hl
split_gram2:    ld      de,4
                add     hl,de
                ld      a,(hl)
                inc     a
                jr      nz,split_gram1

split_done:     pop     iy
                inc     (ix+W_I)
                jp      split_next

; The words at HL. Only the first of each class counts: it is the cheapest.
split_words:    push    hl
                call    seen_none
                pop     hl
split_words1:   ld      a,(hl)
                inc     hl
                cp      $FF
                ret     z
                push    hl
                ld      e,a
                rrca
                rrca
                rrca
                and     31
                ld      d,a
                ld      a,W_SEEN
                call    area
                ld      a,d
                call    bit_at
                jr      nz,split_words2
                or      (hl)
                ld      (hl),a
                ld      a,e
                call    word_cost
                call    split_word
                ld      a,(ix+W_PART)
                ld      (WORDS_PART),a
split_words2:   pop     hl
                call    skip_word
                jr      split_words1

seen_none:      ld      a,W_SEEN
                call    area
                ld      b,8
seen_none1:     ld      (hl),0
                inc     hl
                djnz    seen_none1
                ret

; A word from W_I to W_J of cost A, W_FLAGS and W_STATE. IY = what is known of W_I.
split_word:     push    af
                ld      e,(ix+W_NEW)
                ld      d,(ix+W_NEW+1)
                ld      b,(ix+W_I)
                bit     3,(ix+W_FLAGS)  ; SUFFIX
                jr      z,split_word1
                ld      l,(iy+3)
                ld      h,(iy+4)
                jr      split_word2     ; only behind a noun
split_word1:    bit     6,(ix+W_FLAGS)  ; PLAIN
                jr      z,split_word3
                ld      l,(iy+7)
                ld      h,(iy+8)
                ld      a,h
                and     15
                push    hl
                ld      h,a
                or      a
                sbc     hl,de
                pop     hl
                jr      nc,split_word3
split_word2:    call    split_from
split_word3:    bit     4,(ix+W_FLAGS)  ; COUNT
                jr      z,split_word4
                ld      l,(iy+5)
                ld      h,(iy+6)
                ld      a,h
                and     15
                push    hl
                ld      h,a
                ex      de,hl
                or      a
                sbc     hl,de
                add     hl,de
                ex      de,hl
                pop     hl
                jr      c,split_word4
                call    split_from
                ld      hl,FAR - NEXT
                or      a
                sbc     hl,de
                jr      z,split_word9
                jr      c,split_word9
                ld      hl,-NEXT
                add     hl,de
                ex      de,hl
split_word4:    pop     af
                ld      hl,FAR - NEXT
                or      a
                sbc     hl,de
                ret     z
                ret     c
                ld      l,a
                ld      h,0
                add     hl,de
                ld      (ix+W_K),l
                ld      (ix+W_K+1),h
                ld      (ix+W_START),b
                ld      c,7
                bit     2,(ix+W_FLAGS)  ; PREFIX
                jp      nz,way_inside
                bit     0,(ix+W_FLAGS)  ; GOES_ON
                jr      z,split_word5
                ld      c,3
                bit     5,(ix+W_FLAGS)  ; NUMBER
                jr      z,split_word6
                ld      c,5
split_word6:    call    way_inside
split_word5:    ld      a,(ix+W_J)
                call    code_at
                ex      de,hl
                ld      a,(ix+W_STATE)
                jp      endings
split_word9:    pop     af
                ret

; HL = cost and length of a phrase up to W_I -> DE = the cost, B = where it began
split_from:     ld      a,h
                rrca
                rrca
                rrca
                rrca
                and     15
                ld      b,a
                ld      a,(ix+W_I)
                sub     b
                ld      b,a
                ld      e,l
                ld      a,h
                and     15
                ld      d,a
                ret

split_back:     xor     a
                ld      (ix+W_REST),a
                ld      (ix+W_REST+1),a
                ld      (ix+W_REST+2),a
                ld      (ix+W_REST+3),a
                ld      a,(ix+W_N)
split_back1:    cp      (ix+W_FROM)
                jr      z,split_back4
                ld      (ix+W_J),a
                call    record
                ld      c,(hl)
                inc     hl
                ld      b,(hl)
                inc     hl
                ld      a,(hl)
                push    af
                push    bc
                call    record
                ld      e,(hl)
                inc     hl
                ld      d,(hl)
                pop     hl
                or      a
                sbc     hl,de
                ld      de,CHEAP - PHRASE
                add     hl,de           ; what this phrase costs
                pop     af
                ld      c,a
                ld      a,(ix+W_J)
                sub     c
                cp      3
                jr      c,split_back2
                ld      a,3
split_back2:    ld      e,a
                ld      d,0
                add     hl,de
                ld      a,h
                or      a
                ld      a,l
                jr      nz,split_back3
                cp      CHEAP + UNKNOWN + 1
                jr      nz,split_back5
split_back3:    ld      a,255           ; perhaps not a word at all
split_back5:    ld      b,a
                ld      a,c
                call    cost_at
                ld      (hl),b
                ld      a,c
                ld      e,a
                ld      a,W_REST
                call    area
                ld      a,e
                call    bit_at
                or      (hl)
                ld      (hl),a
                ld      a,e
                jr      split_back1
split_back4:    or      a
                ret     z
                xor     a
                call    cost_at
                ld      (hl),255
                ret

; A = the position where the next phrase begins behind position A, or W_N
next_phrase:    inc     a
                cp      (ix+W_N)
                ret     nc
                ld      c,a
                ld      a,W_REST
                call    area
                ld      a,c
                call    bit_at
                ld      a,c
                ret     nz
                jr      next_phrase

; ---------------------------------------------------------------- the texts

; A byte of a text: into the buffer or into the sum. Keeps the registers but A.
put:            push    hl
                ld      l,(ix+W_SINK)
                ld      h,(ix+W_SINK+1)
                bit     M_WRITE,(ix+W_MODE)
                jr      nz,put1
                push    bc
                ld      c,a
                call    sum
                pop     bc
                jr      put2
put1:           inc     (ix+W_ROOM)
                dec     (ix+W_ROOM)
                jr      z,put3
                dec     (ix+W_ROOM)
                ld      (hl),a
                inc     hl
put2:           ld      (ix+W_SINK),l
                ld      (ix+W_SINK+1),h
put3:           pop     hl
                ret

; The sum of a text, HL, with the byte C added. No two words of one reading have the same sum:
; text_sum in kanji_words.py is the same, and checks it. Changes A and B.
SUM_NONE:       equ     $5A5A           ; of no text
sum:            ld      b,0
                add     hl,bc
                ld      a,h
                add     a,l
                ld      h,a
                ld      a,l
                rrca
                rr      h
                rr      l
                ret

; The characters of the reading from position B up to C; D = 1: in katakana.
put_reading:    ld      a,b
                cp      c
                ret     nc
                call    text_at
put_reading1:   ld      a,(hl)
                inc     hl
                ld      e,(hl)
                inc     hl
                bit     0,d
                jr      z,put_reading2
                cp      $82
                jr      nz,put_reading2
                ld      a,e
                sub     $9F
                cp      $53             ; from small a to n
                ld      a,$82
                jr      nc,put_reading2
                ld      a,e
                sub     $9F - $40
                cp      $7F
                ccf
                adc     a,0             ; there is no $7F
                ld      e,a
                ld      a,$83
put_reading2:   call    put
                ld      a,e
                call    put
                inc     b
                ld      a,b
                cp      c
                jr      c,put_reading1
                ret

; The word at HL, from W_I to W_J.
put_word:       ld      a,(hl)
                cp      3
                jr      nc,put_word1
                dec     a
                ld      d,a
                ld      b,(ix+W_I)
                ld      c,(ix+W_J)
                jr      put_reading
put_word1:      ld      a,(hl)
                inc     hl
                or      a
                ret     z
                jp      p,put_word2
                add     a,$9F - $80
                ld      e,a
                ld      a,$82
                call    put
                ld      a,e
                call    put
                jr      put_word1
put_word2:      ld      b,a             ; JIS, bit 7 of the second byte on the last one
                ld      c,(hl)
                inc     hl
                ld      a,b
                sub     $21
                srl     a
                add     a,$81
                cp      $A0
                jr      c,put_word3
                add     a,$40
put_word3:      call    put
                ld      a,c
                and     $7F
                bit     0,b
                jr      z,put_word5
                add     a,$1F
                cp      $7F
                jr      c,put_word6
                inc     a
                jr      put_word6
put_word5:      add     a,$7E
put_word6:      call    put
                bit     7,c
                jr      z,put_word1
                ret

; ---------------------------------------------------------------- the candidates of a phrase

; Every phrase from W_I to W_END, behind the words that W_LAST, W_DEEP and W_SUM tell of; found for
; each. It calls itself for a word behind a word.
F_I:            equ     0
F_J:            equ     1
F_LAST:         equ     2
F_DEEP:         equ     3
F_SUM:          equ     4
F_DEAD:         equ     5               ; bits 0-2: nothing can follow a noun, a number, a prefix here; 3-7: count to MANY
F_SINK:         equ     6
F_ROOM:         equ     8
F_WORD:         equ     9
F_PART:         equ     11
F_SIZE:         equ     12

phrases:        push    iy
                ld      hl,-F_SIZE
                add     hl,sp
                ld      sp,hl
                push    hl
                pop     iy
                ld      a,(ix+W_I)
                ld      (iy+F_I),a
                ld      a,(ix+W_LAST)
                ld      (iy+F_LAST),a
                ld      a,(ix+W_DEEP)
                ld      (iy+F_DEEP),a
                ld      a,(ix+W_SUM)
                ld      (iy+F_SUM),a
                ld      a,(ix+W_SINK)
                ld      (iy+F_SINK),a
                ld      a,(ix+W_SINK+1)
                ld      (iy+F_SINK+1),a
                ld      a,(ix+W_ROOM)
                ld      (iy+F_ROOM),a

                call    code_at_i
                ld      a,(hl)
                or      a
                jr      nz,phrases_look0
                ld      a,(ix+W_END)
                call    other
                call    phrases_words
                jr      phrases_done
phrases_look0:  call    records_first
phrases_look:   call    lookup
                or      a
                jr      z,phrases_gram
                dec     a
                call    nz,phrases_words
                ld      a,(ix+W_J)
                cp      (ix+W_END)
                jr      z,phrases_gram
                call    code_at
                ld      a,(hl)
                or      a
                jr      z,phrases_gram
                inc     (ix+W_J)
                jr      phrases_look

phrases_gram:   ld      a,(iy+F_LAST)
                inc     a
                jr      nz,phrases_done
                call    grammar_first
phrases_gram1:  call    grammar_here
                jr      nz,phrases_gram2
                push    hl
                inc     hl
                ld      c,(hl)
                inc     hl
                ld      a,(hl)
                inc     hl
                ld      b,(hl)
                push    bc
                call    can_end
                pop     bc
                jr      z,phrases_gram3
                ld      a,(iy+F_SUM)
                add     a,b
                ld      (ix+W_SUM),a
                call    phrases_sink
                ld      hl,gram_itself
                dec     c
                jr      nz,phrases_gram4
                ld      hl,gram_come
phrases_gram4:  call    put_word
                ld      (ix+W_CLASS),255
                call    found
                call    tables
phrases_gram3:  pop     hl
phrases_gram2:  ld      de,4
                add     hl,de
                ld      a,(hl)
                inc     a
                jr      nz,phrases_gram1

phrases_done:   ld      hl,F_SIZE
                add     hl,sp
                ld      sp,hl
                pop     iy
                ret

gram_itself:    db      1
gram_come:      db      $4D,$68 + $80   ; the kanji of "to come"

; the text is as it was in front of this word
phrases_sink:   ld      a,(iy+F_SINK)
                ld      (ix+W_SINK),a
                ld      a,(iy+F_SINK+1)
                ld      (ix+W_SINK+1),a
                ld      a,(iy+F_ROOM)
                ld      (ix+W_ROOM),a
                ret

; Z when a phrase that is in state A at W_J cannot end at W_END.
can_end:        ld      (ix+W_LEN),0
                push    af
                ld      a,(ix+W_J)
                call    code_at
                ex      de,hl
                pop     af
                call    tables
                call    endings
                ld      a,(ix+W_LEN)
                or      a
                ret

; The words at HL, from W_I to W_J.
phrases_words:  ld      a,(ix+W_J)
                ld      (iy+F_J),a
                ld      (iy+F_DEAD),256 - MANY * 8 - 8
                bit     1,(iy+F_DEEP)
                jr      nz,phrases_wd1
                ld      (iy+F_DEAD),256 - FEW * 8 - 8
phrases_wd1:
                ld      a,(ix+W_PART)
                ld      (iy+F_PART),a
                push    hl
                call    seen_none
                pop     hl
phrases_word:   ld      a,(hl)
                inc     hl
                cp      $FF
                ret     z
                ld      (iy+F_WORD),l
                ld      (iy+F_WORD+1),h
                ld      b,a             ; class * 8 + cost
                call    flags_of
                ld      c,(hl)          ; what the class can do

; May it stand here?
                ld      d,0             ; its cost is so much less
                ld      a,(iy+F_LAST)
                inc     a
                jr      z,phrases_f1
                dec     a
                cp      23              ; a number
                jr      nz,phrases_f2
                bit     4,c             ; COUNT
                jr      z,phrases_f3
                ld      d,NEXT
                jr      phrases_f5
phrases_f2:     cp      24              ; a prefix
                jr      nz,phrases_f3
                bit     6,c             ; PLAIN
                jp      z,phrases_skip
                jr      phrases_f5
phrases_f3:     bit     3,c             ; SUFFIX
                ret     z               ; the words are counters, suffixes, numbers, then the others
                jr      phrases_f5
phrases_f1:     bit     3,c
                jp      nz,phrases_skip
phrases_f5:     push    de              ; E = the class, D = less
                push    bc
                ld      a,b
                call    word_cost
                pop     bc
                pop     de
                sub     d
                add     a,(iy+F_SUM)
                ld      (ix+W_SUM),a
                bit     5,c             ; a number can make it cheaper again
                jr      z,phrases_f9
                sub     16
                bit     M_WRITE,(ix+W_MODE)
                jr      z,phrases_f9
                sub     48              ; (surely find again what was found)
phrases_f9:     cp      (ix+W_DEAR)
                jr      c,phrases_f10
                ld      (ix+W_LEFT),1
                bit     M_WRITE,(ix+W_MODE)
                call    z,keep_more
                jp      phrases_skip
phrases_f10:

; Can the phrase end behind it?
                ld      d,0
                bit     2,c             ; PREFIX
                jr      nz,phrases_f8
                ld      a,W_SEEN
                call    area
                ld      a,e
                call    bit_at
                jr      nz,phrases_f7
                or      (hl)
                ld      (hl),a
                push    bc
                push    de
                ld      a,(ix+W_STATE)
                call    can_end
                pop     de
                push    de
                jr      z,phrases_f6
                ld      a,W_CAN
                call    area
                ld      a,e
                call    bit_at
                or      (hl)
                ld      (hl),a
phrases_f6:     pop     de
                pop     bc
phrases_f7:     ld      a,W_CAN
                call    area
                ld      a,e
                call    bit_at
                jr      z,phrases_f8
                inc     d
phrases_f8:                             ; D = 1: it can

; Can another word follow?
                ld      a,(iy+F_J)
                cp      (ix+W_END)
                jr      z,phrases_g0
                bit     2,c
                ld      b,4
                jr      nz,phrases_g1
                bit     5,c             ; NUMBER
                ld      b,2
                jr      nz,phrases_g1
                bit     0,c             ; GOES_ON
                jr      z,phrases_g0
                ld      a,(iy+F_DEEP)
                or      a
                jr      z,phrases_g0
                ld      b,1
                ld      a,(iy+F_DEAD)
                add     a,8
                jr      c,phrases_g0
                ld      (iy+F_DEAD),a
phrases_g1:     ld      a,(iy+F_DEAD)
                and     b
                jr      z,phrases_g2
phrases_g0:     ld      b,0
phrases_g2:     ld      a,b             ; B = the bit of F_DEAD, 0: none can
                or      d
                jr      z,phrases_skip

                call    phrases_sink
                push    bc
                push    de
                call    phrases_part
                ld      l,(iy+F_WORD)
                ld      h,(iy+F_WORD+1)
                call    put_word
                pop     de
                pop     bc
                dec     d
                push    bc
                push    de
                ld      (ix+W_CLASS),e
                call    z,found
                pop     de
                pop     bc
                ld      a,b
                or      a
                jr      z,phrases_skip
                push    bc
                ld      a,(ix+W_SEQ)
                push    af
                ld      a,(ix+W_LEFT)
                push    af
                ld      (ix+W_LEFT),0
                ld      a,(iy+F_J)
                ld      (ix+W_I),a
                ld      (ix+W_LAST),e
                ld      a,(iy+F_DEEP)
                bit     0,b
                jr      z,phrases_g3
                dec     a
phrases_g3:     ld      (ix+W_DEEP),a
                call    phrases
                ld      a,(iy+F_I)
                ld      (ix+W_I),a
                ld      a,(iy+F_J)
                ld      (ix+W_J),a
                call    seen_none
                pop     af
                ld      c,(ix+W_LEFT)
                or      c
                ld      (ix+W_LEFT),a
                pop     af
                ld      e,c
                pop     bc
                dec     e
                jr      z,phrases_skip
                cp      (ix+W_SEQ)
                jr      nz,phrases_skip
                ld      a,(iy+F_DEAD)
                or      b
                ld      (iy+F_DEAD),a
phrases_skip:   call    phrases_part
                ld      l,(iy+F_WORD)
                ld      h,(iy+F_WORD+1)
                call    skip_word
                jp      phrases_word

phrases_part:   ld      a,(iy+F_PART)
                ld      (WORDS_PART),a
                ret

; A candidate: the text up to W_J is made, its cost is W_SUM.
found:          inc     (ix+W_SEQ)
                jr      nz,found1
                inc     (ix+W_SEQ+1)
found1:         ld      l,(ix+W_SINK)
                ld      h,(ix+W_SINK+1)
                push    hl
                ld      a,(ix+W_ROOM)
                push    af
                ld      b,(ix+W_J)
                ld      c,(ix+W_END)
                ld      d,0
                bit     M_WRITE,(ix+W_MODE)
                jr      z,found2
; Only the one that is asked for is written: the text from W_FROM on has the sum W_WANT, or for the best one the cost is W_DEAR - 1.
                bit     M_BEST,(ix+W_MODE)
                jr      z,found7
                ld      a,(ix+W_SUM)
                inc     a
                cp      (ix+W_DEAR)
                jr      nz,found3
                call    put_reading
                jr      found8
found7:         call    put_reading
                ld      l,(ix+W_STACK)  ; write1 has put on the stack where it begins
                ld      h,(ix+W_STACK+1)
                inc     hl
                inc     hl
                ld      e,(hl)
                inc     hl
                ld      d,(hl)          ; DE = where it begins
                ld      hl,SUM_NONE
found4:         ld      a,e
                cp      (ix+W_SINK)
                jr      nz,found5
                ld      a,d
                cp      (ix+W_SINK+1)
                jr      z,found6
found5:         ld      a,(de)
                inc     de
                ld      c,a
                call    sum
                jr      found4
found6:         ld      e,(ix+W_WANT)
                ld      d,(ix+W_WANT+1)
                or      a
                sbc     hl,de
                jr      nz,found3
found8:         ld      l,(ix+W_STACK)
                ld      h,(ix+W_STACK+1)
                ld      sp,hl
                pop     iy
                pop     hl
                ret
found2:         call    put_reading
                call    keep
found3:         pop     af
                ld      (ix+W_ROOM),a
                pop     hl
                ld      (ix+W_SINK),l
                ld      (ix+W_SINK+1),h
                ret

; Into the list: cost W_SUM, number W_SEQ, sum W_SINK, unless the group before had it or the same
; text is there for less.
keep:           bit     M_BEST,(ix+W_MODE)
                jr      nz,keep1
                ld      a,(ix+W_SUM)
                cp      (ix+W_LOW)
                ret     c
                jr      nz,keep1
                ld      a,(ix+W_LOW+1)
                sub     (ix+W_SEQ)
                ld      a,(ix+W_LOW+2)
                sbc     a,(ix+W_SEQ+1)
                ret     nc
keep1:          ld      l,(ix+W_LIST)
                ld      h,(ix+W_LIST+1)
                ld      b,(ix+W_CNT)
                inc     b
                ld      e,(ix+W_SINK)
                ld      d,(ix+W_SINK+1)
                jr      keep4
keep2:          inc     hl
                inc     hl
                inc     hl
                ld      a,(hl)
                inc     hl
                cp      e
                jr      nz,keep3
                ld      a,(hl)
                cp      d
                jr      z,keep5
keep3:          inc     hl
keep4:          djnz    keep2
                jr      keep7           ; HL = behind the list
keep5:          ld      de,-4
                add     hl,de
                ld      a,(ix+W_SUM)    ; the same text at HL; B = the entries from here on
                cp      (hl)
                ret     nc
                dec     (ix+W_CNT)      ; it goes
                dec     b
                jr      z,keep8
                ld      d,h
                ld      e,l
                ld      a,b
                add     a,a
                add     a,a
                add     a,b
                ld      c,a
                ld      b,0
                ld      a,5
                add     a,l
                ld      l,a
                jr      nc,keep6
                inc     h
keep6:          ldir
                ex      de,hl
                jr      keep8
keep7:          ld      a,(ix+W_CNT)
                cp      (ix+W_CAP)
                jr      nz,keep8
                call    keep_more       ; no room: the last one goes, or this one
                ld      de,-5
                add     hl,de
                ld      a,(ix+W_SUM)
                cp      (hl)
                ret     nc
                dec     (ix+W_CNT)
keep8:          push    hl              ; the free place behind the list
                ld      b,(ix+W_CNT)
                inc     (ix+W_CNT)
                inc     b
                ld      c,0             ; so many go one place on
                ld      de,-5
                ld      a,(ix+W_SUM)
                jr      keep10
keep9:          add     hl,de
                cp      (hl)
                jr      nc,keep11       ; it belongs behind that one
                inc     c
keep10:         djnz    keep9
                jr      keep12
keep11:         ld      de,5
                add     hl,de
keep12:         pop     de
                ld      a,c
                or      a
                jr      z,keep13
                push    hl
                add     a,a
                add     a,a
                add     a,c
                ld      c,a
                ld      b,0
                ld      hl,4
                add     hl,de
                ex      de,hl
                dec     hl
                lddr
                pop     hl
keep13:         ld      a,(ix+W_SUM)
                ld      (hl),a
                inc     hl
                ld      a,(ix+W_SEQ)
                ld      (hl),a
                inc     hl
                ld      a,(ix+W_SEQ+1)
                ld      (hl),a
                inc     hl
                ld      a,(ix+W_SINK)
                ld      (hl),a
                inc     hl
                ld      a,(ix+W_SINK+1)
                ld      (hl),a
                ld      a,(ix+W_CNT)    ; a full list: its last one is the limit from now on
                cp      (ix+W_CAP)
                jr      nz,keep14
                dec     a
                call    entry_at
                ld      a,(hl)
                ld      (ix+W_DEAR),a
keep14:         call    much_dearer
                cp      (ix+W_DEAR)
                ret     nc
                ld      (ix+W_DEAR),a
                ret

; A = the cost that is too much beside the first one in the list
much_dearer:    ld      l,(ix+W_LIST)
                ld      h,(ix+W_LIST+1)
                ld      a,(hl)
                add     a,RANGE
                ret     nc
                sbc     a,a
                ret

keep_more:      bit     M_BEST,(ix+W_MODE)
                ret     nz
                ld      (ix+W_MORE),1
                ret

; Entry A of the list, from 0 -> HL
entry_at:       ld      c,a
                add     a,a
                add     a,a
                add     a,c
                ld      c,a
                ld      b,0
                ld      l,(ix+W_LIST)
                ld      h,(ix+W_LIST+1)
                add     hl,bc
                ret

; Every phrase from position A to W_END: found for each.
search:         ld      (ix+W_I),a
                ld      (ix+W_LAST),255
                ld      (ix+W_DEEP),2
                ld      (ix+W_SUM),CHEAP
                xor     a
                ld      (ix+W_SEQ),a
                ld      (ix+W_SEQ+1),a
                set     M_WORDS,(ix+W_MODE)
                bit     M_WRITE,(ix+W_MODE)
                jp      nz,phrases
                ld      (ix+W_LEFT),a
                ld      (ix+W_CNT),a
                ld      (ix+W_SINK),low (SUM_NONE)
                ld      (ix+W_SINK+1),high (SUM_NONE)
                jp      phrases

; The candidates for the first phrase, up to W_FIRST, that are behind W_LOW.
group:          xor     a
                ld      (ix+W_NOW),a
                ld      (ix+W_MORE),a
                ld      (ix+W_FROM),a
                ld      (ix+W_MODE),a
                call    list_first
                ld      a,(ix+W_MAX)
                add     a,a
                sub     6
                cp      MOST
                jr      c,group1
                ld      a,MOST
group1:         ld      (ix+W_CAP),a
                ld      a,(ix+W_FIRST)
                ld      (ix+W_END),a
                ld      a,(ix+W_LOW)
                or      (ix+W_ALONE)
                call    z,remembered
                jr      z,group6
                ld      a,(ix+W_LOW)
                or      (ix+W_ALONE)
                jr      nz,group6
                ld      l,(ix+W_LIST)   ; the one that was accepted the last time stands alone
                ld      h,(ix+W_LIST+1)
                ld      (hl),AS_REMEMBERED
                inc     a
                ld      (ix+W_ALONE),a
                ld      (ix+W_MORE),a
                ld      (ix+W_WORDS),a
                ld      (ix+W_COUNT),a
                ret
group6:         ld      a,(ix+W_LOW)
                or      a
                ld      a,255
                jr      nz,group4
                call    cost_at0
                add     a,RANGE
                jr      nc,group4
                ld      a,255
group4:         ld      (ix+W_DEAR),a
                xor     a
                call    search
group2:         ld      a,(ix+W_CNT)    ; what is much dearer than the first one is for the next group
                ld      (ix+W_WORDS),a
                or      a
                jr      z,group3
                dec     a
                call    entry_at
                ld      b,(hl)
                call    much_dearer
                dec     a
                cp      b
                jr      nc,group3
                dec     (ix+W_CNT)
                ld      (ix+W_MORE),1
                jr      group2
group3:
                inc     (ix+W_CAP)
                inc     (ix+W_CAP)
                ld      d,0
                call    group_reading
                ld      d,1
                ld      a,(ix+W_WORDS)  ; (no katakana for a small tsu alone)
                or      a
                jr      nz,group5
                ld      a,(ix+W_END)
                dec     a
group5:         call    nz,group_reading
                ld      a,(ix+W_CNT)
                ld      (ix+W_COUNT),a
                ret
; The list of candidates is the one at the lists; or at HL
list_first:     call    lists
list_at:        ld      (ix+W_LIST),l
                ld      (ix+W_LIST+1),h
                ret
group_reading:  ld      a,AS_IS
                add     a,d
                ld      (ix+W_SUM),a
                ld      (ix+W_SINK),low (SUM_NONE)
                ld      (ix+W_SINK+1),high (SUM_NONE)
                ld      b,0
                ld      c,(ix+W_END)
                call    put_reading
                jp      keep

; DE = a buffer for a text: its length, then at most 64 bytes.
text_begin:     inc     de
                ld      (ix+W_SINK),e
                ld      (ix+W_SINK+1),d
                ld      (ix+W_ROOM),64
                dec     de
                ret
text_end:       res     M_WRITE,(ix+W_MODE)
                ld      a,64
                sub     (ix+W_ROOM)
                ld      (de),a
                ret

; The candidate that HL points to, from W_FROM to W_END, into the text.
write:          ld      a,(hl)
                inc     hl
                cp      AS_REMEMBERED
                jr      z,write_remembered
                cp      AS_IS
                jr      nc,write_reading
                inc     a
                ld      (ix+W_DEAR),a
                inc     hl
                inc     hl
                ld      a,(hl)
                ld      (ix+W_WANT),a
                inc     hl
                ld      a,(hl)
                ld      (ix+W_WANT+1),a
write2:         set     M_WRITE,(ix+W_MODE)
                call    write1
                res     M_WRITE,(ix+W_MODE)
                ret
cost_at0:       xor     a
                call    cost_at
                ld      a,(hl)
                ret
write1:         ld      l,(ix+W_SINK)
                ld      h,(ix+W_SINK+1)
                push    hl
                push    iy
                ld      hl,0
                add     hl,sp
                ld      (ix+W_STACK),l
                ld      (ix+W_STACK+1),h
                ld      a,(ix+W_FROM)
                call    search
                pop     iy
                pop     hl
                ret
write_remembered:
                call    remembered
                ret     z
write_known:    ld      (ix+W_CLASS),255
                set     M_WRITE,(ix+W_MODE)
                call    put_word
                ld      b,(ix+W_J)
                ld      c,(ix+W_END)
                ld      d,0
                call    put_reading
                res     M_WRITE,(ix+W_MODE)
                ret
write_reading:  and     1
                ld      d,a
                ld      a,1             ; to remember it: katakana is a noun, hiragana a whole phrase
                jr      nz,write_reading1
                ld      a,21
write_reading1: ld      (ix+W_CLASS),a
                ld      a,(ix+W_FROM)
                ld      (ix+W_I),a
                ld      a,(ix+W_END)
                ld      (ix+W_J),a
                ld      b,(ix+W_FROM)
                ld      c,(ix+W_END)
                set     M_WRITE,(ix+W_MODE)
                call    put_reading
                res     M_WRITE,(ix+W_MODE)
                ret

; Candidate A of this group into the text.
write_number:   push    af
                call    list_first
                pop     af
                dec     a
                call    entry_at
                ld      (ix+W_FROM),0
                ld      a,(ix+W_FIRST)
                ld      (ix+W_END),a
                jp      write

; The best candidate of each phrase behind the first one into the text.
write_rest:     ld      a,(ix+W_FIRST)
write_rest1:    cp      (ix+W_N)
                ret     nc
                ld      (ix+W_FROM),a
                call    next_phrase
                ld      (ix+W_END),a
                call    write_best
                ld      a,(ix+W_END)
                jr      write_rest1

; The best candidate from W_FROM to W_END into the text.
write_best:     call    remembered
                jr      nz,write_known
                ld      a,(ix+W_FROM)
                call    cost_at
                ld      a,(hl)
                inc     a
                jr      z,write_best1
                ld      (ix+W_DEAR),a   ; the first one with just that cost
                set     M_BEST,(ix+W_MODE)
                call    write2
                res     M_BEST,(ix+W_MODE)
                ld      a,l
                cp      (ix+W_SINK)
                ret     nz
                ld      a,h
                cp      (ix+W_SINK+1)
                ret     nz
write_best1:    ld      (ix+W_DEAR),255
                ld      l,(ix+W_SINK)
                ld      h,(ix+W_SINK+1)
                push    hl
                ld      a,(ix+W_ROOM)
                push    af
                ld      a,W_BEST
                call    area
                call    list_at
                ld      (hl),AS_IS      ; when there is none
                ld      (ix+W_CAP),1
                set     M_BEST,(ix+W_MODE)
                ld      a,(ix+W_FROM)
                call    search
                res     M_BEST,(ix+W_MODE)
                pop     af
                ld      (ix+W_ROOM),a
                pop     hl
                ld      (ix+W_SINK),l
                ld      (ix+W_SINK+1),h
                ld      a,W_BEST
                call    area
                jp      write

; ---------------------------------------------------------------- the calls

; The work area has 112 + 33 + 64 + 297 bytes for 32 characters. The terminal calls always have
; 14, and T_OUT behind the lists: 112 + 15 + 28 + 135 + 66 = 356 bytes.

; 1: sizes of the work area: HL most, DE least, BC least for learning
call_sizes:     ld      hl,512
                ld      d,h
                ld      e,l
                ld      bc,520
                ret

; 2: start, DE = size of the work area
call_start:     ld      (ix+T_SIZE),32
                ld      hl,511
                or      a
                sbc     hl,de
                jr      c,call_start1
                ld      (ix+T_SIZE),14
call_start1:    ld      (ix+T_LATIN),0
; 4: forget the text
call_forget:    ld      (ix+T_N),0
                ld      (ix+T_CURSOR),0
                ld      (ix+T_RUN),0
                ld      (ix+T_MODE),SHOW_TYPED
                ld      (ix+T_GIVEN),0
; $46: open
call_open:      ld      a,(ix+T_SIZE)
                ld      (ix+W_MAX),a
                ld      (ix+W_N),0
                ld      (ix+W_COUNT),0
                ld      (ix+W_MORE),0
                ld      a,5
                ret

; $4E: close
call_close:     xor     a
                ret

; $47: a reading at DE -> A = candidates for its first phrase
call_convert:   call    call_open
                ld      a,(de)
                inc     de
                srl     a
                ret     z
                cp      (ix+W_MAX)
                jr      c,convert1
                ld      a,(ix+W_MAX)
convert1:       ld      (ix+W_N),a
                add     a,a
                ld      c,a
                ld      b,0
                xor     a
                call    text_at
                ex      de,hl
                ldir
                call    convert
                jp      c,convert_bad
                call    group
                ld      a,(ix+W_COUNT)
                ret

; The W_N characters of the reading: their codes and the phrases. Carry: one is not of full width.
; W_COUNT = 0: the candidates are not known yet, only that the first one is the best.
convert:        ld      (ix+W_AT),255
                ld      a,W_KNOWN
                call    area
                ld      bc,8 * 256 + 255
convert_new:      ld      (hl),c
                inc     hl
                inc     hl
                inc     hl
                inc     hl
                djnz    convert_new
                ld      b,(ix+W_N)
                xor     a
                call    text_at
                ex      de,hl
                xor     a
                call    code_at
convert2:       ld      a,(de)
                inc     de
                cp      $81
                ret     c
                cp      $A0
                jr      c,convert3
                cp      $E0
                ret     c
convert3:       push    bc
                ld      b,a
                ld      a,(de)
                inc     de
                ld      c,a
                call    code_of
                ld      (hl),a
                inc     hl
                pop     bc
                djnz    convert2
                ld      (hl),0
                xor     a
                call    split
                xor     a
                call    next_phrase
                ld      (ix+W_FIRST),a
                ld      (ix+W_FIRST0),a
                ld      (ix+W_COUNT),0
                ld      (ix+W_NOW),1

no_low:         xor     a
                ld      (ix+W_LOW),a
                ld      (ix+W_LOW+1),a
                ld      (ix+W_LOW+2),a
                ld      (ix+W_ALONE),a
                ret

; BC = a character -> A = its code: hiragana from $829F to $82F1 are 1 to 83, vu 84, the long
; mark 85, katakana as hiragana, 0 for others
code_of:        ld      a,b
                cp      $82
                jr      z,code_of1
                cp      $83
                jr      z,code_of2
                cp      $81
                jr      nz,code_none
                ld      a,c
                cp      $5B
                jr      nz,code_none
                ld      a,85
                ret
code_of1:       ld      a,c
                sub     $9E
                jr      c,code_none
                cp      84
                ret     c
code_none:      xor     a
                ret
code_of2:       ld      a,c
                cp      $94
                jr      z,code_vu
                jr      nc,code_none
                cp      $80             ; there is no $7F
                ccf
                sbc     a,$3F
                ret
code_vu:        ld      a,84
                ret

convert_bad:    ld      a,$FF
                ret

; $48, $49: the next and the previous candidate: its text at DE, the rest of the sentence at BC
call_next:      ld      a,(ix+W_NOW)
                cp      (ix+W_COUNT)
                jr      z,call_none
                inc     a
                jr      call_give
call_previous:  ld      a,(ix+W_NOW)
                cp      2
                jr      c,call_none
                dec     a
call_give:      ld      (ix+W_NOW),a
                push    bc
                push    de
                call    text_begin
                call    write_number
                pop     de
                call    text_end
                pop     de
                push    de
                call    text_begin
                call    write_rest
                pop     de
                call    text_end
                ld      a,(ix+W_NOW)
                ret
call_none:      xor     a
                ret

; $4C: candidate E and the rest of the sentence at BC; $4D: only candidate E, A = the length of its reading
call_accept:    call    accept
                ret     z
                push    de
                call    write_rest
                pop     de
                call    text_end
                xor     a
                ret
call_phrase:    call    accept
                ret     z
                call    text_end
                ld      a,(ix+W_FIRST)
                add     a,a
                ret
accept:         ld      a,(ix+W_COUNT)
                cp      e
                jr      c,call_none
                ld      a,e
                or      a
                ret     z
                ld      d,b
                ld      e,c
                push    de
                push    af
                call    text_begin
                pop     af
                call    write_number
                ld      a,64
                sub     (ix+W_ROOM)
                pop     hl
                push    hl
                inc     hl
                call    learn
                ld      (ix+W_COUNT),0
                pop     de
                or      1
                ret

; $4A: another group -> A = its candidates: more for the same phrase, then shorter ones, then longer ones, then the first again
call_group:     ld      a,(ix+W_N)
                or      a
                ret     z
                ld      a,(ix+W_ALONE)
                dec     a
                jr      nz,call_group0
                inc     (ix+W_ALONE)
                call    group
                jr      call_group9
call_group0:    ld      a,(ix+W_MORE)
                or      a
                jr      z,call_group1
                call    list_first
                ld      a,(ix+W_WORDS)
                dec     a
                call    entry_at
                ld      a,(hl)
                ld      (ix+W_LOW),a
                inc     hl
                ld      a,(hl)
                ld      (ix+W_LOW+1),a
                inc     hl
                ld      a,(hl)
                ld      (ix+W_LOW+2),a
                call    group
                ld      a,(ix+W_WORDS)
                or      a
                jr      nz,call_group9
call_group1:    call    no_low
                ld      a,(ix+W_FIRST)
                cp      (ix+W_FIRST0)
                jr      z,call_group2
                jr      nc,call_group3
call_group2:    dec     a
                jr      nz,call_group4
                ld      a,(ix+W_FIRST0)
call_group3:    inc     a
                cp      (ix+W_N)
                jr      z,call_group4
                jr      nc,call_group_back
call_group4:    ld      (ix+W_FIRST),a
                call    cost_at0
                ld      (hl),255        ; that was for another length
                call    group
                ld      a,(ix+W_WORDS)
                or      a
                jr      z,call_group1
                jr      call_group8
; $4B: the first group
call_group_back:
                ld      a,(ix+W_N)
                or      a
                ret     z
                call    no_low
                ld      a,(ix+W_FIRST0)
                ld      (ix+W_FIRST),a
call_group8:    ld      a,(ix+W_FIRST)  ; the rest of the sentence is other text now
                call    split
                call    group
call_group9:    ld      a,(ix+W_COUNT)
                ret

; ---------------------------------------------------------------- the terminal calls

; 5: take text back: only a dictionary that can do that has it
call_take_back: ld      a,$FF
                ret

; 9: the windows: one, of 28 columns
call_windows:   call    out_begin
                ld      a,1
                call    give
                ld      a,2 * T_MAX
                call    give
                ld      a,1
                call    give
                jr      out_end
; 8: the readings of the text accepted: none
call_readings:  call    out_begin
                jr      out_end

; 7: the text accepted
call_text:      call    out_begin
                ld      a,(ix+T_GIVEN)
                ld      hl,call_text_end
                push    hl
                dec     a
                jr      z,show_phrase
                dec     a
                jr      z,call_text_all
                dec     a
                ld      c,(ix+T_CURSOR)
                jr      z,show_from
                dec     a
                jr      z,show_words
                ret
call_text_all:  ld      a,(ix+T_MODE)
                or      a
                ld      b,a
                jr      z,show_to_end
                call    show_words
                ld      b,(ix+W_N)
                jr      show_to_end
call_text_end:  jr      out_end

; T_OUT: what is written into it is a text that ends in 0.
out_begin:      call    out_at
                ld      (ix+W_SINK),l
                ld      (ix+W_SINK+1),h
                ld      (ix+W_ROOM),T_OUT_SIZE - 2
                ret
out_end:        res     M_WRITE,(ix+W_MODE)
                ld      l,(ix+W_SINK)
                ld      h,(ix+W_SINK+1)
                ld      (hl),0
                call    out_at
                xor     a
                ret
give:           set     M_WRITE,(ix+W_MODE)
                jp      put

; What was typed: from character B on, up to character C, or from B to C
show_to_end:    ld      c,(ix+T_N)
                jr      show_typed
show_from:      ld      b,0
show_typed:     ld      d,0
show_typed1:    set     M_WRITE,(ix+W_MODE)
                jp      put_reading

; The conversion, or only its first phrase.
show_words:     call    show_phrase
show_rest:      ld      a,(ix+T_MODE)
                cp      SHOW_HALF
                ret     z
                res     M_WRITE,(ix+W_MODE)
                jp      write_rest
show_phrase:    ld      a,(ix+T_MODE)
                cp      SHOW_WORDS
                jr      z,show_phrase1
                ld      b,0
                ld      c,(ix+W_FIRST)
                ld      a,(ix+T_MODE)
                ld      d,a
                sub     SHOW_HALF
                jr      nz,show_typed1  ; D = SHOW_KATAKANA: bit 0 is set
                ld      b,c
                call    text_at
                ex      de,hl
                set     M_WRITE,(ix+W_MODE)
show_half1:     push    bc
                call    get_char
                push    bc
                call    put_half
                pop     bc
                call    c,put_char      ; there is none in half width
                pop     bc
                djnz    show_half1
                ret

show_phrase1:   ld      a,(ix+W_NOW)
                dec     (ix+W_COUNT)
                inc     (ix+W_COUNT)
                jp      nz,write_number
                res     M_WRITE,(ix+W_MODE)
                ld      (ix+W_FROM),a
                dec     (ix+W_FROM)     ; from 0 on
                ld      a,(ix+W_FIRST)
                ld      (ix+W_END),a
                jp      write_best

draw_first:     ld      a,1
; Drawing codes. The cursor to column A of the line
draw_column:    push    af
                ld      a,24
                call    give
                pop     af
                call    give
                ld      a,25
                call    give
                ld      a,1
                jp      give
draw_clear:     ld      a,5
                jp      give
draw_line:      ld      a,LINE_COLOURS
draw_colours:   push    af
                ld      a,26
                call    give
                pop     af
                jp      give
; A = the column of the cursor
cursor:         ld      a,(ix+T_CURSOR)
                add     a,a
                inc     a
                ret

; What was typed behind the cursor, and the cursor back to its column, A
draw_tail:      push    af
                ld      a,(ix+T_CURSOR)
                cp      (ix+T_N)
                jr      z,draw_tail1
                call    draw_line
                ld      b,(ix+T_CURSOR)
                call    show_to_end
                pop     af
                push    af
                call    draw_column
draw_tail1:     pop     af
                call    draw_column
; -> status 1: something to draw
drawn:          ld      a,1
drawn1:         push    af
                call    out_end
                pop     af
                or      (ix+T_LATIN)
                ret

; All that was typed, from the first column
draw_typed:     call    draw_empty
                call    draw_line
                ld      c,(ix+T_CURSOR)
                call    show_from
                call    cursor
                jr      draw_tail

; The conversion, from the first column
draw_words:     call    out_begin
                call    draw_empty
                ld      a,PHRASE_COLOURS
                call    draw_colours
                ld      a,(ix+T_N)      ; keep room for what stands behind it
                sub     (ix+T_CURSOR)
                add     a,a
                add     a,13
                ld      c,a
                ld      a,(ix+W_ROOM)
                sub     c
                ld      (ix+W_ROOM),a
                push    bc
                push    af
                call    show_phrase
                ld      a,(ix+W_ROOM)
                add     a,2
                ld      (ix+W_ROOM),a
                call    draw_line
                call    show_rest
                pop     af              ; as many columns as bytes
                sub     (ix+W_ROOM)
                pop     bc
                ld      b,a
                ld      a,(ix+W_ROOM)
                add     a,c
                sub     2
                ld      (ix+W_ROOM),a
                ld      a,b
                inc     a
                jr      draw_tail

; The first key that waits -> A, Z: there is none
key:            ld      hl,(GETPNT)
                ld      a,(PUTPNT)
                cp      l
                ld      a,(hl)
                ret
; Takes it. Keeps A.
key_take:       ld      hl,(GETPNT)
                inc     l
                jr      nz,key_take1
                inc     h
key_take1:      push    af
                ld      a,l
                cp      low (KEYBUF_END)
                jr      nz,key_take2
                ld      hl,KEYBUF
key_take2:      ld      (GETPNT),hl
                pop     af
                ret

; 10: is the first key one for the program? A = $FF: yes, and it is taken
call_other_key: call    key
                ld      a,0
                ret     z
                ld      a,(hl)
                cp      $7F
                jr      z,call_other1
                cp      ' '
                ret     nc
call_other1:    call    key_take
                ld      a,$FF
                ret

; 6: one key -> A = the status, HL = what to draw
call_keys:      ld      a,(ix+T_GIVEN)
                or      a
                jr      z,call_keys1
                call    given
                jr      nz,call_keys1
                call    out_begin       ; what is left is shown again, that is all
                ld      a,(ix+T_MODE)
                or      a
                jp      z,draw_typed
                jp      draw_words
call_keys1:     ld      a,(ix+T_N)
                or      a
                jr      nz,call_keys2
                ld      (ix+W_MAX),T_MAX
call_keys2:     call    out_begin
                call    key
                jr      z,nothing
                cp      1
                jp      z,key_f
                cp      ' '
                jp      z,key_space
                jp      nc,key_character
                cp      14
                jp      z,key_n
                ld      c,a
                ld      a,(ix+T_N)
                or      a
                ld      a,4             ; nothing is typed: a key for the program
                jr      z,nothing1
                ld      a,(ix+T_MODE)
                or      a
                ld      a,c
                jr      nz,words_key
                call    key_take
                ld      hl,typed_keys
                jr      key_find
words_key:      ld      hl,words_keys
key_find:       ld      b,(hl)
                inc     hl
key_find1:      cp      (hl)
                inc     hl
                ld      e,(hl)
                inc     hl
                ld      d,(hl)
                inc     hl
                jr      z,key_find2
                djnz    key_find1
                jp      (hl)
key_find2:      ex      de,hl
                jp      (hl)

nothing:        xor     a
nothing1:       jp      drawn1

typed_keys:     db      (typed_keys_end - typed_keys) / 3
                db      8
                dw      typed_back
                db      13
                dw      typed_accept
                db      27
                dw      typed_forget
                db      29
                dw      typed_left
                db      28
                dw      typed_right
                db      7
                dw      typed_begin
                db      6
                dw      typed_end
                db      30
                dw      to_words
                db      31
                dw      to_words
typed_keys_end: jr      nothing

words_keys:     db      (words_keys_end - words_keys) / 3
                db      13
                dw      words_accept
                db      27
                dw      words_typed
                db      28
                dw      words_typed
                db      29
                dw      words_typed
                db      30
                dw      words_previous
                db      31
                dw      words_down
words_keys_end:
; everything is accepted; the key stays for the next call
accept_all:     ld      a,GIVEN_ALL
; A = what is accepted
accepted:       ld      (ix+T_GIVEN),a
                call    draw_clear
accepted1:      call    draw_empty
                call    draw_first
accepted2:      ld      a,(ix+T_GIVEN)
                cp      GIVEN_ALL
                ld      a,3
                jr      nz,nothing1
                ld      a,7
                jr      nothing1

; F keys
key_f:          call    key_take
                call    key
                jr      z,nothing
                call    key_take
                cp      '1'
                jr      z,key_f1
                cp      '2'
                jr      z,key_f2
                cp      '3'
                jr      z,key_f3
                cp      '?'             ; CTRL+F5 on the input line
                jr      z,key_ctrl_f5
                cp      '5'
                jr      nz,nothing
; F5: accept
                ld      a,(ix+T_MODE)
                or      a
                jr      nz,accept_words
typed_accept:   call    typed_front
                ld      b,GIVEN_TYPED
                jr      accept_part
accept_words:   ld      a,(ix+W_N)
                ld      b,GIVEN_WORDS
accept_part:    cp      (ix+T_N)
                jr      z,accept_all
                ld      a,b
                jr      accepted
; A = so many are in front of the cursor. They are one piece: when it is accepted the rest is typed text again.
typed_front:    ld      a,(ix+T_CURSOR)
                ld      (ix+W_NOW),0
                ret
key_f1:         ld      a,(ix+T_LATIN)
                xor     128
                ld      (ix+T_LATIN),a
                jp      nothing
key_ctrl_f5:    ld      c,SHOW_HIRAGANA
                jr      key_f21
key_f2:         ld      c,SHOW_KATAKANA
key_f21:        ld      a,(ix+T_MODE)
                or      a
                jr      nz,key_f4       ; only the first phrase
                jr      key_f5
key_f3:         ld      c,SHOW_HALF
key_f5:         call    typed_front
                or      a
                jp      z,nothing
                ld      (ix+W_N),a
                ld      (ix+W_FIRST),a
key_f4:         ld      (ix+T_MODE),c
                jp      draw_words

key_space:      ld      a,(ix+T_N)
                or      a
                jr      z,key_space1
                call    key_take
                ld      a,(ix+T_MODE)
                or      a
                jp      nz,words_next
to_words:       ld      a,(ix+T_CURSOR)
                or      a
                jp      z,nothing
again:          call    convert_front
                ld      a,1
words_now:      ld      (ix+W_NOW),a
                jp      draw_words
key_space1:     call    key_take        ; nothing is typed: a wide space, accepted at once
                ld      bc,$8140
                call    type_plain
                ld      (ix+T_GIVEN),GIVEN_ALL
                call    draw_first
                jp      accepted2
; CTRL+N: a wide space, in a conversion the candidate before
key_n:          call    key_take
                ld      a,(ix+T_MODE)
                dec     a
                jr      z,words_previous2
                inc     a
                jr      nz,typed_full   ; shown as kana: nothing
                call    typed_room
                ld      e,' '
                call    type_sign
                jp      typed_drawn
; Goes back to call_keys' end when no more can be typed
typed_room:     ld      a,(ix+T_N)
                cp      T_MAX
                ret     c
                pop     hl
typed_full:     jp      nothing

words_typed:    call    key_take
                ld      (ix+T_MODE),SHOW_TYPED
                jp      draw_typed
words_accept:   call    key_take
                ld      a,(ix+T_MODE)
                cp      SHOW_HALF
                jp      z,accept_words
                ld      a,(ix+W_FIRST)
                cp      (ix+T_N)
                ld      a,GIVEN_PHRASE
                jr      nz,words_accept1
                ld      a,(ix+T_MODE)
                dec     a
                jp      nz,accept_all   ; kana
                ld      a,GIVEN_ALL
words_accept1:  ld      (ix+T_GIVEN),a
                jp      accepted1
words_previous: call    key_take
                ld      a,(ix+T_MODE)
                dec     a
                jr      nz,again
words_previous2:
                ld      a,(ix+W_NOW)
                dec     a
                jr      nz,words_now
                inc     a
                jr      words_now
words_down:     call    key_take
words_next:     ld      a,(ix+T_MODE)
                dec     a
                jp      nz,again
                ld      a,(ix+W_COUNT)
                or      a
                jr      nz,words_next1
                call    group           ; the first time: now all of them
                ld      (ix+W_NOW),1
words_next1:
                ld      a,(ix+W_NOW)
                cp      (ix+W_COUNT)
                inc     a
                jp      c,words_now
                call    call_group
                ld      a,1
                jp      words_now

; A character
key_character:  ld      c,a
                ld      a,(ix+T_MODE)
                or      a
                jp      nz,accept_all
                call    key_take
                ld      a,c
                cp      $7F
                jp      z,typed_delete
                jr      c,key_character3
                cp      $E0             ; the hiragana of the MSX are the katakana, $20 further
                jr      c,key_character1
                sub     $20
                jr      key_character2
key_character1: cp      $A1
                jr      nc,key_character2
                cp      $86
                jr      c,nothing2
                cp      $A0
                jr      nc,nothing2
                add     a,$20
key_character2: cp      $DE
                jr      nc,typed_mark
key_character3: ld      c,a
                call    typed_room
                ld      a,(ix+T_LATIN)
                or      a
                ld      a,c
                jr      z,key_character4
                cp      $7F
                jr      nc,key_character4
                call    ascii_of
                call    type_plain
                jr      typed_new
key_character4: call    type_key
typed_drawn:    jr      nz,typed_changed
; one new character in front of the cursor
typed_new:      call    draw_line
                ld      a,(ix+T_CURSOR)
                ld      c,a
                dec     a
                ld      b,a
                call    show_typed
typed_shown:    call    cursor
                jp      draw_tail
; A characters in front of the cursor are other ones now
typed_changed:  ld      b,a
                ld      a,(ix+T_CURSOR)
                sub     b
                ld      b,a
                push    bc
                add     a,a
                inc     a
                call    draw_column
                call    draw_clear
                call    draw_line
                pop     bc
                ld      c,(ix+T_CURSOR)
                call    show_typed
                jr      typed_shown
nothing2:       jp      nothing

; A = the mark of voiced or half-voiced kana, $DE or $DF: goes to the kana in front of it
typed_mark:     ld      (ix+W_I),a
                ld      a,(ix+T_CURSOR)
                or      a
                jr      z,typed_mark2
                dec     a
                call    text_at
                ld      a,(hl)
                cp      $82             ; (only hiragana)
                jr      nz,typed_mark2
                ld      b,a
                inc     hl
                ld      c,(hl)
                push    hl
                call    code_of
                call    half_find       ; which kana it is
                pop     hl
                jr      c,typed_mark2
                cp      $CF
                jr      nc,typed_mark2
                cp      $CA
                jr      nc,typed_mark1  ; from ha to ho: both marks
                bit     0,(ix+W_I)
                jr      nz,typed_mark2
                cp      $C5             ; from ka to to
                jr      nc,typed_mark2
                cp      $B6
                jr      c,typed_mark2
typed_mark1:    ld      a,(ix+W_I)
                sub     $DD
                add     a,(hl)
                ld      (hl),a
                ld      a,(ix+T_CURSOR)
                dec     a
                add     a,a
                inc     a
                call    draw_column
                call    draw_line
                ld      a,(ix+T_CURSOR)
                ld      c,a
                dec     a
                ld      b,a
                call    show_typed
                call    cursor
                call    draw_column
                jp      drawn
typed_mark2:    ld      a,(ix+W_I)
                jp      key_character3

typed_left:     ld      a,(ix+T_CURSOR)
                or      a
                jr      z,nothing2
                dec     a
                jr      typed_move
typed_right:    ld      a,(ix+T_CURSOR)
                inc     a
                jr      typed_move
typed_begin:    xor     a
                jr      typed_move
typed_end:      ld      a,(ix+T_N)
typed_move:     cp      (ix+T_CURSOR)
                jr      z,nothing2
                cp      (ix+T_N)
                jr      z,typed_move1
                jp      nc,nothing2
typed_move1:    ld      (ix+T_CURSOR),a
                ld      (ix+T_RUN),0
                call    cursor
                push    af
                call    draw_column
                pop     af
                call    draw_column
                jp      drawn

typed_back:     ld      a,(ix+T_CURSOR)
                or      a
                jp      z,nothing2
                ld      b,1
                call    delete_before
                ld      a,(ix+T_RUN)
                or      a
                jr      z,typed_back1
                dec     (ix+T_RUN)
typed_back1:    call    cursor
                call    draw_column
typed_back2:    call    draw_clear
                jr      typed_shown1
typed_delete:   ld      a,(ix+T_CURSOR)
                cp      (ix+T_N)
                jp      z,nothing2
                call    delete
                ld      (ix+T_RUN),0
                jr      typed_back2
typed_shown1:   jp      typed_shown

; An empty line
draw_empty:     call    draw_first
                jp      draw_clear
; What stands in front of the cursor is converted
convert_front:  ld      a,(ix+T_CURSOR)
                ld      (ix+W_N),a
                ld      (ix+T_MODE),SHOW_WORDS
                jp      convert
; HL = the buffer for what is to be drawn
out_at:         call    lists
                ld      de,T_OUT
                add     hl,de
                ret
typed_forget:   call    call_forget
                call    out_begin
                call    draw_empty
                call    draw_first
                ld      a,5
                jp      drawn1

; What was accepted goes -> Z: something is left, and shown as T_MODE says
given:          push    af
                call    given_learn
                pop     af
                ld      (ix+T_GIVEN),0
                cp      GIVEN_ALL
                jr      z,given_all
                ld      b,(ix+T_CURSOR)
                cp      GIVEN_TYPED
                jr      z,given1
                ld      b,(ix+W_N)
                cp      GIVEN_WORDS
                jr      z,given1
                ld      b,(ix+W_FIRST)
given1:         ld      a,(ix+T_CURSOR) ; so many are left in front of the cursor
                sub     b
                push    af
                ld      a,b
                ld      (ix+T_CURSOR),a
                or      a
                call    nz,delete_before
                pop     af
                ld      c,(ix+T_N)      ; the cursor goes to the end
                ld      (ix+T_CURSOR),c
                cp      c
                jr      z,given2
                xor     a
given2:         cp      (ix+T_RUN)
                jr      nc,given3
                ld      (ix+T_RUN),a    ; the letters that are left
given3:         ld      a,(ix+W_NOW)
                or      a
                jr      nz,given4
                ld      (ix+T_MODE),a   ; SHOW_TYPED
                ret
given4:         call    convert_front
                ld      (ix+W_NOW),1
                xor     a
                ret
given_all:      call    call_forget
                or      1
                ret

; The candidate that was chosen for the first phrase and accepted
given_learn:    dec     a
                jr      z,given_learn1  ; GIVEN_PHRASE
                dec     a
                ret     nz              ; GIVEN_ALL
given_learn1:   ld      a,(ix+T_MODE)
                cp      SHOW_WORDS
                ret     nz
                ld      a,(ix+W_COUNT)
                or      a
                ret     z
                call    out_begin
                ld      a,(ix+W_NOW)
                call    write_number
                call    out_at
                ld      a,T_OUT_SIZE - 2
                sub     (ix+W_ROOM)
;               jr      learn

; ---------------------------------------------------------------- the words of the user

; The part behind the words is battery memory. In it: MARK, a 0, the free place, and for each kana the newest record that begins with
; it, 0 for none. Without MARK the memory is empty: so a power cut during a write forgets all and leaves nothing half done. A record: the next older one with that kana; the length of the reading, 0 when it was deleted; its codes; and a list
; of one word as the others have: class * 8 + the kind it was added with, 0 for a choice that was accepted; the word; $FF.
RECORDS:        equ     64
MARK:           equ     $4A
FREE:           equ     WORDS + 2
KANAS:          equ     WORDS + 4
FIRST_RECORD:   equ     WORDS + $B0

; Remember the candidate with the text at HL, A bytes, for the phrase from W_FROM to W_END: its words without the ending.
learn:          ld      c,a
                ld      b,(ix+W_CLASS)
                inc     b
                ret     z
                dec     b
                ld      a,(ix+W_J)
                sub     (ix+W_END)
                add     a,a
                add     a,c
                ld      c,a
                ld      a,(ix+W_I)
                cp      (ix+W_FROM)
                jr      z,learn1
                ld      b,1             ; more than one word: a noun
learn1:         ld      a,b
                add     a,a
                add     a,a
                add     a,a
                push    hl
                push    bc
                push    af
                call    lists
                ex      de,hl
                ld      a,(ix+W_J)
                sub     (ix+W_FROM)
                ld      b,a
                ld      (de),a
                inc     de
                ld      a,(ix+W_FROM)
                call    code_at
learn2:         ld      a,(hl)
                inc     hl
                ld      (de),a
                inc     de
                or      a
                jr      z,learn3        ; digits and so on
                djnz    learn2
                pop     af
                pop     bc
                pop     hl
                ld      (de),a
                inc     de
                call    encode
                ret     c
                call    forget
                jr      store
learn3:         pop     af
                pop     bc
                pop     hl
                ret

; $4F: the word at BC, with its kind behind it, for the reading at DE
call_add:       call    record_of
                or      a
                ret     nz
; The record at the lists into the memory -> A = 0, 1 no room, $FF no memory
store:          call    records
                ld      a,$FF
                ret     nz
                call    room
                jr      nc,store1
                call    make_room
                call    room
                ld      a,1
                ret     c
store1:         call    unmark          ; the power may go off
                call    lists
                call    append
                call    set_mark
                xor     a
                ret

; $50: the newest record like that goes
call_delete:    call    record_of
                or      a
                ret     nz
; The newest record that is as the one at the lists goes -> A = 0, 1: there is none
forget:         call    lists
                inc     hl
                ld      l,(hl)
                call    newest1
forget1:        ld      a,h
                or      l
                ld      a,1
                ret     z
                push    hl
                inc     hl
                inc     hl
                ex      de,hl
                call    lists
forget2:        ld      a,(de)
                cp      (hl)
                jr      nz,forget3
                inc     de
                inc     hl
                inc     a
                jr      nz,forget2
                pop     de
                inc     de
                inc     de
                xor     a
                jp      poke
forget3:        pop     hl
                call    older
                jr      forget1

; The reading at DE and the word at BC as a record without its link, at the lists -> A = 0, 4 bad reading, 8 bad word
record_of:      push    bc
                call    lists
                ex      de,hl
                ld      a,(hl)
                inc     hl
                srl     a
                jr      c,record_of4
                jr      z,record_of4
                cp      READING_MAX + 1
                jr      nc,record_of4
                ld      (de),a
                inc     de
                ld      b,a
record_of1:     push    bc
                ld      b,(hl)
                inc     hl
                ld      c,(hl)
                inc     hl
                ld      a,b
                cp      $82
                ld      a,0             ; not in hiragana
                call    nz,code_of
                pop     bc
                or      a
                jr      z,record_of4
                cp      78              ; small wa
                jr      z,record_of4
                cp      84              ; vu
                jr      z,record_of4
                ld      (de),a
                inc     de
                djnz    record_of1
                pop     hl
                ld      c,(hl)
                inc     hl
                ld      a,c
                cp      65
                jr      nc,record_of8
                push    hl
                add     hl,bc
                ld      a,(hl)
                dec     a
                cp      5
                jr      nc,record_of7
                ld      c,a
                ld      hl,kind_classes
                add     hl,bc
                ld      a,(hl)
                ld      (de),a
                inc     de
                pop     hl
                dec     hl
                ld      c,(hl)
                inc     hl
                call    encode
                ld      a,8
                ret     c
                xor     a
                ret
record_of4:     pop     bc
                ld      a,4
                ret
record_of7:     pop     hl
record_of8:     ld      a,8
                ret
READING_MAX:    equ     31
kind_classes:   db      1 * 8 + 1,16 * 8 + 2,16 * 8 + 3,17 * 8 + 4,2 * 8 + 5

; The text of C bytes at HL as a word of a list, to DE, and $FF. Carry: not a text of full width.
encode:         srl     c
                ret     c
                scf
                ret     z
                ld      b,c
encode1:        ld      a,(hl)
                inc     hl
                ld      c,(hl)
                inc     hl
                cp      $82
                jr      nz,encode2
                ld      a,c
                sub     $9F
                cp      83
                ld      a,$82
                jr      nc,encode2
                ld      a,c
                sub     $9F - $80
                ld      (de),a
                inc     de
                djnz    encode1
                xor     a
                ld      (de),a
                inc     de
                jr      encode7
encode2:        sub     $81             ; JIS: two rows for one first byte
                ret     c
                cp      $1F
                jr      c,encode3
                sub     $40
                ret     c
                cp      $2F
                ccf
                ret     c
encode3:        add     a,a
                add     a,$21
                ld      (de),a
                ld      a,c
                cp      $40
                ret     c
                cp      $9F
                jr      c,encode4
                ex      de,hl
                inc     (hl)
                ex      de,hl
                sub     $7E
                jr      encode6
encode4:        cp      $80
                jr      c,encode5
                dec     a
encode5:        sub     $1F
encode6:        inc     de
                ld      (de),a
                inc     de
                djnz    encode1
                ex      de,hl
                dec     hl
                set     7,(hl)
                inc     hl
                ex      de,hl
encode7:        ld      a,$FF
                ld      (de),a
                or      a
                ret

; The memory at WORDS. Z: it is there. Changes A.
records:        ld      a,RECORDS
                ld      (WORDS_PART),a
                ld      a,(WORDS)
                cp      MARK
                ret

; HL = the newest record that begins with the kana at W_I, 0 for none. Changes DE.
newest:         call    code_at_i
                ld      l,(hl)
newest1:        call    records         ; L = the kana
                ld      h,0
                jr      nz,newest0
                add     hl,hl
                ld      de,KANAS - 2
                add     hl,de
; HL = a record -> HL = the next older one
older:          ld      e,(hl)
                inc     hl
                ld      d,(hl)
                ex      de,hl
                ret
newest0:        ld      hl,0
                ret

; From record HL on, the first one whose reading stands at W_I and ends in time -> NZ, HL = it, W_J = its end, DE = its list; or Z
record_find:    ld      a,h
                or      l
                ret     z
                push    hl
                inc     hl
                inc     hl
                ld      b,(hl)
                inc     hl
                ld      a,b
                or      a
                jr      z,record_find3
                ld      c,(ix+W_I)
                add     a,c
                ld      (ix+W_J),a
                ld      e,(ix+W_N)
                bit     M_WORDS,(ix+W_MODE)
                jr      z,record_find1
                ld      e,(ix+W_END)
record_find1:   dec     a
                cp      e
                jr      nc,record_find3
                ex      de,hl
                ld      a,c
                call    code_at
record_find2:   ld      a,(de)
                cp      (hl)
                jr      nz,record_find3
                inc     de
                inc     hl
                djnz    record_find2
                pop     hl
                or      a
                ret
record_find3:   pop     hl
                call    older
                jr      record_find

; W_J one behind W_I, after the words of the user
records_first:  call    records_words
one_kana:       ld      a,(ix+W_I)
                inc     a
                ld      (ix+W_J),a
                ret
; HL = the endings
grammar_first:  call    one_kana
                call    tables
                ld      hl,WORDS_GRAMMAR
                ret
; Z: the ending at HL begins with the kana at W_I
grammar_here:   push    hl
                call    code_at_i
                ld      a,(hl)
                pop     hl
                cp      (hl)
                ret
; The records at W_I as the words of a list: for split_words or phrases_words
records_words:  call    newest
records_words1: call    record_find
                ret     z
                push    hl
                ld      (ix+W_PART),RECORDS
                ex      de,hl
                bit     M_WORDS,(ix+W_MODE)
                push    af
                call    nz,phrases_words
                pop     af
                call    z,split_words
                call    records
                pop     hl
                call    older
                jr      records_words1

; Is the newest record for the phrase from W_FROM to W_END a choice that was accepted? NZ: HL = its word, W_J = its end.
remembered:     ld      a,(ix+W_FROM)
                ld      (ix+W_I),a
                call    code_at
                ld      a,(hl)
                or      a
                ret     z
                set     M_WORDS,(ix+W_MODE)
                call    newest
remembered1:    call    record_find
                ret     z
                push    hl
                push    de
                ld      a,(de)
                rrca
                rrca
                and     $3E
                ld      e,a
                ld      d,0
                call    tables
                ld      hl,WORDS_CLASS
                add     hl,de
                ld      a,(hl)
                call    can_end
                push    af
                call    records
                pop     af
                pop     hl
                pop     de
                jr      z,remembered2
                ld      a,(hl)
                inc     hl
                and     7
                sub     1               ; carry: kind 0
                sbc     a,a
                ret
remembered2:    ex      de,hl
                call    older
                jr      remembered1

; Carry: no room for the record at the lists. The end of a record at HL -> HL
room:           call    lists
                push    hl
                call    record_end
                pop     de
                or      a
                sbc     hl,de
                ld      de,(FREE)
                add     hl,de
                ld      de,$8002
                add     hl,de
                ret
record_end:     ld      bc,0
                ld      a,$FF
                cpir
                ret

; The record without link at HL becomes the newest one: the caller takes MARK away meanwhile.
append:         push    hl
                inc     hl
                ld      a,(hl)
                add     a,a
                add     a,low (KANAS - 2)
                ld      l,a
                ld      h,high (KANAS)
                ld      de,(FREE)
                ld      b,d
                ld      c,e
                ld      a,(hl)
                call    poke
                inc     hl
                ld      a,(hl)
                call    poke
                dec     hl
                ex      (sp),hl
append1:        ld      a,(hl)
                inc     hl
                call    poke
                inc     a
                jr      nz,append1
                ex      de,hl
                ld      de,FREE
                call    poke_hl
                pop     de
                ld      h,b
                ld      l,c
poke_hl:        ld      a,l
                call    poke
                ld      a,h
; A into the memory at DE, a place at WORDS; DE + 1. It can be written in page 2 only.
poke:           push    af
                push    bc
                push    de
                push    hl
                ld      hl,$2000
                add     hl,de
                ld      e,a
                ld      a,RECORDS
                ld      ($7000),a
                push    hl
                call    own_slot
                pop     hl
                call    WRSLT
                ld      a,1
                ld      ($7000),a
                ei
                pop     hl
                pop     de
                pop     bc
                pop     af
                inc     de
                ret

; The oldest quarter goes, but for the words that were added
make_room:      ld      hl,(FREE)
                push    hl
                call    no_records
                ld      hl,FIRST_RECORD
make_room1:     pop     de
                push    de
                or      a
                sbc     hl,de
                add     hl,de
                jr      nc,make_room4
                inc     hl
                inc     hl
                push    hl
                call    record_end
                ex      (sp),hl
                ld      a,(hl)
                or      a
                jr      z,make_room3
                push    hl
                ld      c,a
                ld      b,0
                add     hl,bc
                inc     hl
                ld      a,(hl)
                pop     hl
                and     7
                jr      nz,make_room2
                ld      a,h
                cp      high (WORDS + $800)
                jr      c,make_room3
make_room2:     call    append
make_room3:     pop     hl
                jr      make_room1
make_room4:     pop     de
set_mark:       ld      a,MARK
                ld      de,WORDS
                jr      poke
unmark:         xor     a
                ld      de,WORDS
                jr      poke
; An empty memory, still without MARK
no_records:     call    unmark
                ld      de,KANAS
                ld      b,FIRST_RECORD - KANAS
no_records1:    call    poke
                djnz    no_records1
                ld      de,FREE
                ld      hl,FIRST_RECORD
                jr      poke_hl

; ---------------------------------------------------------------- half and full width

; A code -> BC = its character; codes from $80 on are signs: $8100 + the code without bit 7
char_of:        ld      b,$81
                ld      c,a
                res     7,c
                bit     7,a
                ret     nz
                inc     b
                add     a,$9E
                ld      c,a
                cp      $9E + 84
                ret     c
                ld      bc,$8394        ; vu
                ret     z
                ld      bc,$815B        ; the long mark
                ret

; A sign or a letter of half width, $20-$7E -> BC = the same in full width
ascii_of:       sub     $20
                ld      c,a
                ld      b,0
                ld      hl,ascii_signs
                add     hl,bc
                ld      c,(hl)
                ld      b,$81
                inc     c
                dec     c
                ret     nz
                ld      b,$82
                add     a,$4F - $10     ; digits
                ld      c,a
                cp      $59
                ret     c
                add     a,$60 - ($4F - $10 + $21)
                ld      c,a
                cp      $7A
                ret     c
                add     a,$81 - ($60 + $20)
                ld      c,a
                ret

ascii_signs:    db      $40,$49,$68,$94,$90,$93,$95,$66,$69,$6A,$96,$7B,$43,$7C,$44,$5E
                db      0,0,0,0,0,0,0,0,0,0,$46,$47,$83,$81,$84,$48
                db      $97,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0
                db      0,0,0,0,0,0,0,0,0,0,0,$6D,$8F,$6E,$4F,$51
                db      $65,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0
                db      0,0,0,0,0,0,0,0,0,0,0,$6F,$62,$70,$60

; the codes of the kana of half width, $A1 to $DF
half_kana:      db      $C2,$F5,$F6,$C1,$C5
                db      82,1,3,5,7,9,67,69,71,35,85,2,4,6,8,10,11,13,15,17,19,21,23,25,27,29,31,33,36,38,40,42,43,44,45,46,47,50,53,56,59,62,63,64,65,66,68,70,72,73,74,75,76,77,79,83
                db      $CA,$CB

; BC -> as katakana when it is hiragana
to_katakana:    ld      a,b
                cp      $82
                ret     nz
                ld      a,c
                cp      $9F
                ret     c
                cp      $F2
                ret     nc
                inc     b
                sub     $9F - $40
                cp      $7F
                ccf
                adc     a,0
                ld      c,a
                ret

; BC -> as hiragana when it is katakana that has one
to_hiragana:    ld      a,b
                cp      $83
                ret     nz
                call    code_of
                dec     a
                cp      83
                ret     nc
                inc     a
                jp      char_of

put_char:       ld      a,b
                call    put
                ld      a,c
                jp      put

; DE = a character of a text -> BC, DE behind it
get_char:       ld      a,(de)
                inc     de
                ld      b,a
                ld      a,(de)
                inc     de
                ld      c,a
                ret

; The character BC in half width; carry when there is none.
put_half:       ld      hl,ascii_signs
                ld      a,b
                cp      $82
                jr      z,put_half_82
                cp      $81
                jr      nz,put_half_kana
                ld      b,$5F
put_half1:      ld      a,(hl)
                inc     hl
                cp      c
                jr      z,put_half2
                djnz    put_half1
                ld      a,c             ; not one of ASCII
                ld      b,$81
                cp      $5B             ; (the long mark is among the kana)
                jr      z,put_half_kana
                or      $80
                ld      c,a
                jr      put_half_code
put_half2:      ld      a,$7F
                sub     b
                jr      put_ok
put_half_82:    ld      a,c
                sub     $4F - $30
                cp      $3A
                jr      c,put_ok
                sub     $60 - $41 - ($4F - $30)
                cp      $5B
                jr      c,put_ok
                sub     $81 - $61 - ($60 - $41)
                cp      $7B
                jr      c,put_ok
put_half_kana:  call    code_of
                or      a
                scf
                ret     z
                ld      c,a
                cp      84
                jr      nz,put_half_code
                ld      a,$B3           ; vu: u and the mark
                call    put
                ld      a,$DE
                jr      put_ok
; C = a code. The marks of voiced kana are characters of their own.
put_half_code:  ld      a,c
                call    half_find
                jr      nc,put_ok
                ld      a,c
                cp      $80
                ccf
                ret     c
                dec     a
                call    half_find       ; "ga" is behind "ka", "pa" two behind "ha"
                jr      nc,put_half3
                ld      a,c
                sub     2
                call    half_find
                ret     c
                cp      $CF
                ccf
                ret     c
                call    put
                ld      a,$DF
                jr      put_ok
put_half3:      cp      $CF             ; behind "ho" none has a mark: "ro" is in front of small "wa"
                ccf
                ret     c
                call    put
                ld      a,$DE
put_ok:         call    put
                or      a
                ret

; Code A -> A = the kana of half width; carry: there is none
half_find:      ld      hl,half_kana
                ld      b,$DF - $A1 + 1
half_find1:     cp      (hl)
                jr      z,half_find2
                inc     hl
                djnz    half_find1
                scf
                ret
half_find2:     ld      a,$E0
                sub     b
                or      a
                ret

; $40, $41: the text at DE in full and in half width to BC -> A = 0, or the place of what has none
call_full:      ld      hl,full_one
                jr      width
call_half:      ld      hl,half_one
width:          ld      (ix+W_NEW),l
                ld      (ix+W_NEW+1),h
                push    bc
                push    de
                ld      d,b
                ld      e,c
                call    text_begin
                pop     de
                ld      (ix+W_MODE),1   ; M_WRITE
                ld      a,(de)
                inc     de
                ld      c,a
                ld      b,1             ; the place
width1:         ld      a,c             ; C = bytes left
                or      a
                jr      z,width2
                push    bc
                ld      hl,width3
                push    hl
                ld      l,(ix+W_NEW)
                ld      h,(ix+W_NEW+1)
                jp      (hl)
width3:         pop     bc
                jr      c,width4
                inc     b
                dec     c
                cp      1               ; A = 1: it was one byte
                jr      z,width1
                dec     c               ; (the place counts characters)
                jr      width1
width2:         ld      b,0
width4:         pop     de
                push    bc
                call    text_end
                pop     bc
                ld      a,b
                ret
full_one:       ld      a,(de)
                inc     de
                cp      $20
                ret     c
                cp      $7F
                jr      nc,full_kana
                push    de
                call    ascii_of
                pop     de
full_one1:      call    put_char
                ld      a,1
                or      a
                ret
full_kana:      cp      $A1
                ret     c
                cp      $E0
                ccf
                ret     c
                call    half_kana_of
                call    to_katakana
                jr      full_one1
; A = a kana of half width -> BC = its character
half_kana_of:   sub     $A1
                ld      c,a
                ld      b,0
                ld      hl,half_kana
                add     hl,bc
                ld      a,(hl)
                jp      char_of
half_one:       ld      a,c
                cp      1               ; half a character: as if it was not there
                ret     z
                ld      a,(de)
                cp      $81
                ret     c
                call    get_char
                call    put_half
                ret     c
                ld      a,2
                ret

; $44, $45: katakana to hiragana and hiragana to katakana. A stays the number of the call.
call_hiragana:  ld      hl,to_hiragana
                ld      a,$44
                jr      kana_swap
call_katakana:  ld      hl,to_katakana
                ld      a,$45
kana_swap:      push    af
                push    bc
                push    hl
                ld      h,d
                ld      l,e
                ld      d,b
                ld      e,c
                ld      a,(hl)
                inc     hl
                ld      (ix+W_LEN),a
                ex      de,hl
                push    de
                ex      de,hl
                call    text_begin
                ld      (ix+W_MODE),1
                pop     de
kana_swap1:     ld      a,(ix+W_LEN)
                sub     2
                jr      c,kana_swap3
                ld      (ix+W_LEN),a
                call    get_char
                ld      a,b
                cp      $81
                jr      c,kana_swap3
                pop     hl
                push    hl
                push    de
                ld      de,kana_swap2
                push    de
                jp      (hl)
kana_swap2:     call    put_char
                pop     de
                jr      kana_swap1
kana_swap3:     pop     hl
                pop     de
                call    text_end
                pop     af
                ret

; $42, $43: a text as it would be typed, in katakana and in hiragana -> A = 0, or the place of letters that are no kana
call_typed_kata:
                ld      a,1
                jr      typed
call_typed_hira:
                xor     a
typed:          ld      (ix+W_J),a
                push    bc
                push    de
                call    call_forget
                pop     de
                ld      a,(de)
                inc     de
                ld      c,a
                ld      b,1
                ld      (ix+W_I),0    ; where the letters began
typed1:         ld      a,c
                or      a
                jr      z,typed4
                ld      a,(ix+T_N)
                cp      (ix+W_MAX)
                jr      z,typed4
                ld      a,(de)
                inc     de
                cp      $20
                jr      c,typed3
                cp      $7F
                jr      c,typed2
                cp      $A1
                jr      c,typed3
                cp      $E0
                jr      nc,typed3
typed2:         push    de
                push    bc
                call    type_key
                pop     bc
                pop     de
                ld      a,(ix+T_RUN)
                dec     a
                jr      nz,typed5
                ld      (ix+W_I),b    ; (n before a consonant was the end of another)
typed5:         inc     b
                dec     c
                jr      typed1
typed3:         ld      a,(ix+T_RUN)
                or      a
                jr      nz,typed4
                ld      (ix+W_I),b
                ld      (ix+T_RUN),0
                jr      typed6
typed4:         ld      a,(ix+T_RUN)
                or      a
                jr      nz,typed6
                ld      (ix+W_I),0
typed6:         ld      a,(ix+T_N)
                sub     (ix+T_RUN)
                ld      c,a
                ld      b,0
                pop     de
                push    de
                call    text_begin
                ld      (ix+W_MODE),1
                ld      d,(ix+W_J)
                call    put_reading
                pop     de
                call    text_end
                ld      a,(ix+W_I)
                push    af
                call    call_forget
                pop     af
                ret

; ---------------------------------------------------------------- typing

; The character BC in front of the cursor.
insert:         push    bc
                ld      a,(ix+T_N)
                sub     (ix+T_CURSOR)
                jr      z,insert1
                add     a,a
                ld      c,a
                ld      b,0
                ld      a,(ix+T_N)
                call    text_at
                dec     hl
                ld      d,h
                ld      e,l
                inc     de
                inc     de
                lddr
insert1:        ld      a,(ix+T_CURSOR)
                call    text_at
                pop     bc
                ld      (hl),b
                inc     hl
                ld      (hl),c
                inc     (ix+T_N)
                inc     (ix+T_CURSOR)
                ret

; The character at the cursor goes. B characters in front of it go.
delete_before:  dec     (ix+T_CURSOR)
                push    bc
                call    delete
                pop     bc
                djnz    delete_before
                ret
delete:         dec     (ix+T_N)
                ld      a,(ix+T_N)
                sub     (ix+T_CURSOR)
                ret     z
                add     a,a
                ld      c,a
                ld      b,0
                ld      a,(ix+T_CURSOR)
                call    text_at
                ld      d,h
                ld      e,l
                inc     hl
                inc     hl
                ldir
                ret

; Type the character A: from $20 to $7E, or a kana of half width. The letters in front of it can become kana together with it.
; A = how many characters in front of the cursor are new, Z: only the key itself
type_key:       cp      $A1
                jr      c,type_ascii
                call    half_kana_of
                push    bc
                call    end_n
                pop     bc
                jr      nz,type_plain
                call    type_plain
                ld      a,2
                or      a
                ret
type_plain:     ld      (ix+T_RUN),0
type_plain1:    call    insert
                ld      a,1
                cp      a
                ret

type_ascii:     ld      e,a             ; E = the key, a letter as a small one
                cp      'A'
                jr      c,type_ascii1
                cp      'Z' + 1
                jr      nc,type_ascii1
                add     a,32
                ld      e,a
                jr      type_letter
type_ascii1:    cp      'a'
                jp      c,type_sign
                cp      'z' + 1
                jp      nc,type_sign
                ld      a,e
                jr      type_letter1
type_letter:    sub     32              ; a capital stays one as long as it is a letter
type_letter1:   push    de
                call    ascii_of
                call    insert
                pop     de
                inc     (ix+T_RUN)
                ld      a,(ix+T_RUN)
                dec     a
                ld      c,a             ; so many letters are in front of it
                ld      a,e
                cp      'x'
                jr      z,type_x
                cp      'n'
                jr      z,type_n
                call    type_vowel
                jp      nc,type_syllable
type_no:        ld      a,1             ; it stays a letter
                cp      a
                ret

type_x:         ld      hl,SIGN_LONG
                jr      type_nx
type_n:         ld      hl,0
type_nx:        ld      a,c
                or      a
                jr      nz,type_nx1
                ld      a,l             ; no letter in front: x is the long mark, n waits
                or      a
                jr      z,type_no
                ld      b,1
                jr      type_new
type_nx1:       dec     a
                jr      nz,type_no
                push    hl
                call    type_after_n
                pop     hl
                jr      nz,type_no
                ld      b,2             ; nn, or n and the long mark
                ld      h,KANA_N
                jr      type_new2

; Z when the character before the last one is an n
type_after_n:   ld      a,(ix+T_CURSOR)
                sub     2
type_is_n:      call    text_at
                ld      a,(hl)
                cp      $82
                ret     nz
                inc     hl
                ld      a,(hl)
                cp      $8E             ; n
                ret     z
                cp      $6D             ; N
                ret

; B characters in front of the cursor become the codes H and L (0: none) -> A = how many codes, NZ
type_new2:      push    hl
                call    delete_before
                pop     hl
                push    hl
                ld      a,h
                call    type_code
                pop     hl
                ld      a,l
                neg                     ; carry: there is a second one
                push    af
                ld      a,l
                call    nz,type_code
                ld      (ix+T_RUN),0
                pop     af
                ld      a,1
                adc     a,0             ; so many new ones, NZ
                ret
type_new:       ld      a,l
                push    af
                push    bc
                call    delete_before
                pop     bc
                pop     af
                call    type_code
                ld      (ix+T_RUN),0
                ld      a,1
                dec     b
                ret
type_code:      call    char_of
                push    bc
                call    insert
                pop     bc
                ret

; E = a letter -> A = 0 to 4 for a, i, u, e, o; carry: no vowel
type_vowel:     ld      hl,type_vowels
                ld      b,5
type_vowel1:    ld      a,(hl)
                inc     hl
                cp      e
                jr      z,type_vowel2
                djnz    type_vowel1
                scf
                ret
type_vowel2:    ld      a,5
                sub     b
                ret
type_vowels:    db      "aiueo"

; An n in front of the cursor that no letter follows: it is a kana -> Z. Keeps DE.
end_n:          ld      a,(ix+T_RUN)
                dec     a
                ret     nz
                ld      a,(ix+T_CURSOR)
                dec     a
                call    type_is_n
                ret     nz
                push    de
                ld      b,1
                ld      l,KANA_N
                call    type_new
                pop     de
                cp      a
                ret

; A sign or a digit, E
type_sign:      call    end_n
                jr      nz,type_sign2
                ld      a,e
                cp      39              ; an apostrophe only ends the n
                ld      a,1
                jr      z,type_sign1
                call    type_sign3
                ld      a,2
type_sign1:     or      a
                ret
type_sign2:     ld      a,(ix+T_RUN)
                or      a
                jr      z,type_sign3
                ld      a,e             ; behind letters that are no kana it is one of them
                inc     (ix+T_RUN)
                call    ascii_of
                jp      type_plain1
type_sign3:     ld      hl,kana_signs
                ld      b,(kana_signs_end - kana_signs) / 2
type_sign4:     ld      a,(hl)
                inc     hl
                cp      e
                jr      z,type_sign5
                inc     hl
                djnz    type_sign4
                ld      a,e
                call    ascii_of
                jp      type_plain
type_sign5:     ld      a,(hl)
                call    char_of
                jp      type_plain

kana_signs:     db      '.',$C2,',',$C1,'/',$C5,'[',$F5,']',$F6,'<',$C3,'>',$C4
kana_signs_end:

; The vowel A behind C letters: a syllable?
type_syllable:  ld      (ix+W_LEN),a
                ld      a,c
                cp      5
                jp      nc,type_syl_no
                ld      (ix+W_STATE),c
; the letters to W_LETTERS, small ones, and two zeros
                ld      a,(ix+T_CURSOR)
                dec     a
                sub     c
                call    text_at
                ex      de,hl
                ld      a,W_LETTERS
                call    area
                ld      b,c
                inc     b
                jr      type_syl2
type_syl1:      ld      a,(de)
                inc     de
                cp      $82             ; a sign is no letter
                ld      a,(de)
                inc     de
                jp      nz,type_syl_no
                cp      $81
                jr      nc,type_syl3
                add     a,$81 - $60     ; a capital
type_syl3:      sub     $81 - 'a'
                ld      (hl),a
                inc     hl
type_syl2:      djnz    type_syl1
                ld      (hl),b
                inc     hl
                ld      (hl),b
; the kana in front of it
                ld      a,W_LETTERS
                call    area
                ld      c,b             ; so many
                ld      a,(hl)
                cp      'n'
                jr      nz,type_syl5
                inc     hl
                ld      a,(hl)
                or      a
                jr      z,type_syl4
                cp      'y'
                jr      z,type_syl4
                ld      (ix+W_KANA),KANA_N
                inc     c
                jr      type_syl5
type_syl4:      dec     hl
type_syl5:      ld      b,2             ; the same letter twice: small tsu, at most two of them
type_syl6:      ld      a,(hl)
                or      a
                jr      z,type_syl7
                inc     hl
                cp      (hl)
                dec     hl
                jr      nz,type_syl7
                inc     hl
                push    hl
                ld      a,W_KANA
                add     a,c
                call    area
                ld      (hl),KANA_TSU
                pop     hl
                inc     c
                djnz    type_syl6
type_syl7:      ld      (ix+W_KANAS),c
                ld      e,(hl)          ; what is left: none, one or two letters
                inc     hl
                ld      d,(hl)
                ld      a,e
                or      a
                jr      z,type_syl8
                ld      a,d
                or      a
                jr      z,type_syl8
                inc     hl
                ld      a,(hl)
                or      a
                jr      nz,type_syl_no
; its row in the table
type_syl8:      ld      hl,syllables
type_syl9:      ld      a,(hl)
                inc     hl
                inc     a
                jr      z,type_syl_no
                dec     a
                cp      e
                ld      a,(hl)
                inc     hl
                jr      nz,type_syl10
                cp      d
                jr      z,type_syl12
type_syl10:     ld      b,5             ; the next row
type_syl11:     bit     7,(hl)
                inc     hl
                jr      z,type_syl11
                djnz    type_syl11
                jr      type_syl9
type_syl12:     ld      b,(ix+W_LEN)
                inc     b
                jr      type_syl14
type_syl13:     bit     7,(hl)
                inc     hl
                jr      z,type_syl13
type_syl14:     djnz    type_syl13
                ld      a,(hl)
                cp      $80
                jr      z,type_syl_no   ; none with this vowel
; the kana in place of the letters
                push    hl
                ld      b,(ix+W_STATE)
                inc     b
                call    delete_before
                ld      b,(ix+W_KANAS)
                inc     b
                ld      a,W_KANA
                call    area
                jr      type_syl16
type_syl15:     ld      a,(hl)
                inc     hl
                push    hl
                push    bc
                call    type_code
                pop     bc
                pop     hl
type_syl16:     djnz    type_syl15
                pop     hl
type_syl17:     ld      a,(hl)
                and     $7F
                push    hl
                call    type_code
                pop     hl
                inc     (ix+W_KANAS)
                bit     7,(hl)
                inc     hl
                jr      z,type_syl17
                ld      (ix+T_RUN),0
                ld      a,(ix+W_STATE)  ; a vowel alone changes nothing in front of it
                or      a
                ld      a,(ix+W_KANAS)
                ret
type_syl_no:    ld      a,1
                cp      a
                ret

syllables:
                db      0,0,130,132,134,136,138
                db      'b',0,176,179,182,185,188
                db      'b','y',51,195,51,131,51,197,51,135,51,199
                db      'c','h',33,195,161,33,197,33,135,33,199
                db      'c','y',33,195,33,131,33,197,33,135,33,199
                db      'd',0,160,162,165,167,169
                db      'd','h',39,195,39,131,39,197,39,135,39,199
                db      'd','y',34,195,34,131,34,197,34,135,34,199
                db      'f',0,53,129,53,131,181,53,135,53,137
                db      'f','y',53,195,53,131,53,197,53,135,53,199
                db      'g',0,140,142,144,146,148
                db      'g','w',16,129,16,131,144,16,135,16,137
                db      'g','y',14,195,14,131,14,197,14,135,14,199
                db      'h',0,175,178,181,184,187
                db      'h','y',50,195,50,131,50,197,50,135,50,199
                db      'j',0,24,195,152,24,197,24,135,24,199
                db      'j','y',24,195,24,131,24,197,24,135,24,199
                db      'k',0,139,141,143,145,147
                db      'k','w',15,129,15,131,143,15,135,15,137
                db      'k','y',13,195,13,131,13,197,13,135,13,199
                db      'l',0,129,131,133,135,137
                db      'l','k',139,128,128,145,128
                db      'l','t',128,128,163,128,128
                db      'l','y',195,131,197,135,199
                db      'm',0,190,191,192,193,194
                db      'm','y',63,195,63,131,63,197,63,135,63,199
                db      'n',0,170,171,172,173,174
                db      'n','y',43,195,43,131,43,197,43,135,43,199
                db      'p',0,177,180,183,186,189
                db      'p','y',52,195,52,131,52,197,52,135,52,199
                db      'q','y',15,195,15,131,15,197,15,135,15,199
                db      'r',0,201,202,203,204,205
                db      'r','y',74,195,74,131,74,197,74,135,74,199
                db      's',0,149,151,153,155,157
                db      's','h',23,195,151,23,197,23,135,23,199
                db      's','y',23,195,23,131,23,197,23,135,23,199
                db      't',0,159,161,164,166,168
                db      't','h',38,195,38,131,38,197,38,135,38,199
                db      't','s',128,128,164,128,128
                db      't','y',33,195,33,131,33,197,33,135,33,199
                db      'v',0,84,129,84,131,212,84,135,84,137
                db      'w',0,207,6,131,134,6,135,210
                db      'y',0,196,132,198,4,135,200
                db      'z',0,150,152,154,156,158
                db      'z','y',24,195,24,131,24,197,24,135,24,199
                db      $FF

; ---------------------------------------------------------------- how programs find it

EXTBIO:         equ     $FFCA           ; the extended BIOS, and the two hooks behind it
HOKVLD:         equ     $FB20           ; bit 0: they can be called
EXPTBL:         equ     $FCC1
SLTWRK:         equ     $FD09           ; 8 bytes for each slot: here the hook as it was, or zeros when nobody had it
WRSLT:          equ     $0014
DEVICE:         equ     16              ; kanji dictionaries
ABILITIES:      equ     $F0             ; 0 bits: the terminal calls, the dictionary calls, adding words

; The BIOS starts this ROM.
init:           ld      a,1             ; other parts than the first in page 2, so the BIOS does not take that for another ROM
                ld      ($7000),a
                ld      ($7800),a
                ld      hl,HOKVLD
                bit     0,(hl)
                set     0,(hl)
                jr      nz,init1
                ld      hl,EXTBIO
                ld      de,EXTBIO + 1
                ld      bc,3 * 5 - 1
                ld      (hl),$C9
                ldir
init1:          call    records
                jr      z,init2
                call    no_records
                call    set_mark
init2:          call    own_slot
                push    af
                call    own_work
                ex      de,hl
                ld      hl,EXTBIO
                di
                ld      a,(hl)
                cp      $C9
                jr      z,init3         ; nobody is there: nothing to keep
                push    hl
                ld      bc,5
                ldir
                pop     hl
init3:          pop     bc
                ld      (hl),$F7        ; RST $30: a call to the slot and address behind it
                inc     hl
                ld      (hl),b
                inc     hl
                ld      (hl),low (extbio)
                inc     hl
                ld      (hl),high (extbio)
                inc     hl
                ld      (hl),$C9
                ei
                ret

; EXTBIO: D = 16, E = 0: four bytes at HL in slot B. Then the one that was there before.
extbio:         push    hl              ; (becomes the address of that one)
                push    af
                push    bc
                push    de
                ld      a,d
                xor     DEVICE
                or      e
                jr      nz,extbio2
                push    hl
                call    own_slot
                pop     hl
                ld      c,a
                ld      e,ABILITIES
                call    extbio_put
                ld      e,c
                call    extbio_put
                ld      e,low (entry)
                call    extbio_put
                ld      e,high (entry)
                call    extbio_put
extbio2:        push    hl
                call    own_slot
                call    own_work
                ld      a,(hl)
                or      a
                jr      nz,extbio3
                ld      hl,extbio_ret   ; there was none
extbio3:        ex      de,hl
                ld      hl,8
                add     hl,sp
                ld      (hl),e
                inc     hl
                ld      (hl),d
                pop     hl
                pop     de
                pop     bc
                pop     af
extbio_ret:     ret
extbio_put:     ld      a,b
                push    bc
                call    WRSLT
                pop     bc
                inc     hl
                ret

; A = the slot of this ROM. Changes HL and F.
own_slot:       push    bc
                in      a,($A8)
                rrca
                rrca
                and     3
                ld      c,a
                ld      b,0
                ld      hl,EXPTBL
                add     hl,bc
                ld      a,(hl)
                and     $80
                or      c
                jp      p,own_slot1
                ld      c,a
                ld      a,l             ; SLTTBL, four further
                add     a,4
                ld      l,a
                ld      a,(hl)
                and     $0C
                or      c
own_slot1:      pop     bc
                ret
; A = a slot -> HL = its 8 bytes in SLTWRK. Changes AF.
own_work:       ld      l,a
                and     $0C
                add     a,a
                ld      h,a
                ld      a,l
                and     3
                rrca
                rrca
                rrca
                or      h
                add     a,low (SLTWRK)
                ld      l,a
                ld      h,high (SLTWRK)
                ret

KANA_N:         equ     83
KANA_TSU:       equ     35
SIGN_LONG:      equ     85

                ds      $6000 - $,$FF
