; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
;
; CLEAN-ROOM: measured black-box on the Philips VG-8020, the NMS 8250 and the Sony HB-F700P: what each key types
; (zerobas, evidence/keystates_probe.out and accentkey_probe.out).
;
; The letters with an accent on an international keyboard.

; For each letter that takes an accent, what it becomes after the accent key alone, with SHIFT, with CODE, and with both.
scode_tbl_accent:
                db      "a",$85,$A0,$83,$84
                db      "e",$8A,$82,$88,$89
                db      "i",$8D,$A1,$8C,$8B
                db      "o",$95,$A2,$93,$94
                db      "u",$97,$A3,$96,$81
                db      "yyyy",$98
scode_tbl_accent_end:

; vim:ts=8:expandtab:filetype=z8a:syntax=z8a:
