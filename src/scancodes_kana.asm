; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
;
; CLEAN-ROOM: measured black-box on the National CF-3300 and the Panasonic FS-A1WSX, FS-A1FX and FS-A1GT: what each key
; types (zerobas, evidence/kanakey_probe.out).
;
; KANA on a Japanese keyboard, rows 0-5.

; KANAMD 0: the kana in the order of the syllabary. Then the 15 that change with SHIFT, and what they become.
scode_tbl_kana:
                db      $E9,$91,$92,$93,$94,$95,$E5,$E6,$E7,$E8,$F7,$F8,$F9,$FA,$FB,$F3
                db      $DE,$DF,$F6,$FC,$86,$FD,$9B,$E4,$E2,$9D,$98,$9E,$9F,$EF,$EC,$F0
                db      $F1,$F2,$F5,$F4,$ED,$EE,$96,$99,$9C,$9A,$EB,$E3,$97,$E1,$EA,$E0
                db      $91,$92,$93,$94,$95,$FB,$DE,$DF,$F6,$FC,$86,$FD,$E2,$F5,$F4
                db      $87,$88,$89,$8A,$8B,$A2,$B0,$A3,$8E,$A4,$A1,$A5,$8F,$8D,$8C

; KANAMD not 0: the order of the Japanese standard. Then the 15 that change with SHIFT, and what they become.
scode_tbl_kana_jis:
                db      $FC,$E7,$EC,$91,$93,$94,$95,$F4,$F5,$F6,$EE,$ED,$B0,$DE,$DF,$FA
                db      $99,$F1,$E8,$F9,$F2,$FB,$E1,$9A,$9F,$9C,$92,$EA,$97,$98,$E6,$EF
                db      $E9,$F8,$F3,$F0,$F7,$9E,$E0,$9D,$E4,$96,$E5,$EB,$E3,$9B,$FD,$E2
                db      $FC,$91,$93,$94,$95,$F4,$F5,$F6,$DF,$F1,$E8,$F9,$F2,$92,$E2
                db      $86,$87,$89,$8A,$8B,$8C,$8D,$8E,$A2,$A3,$A4,$A1,$A5,$88,$8F

; vim:ts=8:expandtab:filetype=z8a:syntax=z8a:
