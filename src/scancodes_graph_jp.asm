; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
;
; CLEAN-ROOM: measured black-box on the National CF-3300 and the Panasonic FS-A1WSX, FS-A1FX and FS-A1GT: what each key
; types (zerobas, evidence/kanakey_probe.out).
;
; GRAPH on a Japanese keyboard, rows 0-5. 0 is no character, $01-$1F go behind a byte $01, as + $40.
scode_tbl_graph:
                db      $0F,$07,$01,$02,$03,$04,$05,$06,$0D,$0E,$17,$00,$09,$00,$84,$82
                db      $81,$85,$1F,$1D,$80,$83,$00,$1B,$1A,$14,$18,$15,$13,$0A,$16,$00
                db      $00,$1E,$0B,$00,$00,$10,$00,$12,$0C,$19,$00,$11,$00,$1C,$08,$00

; vim:ts=8:expandtab:filetype=z8a:syntax=z8a:
