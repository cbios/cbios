; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
;
; CLEAN-ROOM: measured black-box on the Philips VG-8020, the NMS 8250 and the Sony HB-F700P: what each key types
; (zerobas, evidence/keystates_probe.out and accentkey_probe.out).
;
; GRAPH and CODE on an international keyboard, and capitals above $80.

; For the characters $FE down to $80 and $1F down to $01, the key that types each: its number, 8 * row + bit, and
; + 48 for SHIFT, + 96 for CODE (else it is GRAPH). Each character is on one key only.
scode_tbl_char:
                db      $46,$32,$33,$07,$48,$5D,$5F,$41 ;FE-F7
                db      $44,$36,$06,$12,$13,$0B,$3B,$04 ;F6-EF
                db      $6A,$6D,$08,$60,$9E,$6B,$9D,$68 ;EE-E7
                db      $82,$71,$A1,$B5,$98,$67,$66,$4E ;E6-DF
                db      $50,$20,$1E,$25,$6E,$62,$90,$55 ;DE-D7
                db      $4D,$5B,$4B,$53,$28,$58,$5C,$2C ;D6-CF
                db      $4A,$1A,$26,$56,$4F,$51,$21,$19 ;CE-C7
                db      $1F,$5A,$16,$54,$24,$49,$2A,$63 ;C6-BF
                db      $93,$05,$18,$11,$03,$70,$A0,$6F ;BE-B7
                db      $9F,$81,$B1,$80,$B0,$7D,$AD,$43 ;B6-AF
                db      $42,$91,$01,$02,$5E,$57,$A4,$74 ;AE-A7
                db      $73,$B3,$83,$85,$84,$7E,$8E,$61 ;A6-9F
                db      $92,$95,$94,$64,$AC,$AB,$65,$77 ;9E-97
                db      $89,$8B,$7B,$87,$AF,$7F,$BA,$A2 ;96-8F
                db      $A6,$78,$7A,$79,$8D,$88,$8C,$69 ;8E-87
                db      $72,$8F,$76,$86,$8A,$7C,$99,$3A ;86-1F
                db      $0C,$14,$2D,$23,$2B,$2E,$27,$0A ;1E-17
                db      $3C,$1C,$1B,$1D,$29,$17,$4C,$2F ;16-0F
                db      $3E,$0E,$52,$22,$30,$00,$39,$09 ;0E-07
                db      $0F,$10,$3F,$40,$3D,$0D         ;06-01

; The small letters above $80 that have a capital, and those capitals.
scode_tbl_small:
                db      $81,$82,$84,$86,$87,$91,$94,$A4,$B1,$B3,$B5,$B7,$B9
scode_tbl_capital:
                db      $9A,$90,$8E,$8F,$80,$92,$99,$A5,$B0,$B2,$B4,$B6,$B8

; vim:ts=8:expandtab:filetype=z8a:syntax=z8a:
