; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; fileitem.asm -- the items of INPUT # and LINE INPUT #; in the low region, for room.
; CLEAN-ROOM: our own code; the behaviour is measured on the reference machines from the outside.
; Basis: basic/PROVENANCE.md.

; --- file_item: an item of INPUT # or LINE INPUT # into BUF, a 0 behind it, whatever the device -----------------
; in: C = 0 a line, `,` a string, ` ` a number: what ends the item besides a CR (and the LF behind it).
; A zero byte is no data, but a file that ends behind one still gives an item, an empty one. Item 255 bytes long: the rest is the next
; item. The file at its end and nothing read but blanks: Input past end.
; A string and a number: leading blanks are shed, behind the first LF nothing is shed any more. A string sheds an LF anywhere. A number keeps
; it, and VAL's rules are for it: `12<LF>3` is 123, `&H1F<LF>A` is 31 (probes/basic/answers/inputlf.bas). A `"` as a string's
; first byte opens a quoted one, inside which every byte is data, CR and LF too, until the closing `"`; after it come the blanks and ONE
; comma, or ONE CR with its LF. Any other byte (`"AB"CD`) belongs to the next item. A number ends at a blank too, then what may follow
; it goes, as behind a quote. A CR behind an LF ends nothing: it goes with the LF.
; A line keeps a lone LF (`A<LF>B` is 3 characters), and the CR behind one.
; Evidence: evidence/inplf_probe.out, evidence/inputbuf_probe.out, evidence/AE_casnum.out, evidence/inpquote_cas_run.out, evidence/inpquote_run.out,
; evidence/inplf_grid2.out, evidence/tapecells_probe.out.
file_item:
                ld      hl,BUF
                call    fit_first
                ld      (hl),0
                ret     nc
                jp      gp_past_eof
fit_first:
                inc     c
                dec     c
                jr      z,fit_body
fit_skip:
                call    ni_take
                ret     c
                cp      ' '
                jr      z,fit_skip
                cp      '"'
                jr      nz,fit_got
                bit     2,c                 ; `,` has it, ` ` has not
                jr      z,fit_data
fit_quoted:
                call    ni_take
                jr      c,fit_ok            ; an unclosed quote: to the end, line ends included
                cp      '"'
                jr      z,fit_tail
                call    fit_put
                jr      nz,fit_quoted
                ret
fit_lf:
                bit     2,c                 ; `,` has it, 0 and ` ` have not
                jr      nz,flf_behind
                call    fit_put             ; a line and a number keep it
                ret     z
flf_behind:
                call    ni_take
                jr      c,fit_ok
                cp      $0D
                jr      nz,fit_got
                inc     c
                dec     c
                jr      z,fit_data
fit_more:
                call    ni_take
                jr      nc,fit_got
                jr      fit_ok
fit_body:
                call    ni_take
                ret     c
fit_got:
                cp      $0D
                jr      z,fit_cr
                cp      $0A
                jr      z,fit_lf
                inc     c
                dec     c
                jr      z,fit_data
                cp      ','
                ret     z                   ; (CF clear)
                cp      c
                jr      z,fit_tail
fit_data:
                call    fit_put
                jr      nz,fit_more
                ret
fit_put:                                    ; A into the item; Z, CF clear: it is full
                or      a
                jr      z,fpt_room
                ld      (hl),a
                inc     hl
fpt_room:
                ld      a,l
                cp      low (BUF+STRMAX)
                ret
fit_tail:
                call    ni_take
                jr      c,fit_ok
                cp      ' '
                jr      z,fit_tail
                cp      ','
                ret     z                   ; the comma goes with the item
                cp      $0D
                jr      nz,fit_back         ; the next item's byte
fit_cr:
                call    ni_take
                jr      c,fit_ok
                cp      $0A
                ret     z                   ; the CR's LF too
fit_back:
                push    hl
                call    file_unget
                pop     hl
fit_ok:
                or      a
                ret

; file_unget -- A = the byte read last from the file in use: it is read again. A disk's: H.BAKU with C = the byte, HL = the block.
; BAKU returns 8 bytes past its return address, where BASIC's code for other devices is; the 8 NOPs make the claimed and the
; unclaimed return the same. The NMS 1200's handler drops the return word and jumps to MS-BASIC's own address past its BAKU
; call, $6E41 (evidence/AE_nmscalbas_ref.out): main pins a `jp din_bk` there.
; Evidence: docs/archive/disk/disk-basic-hooks.md, "How a channel handler returns"; evidence/AE_bakuexit_ref.out.
file_unget:
                ld      c,a
                ld      hl,(PTRFIL)
                call    blk_dev
                cp      3
                ld      a,c
                jp      z,cas_hold
                ld      a,18
                call    blk_ext
                jp      c,ext_call
                call    H_BAKU
                ds      8, $00
din_bk:
                ei
                ret
