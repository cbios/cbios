; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; biosfnk.asm -- BIOS entry points whose bodies replace C-BIOS's stubs or skeletons.
; Included from float-arith.asm into the page-0 pad in front of the fixed $3283
; pin, so everything here is main page 0 and must fit that pad. Real code here:
; calbas (CALBAS), bios_outdlp and its odl_* helpers (OUTDLP), iscntc
; (ISCNTC / CKCNTC), st_start (STRTMS's body) and the nsx_* loop of NSETCX,
; isflio (ISFLIO). The comment blocks for BREAKX,
; PNTINI, SCANL / SCANR, PUTQ, PINLIN / INLIN / QINLIN, CLRSPR, MAPXYC, SCALXY and
; NSETCX record what each entry must do; their code is not in this file (C-BIOS
; supplies most of those bodies, cbios/src).
; Clean-room: own code; the published entry names and work-area cells.

; CALBAS ($0159): call the BASIC interpreter at IX from any slot. As the VG-8020,
; measured with IX = WRTVRM: HL / DE / BC / A come back, IY 0 -- an inter-slot call
; into the main ROM's slot (EXPTBL's byte, slot 0 here). IYH := that byte, then CALSLT.
; Evidence: evidence/biossweep_b5.out, evidence/biossweep_fnk.out, evidence/calbas_run.out,
;   evidence/fnksb_probe.py@75c35e018.
calbas:
                ld      iy,(EXPTBL - 1)     ; IYH = EXPTBL[0]: the main ROM's slot
                jp      CALSLT

; OUTDLP ($014D): A to the printer, as measured on the VG-8020 with openMSX's
; printer logger. A TAB pads with spaces to the next multiple of 8 of LPTPOS (0
; after a CR). LPRINT, LLIST and a file on LPT: print through here (pchar). LPTPOS:
; CR -> 0, any other control code leaves it, else +1, and 0 again after 255. A failing LPTOUT is BASIC's
; Device I/O error, as the VG-8020's.
; An MSX printer ($F417, NTMSXP, is 0) gets every byte as it is. For any other one the byte goes through CNVCHR first, as on the originals: a
; graphic character's $01 is held in GRPHED ($FCA6; A 1, F $42 then), and the code after it goes out as one space. The spaces of a TAB go
; the same way. F is LPTOUT's on the byte sent, as on entry after a TAB.
; With $F418 (RAWPRT) set every byte goes as it is, a TAB too, and only a CR changes LPTPOS. Evidence: probes/basic/answers/rawprt.out.
; On a Japanese machine such a printer gets katakana for hiragana, and a space for $80-$85 (outdlp_kana).
; Evidence: evidence/OUTDLPHOLD_run1.out, evidence/outdlp_probe.py, probes/basic/answers/printerheader.out.
bios_outdlp:
                push    hl
                push    af                  ; A / F as on entry (a TAB returns them)
                ld      a,(RAWPRT)
                or      a
                jr      nz,odl_msx
                pop     af
                push    af
                cp      9
                jr      z,odl_tab
                ld      a,(NTMSXP)
                or      a
                jr      z,odl_msx
                pop     af
    IF LOCALE_CHSET = LOCAL_CHSET_JP
                call    outdlp_kana
    ENDIF
                call    CNVCHR
                jr      nc,odl_ret          ; the $01 is held
                jr      z,odl_send
                ld      a,' '
odl_send:
                call    odl_put
odl_ret:
                pop     hl
                ret
odl_msx:
                pop     af
                jr      odl_send
; odl_put: A to the printer, LPTPOS moved (CR -> 0, another control code: kept, else +1; 255 goes on with 0, as on the originals).
; Out: A as sent, F LPTOUT's. HL is changed.
odl_put:
                call    LPTOUT
                jr      c,odl_fail
                push    af
                ld      hl,LPTPOS
                cp      13
                jr      nz,odl_count
                ld      (hl),0
odl_count:
                cp      ' '                 ; a control code takes no place, as on the originals
                jr      c,odl_done
                ld      a,(RAWPRT)
                or      a
                jr      nz,odl_done
                inc     (hl)
odl_done:
                pop     af
                ret
odl_fail:
                ; the VG-8020 says `Device I/O error`, raised through BASIC like its
                ; other errors
                jp      err_device
odl_tab:                                    ; (stack: the entry AF, HL)
odl_tlp:
                ld      a,' '
                call    bios_outdlp
                ld      a,(LPTPOS)
                and     7
                jr      nz,odl_tlp
                pop     af                  ; A 9, F as on entry
                pop     hl
                ret

; BREAKX ($00B7): C-BIOS's body reads CTRL+STOP. On the VG-8020 a press BREAKX has
; seen does not also reach the interrupt's latch (measured: after LPTOUT's CTRL-STOP
; abort INTFLG reads 0, and still 0 ten frames later with the key down; only the
; auto-repeat latches it later). C-BIOS latches INTFLG only for a key the scan sees
; as newly down against OLDKEY (or a repeat), so marking STOP down in OLDKEY consumes
; the press the same way. CF / A as C-BIOS's body leaves them.


; ISCNTC ($00BA) and CKCNTC ($00BD). BASROM not 0, a program from a cartridge: A = BASROM, INTFLG as it is. INTFLG 0: A = 0. Otherwise
; the pause and the break, isc_slow in page 1 (basic/input.asm). BC, DE, HL kept. After a break CONT goes on at ISCNTC's HL;
; CKCNTC (ckcntc, basic/str-engine.asm) gives 0 there: Can't CONTINUE.
; Evidence: evidence/BL_lptintflg.out, evidence/iscntc_probe.py, evidence/brkcont_probe.out.
iscntc:
                ld      a,(BASROM)
                or      a
                ret     nz                  ; a protected ROM BASIC: A = BASROM
                ei                          ; interrupts on after, and with nothing pending
                ld      a,(INTFLG)          ;   A = 0, F $54 (an AND's), as the VG-8020
                and     a                   ;   (docs/bios/ISCNTC.md R-IS-AF / R-IS-EI)
                ret     z                   ; nothing pending: A = 0
                jp      isc_slow

; PUTQ ($00F9) -- A = the queue (0..2), E = the byte. The VG-8020's steps PUT first,
; then writes (three bytes land at VOICAQ+1..3, PUT 3), as its rings are read;
; C-BIOS's writes at PUT and then steps it. A full queue: Z, nothing written, B / C
; the old / new PUT, HL the entry + 3. Stored: HL = the descriptor, BC = the new PUT,
; A = the buffer's low byte, Z / C clear, DE kept -- as the VG-8020.

; BEEP also ends with GICINI's reset as the VG-8020's does -- R7 $B8, the volumes 0,
; the queues and MUSICF / PLYCNT -- and returns A 0, F $44, BC 0, E 7, D and HL kept
; (docs/bios/BEEP.md R-BP-PSG / R-BP-REGS).

BIOS_SETC       equ     $0120
BIOS_UPC        equ     $0102
BIOS_DOWNC      equ     $0108
nsx_px:
                ld      a,(SCRMOD)
                cp      2
                jp      nz,BIOS_SETC
                ld      a,(CMASK)
                ld      c,a                 ; C: the pixel, B: the mask so far
                ld      b,a
nsx_lp:
                bit     0,c
                jr      nz,nsx_go           ; the byte's last pixel
                ld      a,h
                or      a
                jr      nz,nsx_more
                ld      a,l
                dec     a
                jr      z,nsx_go            ; the run's last pixel
nsx_more:
                srl     c
                ld      a,b
                or      c
                ld      b,a
                dec     hl
                jr      nsx_lp
nsx_go:
                ld      a,b
                inc     a
                jr      z,nsx_full          ; all 8 pixels
                dec     a
                ld      (CMASK),a
                call    BIOS_SETC           ; BC / DE / HL kept
nsx_end:
                ld      a,c
                ld      (CMASK),a           ; on the run's last pixel in this byte
                ret
nsx_full:
                push    hl
                ld      hl,(CLOC)
                xor     a
                call    WRTVRM              ; the pattern byte: $00
                ld      a,h
                xor     $20
                ld      h,a
                ld      a,(ATRBYT)
                call    WRTVRM              ; the colour byte: ATRBYT, whole
                pop     hl
                jr      nsx_end

; isflio -- ISFLIO ($014A): calls the hook H.ISFL first, with the caller's registers
; (docs/bios/ISFLIO.md); then, as the VG-8020, returns A = PTRFIL ($F864)'s two bytes
; ORed -- non-zero exactly when a file is the I/O target -- with that OR's flags,
; BC / DE / HL kept (docs/bios/ISFLIO.md R-IF-A / R-IF-F / R-IF-KEEP). C-BIOS's
; looked at the low byte only, so a file whose FCB sits at $xx00 read as "no file".
; Page 0: a caller's page 1 may be RAM.
isflio:
                call    H_ISFL              ; the published hook (a RET by default)
                push    hl
                ld      hl,(PTRFIL)
                ld      a,h
                or      l
                pop     hl
                ret

; bios_clrspr -- CLRSPR ($0069), as the VG-8020 (docs/bios/CLRSPR.md): VDP R#1 :=
; RG1SAV; the sprite pattern table (2 KB from PATBAS) := 0 first, then the 32
; attribute entries from ATRBAS -- Y $D1 in every SCRMOD (SCREEN 0 too), X not
; written, pattern k (4 x k with 16 x 16 sprites), colour FORCLR as it is. On return
; A = E = FORCLR, D kept, BC = $0020 / $0080, HL = ATRBAS + $80, F as the loop's last
; GSPSIZ / `inc c` leaves it, interrupts on. Page 0.

; bios_mapxyc -- MAPXYC ($0111), as the VG-8020 (docs/bios/MAPXYC.md), X in C and Y
; in E (B and D play no part):
;   SCRMOD 2: CLOC := GRPCGP + (Y AND $F8) x 32 + (X AND $F8) + (Y AND 7), CMASK := $80 >> (X AND 7),
;     A := the offset's low byte, D := X;
;   any other SCRMOD: CLOC := MLTCGP + ((Y >> 3) AND 7) x 256 + ((X >> 1) AND 31) x 8 + (Y AND 7),
;     CMASK := $F0 / $0F for an even / odd X, A := (Y >> 3) AND 7.
; F: S / Z / P/V from A, then `add hl,de` adds the base -- H the carry out of bit 11, C out of bit
; 15, bits 5 / 3 from CLOC's high byte, N clear -- exactly the reference's. HL := CLOC, BC kept, DE
; kept (but D), the interrupt state kept. Page 0.

; bios_scalxy -- SCALXY ($010E), as the VG-8020 (docs/bios/SCALXY.md): BC (X) and DE
; (Y) clipped as signed 16-bit numbers to 0..255 / 0..191, then, with SCRMOD other
; than 2, both divided by 4. The carry set and A $80 when neither was clipped, clear
; and $00 when either was; the other flags: SCREEN 2 Z alone; otherwise Z and P/V
; from the new E, the rest clear. A / F are built in HL and popped, which also
; restores HL; IX, IY and the interrupt state are kept. Page 0.

; bios_nsetcx -- NSETCX ($0123), as the VG-8020 (docs/bios/NSETCX.md): outside
; SCREEN 2 the count is L alone, L = 0 giving 256 (HL $0102 sets 2); in SCREEN 2
; HL = 0 still takes the byte at CLOC through SETC's steps with no bit -- SETC with
; CMASK 0 (the colour into the background nibble when the pattern byte is $FF, else
; the foreground, unless ATRBYT is one already there), CLOC / CMASK kept, interrupts
; on after. Every other case is C-BIOS's own body (CBIOS_NSETCX, from C-BIOS's symbol
; table: basic/cbios-abi.inc), whose per-pixel `call setc` is nsx_px (above). Page 0.
