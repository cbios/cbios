; C-BIOS main ROM
;
; Copyright (c) 2002-2005 BouKiCHi.  All rights reserved.
; Copyright (c) 2003 Reikan.  All rights reserved.
; Copyright (c) 2004-2005 Maarten ter Huurne.  All rights reserved.
; Copyright (c) 2004-2009 Albert Beevendorp.  All rights reserved.
; Copyright (c) 2004 Manuel Bilderbeek.  All rights reserved.
; Copyright (c) 2004-2005 Joost Yervante Damad.  All rights reserved.
; Copyright (c) 2004-2005 Jussi Pitkänen.  All rights reserved.
; Copyright (c) 2006-2007 Eric Boon.  All rights reserved.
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

                include "systemvars.asm"
                include "hooks.asm"

; What BASIC (basic/) differs in from one generation to the next.
        IF MODEL_MSX != MODEL_MSX1
MSX2_BASIC:     equ     1
        ENDIF
        IF MODEL_MSX = MODEL_MSXTR
TURBOR_BASIC:   equ     1
        ENDIF
; The start-up header names the free memory on every original but the MSX2 machines made for Europe; the Japanese MSX2 machines do.
; A European MSX2+ or turbo R, which no maker sold, follows the European MSX2. Evidence: evidence/startfree_probe.out.
        IF MODEL_MSX != MODEL_MSX1
        IF LOCALE_BASIC != LOCAL_BASIC_JP
NO_FREE_LINE:   equ     1
        ENDIF
        ENDIF

;---------------------
; Jump table
;---------------------

; $0000 CHKRAM
                org     $0000
                di
                jp      chkram

; Pointer to font
; $0004 CGTABL  Base address of the MSX character set in ROM
                ds      $0004 - $
                dw      B_Font

                ds      $0006 - $

; $0006 VDP.DR  Base port address for VDP data read
vdp_dr:         db      VDP_DATA        ; VDP read port
; $0007 VDP.WR  Base port address for VDP data write
vdp_dw:         db      VDP_DATA        ; VDP write port

; $0008 SYNCHR
                ds      $0008 - $
                jp      synchr

; $000C RDSLT   Read memory from an optional slot
                ds      $000C - $
                jp      rdslt

; $0010 CHRGTR
                ds      $0010 - $
                jp      chrgtr

; $0014 WRSLT   Write memory to an optional slot
                ds      $0014 - $
                jp      wrslt

; $0018 OUTDO
                ds      $0018 - $
                jp      outdo

; $001C CALSLT   inter slot call routine
                ds      $001C - $
                jp      calslt

; $0020 DCOMPR  Compare HL to DE
                ds      $0020 - $
                jp      dcompr

; $0024 ENASLT  Change slot
                ds      $0024 - $
                jp      enaslt

; $0028 GETYPR
                ds      $0028 - $
                jp      getypr

; $002B IDBYT1
                ds      $002B - $
idbyt1:
; Basic ROM version
; 7 6 5 4 3 2 1 0
; | | | | +-+-+-+-- Character set
; | | | |           0 = Japanese, 1 = International (ASCII), 2=Korean
; | +-+-+---------- Date format
; |                 0 = Y-M-D, 1 = M-D-Y, 2 = D-M-Y
; +---------------- Default interrupt frequency
;                   0 = 60Hz, 1 = 50Hz
                db      LOCALE_CHSET + LOCALE_DATE + LOCALE_INT
; $002C IDBYT2
idbyt2:
; Basic ROM version
; 7 6 5 4 3 2 1 0
; | | | | +-+-+-+-- Keyboard type
; | | | |           0 = Japanese, 1 = International (QWERTY)
; | | | |           2 = French (AZERTY), 3 = UK, 4 = German (DIN)
; +-+-+-+---------- Basic version
;                   0 = Japanese, 1 = International
                db      LOCALE_KBD + LOCALE_BASIC

; $002D Version ID
romid:
                ds      $002D - $
; version ID
; MSX version number
;  0 = MSX 1
;  1 = MSX 2
;  2 = MSX 2+
;  3 = MSX turbo R
                db      MODEL_MSX
; Bit 0: if 1 then MSX-MIDI is present internally (MSX turbo R only)
        IF MODEL_MSX = MODEL_MSXTR
                db      1
        ELSE
                db      0
        ENDIF
; Reserved
                db      0

; $0030 CALLF    Call interslot routine(RST30h version)
                ds      $0030 - $
                jp      callf

; $0033 Reserved
; These bytes stay 0: with a value in $0034, $0035 or $0037 the MSX-DOS 2.20 cartridge takes the machine for a Japanese one,
; and asks for a disk in kanji.

; $0038 KEYINT   Interrupt routines(RST38,VBlank,Timer...)
KEYINT_ENTRY:   equ     $0038           ; by name: no piece of BASIC may be put in front of it
                ds      KEYINT_ENTRY - $
                jp      keyint

; $003B INITIO  Initialize I/O
                ds      $003B - $
                jp      initio

; $003E INIFNK
                ds      $003E - $
                jp      inifnk

; $0041 DISSCR  Disable screen display
                ds      $0041 - $
                jp      disscr

; $0044 ENASCR  Enable screen display
                ds      $0044 - $
                jp      enascr

;---------------
;VDP routines
;---------------

; $0047 WRTVDP
                ds      $0047 - $
                jp      wrtvdp

; $004A RDVRM
                ds      $004A - $
                jp      rdvrm

; $004D WRTVRM
                ds      $004D - $
                jp      wrtvrm

; $0050 SETRD
                ds      $0050 - $
                jp      setrd

; $0053 SETWRT  Set VRAM Write Address
                ds      $0053 - $
                jp      setwrt

; $0056 FILVRM  Fill VRAM
                ds      $0056 - $
        IF VDP = TMS99X8
                jp      filvrm
        ELSE
                jp      filvrm_entry
        ENDIF

; $0059 LDIRMV  Copy VRAM to RAM
                ds      $0059 - $
                jp      ldirmv

; $005C LDIRVM  Copy RAM to VRAM
                ds      $005C - $
                jp      ldirvm

; $005F CHGMOD Change VDP screen mode
                ds      $005F - $
                jp      chgmod

; $0062 CHGCLR
                ds      $0062 - $
                jp      chgclr

; $0066 NMI     Non-maskable interrupt
                ds      $0066 - $
                jp      nmi

; $0069 CLRSPR  Clear sprites
                ds      $0069 - $
                jp      clrspr

; $006C INITXT  Initialize display to mode TEXT1    (SCREEN 0)
                ds      $006C - $
                jp      initxt

; $006F INIT32  Initialize display to mode GRAPHIC1 (SCREEN 1)
                ds      $006F - $
                jp      init32

; $0072 INITGRP Initialize display to mode GRAPHIC2 (SCREEN 2)
                ds      $0072 - $
                jp      inigrp

; $0075 INIMLT  Initialize display to mode MULTI    (SCREEN 3)
                ds      $0075 - $
                jp      inimlt

; $0078 SETTXT
                ds      $0078 - $
                jp      settxt

; $007B SETT32
                ds      $007B - $
                jp      sett32

; $007E SETGRP
                ds      $007E - $
                jp      setgrp

; $0081 SETMLT
                ds      $0081 - $
                jp      setmlt

; $0084 CALPAT
                ds      $0084 - $
                jp      calpat

; $0087 CALATR
                ds      $0087 - $
                jp      calatr

; $008A GSPSIZ
                ds      $008A - $
                jp      gspsiz

; $008D GRPPRT
                ds      $008D - $
                jp      grpprt

; $0090 GICINI  initialize sound IC
                ds      $0090 - $
                jp      gicini
; $0093 WRTPSG
                ds      $0093 - $
                jp      wrtpsg
; $0096 RDPSG
                ds      $0096 - $
                jp      rdpsg

; $0099 STRTMS
                ds      $0099 - $
                jp      strtms

; $009C CHSNS  .. check key buffer
                ds      $009C - $
                jp      chsns

; $009F CHGET .. Get data from keyboard buffer
                ds      $009F - $
                jp      chget

; $00A2 CHPUT .. Output charactor to display
                ds      $00A2 - $
                jp      chput

; $00A5 LPTOUT
                ds      $00A5 - $
                jp      lptout

; $00A8 LPTSTT
                ds      $00A8 - $
                jp      lptstt

; $00AB CNVCHR
                ds      $00AB - $
                jp      cnvchr

; $00AE PINLIN
                ds      $00AE - $
                jp      pinlin

; $00B1 INLIN
                ds      $00B1 - $
                jp      inlin

; $00B4 QINLIN
                ds      $00B4 - $
                jp      qinlin

; $00B7 BREAKX
                ds      $00B7 - $
                jp      breakx

; $00BA ISCNTC
                ds      $00BA - $
                jp      iscntc

; $00BD CKCNTC
                ds      $00BD - $
                jp      ckcntc

; $00C0 BEEP
                ds      $00C0 - $
                jp      beep

; $00C3 CLS
                ds      $00C3 - $
                jp      cls_z

; $00C6 POSIT
                ds      $00C6 - $
                jp      posit

; $00C9 FNKSB
                ds      $00C9 - $
                jp      fnksb

; $00CC ERAFNK
                ds      $00CC - $
                jp      erafnk

; $00CF DSPFNK
                ds      $00CF - $
                jp      dspfnk

; $00D2 TOTEXT
                ds      $00D2 - $
                jp      totext

; $00D5 GTSTCK .. Get joystick infomation
                ds      $00D5 - $
                jp      gtstck

; $00D8 GTTRIG .. Get trigger infomation
                ds      $00D8 - $
                jp      gttrig

; $00DB GTPAD
                ds      $00DB - $
                jp      gtpad

; $00DE GTPDL
                ds      $00DE - $
                jp      gtpdl

; $00E1 TAPION
                ds      $00E1 - $
                jp      tapion

; $00E4 TAPIN
                ds      $00E4 - $
                jp      tapin

; $00E7 TAPIOF
                ds      $00E7 - $
                jp      tapiof

; $00EA TAPOON
                ds      $00EA - $
                jp      tapoon

; $00ED TAPOUT
                ds      $00ED - $
                jp      tapout

; $00F0 TAPOOF
                ds      $00F0 - $
                jp      tapoof

; $00F3 STMOTR
                ds      $00F3 - $
                jp      stmotr

; $00F6 LFTQ
                ds      $00F6 - $
                jp      lftq

; $00F9 PUTQ
                ds      $00F9 - $
                jp      putq

; $00FC RIGHTC
                ds      $00FC - $
                jp      rightc

; $00FF LEFTC
                ds      $00FF - $
                jp      leftc

; $0102 UPC
                ds      $0102 - $
                jp      upc

; $0105 TUPC
                ds      $0105 - $
                jp      tupc

; $0108 DOWNC
                ds      $0108 - $
                jp      downc

; $010B TDOWNC
                ds      $010B - $
                jp      tdownc

; $010E SCALXY
                ds      $010E - $
                jp      scalxy

; $0111 MAPXY
                ds      $0111 - $
                jp      mapxy

; $0114 FETCHC
                ds      $0114 - $
                jp      fetchc

; $0117 STOREC
                ds      $0117 - $
                jp      storec

; $011A SETATR
                ds      $011A - $
                jp      setatr

; $011D READC
                ds      $011D - $
                jp      readc

; $0120 SETC
                ds      $0120 - $
                jp      setc

; $0123 NSETCX
                ds      $0123 - $
                jp      nsetcx

; $0126 GTASPC
                ds      $0126 - $
                jp      gtaspc

; $0129 PNTINI
                ds      $0129 - $
                jp      pntini

; $012C SCANR
                ds      $012C - $
                jp      scanr

; $012F SCANL
                ds      $012F - $
                jp      scanl

; $0132 CHGCAP
                ds      $0132 - $
                jp      chgcap

; $0135 CHGSND
                ds      $0135 - $
                jp      chgsnd

; $0138 RSLREG  Read infomation of primary slot
                ds      $0138 - $
                jp      rslreg

; $013B WSLREG  Write infomation to primary slot
                ds      $013B - $
                jp      wslreg

; $013E RDVDP   Read VDP status
                ds      $013E - $
                jp      rdvdp

; $0141 SNSMAT  Get key matrix
                ds      $0141 - $
                jp      snsmat

; $0144 PHYDIO
                ds      $0144 - $
                jp      phydio

; $0147 FORMAT
                ds      $0147 - $
                jp      format

; $014A ISFLIO
                ds      $014A - $
                jp      isflio

; $014D OUTDLP
                ds      $014D - $
                jp      bios_outdlp     ; BASIC's: a failed print is its Device I/O error

; $0150 GETVCP
                ds      $0150 - $
                jp      getvcp

; $0153 GETVC2
                ds      $0153 - $
                jp      getvc2

; $0156 KILBUF  Clear keyboard buffer
                ds      $0156 - $
                jp      kilbuf

; $0159 CALBAS  Call BASIC interpreter
                ds      $0159 - $
                jp      calbas


        IF VDP = TMS99X8
; fake EXTROM call, fixes Nemesis 3 reset bug
                ds      $015f - $
                ret
        ELSE
; ---------------
; MSX2 BIOS calls
; ---------------

; $015C SUBROM   Calls a routine in the subrom.
                ds      $015C - $
                jp      subrom

; $015F EXTROM   Calls a routine in the subrom.
                ds      $015F - $
                jp      extrom

; $0162 CHKSLZ   Search slots for the subrom
                ds      $0162 - $
                jp      chkslz

; $0165 CHKNEW   Is the current screen mode a bitmap mode?
                ds      $0165 - $
                jp      chknew

; $0168 EOL      Deletes to the end of the line
                ds      $0168 - $
                jp      eol

; $016B BIGFIL   Like FILVRM, but supports 128K of VRAM.
                ds      $016B - $
                jp      bigfil

; $016E NSETRD   Like SETRD, but supports 128K of VRAM.
                ds      $016E - $
                jp      nsetrd

; $0171 NSETWR   Like SETWRT, but supports 128K of VRAM.
                ds      $0171 - $
                jp      nsetwr

; $0174 NRDVRM   Like RDVRM, but supports 128K of VRAM.
                ds      $0174 - $
                jp      nrdvrm

; $0177 NWRVRM   Like WRTVRM, but supports 128K of VRAM.
                ds      $0177 - $
                jp      nwrvrm

        ENDIF

        IF VDP = V9958
; ----------------
; MSX2+ BIOS calls
; ----------------

; $017A RDRES
                ds      $017A - $
                jp      rdres

; $017D WRRES
                ds      $017D - $
                jp      wrres

        ENDIF

; ---------------------
; MSX TurboR BIOS calls
; ---------------------

        IF MODEL_MSX = MODEL_MSXTR
; $0180 CHGCPU
                ds      $0180 - $
                jp      chgcpu

; $0183 GETCPU
                ds      $0183 - $
                jp      getcpu

; $0186 PCMPLY
                ds      $0186 - $
                jp      pcmply

; $0189 PCMREC
                ds      $0189 - $
                jp      pcmrec
        ENDIF

; -------------------

        IF VDP != TMS99X8
        IF MODEL_MSX != MODEL_MSXTR
; $0189, not a BIOS call: the sub-ROM's calls to BASIC start here when it is in slot 0 (bas_main_slot0)
                ds      MAIN_JP_IY - $
                ei
                jp      (iy)
        ENDIF
        ENDIF
                include "basic/island-0160.asm" ; BASIC's code in this padding
                ds      $0200 - $

                include "util.asm"
                ;include "slot.asm"

        IF VDP = TMS99X8
                include "video_msx1.asm"
        ELSE
                include "video_msx2.asm"
        ENDIF
                include "video_main.asm"
                include "video_shared.asm"


; $0000 CHKRAM
; Function : Tests RAM and sets RAM slot for the system
; Registers: All
; Remark   : After this, a jump must be made to INIT, for further initialisation.
; Note     : Placed before $0D01 because the area from $0D01 up to the font
;            at $1BBF is nearly full on MSX2 and MSX2+.
chkram:
        IF MODEL_MSX = MODEL_MSXTR
                jp      cpu_start
chkram_z80:
        ENDIF
                ; Initialize interface
                ld      a,$82
                out     (PPI_REGS),a
                ld      a,$50
                out     (GIO_REGS),a

                ; Initialize memory bank
                xor     a
                out     (MAP_REG4),a
                inc     a
                out     (MAP_REG3),a
                inc     a
                out     (MAP_REG2),a
                inc     a
                out     (MAP_REG1),a

        IF MODEL_MSX = MODEL_MSXTR
                ; Always the built-in RAM, slot 3-0: a cartridge may have RAM
                ; too, but DRAM mode uses the built-in one.
                ld      a,$F0
                out     (PSL_STAT),a
                xor     a
                ld      (SSL_REGS),a
                ld      d,$80           ; for BOTTOM
        ELSE
                ; Select the longest contiguous memory area for pages 3 and 2.
                ld      d,$FF           ; The best so far: D = its first page with RAM, IX = its slots.
                ; For each primary slot:
                in      a,(PSL_STAT)
                or      $F0
                ld      b,a
chkram_pslot:
                ; Select primary slot.
                ld      a,b
                out     (PSL_STAT),a
                ; For each secondary slot:
                ; Note that we do not check if the secondary slot is actually
                ; available: in case there is no secondary slot, we do the same
                ; test four times for the same primary slot.
                ld      a,(SSL_REGS)
                cpl
                or      $F0
                ld      c,a
chkram_sslot:
                ld      a,c
                ld      (SSL_REGS),a
                ; Find the longest contiguous memory area for this slot
                ; configuration.  Note that there is always ROM in pages
                ; 1 and 0.
                ; Each byte must take its own complement, then gets its value
                ; back: a disk's boot loader may run through empty RAM.
                ld      hl,$FF00
chkram_find:
                ld      a,(hl)
                cpl
                ld      (hl),a
                cp      (hl)
                cpl                     ; (CPL keeps Z)
                ld      (hl),a
                jr      nz,chkram_find_end
                dec     h
                jr      chkram_find
chkram_find_end:
                ; H is the last page without RAM. Update the best values if the
                ; RAM starts no higher than theirs.
                ld      a,h
                cp      d
                jr      nc,chkram_sslot_end
                inc     a
                ld      d,a
                ld      ixh,b
                ld      ixl,c
chkram_sslot_end:
                ld      a,c
                sub     $10
                ld      c,a
                jr      nc,chkram_sslot
chkram_pslot_end:
                ld      a,b
                sub     $10
                ld      b,a
                jr      nc,chkram_pslot
                ; Select the longest contiguous memory area.
                ld      a,d
                inc     a               ; 0: there is no RAM
                jr      nz,chkram_found
                                        ; A = 0: the logo ROM, in page 2 of the BIOS's slot, says so
                out     (PSL_STAT),a
                ld      (SSL_REGS),a
                jp      LOGO_NO_RAM
chkram_found:
                ld      a,ixh
                out     (PSL_STAT),a
                ld      a,ixl
                ld      (SSL_REGS),a
                                        ; D = the start of the memory area / 256 (for BOTTOM)
        ENDIF
                exx
                jp      chkram_done

;--------------------------------
; $00DE GTPDL
; Function : Returns the value of a paddle
; Input    : A  - paddle number 1-12: odd numbers on port 1, even on port 2
; Output   : A  - value 0-255 (255 when no paddle is connected)
; Registers: All
; Remark   : A high-to-low edge on the port's pin 8 starts a pulse on the
;            paddle's pin (paddle 1/2 on pin 1, 3/4 on pin 2, ...) that is
;            as long as the paddle's value times 41 cycles: the time of one
;            pass of the counting loop.
        IF MODEL_MSX != MODEL_MSXTR     ; else in turbor.asm
gtpdl:
                dec     a
                srl     a               ; CF = port 2, A = R14 bit of the paddle
                ld      b,a
                sbc     a,a
                and     $50
                add     a,$10
                ld      e,a             ; E = port 1: $10 (pin 8),
                                        ;     port 2: $60 (select + pin 8)
                inc     b
                xor     a
                scf
gtpdl_mask:
                rla
                djnz    gtpdl_mask
                ld      d,a             ; D = R14 bit mask
                ld      a,$0F
                di
                call    rdpsg           ; A = R15
                and     $8F
                or      e
                out     (PSG_DATA),a    ; pin 8 high
                and     $CF
                out     (PSG_DATA),a    ; pin 8 low: starts the pulse
                ld      a,$0E
                out     (PSG_REGS),a
                ld      c,255
gtpdl_loop:
                ; 41 cycles per pass, M1 wait states included.
                in      a,(PSG_STAT)
                and     d
                jr      z,gtpdl_done
                dec     c
                jp      nz,gtpdl_loop
gtpdl_done:
                ld      a,c
                cpl                     ; A = 255 - C: the passes while high
                ei
                ret
        ENDIF

;--------------------------------
; $00DB GTPAD
; Function : Returns the state of a touch pad
; Input    : A  - 0-3: touch pad in port 1, 4-7: in port 2
;                 +0: $FF if the pad is touched (PADX/PADY updated), else $00
;                 +1: X of the last touch (PADX)
;                 +2: Y of the last touch (PADY)
;                 +3: $FF if the pen button is pressed, else $00
;                 8-19: light pen, mouse, trackball: MSX1: $00,
;                       MSX2: NEWPAD in the sub-ROM
; Output   : A  - value
; Registers: AF, BC, DE, HL
; Remark   : The pad's converter is read serially. Pin 8 selects it (CS, low),
;            pin 6 is the clock (SCK), pin 7 picks the channel of the next
;            conversion (SI: 0 = X, 1 = Y), pin 3 shifts out the result (SO),
;            pin 2 signals the end of a conversion (EOC). Pin 1 is low while
;            the pad is touched, pin 4 while the button is pressed.
gtpad:
                ld      b,a
        IF MODEL_MSX = MODEL_MSX1
                add     a,$F8
                jr      c,gtpad_done    ; 8-19: CF = 1: A = $00
        ELSE
                cp      8
                jp      nc,gtpad_newpad ; 8-19
        ENDIF
                and     3
                ld      hl,PADX
                dec     a
                jr      z,gtpad_read    ; X: PADX
                dec     hl
                dec     a
                jr      nz,gtpad_port   ; touched? or button
gtpad_read:
                ld      a,(hl)          ; Y: PADY = PADX - 1
                ret

gtpad_port:
                ; Port 1: SCK = R15 bit 0, SI = bit 1, CS = bit 4.
                ; Port 2: SCK = bit 2, SI = bit 3, CS = bit 5, select = bit 6.
                ; The other port's pins 6 and 7 stay high, its pin 8 low.
                ld      hl,$0110        ; H = SCK, L = CS
                ld      c,$0F           ; SI and SCK high, CS low
                ld      a,c             ; R15
                bit     2,b
                jr      z,gtpad_port1
                ld      hl,$0420
                set     6,c
gtpad_port1:
                di
                call    rdpsg
                and     $80             ; keep the kana lamp
                call    gtpad_out       ; C = R15: CS low, SI high, SCK high
                bit     0,b
                jr      z,gtpad_sense
                ; The pen button.
                in      a,(PSG_STAT)
                and     $08
                add     a,$F8           ; pressed (0): CF = 0
gtpad_done:
                sbc     a,a
                cpl                     ; CF = 0: $FF, else $00
                ei
                ret

gtpad_sense:
                ; If touched: SI during a conversion picks the channel of the
                ; next one, so the first is discarded. Then X and Y, until two
                ; pairs in a row differ by 4 or less: the pen may move between
                ; X and Y.
                ld      a,l
                call    gtpad_out       ; CS high
                in      a,(PSG_STAT)
                rra                     ; CF = pin 1: not touched
                jr      c,gtpad_done
                call    gtpad_frame_si  ; SI low: X next
                call    gtpad_xy
gtpad_again:
                push    de
                call    gtpad_xy
                ex      (sp),hl         ; HL = the pair before
                ld      a,h
                sub     d
                call    gtpad_near
                ld      a,l
                pop     hl
                jr      nc,gtpad_again
                sub     e
                call    gtpad_near
                jr      nc,gtpad_again
                ld      a,b
                rra                     ; lifted meanwhile, or no pad: X and Y are wrong
                jr      c,gtpad_done
                ld      (PADY),de       ; PADY = E, PADX = D
                jr      gtpad_done      ; CF = 0: $FF

; A, CF = a difference: CF = 1 if it is 4 or less either way.
gtpad_near:
                jr      nc,gtpad_abs
                neg
gtpad_abs:
                cp      5
                ret

; Read a pair: D = X, E = Y. The rest is as gtpad_frame_si's.
gtpad_xy:
                call    gtpad_frame_si  ; SI high: E = X, Y next
                ld      d,e             ; and on: SI low: E = Y, X next

; Toggle SI, read one conversion and start the next.
; Input:   C = R15 (CS high), H = SCK, L = CS
; Output:  E = result, B bit 0 = 1: not touched, R14 selected, CS high
; Changes: AF
gtpad_frame_si:
                ld      a,h
                add     a,a             ; SI = SCK * 2
                call    gtpad_out
                ld      b,0             ; bounded: this may not be a pad
gtpad_eoc:
                in      a,(PSG_STAT)
                and     $02
                jr      nz,gtpad_conv   ; the end of the conversion
                djnz    gtpad_eoc
gtpad_conv:
                ld      a,l
                call    gtpad_out       ; CS low: the result comes out
                ld      b,8
gtpad_bit:
                ld      a,h
                call    gtpad_out       ; SCK low
                in      a,(PSG_STAT)
                rra
                rra
                rra                     ; CF = SO
                rl      e
                ld      a,h
                call    gtpad_out       ; SCK high
                djnz    gtpad_bit
                in      a,(PSG_STAT)    ; a paddle answers like a touched pad, but not while CS is low
                ld      b,a
                ld      a,l             ; CS high: the next conversion starts

; Toggle the R15 bits in A, write R15 and select R14.
gtpad_out:
                xor     c
                ld      c,a
                ld      a,$0F
                out     (PSG_REGS),a
                ld      a,c
                out     (PSG_DATA),a
                ld      a,$0E
                out     (PSG_REGS),a
                ret

; The game "Hacker" jumps directly to this location($0D02).
; Star force calls $0D0E.

                include "basic/island-0b18.asm" ; BASIC's code in this padding
                ds      $0D01 - $
; for all wrong jumper,put RET instruction there
                ret
int_end:                                ; $0D02, and the end of keyint
                pop     ix
                pop     iy
                pop     af
                pop     bc
                pop     de
                pop     hl
                exx
                ex      af,af'
                pop     af
                pop     bc
                pop     de
                pop     hl
                ei
                ret

; $0D12 keyboard scan
; Not a documented entry, but some games (Buzz Off, Shark Hunter) call the
; MSX1 BIOS keyboard scan here. Behaviour as measured on real MSX:
; Function : Scans the keyboard once (new keys are put into KEYBUF)
; Output   : A  - low(PUTPNT) - low(GETPNT), flags of that SUB (Z: KEYBUF empty)
;            HL - (GETPNT)
;            DE - KEYBUF
;            BC - $00FF
; Registers: AF BC DE HL
                ds      $0D12 - $
kscan:
                call    key_in          ; returns DE = NEWKEY + 11 = KEYBUF, B = 0
                ld      hl,(GETPNT)
                ld      a,(PUTPNT)
                sub     l
                ld      c,$FF
                ret

;--------------------------------
; $003E INIFNK
; Function : Writes the ten default function key texts into FNKSTR, each
;            padded with 0 to its 16 bytes; the key line is not redrawn
; Registers: AF, BC, DE, HL
; It stands here for the high byte of its address, $0D: that is the byte at $0040, and a game calls $0040 for DISSCR. As an
; instruction it is `dec c`, which does no harm there.
inifnk:
                ld      hl,inifnk_texts
                ld      de,FNKSTR
                ld      b,10
inifnk_key:
                ld      c,16
inifnk_char:
                ld      a,(hl)
                and     $7F
                ld      (de),a
                inc     de
                dec     c
                cp      (hl)            ; NZ: bit 7 set, the text's last byte
                inc     hl
                jr      z,inifnk_char
                xor     a
inifnk_pad:
                ld      (de),a          ; 0 up to 16 bytes
                inc     de
                dec     c
                jr      nz,inifnk_pad
                djnz    inifnk_key
                ret
        IF inifnk / 256 != $0D
                ERROR "INIFNK's address must begin with $0D"
        ENDIF

chkram_done:
;----------------------
; User interface
;----------------------

                ; The stack starts at STKTOP for HIMEM $F380: a disk ROM's
                ; INIT claims and clears the RAM above it.
                ld      sp,$F0A0
                im      1

                call    init_ram
                call    check_expanded
        IF MODEL_MSX = MODEL_MSXTR
                call    cpu_init        ; (reads EXPTBL)
        ENDIF
        IF VDP != TMS99X8
                call    chksubpos
        ENDIF

        IF VDP = TMS99X8
                in      a,(VDP_STAT)    ; reset latch
                call    init32
        ELSE
                call    init_vdp
        ENDIF

                ei

                call    initio
        IF LOCALE_KBD = LOCAL_KBD_JP
                ld      a,$0E           ; the sound chip's bit 6: the order of the kana keys
                di
                call    rdpsg
                ei
                and     $40
                ld      (KANAMD),a
        ENDIF
                call    inifnk
        IF VDP != TMS99X8
                ld      a,LOCALE_CHSET  ; for the clock's defaults
                ld      ix,SUB_START    ; the clock's settings, the AV port, the size of the video memory
                call    extrom
        ENDIF

                ; The logo ROM, when there is one: it starts with "C-BIOS Logo ROM". It shows the logo, waits, and leaves
                ; the screen and the cells as they were.
                ld      hl,$8000
                ld      a,(EXPTBL)
                call    search_roms_read ; DE = the two bytes
                ld      hl,'-' * 256 + 'C'
                rst     $20
                jr      nz,logo_none
                ld      ix,$8010
                ld      iy,(EXPTBL -1)
                call    calslt
logo_none:
                ei
                call    kilbuf          ; keys typed during the logo are dropped
                call    init32
        IF VDP != TMS99X8
                ld      ix,$0141 ; call INIPLT: its copy in video memory is where the screen mode has it
                call    extrom
        ENDIF

; BASIC in this ROM starts here. It looks for the other ROMs itself (search_roms_lp) and never returns.
                ld      ix,init         ; page 1 still holds the RAM
                jp      $0159           ; CALBAS brings BASIC there

;----------------------
; Search for any extension ROMs and initialize them.
search_roms_lp:
                push    hl
                or      (hl)
search_roms_lp_sub:
                ld      hl,$4000
search_roms_page:
                call    search_roms_check
                jr      z,search_roms_init
search_roms_page_done:
                bit     7,h
                ld      hl,$8000
                jr      z,search_roms_page
                bit     7,a
                jr      z,search_roms_next_slot
                add     a,4             ; Select next subslot.
                bit     4,a
                jr      z,search_roms_lp_sub
search_roms_next_slot:
                pop     hl              ; Select next slot.
                inc     hl
                inc     a
                and     $03
                jr      nz,search_roms_lp
                ret

                ; Helper routine to read two bytes from a given slot.
search_roms_read:
                call    search_roms_byte
search_roms_byte:
                push    de
                push    af              ; Save the input for RDSLT.
                call    rdslt
                inc     hl
                pop     bc              ; B = input for RDSLT
                pop     de
                ld      e,d             ; the byte before this one
                ld      d,a
                ld      a,b
                ret

                ; Check whether the ROM is present or not.
search_roms_check:
                push    hl
                call    search_roms_read
                ld      hl,$4241        ; "AB"
                rst     $20             ; DCOMPR: ZF is set if the ROM is present.
                ld      a,b
                pop     hl
                ret

                ; Initialize the ROM and set up the related system variables.
; While its INIT runs, the stack holds, above the two words of CALSLT and its return address: the ROM's slot, the address of
; the next word in its header, its entry in SLTATR and its slot's entry in EXPTBL. At least one game takes its place in SLTATR
; from there, to give itself a CALL statement.
search_roms_init:
                push    hl
                call    search_roms_entry
                ex      (sp),hl         ; its entry in SLTATR stays on the stack

                ; Read the initialization address and initialize the ROM.
                inc     hl
                inc     hl
                call    search_roms_address
                jr      z,search_roms_init_statement

                ; Reg.C is using some games for slot number
                ld      c,a
                push    de
                pop     ix
                push    af
                pop     iy
                ; Some cartridges have buggy initialisation code.
                ; By postponing the interrupt as long as possible,
                ; there is a better chance they will boot correctly.
                ; For example the game "Koronis Rift" depends on this.
                ; Too late is wrong as well: some games are not ready yet when
                ; the third or fourth interrupt comes. So the ROM starts where the
                ; real machines start it, counted from a frame's interrupt flag,
                ; which is read away here: 11 ms on the VG-8020, 5.5 on the
                ; FS-A1WSX. On an MSX2 (19.5 on the NMS 8250) it is the moment at
                ; which most games run. Interrupts are off since RDSLT.
                in      a,($99)         ; an old flag does not count
search_roms_init_waitv:
                in      a,($99)
                rlca
                jr      nc,search_roms_init_waitv
                rrca                    ; A = $9F: 0.8 ms, then 1.3 ms for each more in B
        IF MODEL_MSX = MODEL_MSX1
                ld      b,9             ; 11.1 ms
        ELSE
        IF MODEL_MSX = MODEL_MSX2
                ld      b,6             ; 7.2 ms
        ELSE
                ld      b,5             ; 6.0 ms
        ENDIF
        ENDIF
search_roms_init_later:
                dec     a
                jr      nz,search_roms_init_later
                djnz    search_roms_init_later
                ld      a,c             ; A = the ROM's slot, too
                push    hl
                push    bc              ; B is 0 after the wait
                call    calslt
                di
                pop     bc
                ld      a,c
                pop     hl

                ; Check if the addresses are valid.
search_roms_init_statement:
                ld      c,4             ; STATEMENT, DEVICE and TEXT go to bits 5, 6 and 7
search_roms_init_word:
                call    search_roms_address
                jr      z,search_roms_init_none
                scf
search_roms_init_none:
                rr      c
                jr      nc,search_roms_init_word

                ; Set up the related system variables.
search_roms_init_variables:
                ex      de,hl
                pop     hl
                ld      (hl),c
                ex      de,hl
                jr      search_roms_page_done

                ; HL = the entry in SLTATR of page 2 of slot A if H is $80 or more, of page 1 otherwise. B = A, which is kept.
search_roms_entry:
                ld      b,a             ; A = x000sspp
                rlca
                rlca
                rlca
                rlca
                and     $30
                xor     b
                and     $F3
                xor     b               ; A = 00ppss00
                inc     a
                add     hl,hl           ; CF is set for page 2
                adc     a,0             ; A = 00ppssPP
                ld      hl,SLTATR
                ld      d,0
                ld      e,a
                add     hl,de
                ld      a,b
                ret

                ; Read an address and check whether it is valid or not.
search_roms_address:
                push    bc
                call    search_roms_read
                ld      a,d
                or      e               ; ZF is not set if the address is
                ld      a,b             ; correct.
                pop     bc
                ret

;------------------------
; Initialize RAM

init_ram:

; Initialize workarea
                xor     a
                ld      hl,$F380
                ld      (hl),a
                ld      de,$F381
        IF VDP = TMS99X8
                ld      bc,H_KEYI - 1 - $F380 ; up to the hooks
        ELSE
                ld      bc,$FFFD - $F380
        ENDIF
                ldir

; Initialize the hook area with $C9 (RET). $F300-$F37F stay: a disk ROM keeps
; a mark there over a restart.
        IF VDP = TMS99X8
                inc     hl              ; HL = H_KEYI
                ld      (hl),$C9
                inc     de
        ELSE
                ld      hl,H_KEYI
                ld      (hl),$C9
                ld      de,H_KEYI+1
        ENDIF
                ld      bc,$FFD8 - H_KEYI
                ldir

; Initialize key matrix
                ld      hl,OLDKEY
                ld      b,22
init_ram_keys:
                ld      (hl),$FF
                inc     hl
                djnz    init_ram_keys

; The cells from LINL40 up; the workarea fill above has already cleared KEYBUF and
; RG9SAV-RG23SAV.
        IF VDP != TMS99X8
                ld      hl,LOCALE_INT >> 6 * 256 + $08
                ld      (RG8SAV),hl     ; and RG9SAV
        ENDIF
                ld      hl,init_cells
                ld      de,LINL40
                ld      bc,init_cells_end - init_cells
                ldir

;                ld      hl,$8000
                exx
                ld      a,d
                exx
                ld      (BOTTOM+1),a    ; Page1 and 2 is ROM,Page3 and 4 is RAM.

                ; I don't know exactly what is stored between $F168 and $F380,
                ; but the disk ROM needs some space there, so I'll just
                ; reserve all of it.
                ld      de,$F380        ; was $F168, but needs to be changed by disk ROM
                ld      (HIMEM),de      ; limit of usable memory
                ld      hl,MAXFIL       ; 0 from the work-area fill
                inc     (hl)            ; MAXFILES=1: files 0 and 1

;Transmit RDPRIM to RAM.

                ld      hl,m_rdprim
                ld      bc,m_prim_end-m_rdprim ; to DE = $F380
                ldir

                ld      hl,(4)          ; the font; its slot, CGPNT, is 0 from the fill
                ld      (CGPNT+1),hl

                ret

        IF VDP = TMS99X8
                include "init_cells.asm"        ; just fits in front of $0F36
        ENDIF

;--------------------------------
; $0020 DCOMPR
; Function : Compared HL to DE
; Output   : flags influenced like CP instruction
;            A = H - D, or L - E if H = D
; Registers: A
dcompr:
                ld      a,h
                sub     d
                ret     nz
                ld      a,l
                sub     e
                ret

;--------------------------------
; $0F36
; Not a documented entry, but a music player's start-up program calls it.
; Function : Switches CAPS LOCK, as the CAPS key does: CAPST and the lamp
; Output   : HL - CAPST
; Registers: AF, HL
CAPS_TOGGLE:    equ     $0F36
                include "basic/island-0f36.asm" ; BASIC's code in this padding
                ds      CAPS_TOGGLE - $
caps_toggle:
                ld      hl,CAPST
                ld      a,(hl)
                cpl
                ld      (hl),a
                cpl                     ; 0 when it is on now: the lamp on
;--------------------------------
; $0132 CHGCAP
; Function : Alternates the CAP lamp status
; Input    : A  - #00 is lamp on
;             not #00 is lamp off
; Registers: AF
; Output   : A  - the PPI command written: $0C (lamp on) or $0D (lamp off)
chgcap:
                and     a
                ld      a,$0C           ; PPI command: reset port C bit 6, lamp on; $0D: set it, lamp off
                jp      chgsnd_ppi

        IF VDP != TMS99X8
                include "init_cells.asm"
        ENDIF

;----------------------
; Check which slots are expanded.
; Initialises EXPTBL for all 4 slots.
check_expanded:
                ; Prepare to iterate over slots [0..3].
                di
                ld      hl,EXPTBL
                in      a,(PSL_STAT)
                ld      d,a             ; D = saved value from port $A8
                and     $3F
                ld      c,a
check_expanded_lp:
                out     (PSL_STAT),a
                ld      a,(SSL_REGS)
                cpl
                ld      e,a             ; E = saved SSL value

                ; Test whether $0x is read back as complement, then $5x.
                and     $0F
check_expanded_test:
                ld      (SSL_REGS),a
                ld      b,a
                ld      a,(SSL_REGS)
                cpl
                cp      b
                jr      nz,check_expanded_not
                xor     $50
                bit     4,a
                jr      nz,check_expanded_test
check_expanded_not:
                ; Z: SSL register present -> slot expanded.
                ld      a,e             ; E = saved SSL value
                ld      b,$80
                jr      z,check_expanded_next
                ld      b,0
                cpl                     ; not SSL -> back to original
check_expanded_next:
                ld      (SSL_REGS),a
                ld      a,d             ; D = saved value from port $A8
                out     (PSL_STAT),a
                ld      (hl),b
                inc     hl
                ; Next slot.
                ld      a,c
                add     a,$40
                ld      c,a
                jr      nc,check_expanded_lp

                ei
                ret

        IF VDP != TMS99X8
;----------------------
;Detect position of subrom
chkslz:
chksubpos:

                ld      bc,$0400
                ld      hl,EXPTBL
pri_subpos_loop:
                push    bc
                push    hl
                ld      a,c
                or      (hl)
                bit     7,a
                jr      nz,pri_subpos_call

                call    chk_subpos
                jr      pri_subpos_next
pri_subpos_call:
                call    sub_subpos
pri_subpos_next:
                pop     hl
                pop     bc
                ret     c
                inc     hl
                inc     c
                djnz    pri_subpos_loop

                xor     a
                ld      (EXBRSA),a
                ret

sub_subpos:
                ld      b,4
sub_subpos_loop:
                push    bc
                call    chk_subpos
                pop     bc
                ret     c

                add     a,4
                djnz    sub_subpos_loop
                ret

chk_subpos:
                ld      c,a
                ld      (EXBRSA),a

                ld      hl,0
                call    rd_subpos
                cp      'C'
                jr      nz,chk_subpos_notfound

                inc     hl
                call    rd_subpos
                cp      'D'

chk_subpos_notfound:
                ld      a,c
                scf
                ret     z
                or      a
                ret

rd_subpos:
                ld      a,c
                push    bc
                push    hl
                call    rdslt
                pop     hl
                pop     bc
                ret

        ENDIF

;--------------------------------
; Determine bytes per line in the current text mode.
; Input:   SCRMOD, LINLEN
; Output:  C = number of bytes per line
; Changes: AF
text_bytes_per_line:
                ld      c,32            ; text32
                ld      a,(SCRMOD)
                or      a
                ret     nz
                ld      c,40            ; text40
        IF MODEL_MSX != MODEL_MSX1      ; MSX1 has no 80 columns
                ld      a,(LINLEN)
                cp      41
                ret     c
                ld      c,80            ; text80
        ENDIF
                ret

;--------------------------------
; Calculate the VRAM address that corresponds to the current cursor position.
; Input:   CSRX, CSRY
; Output:  HL = VRAM address
; Changes: none
curs2hl:
                ld      hl,(CSRY)       ; H = CSRX
curs2hl_at:                             ; H = the column, L = the row
                push    bc
                push    af

                call    text_bytes_per_line

                ; Calculate left border.
                ld      a,(LINLEN)
                neg
                add     a,c             ; A = bytes_per_line - LINLEN
                inc     a               ; round up
                srl     a               ; A = A / 2

                ; Add X coordinate.
                add     a,h
                dec     a               ; from 1-based to 0-based

                ; Convert to 16-bits counters.
                ld      b,l
                ld      l,a
                ld      h,0
                ld      a,b
                ld      b,h

                ; Add Y * bytes_per_line.
                dec     a               ; from 1-based to 0-based
curs2hl_mult_loop:
                srl     a
                jr      nc,curs2hl_mult_skip
                add     hl,bc
curs2hl_mult_skip:
                sla     c               ; BC = BC * 2
                rl      b
                or      a
                jr      nz,curs2hl_mult_loop

                ; Add base address.
                ld      bc,(NAMBAS)
                add     hl,bc

                pop     af
                pop     bc
                ret


;---------------------------
; Subroutines
;---------------------------

; the extensive descriptions were taken with permission from http://map.tni.nl/

;-------------------------------------
; $0008 SYNCHR
; Function : Checks that the character at HL is the byte that follows the
;            RST 08h (an inline parameter); on a match goes on as CHRGTR
; Input    : HL - the character to check
; Output   : as CHRGTR, from the matched character; returns past the
;            inline byte
; Registers: AF, HL
; Remark   : On a mismatch it is a Syntax error.
; The body is BASIC's (basic/).


;--------------------------------
; $0028 GETYPR
; Function : Returns Type of DAC
; Input    : VALTYP(F663)
; Output   : C, Z, S
;       C       Z       S       Type    VALTYP
;       low     -       -       double  8
;       high    high    low     string  3
;       high    low     high    integer 2
;       high    low     low     float   4
; Output   : A  - VALTYP - 3; F as OR A on it, with C when VALTYP < 8
; Registers: AF
; The body is BASIC's (basic/).

;--------------------------------
; $0030 CALLF
; Function: CALSLT with the slot ID and the address inline after the call
; Remark  : the called routine gets IY = slot ID, caller's F
callf:
                exx
                pop     hl              ; the inline data
                push    af
                pop     de              ; E = the caller's F
                ld      d,(hl)          ; D = slot ID
                push    de
                pop     iy
                inc     hl
                ld      e,(hl)
                inc     hl
                ld      d,(hl)
                inc     hl
                push    de
                pop     ix              ; IX = call address
                push    hl              ; the return address, past the data
                exx
                jp      calslt          ; Perform inter-slot call.

;--------------------------------
; $003B INITIO
;Function:  Initialises the device
;Registers: All
initio:
                ld      e,$CF           ; strobe off, triggers on, joystick port 2
                ld      a,$0F
                call    wrtpsg
                ld      e,$0B           ; envelope period, low byte
                ld      a,e
                call    wrtpsg
                and     0               ; returns F = $54 (Z, H, P/V), A = $FF,
                ld      a,$FF           ; E = $0B; GICINI keeps them
                jp      gicini

; The ten texts; the last byte of each has bit 7 set.
inifnk_texts:
                db      "color",' '+$80
                db      "auto",' '+$80
                db      "goto",' '+$80
                db      "list",' '+$80
                db      "run",$0D+$80
                db      "color 15,4,",'0'+COLOR_BORDER,$0D+$80
        IF VDP = V9958
                db      "load",'"'+$80
        ELSE
                db      "cload",'"'+$80
        ENDIF
                db      "cont",$0D+$80
                db      "list.",$0D,$1E,$1E+$80
                db      $0C,"run",$0D+$80

;--------------------------------
; $009C CHSNS
; Function : Tests the status of the keyboard buffer. With the function key
;            line on in SCREEN 0 or 1, it draws keys 6-10 when SHIFT went down
;            since it was drawn, and 1-5 when it came up
; Output   : A = PUTPNT - GETPNT (low bytes), with the flags of that
;            subtraction: Z-flag set if the buffer is empty
; Registers: AF
chsns:
                ei
                push    hl
                ld      a,(CNSDFG)
                or      a
                jr      z,chsns_buffer
                call    text_mode
                jr      nc,chsns_buffer
                ld      a,(NEWKEY+6)
                ld      hl,FNKSWI
                xor     (hl)
                rra
                jr      nc,chsns_buffer ; SHIFT is as the line shows
                push    de
                push    bc
                push    ix
                push    iy
                call    dspfnk
                pop     iy
                pop     ix
                pop     bc
                pop     de
chsns_buffer:
                ld      hl,GETPNT
                ld      a,(PUTPNT)
                sub     (hl)
                pop     hl
                ret

;--------------------------------
; $009F CHGET
; Function : One character input (waiting)
; Output   : A  - ASCII-code of the input character
; Registers: AF
; A STOP pause (INTFLG 4) ends here.

chget:
                call    H_CHGE
                push    hl
                push    de
                ld      hl,INTFLG
                ld      a,(hl)
                sub     4
                jr      nz,chget_wait
                ld      (hl),a          ; 4, the STOP pause: 0
chget_wait:
                ld      hl,(GETPNT)
                ld      a,(PUTPNT)
                cp      l
                jr      nz,chget_char
                ; Waiting: with CSRSW = 0 the cursor shows, with 1 CHPUT's does.
                push    bc
                ld      a,(CSRSW)
                or      a
                push    af
                call    z,chput_draw_cursor
chget_halt:
                ei
                halt
                call    chsns
                jr      z,chget_halt
                pop     af
                call    z,chput_undraw_cursor
                pop     bc
                jr      chget_wait
chget_char:
                ld      d,(hl)          ; HL = (GETPNT); the code waits in D
                call    key_next        ; F stays that of its cp $18
                ld      (GETPNT),hl
                ld      a,d
                pop     de
                pop     hl
                ei
                ret

;--------------------------------
; $00A2 CHPUT
; Input:   A = character code
; Changes: none

                include "chput.asm"

;--------------------------------
; $0018 OUTDO
; Function : Output to the current output channel
; Input    : A - the character; PRTFLG - 0: the screen, else the printer
; Remark   : H_OUTD comes first (disk BASIC's file output hooks in there)
; Registers: F; A too for a graphic character to a printer that is not
;            an MSX printer (see OUTDLP)
; The body is BASIC's (basic/).

        IF VDP != TMS99X8
;--------------------------------
; $013B WSLREG
; Function : Writes value to the primary slot register
; Input    : A  - value value to (see RSLREG)
wslreg:
                out     (PSL_STAT),a
                ret
; At $14xx, as on the originals: a program that means the sub-ROM's SETPAG, but calls $013D here, gets the high byte as an INC D and then
; RDVDP, and comes back.
        IF ($ / 256) != $14
                error   "wslreg is not at $14xx"
        ENDIF

        ENDIF
;--------------------------------
; The Japanese half of OUTDLP ($014D, bios_outdlp in basic/): a code from $80 up for a printer that is not an MSX one.
; Input    : A  - the code
; Output   : A  - what to print: a hiragana becomes the katakana of the same sound, $80-$85 a space
; Registers: F
        IF LOCALE_CHSET = LOCAL_CHSET_JP
outdlp_kana:
                or      a
                ret     p
                cp      $86
                jr      c,outdlp_blank
                cp      $A0
                jr      c,outdlp_flip
                cp      $E0
                ret     c
outdlp_flip:
                xor     $20             ; $86-$9F: $A6-$BF, $E0-$FF: $C0-$DF
                ret
outdlp_blank:
                ld      a,' '
                ret
        ENDIF

;--------------------------------
; $00A5 LPTOUT
; Function : Sends one character to printer
; Input    : A  - ASCII-code of character to send
; Output   : C-flag set if failed
; Registers: F

lptout:
                call    H_LPTO
                push    af
lptout_wait:
                call    breakx
                jr      c,lptout_abort
                call    lptstt
                jr      z,lptout_wait
                pop     af
                jr      lptout_write

lptout_abort:
                ld      a,13
                call    lptout_write
                xor     a
                ld      (LPTPOS),a
                pop     af
                scf
                ret

lptout_write:
                push    af
                out     (PRN_DATA),a
                ld      a,0
                out     (PRN_STAT),a
                cpl
                out     (PRN_STAT),a
                pop     af
                and     a
                ret

;--------------------------------
; $00A8 LPTSTT
; Function : Tests printer status
; Output   : A  - #FF and Z-flag reset if printer is ready
;                 #00 and Z-flag set if not ready
; Registers: AF

lptstt:
                call    H_LPTS
                in      a,(PRN_STAT)
                rra
                rra                     ; Cy = busy
                ccf
                sbc     a,a             ; ready: A = $FF, F = $BB; busy: A = 0, F = $42
                ret

                include "cnvchr.asm"

;--------------------------------
; $00B7 BREAKX
; Tests status of CTRL-STOP.
; This routine reads the keyboard status from the hardware, so its result
; will be accurate even if interrupts have been disabled for a while.
; Output:  CF set if CTRL-STOP is pressed; then the key buffer is also
;          emptied and STOP is marked as down in OLDKEY
; Changes: AF
breakx:
                in      a,(GIO_REGS)
                and     $F0
                or      $07
                out     (GIO_REGS),a
                in      a,(KBD_STAT)
                and     $10             ; check STOP, also resets CF
                ret     nz              ; some programs like to return with $10

                in      a,(GIO_REGS)
                dec     a               ; row 6
                out     (GIO_REGS),a
                in      a,(KBD_STAT)
                and     $02             ; check CTRL, also resets CF
                ret     nz

                push    hl
                call    kilbuf
                ld      hl,OLDKEY+7
                res     4,(hl)          ; STOP is down
                pop     hl
                scf
                ret

;--------------------------------
; $00BA ISCNTC, $00BD CKCNTC
; Function: BASIC's test for a break (STOP or CTRL+STOP, flagged in INTFLG
;           by the interrupt). C-BIOS has no BASIC to break, so this is
;           the answer with no break pending: A = 0, Z, H and P/V set, and
;           interrupts on.
; Registers: AF
; The body is BASIC's (basic/).

;--------------------------------
; $00C6 POSIT
; Sets cursor position.
; Input:   H = column
;          L = row
; Output:  TTYPOS = the column, from 0
; Changes: AF
; It goes out as ESC, Y, the row and the column through OUTDO, so a hook of
; OUTDO or CHPUT sees it. In SCREEN 2 and up CHPUT, and so POSIT, does nothing.
posit:
                ld      a,27
                rst     $18
                ld      a,'Y'
                rst     $18
                ld      a,l
                add     a,$1F
                rst     $18
                ld      a,h
                add     a,$1F
                rst     $18
                ret

;--------------------------------
; $00C9 FNKSB
; Function : Draws the function key line when it is on (CNSDFG not 0), as
;            DSPFNK; when it is off, does nothing
; Registers: All
fnksb:
                ld      a,(CNSDFG)
                or      a
                ret     z
                                        ; on into DSPFNK

;--------------------------------
; $00CF DSPFNK
; Function : Turns the function key line on (CNSDFG := $FF) and draws it on
;            row CRTCNT, in the text width's span: the labels of keys 1-5,
;            or 6-10 while SHIFT is down (FNKSWI := 1 or 0), each in a slot
;            of (LINLEN + 1) / 5 cells and cut to one cell less
; Registers: All
; Remark   : A label's $01 makes the next character of $40-$5F a graphic
;            one; control codes show as spaces. With the cursor on the key
;            line's row, the rows above it first scroll up one, and the
;            cursor with them. SCREEN 2 and up: only CNSDFG is set.
dspfnk:
                call    H_DSPF
        IF VDP != TMS99X8
                ld      de,(CSRY)       ; E = CSRY; HL is kept
                ld      a,(CRTCNT)
                cp      e
                ld      de,chput_shown
                jr      nz,dspfnk_sub
                push    hl              ; the text scrolls up: CHPUT's end shows the
                push    de              ; cursor in its new place and takes these back
                push    bc
                push    af
                push    de
dspfnk_sub:
                push    ix              ; the sub-ROM's DSPFNK
                ld      ix,$011D
                jp      subrom
        ELSE
                ld      a,$FF
                call    fnk_span        ; HL = the span's first cell
                push    hl
                call    z,dspfnk_scroll ; the cursor is on the key line's row
                pop     hl
                call    setwrt
                ld      a,(LINLEN)
                inc     a
                ld      b,-1
dspfnk_slot:
                inc     b
                sub     5
                jr      nc,dspfnk_slot  ; B = the slot
                inc     b
                dec     b
                ret     z               ; LINLEN 1-3: no room for labels
                ld      de,FNKSTR
                ld      a,(NEWKEY+6)
                and     1               ; 0: SHIFT is down
                ld      (FNKSWI),a
                jr      nz,dspfnk_keys
                ld      de,FNKSTR+5*16
dspfnk_keys:
                ld      c,5
dspfnk_key:
                push    bc
                push    de
                jr      dspfnk_first    ; a label shows in slot - 1 cells
dspfnk_char:
                ld      a,(de)
                or      a
                jr      z,dspfnk_code   ; the label's end: spaces after it
                inc     de
dspfnk_code:
                call    cnvchr          ; a graphic header left from before counts for the first label
                jr      nc,dspfnk_char  ; a header takes no cell
                jr      nz,dspfnk_put   ; a graphic character
                cp      $20
                jr      nc,dspfnk_put
                ld      a,' '           ; a control code shows as a space
dspfnk_put:
                out     (VDP_DATA),a
dspfnk_first:
                djnz    dspfnk_char
                pop     de
                pop     bc
                inc     de
                ld      a,e
                or      $0F
                ld      e,a             ; the next label: FNKSTR's start
                                        ; addresses all end in $F
                dec     c
                ret     z
                ld      a,' '           ; the slot's last cell
                out     (VDP_DATA),a
                jr      dspfnk_key
        ENDIF

;--------------------------------
; $00CC ERAFNK
; Function : Turns the function key line off (CNSDFG := 0), blanks its span
;            on row CRTCNT and marks the row in LINTTB
; Output   : A - LINLEN (SCREEN 0 and 1)
; Registers: AF, DE
; Remark   : SCREEN 2 and up: only CNSDFG is cleared.
erafnk:
                call    H_ERAF
                push    bc
                push    hl
                call    erafnk_row
                pop     hl
                pop     bc
                ret

erafnk_row:
                xor     a
                call    fnk_span        ; A = CRTCNT
                call    inlin_linttb
                ld      (hl),$AF        ; a blanked row: not linked
                ld      a,(LINLEN)
                ret

; Sets CNSDFG to A. In SCREEN 2 and up it then returns from its caller;
; else it blanks the key line's span: LINLEN cells of row CRTCNT from the
; left margin.
; Output   : HL = the VRAM address of the span's first cell; A = CRTCNT,
;            Z if the cursor is on its row; DE = the cursor (E row, D column)
; Registers: AF, BC, DE, HL
fnk_span:
                ld      (CNSDFG),a
                call    text_mode
                jr      c,fnk_span_text
                inc     sp              ; SCREEN 2 and up: done, HL kept
                inc     sp
                ret
fnk_span_text:
                ld      hl,(CSRY)
                ld      a,(CRTCNT)
                cp      l               ; Z: the cursor is on the key row
                push    hl
                push    af
                ld      l,a
                ld      h,1
                ld      (CSRY),hl       ; column 1 of row CRTCNT
        IF VDP = TMS99X8
                call    chput_esc_k_fill
        ELSE
                call    chput_esc_k_area
                ld      a,32
                call    filvrm          ; always in page 0
        ENDIF
                pop     af              ; A = CRTCNT, Z kept
                pop     de              ; E = CSRY, D = CSRX
                ld      (CSRY),de
                ret

;--------------------------------
; $00D2 TOTEXT
; In a graphic mode, switches to the screen mode in OLDSCR (normally the
; last text mode) through CHGMOD; in SCREEN 0 and 1 does nothing.
; Input: SCRMOD, OLDSCR
; Changes: all
totext:
                call    text_mode
                ret     c
                ld      a,(OLDSCR)
                call    H_TOTE
        IF VDP = TMS99X8
                jp      chgmod          ; back to the mode in OLDSCR
        ELSE
                call    chgmod
                ei
                ret
        ENDIF








;--------------------------------
; $00C0 BEEP
; Function : Sounds a short beep, then resets the sound system with GICINI;
;            on MSX2 and newer the sub-ROM's BEEP, with SET BEEP's sound
; Registers: AF, BC, E; on MSX2 and newer AF, BC, DE, HL
; Remark   : Interrupts are on during the beep and, but for an MSX2+,
;            afterwards.
beep:
        IF VDP != TMS99X8
                push    ix
                ld      ix,$017D
extrom_ix:
                call    extrom
                pop     ix
                ret

; GTPAD 8-19 ends here. IX is kept: a compiled C function counts on it.
gtpad_newpad:
                push    ix
                ld      ix,$01AD        ; NEWPAD
                jr      extrom_ix
        ELSE
                xor     a
                ld      e,$55           ; channel A's tone period: $055
                call    wrtpsg
                ld      e,a             ; 0
                inc     a
                call    wrtpsg
                ld      a,7
                ld      e,$BE           ; tone A only
                call    wrtpsg
                ld      e,a             ; volume 7
                inc     a
                call    wrtpsg
                ld      bc,4900         ; about 42 ms
beep_wait:
                dec     bc
                ld      a,b
                or      c
                jr      nz,beep_wait
                                        ; on into GICINI
        ENDIF

;--------------------------------
; $0090 GICINI  Initialize Sound IC
; Function : Initialises the PSG and the PLAY state: the volumes R8-R10 := 0,
;            then R7 := $B8 (tones on, noise off, port A in, port B out);
;            queues 0-2 emptied, at QUEUES (size $7F, VOICAQ, VOICBQ,
;            VOICCQ); MUSICF and PLYCNT := 0; the three voice buffers from
;            VCBA cleared, but for PLAY's defaults in bytes 15-19 (octave 4,
;            length 4, tempo 120, volume 8, the envelope period $FF)
; Registers: None
; Remark   : Interrupts are on afterwards.
gicini:
                push    hl
                push    de
                push    bc
                push    af
                ld      e,$00
                ld      hl,MUSICF       ; MUSICF, PLYCNT and the voice buffers
                ld      b,2+3*37
gicini_clr:     ld      (hl),e          ; 0
                inc     hl
                djnz    gicini_clr
                ld      a,$07           ; amplitudes 8, 9 and 10: silent
gicini_amp:     inc     a
                call    wrtpsg
                cp      $0A
                jr      nz,gicini_amp
                ld      e,$B8           ; then the mixer: tone on, noise off,
                sub     3               ; port A in, B out
                call    wrtpsg
                ld      hl,VCBA+15
                ld      de,37-4
                ld      bc,$0304
gicini_vcb:     ld      (hl),c          ; octave 4
                inc     hl
                ld      (hl),c          ; length 4
                inc     hl
                ld      (hl),120        ; tempo
                inc     hl
                ld      (hl),$88        ; volume 8
                inc     hl
                ld      (hl),$FF        ; envelope period
                add     hl,de
                djnz    gicini_vcb
                ld      hl,(QUEUES)     ; the queue table
                ld      de,VOICAQ
                ld      b,3
gicini_que:     xor     a
                ld      (hl),a          ; put
                inc     hl
                ld      (hl),a          ; get
                inc     hl
                ld      (hl),a          ; back
                inc     hl
                ld      (hl),$7F        ; size
                inc     hl
                ld      (hl),e
                inc     hl
                ld      (hl),d          ; the buffer
                inc     hl
                ld      a,e
                add     a,$80           ; the next voice's buffer
                ld      e,a
                adc     a,d
                sub     e
                ld      d,a
                djnz    gicini_que
                pop     af
                pop     bc
                pop     de
                pop     hl
                ret                     ; WRTPSG left interrupts on

;--------------------------------
; $0093 WRTPSG
; Function : Writes data to PSG-register
; Input    : A  - PSG register number
;            E  - data write
wrtpsg:
                di
                out     (PSG_REGS),a
                push    af
                ld      a,e
                out     (PSG_DATA),a
                ei
                pop     af
                ret

;--------------------------------
; PSG register 15 := (R15 AND D) OR E, then read register 14 (the joystick
; port). Changes: AF
trg_read:
                ld      a,$0F
                call    rdpsg           ; R15 stays selected
                and     d
                or      e
                out     (PSG_DATA),a
                ld      a,$0E
                ; fall through

;--------------------------------
; $0096 RDPSG
; Function : Reads value from PSG-register
; Input    : A  - PSG-register read
; Output   : A  - value read
rdpsg:
                out     (PSG_REGS),a
                in      a,(PSG_STAT)
                ret

;--------------------------------
; $0135 CHGSND
; Write to the 1-bit sound port.
; Input:   A = zero to set sound state to 0, non-zero to set sound state to 1
; Changes: AF
chgsnd:
                and     a               ; A = 0: Z, H and P/V set
                ld      a,$0E           ; $0E = command to reset bit 7
chgsnd_ppi:                             ; Z: the command A, else the one that sets the bit
                jr      z,chgsnd_write
                inc     a               ; $0F = command to set bit 7
chgsnd_write:
                out     (PPI_REGS),a    ; set/reset bit of port C
                ret

;--------------------------------
; $0138 RSLREG
; Function : Reads the primary slot register
; Output   : A  - for the value which was read
;            33221100
;            ||||||- Pagina 0 (#0000-#3FFF)
;            ||||--- Pagina 1 (#4000-#7FFF)
;            ||----- Pagina 2 (#8000-#BFFF)
;            ------- Pagina 3 (#C000-#FFFF)
; Registers: A
rslreg:
                in      a,(PSL_STAT)
                ret

        IF VDP = TMS99X8
;--------------------------------
; $013B WSLREG
; Function : Writes value to the primary slot register
; Input    : A  - value value to (see RSLREG)
wslreg:
                out     (PSL_STAT),a
                ret
        ENDIF

;--------------------------------
; $013E RDVDP
; Function : Reads VDP status register
; Output   : A  - Value which was read
; Registers: A
rdvdp:
                in      a,(VDP_STAT)
                ret

;--------------------------------
;0141h SNSMAT
; Function : Returns the value of the specified line from the keyboard matrix
; Input    : A  - for the specified line
; Output   : A  - for data (the bit corresponding to the pressed key will be 0)
;            C  - the line number
; Registers: AF, C
snsmat:
                di
                ld      c,a             ; C returns the row
                in      a,(GIO_REGS)
                and     $F0
                add     a,c             ; F returns this addition's flags
                out     (GIO_REGS),a
                in      a,(KBD_STAT)
                ei
                ret

;--------------------------------
; $0144 PHYDIO
; Executes I/O for mass-storage media like diskettes.
; All this routine does is call H_PHYD, which should be installed by the main
; disk ROM.
; Input:     B  = number of sectors to save/load
;            C  = media ID of the disk
;            DE = begin sector
;            HL = begin address in memory
; Changes:   all but HL
; Remark:    Before the call is called, the Z-flag must be reset, and the
;            execution address which was in HL must be at the last stack address
;            HL is kept: the disk ROM's DSKIO may change it.
phydio:
                push    hl
                call    H_PHYD
                pop     hl
                ret

;--------------------------------
; $0147 FORMAT
; Initialises mass-storage media like formatting of diskettes.
; All this routine does is call H_FORM, which should be installed by the main
; disk ROM.
; Changes:   all
format:
                call    H_FORM
                ret

;--------------------------------
; $014A ISFLIO
; Function : Tests if I/O to device is taking place
; Output   : A  - #00 if not taking place
;             not #00 if taking place
;            F  - Z set if not taking place
; Registers: AF
; The body is BASIC's (basic/).

;--------------------------------
; $00D5 GTSTCK
; Function : Returns the joystick status
; Input    : A  - Joystick number to test (0 = cursors, 1 = port 1, 2 = port 2;
;                 3-$80 port 1, $81-$FF the cursors)
; Output   : A  - Direction,D = $00(when A=0)
; Registers: All
gtstck:
                push    bc
                dec     a
                jp      p,joy_stc1      ; 1-$80: a joystick

                ld      a,$08
                call    snsmat
                rrca
                rrca
                rrca
                rrca
                cpl
                and     $0F             ; 0000RDUL

                push    hl
                ld      d,0
                ld      e,a
                push    de
                ; The joystick's order, 0000RLDU.
                rrca                    ; L0000RDU
                ld      c,a
                and     $04
                add     a,c             ; L000R0DU
                jp      p,gtstck_get
                sub     $80 - $04       ; L to bit 2
                jr      gtstck_get

joy_stc1:
;PSG reg 15h
;0J001111
;PSG reg 14h
;00BARLDU
                push    hl
                push    de

                ld      e,$00
                dec     a
                jr      nz,sel_stc1     ; port 1 but for A = 2
                set     6,e             ; select stick 2
sel_stc1:
                ld      d,$BF
                di
                call    trg_read
                ei
                cpl
                and     $0F             ; 0000RLDU

gtstck_get:
                ld      hl,joypos_tbl
                ld      b,0
                ld      c,a
                add     hl,bc
                ld      a,(hl)
                pop     de
                pop     hl

                pop     bc
                and     a
                ret

joypos_tbl:
                ;         0   1   2   3   4   5   6   7
                db      $00,$01,$05,$00,$07,$08,$06,$07
                ;         8   9   A   B   C   D   E   F
                db      $03,$02,$04,$03,$00,$01,$05,$00


;--------------------------------
; Keyboard (spacebar): GTTRIG 0 and $81-$FF, and TRGFLG's scan
gttrig_space:
                push    bc
                ld      a,$08
                call    snsmat          ; bit0 = 0 -> space pressed
                pop     bc
                rrca                    ; Cy: space not pressed
                ccf
                sbc     a,a             ; pressed: A = $FF, else 0
                ret


;--------------------------------
; $00D8 GTTRIG
; Function : Returns current trigger status
; Input    : A  - trigger button to test
;            0 = spacebar
;            1 = port 1, button A
;            2 = port 2, button A
;            3 = port 1, button B
;            4 = port 2, button B
;            5-$80: an odd one port 1, an even one port 2, button B;
;            $81-$FF: the spacebar
; Output   : A  - #00 trigger button not pressed
;                 #FF trigger button pressed
; Note     : Some programs rely on ZF to be set according to the value in A.
; Registers: All
gttrig:
                dec     a               ; A - 1: bit 0 the port
                jp      m,gttrig_space  ; 0 and $81-$FF
; Joystick triggers
                di
                push    de
                ld      e,$03   ; enable trig A+B of stick 1
                ld      b,a
                and     $01
                jr      z,sel_trig1
                ld      e,$4C   ; enable trig A+B of stick 2 and select stick 2
sel_trig1:
                ld      a,b
                ld      b,$10           ; button A for 1 and 2
                cp      $02
                jr      c,istrg_a
                ld      b,$20           ; button B for 3 and up
istrg_a:
                ld      d,$BF
                call    trg_read
                ei
                pop     de
                and     b               ; Z: pressed
                sub     1               ; Cy: pressed
                sbc     a,a             ; pressed: A = $FF, else 0
                ret


;--------------------------------
; $00F6 LFTQ
; Give the number of bytes left in a queue.
; In:      A  = queue number
; Out:     HL = number of bytes left
;          B  = the next put position, (putpos + 1) & size
;          C  = the get position
; Changes: AF, BC, HL
lftq:
                call    calc_queue_address
                ld      a,(hl)          ; put position
                inc     a
                inc     hl
                ld      c,(hl)          ; C = get position
                inc     hl
                inc     hl
                and     (hl)
                ld      b,a             ; B = (putpos + 1) & size
                ld      a,c
                sub     b
                and     (hl)            ; (getpos - B) & size
                ld      l,a
                ld      h,$00           ; Queues are smaller than 256 bytes.
                ret

;--------------------------------
; $00F9 PUTQ
; Put a byte in a queue.
; In:      A  = queue number
;          E  = data
; Out:     ZF = set if the queue is full; then B = the put position,
;          C = the get position, HL = the queue's entry + 3
; Changes: AF, BC, HL
putq:
                call    calc_queue_address
                ld      b,(hl)          ; put position
                ld      a,b
                inc     a
                push    hl
                inc     hl
                ld      c,(hl)          ; C = get position
                inc     hl
                inc     hl
                and     (hl)            ; A = (putpos + 1) & size
                cp      c
                jr      z,putq_full     ; it would reach get: full
                inc     hl
                ld      c,a
                ld      a,(hl)          ; the buffer address
                inc     hl
                ld      h,(hl)
                ld      l,a
                ld      b,0
                add     hl,bc
                ld      (hl),e          ; the byte goes at the new put position
                pop     hl
                ld      (hl),c          ; ZF is still clear from the cp
                ret
putq_full:
                inc     sp              ; drop the entry: HL stays at its size
                inc     sp
                ret

                ; Calculate the address to the start of queue control block.
                ; A = queue number
calc_queue_address:
                ld      hl,(QUEUES)     ; See QUETAB in systemvars.asm.
                ld      b,a             ; (queue number * 6)
                rlca
                rlca
                add     a,b
                add     a,b
                ld      c,a
                ld      b,0
                add     hl,bc
                ret

;--------------------------------
; $0150 GETVCP
; Returns pointer to a variable at offset 2 in a voice structure.
; TODO: find out the purpose of this variable.
; Address  : #0150
; Function : Returns pointer to play queue
; Input    : A  - Channel number
; Output   : HL - Pointer
; Registers: AF
; Remark   : Only used to play music in background
getvcp:
                ld      l,2
                jr      getvc2_a

;--------------------------------
; $0153 GETVC2
; Returns pointer to a given variable in a voice structure.
; Input    : L        - Pointer in play buffer
;            (VOICEN) - Voice structure number
; Output   : HL - Pointer
; Registers: AF
getvc2:
                ld      a,(VOICEN)
getvc2_a:
                push    de
                ld      d,0
                ld      e,l
                ld      hl,VCBA
                add     hl,de
                ld      e,37            ; Size of a structure
                or      a
                jr      z,getvc2_exit
getvc2_loop:
                add     hl,de
                dec     a
                jr      nz,getvc2_loop  ; ends with the flags of the last dec a
getvc2_exit:
                pop     de
                ret

;--------------------------------
; $0156 KILBUF
; Empties the keyboard buffer.
; Changes: HL
kilbuf:
                ld      hl,(PUTPNT)     ; empty at the put side
                ld      (GETPNT),hl
                ret

;--------------------------------
; Interrupt routine ($0038h)
;--------------------------------
; some games uses Reg.R and the routine affects the register's value.
; if you want to add something to the routine,please try the following first
;
; Riseout , Replicart

; Keyboard timing as on real MSX: the keyboard is scanned every KEY_SCAN
; interrupts, a held key repeats after KEY_DELAY scans and then every
; KEY_REPEAT scans. MSX2 and later machines pick the values that give about
; the same timing at 50 and 60 Hz.
        IF MODEL_MSX = MODEL_MSX1
KEY_SCAN:       equ     3
KEY_DELAY:      equ     13
KEY_REPEAT:     equ     1
        ELSE
        IF LOCALE_INT = LOCAL_INT_50HZ
KEY_SCAN:       equ     1
KEY_DELAY:      equ     32
KEY_REPEAT:     equ     2
        ELSE
KEY_SCAN:       equ     2
KEY_DELAY:      equ     20
KEY_REPEAT:     equ     1
        ENDIF
        ENDIF

; The keyboard: the number of the first of the letters a-z, when they stand in order, and whether there is an accent
; key, with GRAPH and CODE beside it.
        IF LOCALE_KBD = LOCAL_KBD_US OR LOCALE_KBD = LOCAL_KBD_UK
SCODE_LETTERS:  equ     22
KEY_ACCENTS:    equ     1
KEY_KANA:       equ     0
        ELSE
KEY_ACCENTS:    equ     0
        IF LOCALE_KBD = LOCAL_KBD_JP
KEY_KANA:       equ     1
SCODE_LETTERS:  equ     22
        ELSE
KEY_KANA:       equ     0
SCODE_LETTERS:  equ     48              ; their tables have all 48 keys
        ENDIF
        ENDIF

; The trap at HL (a TRPTBL entry), when on, had its event. One that waits
; already changes nothing. When the trap is not stopped or in its handler
; either, it counts in ONGSBF: the events that BASIC can serve.
; Changes: AF; A is 0 or 4 when the trap is on
trap_event:
                ld      a,(hl)
                and     5
                dec     a
                ret     nz
                set     2,(hl)
                bit     1,(hl)
                ret     nz
; trap_pend: an event waits: BASIC's run loop looks at the traps. BASIC calls it too; it has to be in page 0, as the
; interrupt comes while another slot is in page 1. Changes: F
trap_pend:
                push    hl
                ld      hl,ONGSBF
                inc     (hl)
                pop     hl
                ret

; TRGFLG's bits of STRIG 0-4, in TRPTBL's order.
trg_trap:       db      $01,$10,$40,$20,$80

keyint:
                push    hl
                push    de
                push    bc
                push    af
                exx
                ex      af,af'
                push    hl
                push    de
                push    bc
                push    af
                push    iy
                push    ix

        IF MODEL_MSX = MODEL_MSXTR
                ; The built-in MSX-MIDI: a waiting byte or the timer calls its
                ; hook on any interrupt, even with its own interrupt off. H.MDIN
                ; must read the byte, H.MDTM must write to port $EA.
                in      a,(MIDI_STAT)
                and     $02
                call    nz,H_MDIN
                in      a,(MIDI_STAT)
                and     $80
                call    nz,H_MDTM
        ENDIF
                call    H_KEYI
        IF MODEL_MSX = MODEL_MSXTR
                call    vdp_status      ; a call: a cartridge looks for one behind H.KEYI's (turbor.asm)
        ELSE
                in      a,(VDP_STAT)
        ENDIF
                or      a
                ld      (STATFL),a      ; save status
                jp      p,int_end       ; exit if this is not the VDP int
                call    H_TIMI

                ; BASIC's traps: SPRITE on a collision, INTERVAL when INTCNT,
                ; counted down every frame, runs out (then it starts again
                ; from INTVAL).
                ld      hl,TRPTBL + 11*3
                ld      a,(STATFL)
                and     $20
                call    nz,trap_event
                ld      hl,(INTCNT)
                dec     hl
                ld      a,h
                or      l
                jr      nz,int_cnt
                ld      hl,TRPTBL + 17*3
                call    trap_event
                ld      hl,(INTVAL)
int_cnt:
                ld      (INTCNT),hl

                ld      hl,(JIFFY)
                inc     hl
                ld      (JIFFY),hl

                ld      a,(MUSICF)
                or      a
                call    nz,music        ; the background music (PLAY's queues)

                ; TODO: It seems unsafe to me to already allow interrupts
                ;       while this one is still busy: possible interference
                ;       between two interrupts and also the amount of stack
                ;       space claimed is a lot.
                ;ei

                ; Riseout needs that count of RegR in the routine is not
                ; even number
                ; nop

                xor     a
                ld      (CLIKFL),a

                ; Scan the keyboard every KEY_SCAN interrupts.
                ld      hl,SCNCNT
                dec     (hl)
                jp      nz,int_end
                ld      (hl),KEY_SCAN

                ; TRGFLG: bit 0 the space bar, bits 4 and 5 port 1's
                ; triggers A and B, bits 6 and 7 port 2's; 1 = released.
                ; Port 2 stays selected, with R15's bit 7 (the kana lamp)
                ; kept and every trigger pin high.
                ld      de,$BF03        ; port 1, its trigger pins high
                call    trg_read
                and     $30
                ld      b,a             ; port 1's triggers: bits 4 and 5
                ld      de,$C04F        ; port 2, every trigger pin high
                call    trg_read
                add     a,a
                add     a,a
                and     d               ; port 2's triggers: bits 6 and 7
                or      b
                ld      b,a
                call    gttrig_space    ; $FF: space pressed, else 0; keeps BC
                inc     a               ; bit 0: 1 = released
                or      b
                ; STRIG 0-4: a trigger pressed now and released at the last
                ; scan raises its trap.
                ld      hl,TRGFLG
                ld      c,(hl)
                ld      (hl),a
                cpl
                and     c
                ld      c,a             ; C = the triggers just pressed
                ld      de,trg_trap
                ld      hl,TRPTBL + 12*3
                ld      b,5
int_strig:
                ld      a,(de)
                and     c
                call    nz,trap_event
                inc     de
                inc     hl
                inc     hl
                inc     hl
                djnz    int_strig

                ; Scan the keys. When KEYBUF is empty then, decrement REPCNT to
                ; see if auto-repeating should be started.  The user program
                ; needs to continuously read characters to allow repetition.
                call    kscan
                jp      nz,int_end
                ld      hl,REPCNT
                dec     (hl)
                jp      nz,int_end
                ld      hl,OLDKEY
                ld      bc,$0BFF
clear_oldkey:
                ld      (hl),c
                inc     hl
                djnz    clear_oldkey
                ; Compare against the matrix key_in just read: a second read
                ; could catch a key pressed in between, which would then get
                ; the repeat delay below instead of the delay of a new key.
                call    key_cmp
                ld      a,KEY_REPEAT
                ld      (REPCNT),a

                jp      int_end         ; at its fixed place, $0D02

;--------------------------------
; 0066h NMI interrupt
nmi:
                call    H_NMI
                retn

;--------------------------------
; Get buffer from keyboard input
key_in:
                in      a,(GIO_REGS)
                and     $F0
                ld      c,a
                ld      b,11
                ld      hl,NEWKEY
key_in_lp:
                ld      a,c
                out     (GIO_REGS),a
                in      a,(KBD_STAT)
                ld      (hl),a
                inc     hl
                inc     c
                djnz    key_in_lp

key_cmp:
                ld      de,NEWKEY
                ld      c,11
key_chk_lp:
                ld      hl,OLDKEY - NEWKEY
                add     hl,de
                ld      a,(de)
                cp      (hl)
                jr      z,key_row_next  ; Row unchanged: no new key.
                ld      b,a
                ; Row changed: set the auto-repeat delay.
                ld      a,KEY_DELAY
                ld      (REPCNT),a
                ld      a,b
                cpl
                and     (hl)            ; the keys just pressed
                ld      (hl),b
                ld      b,$08
key_bit_lp:
                rrca
                call    c,key_store
                djnz    key_bit_lp
key_row_next:
                inc     de
                dec     c
                jr      nz,key_chk_lp
                ld      b,c             ; (KSCAN gives B = 0)
                ret

; A key was pressed: row 11 - C, bit 8 - B. Keeps AF, BC, DE.
key_store:
                push    af
                push    bc
                push    de
                ; 8 * C + B numbers the keys in scan order: F1-F3 (row 6 bits
                ; 5-7) and F4-F5 (row 7 bits 0-1) are 43 down to 39.
                ld      a,c
                add     a,a
                add     a,a
                add     a,a
                add     a,b
                cpl
                add     a,44            ; F1-F5: 0-4
                cp      5
                jr      nc,kb_other
                ld      hl,NEWKEY+6
                bit     0,(hl)
                jr      nz,put_key_fnk
                add     a,5             ; SHIFT: F6-F10
put_key_fnk:
                ; A program runs (CURLIN not $FFFF) and FNKFLG of the key is
                ; set: the key is trapped instead of typed.
                ld      hl,(CURLIN)
                inc     l
                jr      nz,put_key_fnk_run
                inc     h
                jr      z,put_key_fnk_type
put_key_fnk_run:
                ld      h,FNKFLG >> 8
                add     a,FNKFLG & $FF
                ld      l,a
                sub     FNKFLG & $FF    ; (keeps HL)
                inc     (hl)
                dec     (hl)
                jr      z,put_key_fnk_type
                ; HL := its TRPTBL entry, FNKFLG + n + (TRPTBL - FNKFLG) + 2n
                add     a,a
                add     a,l
                add     a,(TRPTBL - FNKFLG) & $FF
                ld      l,a
                inc     h               ; (always a carry)
                call    trap_event
                jp      kb_done
put_key_fnk_type:
                add     a,a
                add     a,a
                add     a,a
                add     a,a
                add     a,FNKSTR & $FF
                ld      l,a
                adc     a,FNKSTR >> 8
                sub     l
                ld      h,a             ; HL = the key's text in FNKSTR
put_key_fnk_lp:
                ld      a,(hl)
                and     a
                jp      z,kb_done
                push    hl
                call    key_put_into_buf
                pop     hl
                inc     hl
                jr      put_key_fnk_lp

; Not F1-F10. A + 53 is the key's number, 8 * row + bit.
kb_other:
                add     a,53
                ld      e,a
                ld      d,0
                ld      a,(NEWKEY + 6)
                ld      b,a             ; bit 0 SHIFT, 1 CTRL, 2 GRAPH, 4 CODE: 0 when held
                ld      a,e
                sub     48
                jr      c,kb_char
                sub     10
                jr      c,kb_row6
                ; Rows 7-10. HOME is $0B, SHIFT+HOME is $0C (CLS): the one key
                ; here with a SHIFT variant.
                ld      e,a
                ld      hl,scode_tbl_otherkeys
                add     hl,de
                ld      a,(hl)
                cp      $0B
                jr      nz,kb_stop
                rr      b               ; carry set: SHIFT not pressed
                sbc     a,a             ; A := $FF if not pressed, else $00
                add     a,$0C
kb_stop:
                ; STOP is $03. CTRL+STOP queues ^C and sets INTFLG to 3,
                ; STOP alone queues nothing and sets INTFLG to 4.
                cp      $03
                jp      nz,kb_put
                bit     1,b
                jr      z,kb_intflg
                inc     a
kb_intflg:
                ld      (INTFLG),a      ; (keeps the flags)
                jr      z,kb_put
kb_click:
                call    click           ; nothing typed, but heard
                jr      kb_done

kb_row6:
                cp      51 - 58         ; CAPS; the others here only change what a key types
                call    z,caps_toggle
        IF KEY_KANA
                ld      a,e
                cp      52
        IF VDP != TMS99X8
                jr      z,kb_kana_key
        ELSE
                jr      nz,kb_done
                ; KANA: the lock KANAST, $FF or 0, and its lamp, on when bit 7 of R15 is 0.
                ld      hl,KANAST
                ld      a,(hl)
                cpl
                ld      (hl),a
                cpl
                and     $80
                ld      e,a
                ld      d,$7F
                call    trg_read
        ENDIF
        ENDIF
                jr      kb_done

; Rows 0-5: E = the key's number.
kb_char:
        IF KEY_ACCENTS
                ld      a,e
                cp      21
                jr      nz,kb_no_accent
                ; The accent key: KANAST := 1, 1 more with SHIFT, 2 more with CODE.
                ; The next letter gets the accent.
                ld      a,b
                cpl
                and     $11
                cp      $10
                jr      c,kb_accent
                sub     $0E
kb_accent:
                inc     a
                ld      (KANAST),a
                jr      kb_click
kb_no_accent:
                ; GRAPH or CODE, which count without CTRL only: the character with this key
                ; stands in a table by character. GRAPH goes before CODE.
                bit     1,b
                jr      z,kb_plain
                ld      a,b
                and     $14
                cp      $14
                jr      z,kb_plain
                ld      a,e
                bit     2,b
                jr      z,kb_graph
                add     a,96
kb_graph:
                bit     0,b
                jr      nz,kb_find
                add     a,48
kb_find:
                ld      hl,scode_tbl_char
                ld      bc,158
                cpir
                jr      nz,kb_done     ; no character has it
                ld      a,c             ; 157 is $FE, 31 is $80, 30 is $1F, 0 is $01
                inc     a
                cp      $20
                jr      c,kb_symbol
                add     a,$60
                jr      kb_case
kb_symbol:
                ; $01-$1F are typed as $01 and the character + $40.
                push    af
                ld      a,1
                call    key_put_into_buf
                pop     af
                add     a,$40
        ENDIF
        IF KEY_KANA
                ; CTRL goes before GRAPH, GRAPH before KANA.
                bit     1,b
                jr      z,kb_plain
                bit     2,b
                jr      nz,kb_kana
                ld      hl,scode_tbl_graph
                add     hl,de
                ld      a,(hl)
                cp      $20
                jr      nc,kb_put
                and     a
                jr      z,kb_done
kb_symbol:
                ; $01-$1F are typed as $01 and the character + $40.
                push    af
                ld      a,1
                call    key_put_typed
                pop     af
                add     a,$40
                jr      kb_put

kb_kana:
                ld      a,(KANAST)
                and     a
                jr      z,kb_plain
                ld      hl,scode_tbl_kana
                ld      a,(KANAMD)
                and     a
                jr      z,kb_kana_get
                ld      hl,scode_tbl_kana_jis
kb_kana_get:
                push    hl
                add     hl,de
                ld      a,(hl)
                pop     hl
                bit     0,b
                jr      nz,kb_kana_caps
                ; SHIFT: the small letters and the marks.
                ld      e,48
                add     hl,de
                ld      bc,15
                cpir
                jr      nz,kb_kana_caps
                ld      c,14
                add     hl,bc
                ld      a,(hl)
kb_kana_caps:
                ; CAPS LOCK: katakana, 32 codes from the hiragana $80-$9F and $E0-$FF.
                ld      e,a
                ld      a,(CAPST)
                and     a
                ld      a,e
                jr      z,kb_put
                add     a,a
                xor     e
                and     $40             ; bits 5 and 6 differ: a mark
                ld      a,e
                jr      nz,kb_put
                xor     $20
        ENDIF
        IF KEY_ACCENTS + KEY_KANA = 0
                jr      kb_plain
        ENDIF
kb_put:
                call    key_put_typed
kb_done:
                pop     de
                pop     bc
                pop     af
                ret

        IF KEY_KANA
        IF VDP != TMS99X8
kb_kana_key:
                ; KANA: the sub-ROM's KYKLOK does the lock KANAST and its lamp. Locked with SHIFT held:
                ; kana in Latin letters, bit 0 of MODE, with KANAST 0. KYKLOK ends that too.
                push    bc
                ld      ix,$0135
                call    extrom
                di
                pop     bc
                ld      hl,KANAST
                ld      a,(hl)
                inc     a
                or      b               ; bit 0 of B: SHIFT is not held
                rrca
                jr      c,kb_done
                xor     a
                ld      (hl),a
                ld      (CHRCNT),a      ; no letter waits
                ld      hl,MODE
                inc     (hl)
                jr      kb_done
        ENDIF
        ENDIF

kb_plain:
                ; The letters stand in order at the end.
                ld      a,e
                sub     SCODE_LETTERS
                jr      c,kb_sign
                add     a,'a'
                bit     0,b
                jr      nz,kb_plain_ctrl
                sub     $20
                jr      kb_plain_ctrl
kb_sign:
                ld      hl,scode_tbl
                bit     0,b
                jr      nz,kb_sign_get
                ld      hl,scode_tbl_shift
kb_sign_get:
                add     hl,de
                ld      a,(hl)
kb_plain_ctrl:
                ; With CTRL held, a key gives its control code:
                ; a character of $40 or more becomes char AND $1F (which is
                ; stored even when it is 0). Anything below $40 gives nothing
                ; on international machines and itself on Japanese ones.
                bit     1,b
                jr      nz,kb_case
                cp      $40
        IF LOCALE_KBD = LOCAL_KBD_JP
                jr      c,kb_case
        ELSE
                jr      c,kb_done
        ENDIF
                and     $1F
                jr      kb_put

; A is the character: the accent that waits, and CAPS LOCK.
kb_case:
                ld      e,a
                ld      a,(CAPST)
                ld      d,a
        IF LOCALE_KBD = LOCAL_KBD_JP
                ; CAPS LOCK swaps capitals and small letters.
                ld      a,e
                and     a
                jr      z,kb_done      ; a key without a character
                and     $DF
                sub     'A'
                cp      26
                ld      a,e
                jr      nc,kb_put
                ld      a,d
                and     $20
                xor     e
                jr      kb_put
        ELSE
        IF KEY_ACCENTS
                ld      a,e
                cp      $80
                jr      nc,kb_caps
                or      $20
                ld      hl,scode_tbl_accent
                ld      bc,scode_tbl_accent_end - scode_tbl_accent
                cpir
                jr      nz,kb_caps
                bit     5,e
                jr      nz,kb_accent_get
                ld      a,d             ; a capital: with CAPS LOCK it stays without,
                and     a
                jr      nz,kb_caps
                dec     d               ; else it becomes a capital with an accent
kb_accent_get:
                ld      a,(KANAST)
                ld      c,a             ; (B = 0)
                dec     hl
                add     hl,bc
                ld      e,(hl)
        ENDIF
kb_caps:
                ; CAPS LOCK makes a capital of a small letter; SHIFT leaves it one.
                ld      a,d
                and     a
                ld      a,e
                jr      z,kb_put
                cp      'a'
                jr      c,kb_put
                cp      'z' + 1
                jr      c,kb_caps_az
        IF KEY_ACCENTS
                ld      hl,scode_tbl_small
                ld      bc,scode_tbl_capital - scode_tbl_small
                cpir
                jr      nz,kb_caps_vowel
                ld      c,scode_tbl_capital - scode_tbl_small - 1
                add     hl,bc
                ld      a,(hl)
                jr      kb_put
kb_caps_vowel:
                ; The other letters with an accent lose it: their own letter is before them.
                ld      hl,scode_tbl_accent
                ld      c,scode_tbl_accent_end - scode_tbl_accent
                cpir
                jr      nz,kb_put
                dec     hl
kb_caps_back:
                dec     hl
                ld      a,(hl)
                add     a,a
                jr      c,kb_caps_back
                ld      a,(hl)
        ELSE
                jr      kb_put
        ENDIF
kb_caps_az:
                and     $DF
                jp      kb_put
        ENDIF

;--------------------------------
; A typed character A goes into the key buffer. While kana are typed in Latin letters (bit 0 of MODE) the sub-ROM's
; PUTCHR puts it there, converted.
key_put_typed:
        IF KEY_KANA
        IF VDP != TMS99X8
                ld      hl,MODE
                bit     0,(hl)
                jr      z,key_put_into_buf
                ld      ix,$0139
                call    extrom
                di
                jr      click
        ENDIF
        ENDIF
key_put_into_buf:
                ld      hl,(PUTPNT)
                ld      (hl),a
                call    key_next
        IF KEY_ACCENTS
                xor     a               ; whatever was typed, no accent waits now
                ld      (KANAST),a
        ENDIF
                ; Check whether the buffer is full.
                ld      a,(GETPNT)
                cp      l
        IF MODEL_MSX >= MODEL_MSX2P
                jr      z,click         ; MSX2+ and up click for a lost key too
        ELSE
                ret     z
        ENDIF
                ld      (PUTPNT),hl
                ; Click for the key.

; The key click: once per scan (CLIKFL), when CLIKSW is not 0. The 1-bit sound output goes up for 62 microseconds.
; Changes: AF, B, HL
click:
                ld      a,(CLIKSW)
                or      a
                ret     z
                ld      hl,CLIKFL
                ld      a,(hl)
                or      a
                ret     nz
                ld      a,$0F           ; bit 7 of port C: set
                ld      (hl),a
                out     (PPI_REGS),a
                ld      b,14
click_up:
                djnz    click_up
                dec     a               ; reset
                out     (PPI_REGS),a
                ret

; HL, a place in the key buffer, goes on to the next one.
; Changes: AF
key_next:
                ; Note: Ashguine 2 has a bug: it puts KEYBUF at FDF0 iso FBF0
                ;       in the name input routine. This writes keys in memory
                ;       reserved for hooks, but since those hooks are only used
                ;       by BASIC, the game doesn't suffer. When PUTPNT reaches
                ;       FE18, it wraps back to FBF0.
                inc     hl
                ld      a,l
                cp      (KEYBUF + 40) % 256
                ret     nz
                ld      hl,KEYBUF
                ret

; The keys with signs. On MSX2 and up they stand further on, to fill the space before the slot routines.
        IF VDP = TMS99X8
                include "scancodes_signs.asm"
        ENDIF


        IF VDP != TMS99X8
;--------------------------------
; $015C SUBROM
; Function : Calls a routine in SUB-ROM
; Input    : IX - Address of routine in SUB-ROM
; Output   : Depends on the routine
; Registers: Alternative registers, IY
; Remark   : Use of EXTROM or CALSLT is more convenient.
;            You have to use this routine like this:
;               push    ix
;               jp      subrom
;            The purpose is unclear
subrom:
                call    extrom
                pop     ix
                ret


;--------------------------------
; $015F EXTROM
; Function : Calls a routine in SUB-ROM. Most common way
; Input    : IX - Address of routine in SUB-ROM
; Output   : Depends on the routine
; Registers: Alternative registers, IY
; Remark   : Use: LD IX,address
;                 CALL EXTROM
extrom:
                ; EXTROM needs to save alternative registers
                ; and when call with certain status, returns with EI
                ex      af,af'
                exx
                push    af
                push    bc
                push    de
                push    hl
                ld      a,i
                push    af
                exx

                push    iy
                ld      a,(EXBRSA)
                push    af
                pop     iy              ; IYH = slot ID

                ex      af,af'
                call    calslt          ; Perform inter-slot call.

                pop     iy

                ex      af,af'
                exx
                pop     af
                jp      po,extrom_skip_ei
                ei
extrom_skip_ei:
                pop     hl
                pop     de
                pop     bc
                pop     af
                exx
                ex      af,af'
                ret
        ENDIF

;------------------------------------
; $0159 CALBAS
; Function : Calls the routine at IX in the main ROM's slot (the BASIC
;            interpreter's), from any slot: CALSLT with IYH = EXPTBL's first
;            byte
; Input    : IX - the address to call
; Output   : Depends on the called routine
; Registers: Depends on the called routine, and IY
; The body is BASIC's (basic/).

        IF MODEL_MSX != MODEL_MSX1
;--------------------------------
; $0168 EOL
; Function : Deletes to the end of the line, at least one character
; Input    : H  - x-coordinate of cursor
;            L  - y-coordinate of cursor
; Registers: AF, DE
eol:
                push    bc
                push    hl
                ld      de,(CSRY)
                push    de
                ld      (CSRY),hl
                call    chput_esc_k ; clear till EOL
                pop     hl
                ld      (CSRY),hl
                pop     hl
                pop     bc
                ret
        ENDIF

        IF VDP = V9958
;--------------------------------
; $017A RDRES
; Function : Read value of $F4 I/O port
; Input    : None
; Output   : A = value read (inverted)
; Registers: AF
rdres:
                in      a,($f4)
        IF MODEL_MSX != MODEL_MSXTR     ; a turbo R's port is not inverted
                cpl
        ENDIF
                ret

;--------------------------------
; $017D WRRES
; Function : Read value of $F4 I/O port
; Input    : A = value to write read (will be inverted)
;            Bit 7 shows the MSX2+ startup screen when reset,
;            otherwise it's skipped
; Output   : None
; Registers: None
wrres:
        IF MODEL_MSX != MODEL_MSXTR
                cpl
        ENDIF
                out     ($f4),a
                ret
        ENDIF
        IF VDP != TMS99X8
                include "slot0.asm"
        IF MODEL_MSX != MODEL_MSXTR
        IF KEY_KANA = 0
                slot0_access_code
        ENDIF
        ENDIF
        ENDIF
; The padding up to the font.
pad_font:
                include "basic/island-font.asm" ; BASIC's code in this padding
                ds      $1bbf - $
                include "font.asm"

        IF VDP != TMS99X8
; For the disk calls of the sub-ROM (BLTVD, BLTDV, BLTMD, BLTDM), at a fixed
; address: one sub-ROM serves every main ROM.
                ds      $23bf - $
                jp      BDOS            ; $23BF: the disk ROM needs page 0 here
                ld      ix,zb_error     ; $23C2: E = a BASIC error number. Page 1 may hold the caller, a cartridge:
                jp      $0159           ; CALBAS brings BASIC there
        ENDIF

;-------------------------------------
; The keyboard's tables on MSX2 and up: here they keep the slot routines, and the fixed addresses after them, in place.
        IF VDP != TMS99X8
                include "scancodes_signs.asm"
                include "scancodes.asm"
        IF KEY_KANA
                include "scancodes_graph_jp.asm"
        ENDIF
                ds      SLOT_PLACE - $
        ENDIF

                include "slot.asm"
        IF MODEL_MSX = MODEL_MSXTR
                slot0_access_code
                slot0_end_code
        ENDIF
                include "inlin.asm"      ; behind the font: room for the line editor
        IF MODEL_MSX = MODEL_MSXTR
                include "turbor.asm"     ; behind the font: the turbo R's calls
        ELSE
                include "tape.asm"       ; behind the font: the cassette routines
        ENDIF
                include "player.asm"     ; behind the font: the music player
        IF VDP != TMS99X8
        IF MODEL_MSX != MODEL_MSXTR
        IF KEY_KANA
                slot0_access_code
        ENDIF
                slot0_end_code
        ENDIF
        ENDIF

LOGO_NO_RAM:    equ     $BF00           ; logo_no_ram in the logo ROM (logo.asm)

        IF VDP = TMS99X8
                include "scancodes.asm"
        ENDIF
        IF KEY_ACCENTS
                include "scancodes_graph.asm"
        ENDIF
        IF KEY_KANA
                include "scancodes_kana.asm"
        IF VDP = TMS99X8
                include "scancodes_graph_jp.asm"
        ENDIF
        ENDIF

; BASIC has the rest of the ROM, up to $7FFF, and pieces in the padding above.
                include "basic/main.asm"

; vim:ts=8:expandtab:filetype=z8a:syntax=z8a:
