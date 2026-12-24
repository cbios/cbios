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

;-----------------
; A memory address for debug
;-----------------

DISPADDR:       equ     $E010           ; Memory for dump routine
LASTSTAC:       equ     $E000
SP_REGS:        equ     $E002

COMPILE_FONT:   equ     YES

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

; $0038 KEYINT   Interrupt routines(RST38,VBlank,Timer...)
                ds      $0038 - $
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
                jp      filvrm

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
                jp      iscntc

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
                jp      outdlp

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

                ds      $0200 - $

                include "util.asm"
                ;include "slot.asm"

                include "video.asm"
                include "debug.asm"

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
                ld      hl,$8000        ; for BOTTOM
        ELSE
                ; Select the longest contiguous memory area for pages 3 and 2.
                ld      hl,$FFFF        ; Keep the current best values in the
                exx                     ; alternative register set (HL and BC).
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
                inc     h
                ; Update the best values.
                ld      a,h
                or      a
                jr      z,chkram_sslot_end
                exx
                cp      h
                jr      c,chkram_update
                jr      z,chkram_update
                exx
                jr      chkram_sslot_end
chkram_update:
                ld      l,0             ; Fix the L register to indicate that
                ld      h,a             ; RAM is found.
                exx
                ld      a,b
                exx
                ld      b,a
                exx
                ld      a,c
                exx
                ld      c,a
                exx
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
                exx
                ld      a,l
                or      a
                jr      z,chkram_select
                ld      de,str_memory_err
                jp      print_error
chkram_select:
                ld      a,b
                out     (PSL_STAT),a
                ld      a,c
                ld      (SSL_REGS),a
                ; HL contains the start of the memory area (for BOTTOM variable).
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
; Registers: All
; Remark   : The pad's converter is read serially. Pin 8 selects it (CS, low),
;            pin 6 is the clock (SCK), pin 7 picks the channel of the next
;            conversion (SI: 0 = X, 1 = Y), pin 3 shifts out the result (SO),
;            pin 2 signals the end of a conversion (EOC). Pin 1 is low while
;            the pad is touched, pin 4 while the button is pressed.
gtpad:
                ld      b,a
                add     a,$F8
        IF MODEL_MSX = MODEL_MSX1
                jr      c,gtpad_done    ; 8-19: CF = 1: A = $00
        ELSE
                jr      c,gtpad_newpad  ; 8-19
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

        IF MODEL_MSX != MODEL_MSX1
gtpad_newpad:
                ld      a,b
                ld      ix,$01AD        ; NEWPAD
                jp      extrom
        ENDIF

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
                add     a,4
                cp      9
                ld      a,l
                pop     hl
                jr      nc,gtpad_again
                sub     e
                add     a,4
                cp      9
                jr      nc,gtpad_again
                in      a,(PSG_STAT)
                rra                     ; lifted meanwhile: X and Y are wrong
                jr      c,gtpad_done
                ld      (PADY),de       ; PADY = E, PADX = D
                jr      gtpad_done      ; CF = 0: $FF

; Read a pair: D = X, E = Y. The rest is as gtpad_frame_si's.
gtpad_xy:
                call    gtpad_frame_si  ; SI high: E = X, Y next
                ld      d,e             ; and on: SI low: E = Y, X next

; Toggle SI, read one conversion and start the next.
; Input:   C = R15 (CS high), H = SCK, L = CS
; Output:  E = result, B = 0, R14 selected, CS high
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

                ds      $0D01 - $
; for all wrong jumper,put RET instruction there
                ret
                pop     ix  ; $0D02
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
                push    ix
                ex      af,af'
                push    af
                call    key_in          ; returns DE = NEWKEY + 11 = KEYBUF, B = 0
                pop     af
                ex      af,af'
                pop     ix
                ld      hl,(GETPNT)
                ld      a,(PUTPNT)
                sub     l
                ld      c,$FF
                ret

chkram_done:
;----------------------
; User interface
;----------------------

                ; The stack starts at STKTOP for HIMEM $F380: a disk ROM's
                ; INIT claims and clears the RAM above it.
                ld      hl,$F0A0
                ld      sp,hl

                call    init_ram
                call    check_expanded
        IF MODEL_MSX = MODEL_MSXTR
                call    cpu_init        ; (reads EXPTBL)
        ENDIF
        IF VDP != TMS99X8
                call    chksubpos
        ENDIF

                call    init_vdp

                ei

                call    initio
                call    inifnk
        IF VDP != TMS99X8
                call    init_clock
        ENDIF

                ld      b,15
                ld      de,logo_ident
                ld      hl,$8000
logo_check:
                push    bc
                push    hl
                push    de
                ld      a,(EXPTBL)
                call    rdslt
                pop     hl
                pop     de
                pop     bc
                cp      (hl)
                jr      nz,logo_none
                ex      de,hl
                inc     de
                inc     hl
                djnz    logo_check

                ld      ix,$8010
                ld      iy,(EXPTBL -1)
                call    calslt
                jr      logo_done

logo_none:
                ld      a,5
                ld      (BAKCLR),a
                ld      (BDRCLR),a
                call    init32
                ld      hl,str_proginfo
                call    prn_text

logo_done:
        IF VDP != TMS99X8
                di
                ld      a,4
                out     (VDP_ADDR),a
                ld      a,$8E
                out     (VDP_ADDR),a
                xor     a
                out     (VDP_ADDR),a
                or      $40
                out     (VDP_ADDR),a
                ld      a,$76
                out     (VDP_DATA),a
                xor     a
                out     (VDP_ADDR),a
                ld      hl,MODE
                out     (VDP_ADDR),a
                in      a,(VDP_DATA)
                cp      $76
                jr      z,vramsize_128K
                set     1,(hl)
                jr      vramsize_done
vramsize_128K:
                set     2,(hl)
vramsize_done:
                xor     a
                out     (VDP_ADDR),a
                ld      a,$8E
                out     (VDP_ADDR),a
        ENDIF

                ei
                ld      b,120
                call    wait_b
                call    kilbuf          ; keys typed during the logo are dropped

        IF VDP != TMS99X8
                call    vram_clear
        ENDIF

                ld      a,COLOR_BORDER
                ld      (BDRCLR),a
                ld      a,COLOR_BACK
                ld      (BAKCLR),a
                ld      a,COLOR_FORE
                ld      (FORCLR),a
                ld      (ATRBYT),a
                ld      a,29
                ld      (LINL32),a
                call    init32
        IF VDP != TMS99X8
                ld      ix,$0141 ; call INIPLT
                call    extrom
        ENDIF

                ld      hl,str_proginfo
                call    prn_text

                call    search_roms
        IF MODEL_MSX = MODEL_MSXTR
                ld      a,$82           ; the cartridges started on the Z80; from
                call    chgcpu          ; here on the R800 runs, in DRAM mode
        ENDIF
        IF VDP != TMS99X8
                call    call_sdfscr     ; the clock chip's screen settings
        ENDIF
                call    H_STKE
                call    run_basic_roms

                ; Set up hooks and system vars so NMS8250 disk ROM will try
                ; to load and execute the boot sector.
                ld      a,1
                ld      (DEVICE),a
                xor     a
                ; TODO: Find out or invent name for $FB29.
                ld      ($FB29),a

                ; This is the hook the disk ROM uses for booting.
        IF MODEL_MSX = MODEL_MSXTR
                ld      a,$80           ; a disk starts on the Z80
                call    chgcpu
        ENDIF
                call    H_RUNC
        IF MODEL_MSX = MODEL_MSXTR
                ld      a,$82           ; nothing started: back to DRAM mode
                call    chgcpu
        ENDIF

; We couldn't boot anything, instead show disk contents.
; TODO: This breaks boot of MG2, so disabled for now.
;                jp      disk_intr

                ld      a,(H_PHYD)
                cp      $C9                     ; no disk ROM: still a RET
                push    af
                ld      hl,str_proginfo
        IF VDP = TMS99X8
                call    nz,prn_text             ; a disk ROM cleared the screen
        ELSE
                call    prn_text                ; SDFSCR did
        ENDIF
                ld      hl,str_nocart
                call    prn_text
                pop     af
                ld      hl,str_disks
                call    nz,prn_text
                ld      hl,str_restart
                call    prn_text

                jp      hang_up_mode

logo_ident:
                db      "C-BIOS Logo ROM"

;----------------------
; Search for any extension ROMs and initialize them.
search_roms:
                ; Clear SLTATR.
                ld      hl,SLTATR
                ld      de,SLTATR+1
                ld      bc,4*4*4-1
                ld      (hl),0
                ldir

                ; Search for ROMs.
                ld      hl,EXPTBL
                xor     a               ; A = input for RDSLT
search_roms_lp:
                push    hl
                or      (hl)
search_roms_lp_sub:
                ld      hl,$4000
                call    search_roms_check
                call    z,search_roms_init
                ld      hl,$8000
                call    search_roms_check
                call    z,search_roms_init
search_roms_no:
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
                push    af              ; Save the input for RDSLT.
                call    rdslt
                inc     hl
                pop     bc              ; B = input for RDSLT
                push    bc
                push    af
                ld      a,b
                call    rdslt
                inc     hl
                ld      d,a
                pop     af
                ld      e,a
                pop     bc              ; B = input for RDSLT
                ld      a,b
                ret

                ; Check whether the ROM is present or not.
search_roms_check:
                push    hl
                call    search_roms_read
                ld      hl,$4241        ; "AB"
                call    dcompr          ; ZF is set if the ROM is present.
                ld      a,b
                pop     hl
                ret

                ; Initialize the ROM and set up the related system variables.
search_roms_init:
                ; Output a message to show that a ROM is found.
                push    hl
                push    af
                ld      hl,str_slot
                call    prn_text
                pop     af
                push    af
                ld      b,a
                and     $03
                add     a,'0'
                call    chput
                ld      a,b
                bit     7,b
                jr      z,search_roms_init_skip
                ld      a,'.'
                call    chput
                ld      a,b
                rrca
                rrca
                and     $03
                add     a,'0'
                call    chput
search_roms_init_skip:
                ld      a,$0D
                call    chput
                ld      a,$0A
                call    chput

                pop     af
                pop     hl

                ; Read the initialization address and initialize the ROM.
                inc     hl
                inc     hl
                call    search_roms_address
                jr      z,search_roms_init_statement

                ; Reg.C is using some games for slot number
                ld      c,a
                push    de
                pop     ix
                push    af              ; Keep the slot ID for after the call.
                push    af
                pop     iy
                ; Some cartridges have buggy initialisation code.
                ; By postponing the interrupt as long as possible,
                ; there is a better chance they will boot correctly.
                ; For example the game "Koronis Rift" depends on this.
search_roms_init_waitv:
                in      a,($99)
                or      a
                jp      m,search_roms_init_waitv
                ld      a,c             ; A = the ROM's slot, too
                push    hl
                call    calslt
                di
                pop     hl
                pop     af

                ; Check if the addresses are valid.
search_roms_init_statement:
                ld      c,0
                call    search_roms_address
                jr      z,search_roms_init_device
                set     5,c
search_roms_init_device:
                call    search_roms_address
                jr      z,search_roms_init_basic
                set     6,c
search_roms_init_basic:
                call    search_roms_address
                jr      z,search_roms_init_variables
                set     7,c

                ; Set up the related system variables.
search_roms_init_variables:
                ld      b,a             ; A = x000sspp
                and     $0C
                ld      e,a
                ld      a,b
                rlca
                rlca
                rlca
                rlca
                and     $30
                or      e               ; A = 00ppss00
                ld      e,a
                ld      a,h
                rlca
                rlca
                and     $03
                or      e               ; A = 00ppssPP
                ld      hl,SLTATR
                ld      d,0
                ld      e,a
                add     hl,de
                ld      (hl),c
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

;----------------------
; Run any BASIC roms found.
run_basic_roms:
                ld      hl,SLTATR
                ld      b,64
run_basic_roms_lp:
                ld      a,(hl)
                bit     7,a
                jr      z,run_basic_roms_next
                push    hl
                ld      hl,str_basic
                call    prn_text
                pop     hl
run_basic_roms_next:
                inc     hl
                djnz    run_basic_roms_lp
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

; Initialize Disk work
                ld      a,$C9
                ld      hl,$F300
                ld      (hl),a
                ld      de,$F301
                ld      bc,$007F
                ldir

; initialize hook area with $C9 (assembler code for ret), A is still $C9
                ld      hl,H_KEYI
                ld      (hl),a
                ld      de,H_KEYI+1
                ld      bc,$FFD8 - H_KEYI
                ldir

; Initialize key matrix
                ld      a,$FF
                ld      hl,OLDKEY
                ld      (hl),a
                ld      de,OLDKEY+1
                ld      bc,21
                ldir

; The workarea fill above has already cleared KEYBUF and RG9SAV-RG23SAV.
        IF VDP != TMS99X8
                ld      hl,LOCALE_INT >> 6 * 256 + $08
                ld      (RG8SAV),hl     ; and RG9SAV
        ENDIF

; The tape timing: CS120 (1200 baud), CS240 (2400 baud) and the current
; speed, LOW_, HIGH_ and HEADER: 1200 baud.
                ld      hl,init_tape
                ld      de,CS120
                ld      bc,init_tape_end - init_tape
                ldir

; Set address pointer
                ld      hl,KEYBUF
                ld      (PUTPNT),hl
                ld      (GETPNT),hl
; Scan the keyboard at the first interrupt: SCNCNT := 1 (it is 0 here)
                ld      hl,SCNCNT
                inc     (hl)

;                ld      hl,$8000
                exx
                ld      (BOTTOM),hl     ; Page1 and 2 is ROM,Page3 and 4 is RAM.
                exx

                ; I don't know exactly what is stored between $F168 and $F380,
                ; but the disk ROM needs some space there, so I'll just
                ; reserve all of it.
                ld      hl,$F380        ; was $F168, but needs to be changed by disk ROM
                ld      (HIMEM),hl      ; limit of usable memory
                ; MS-BASIC's layout under HIMEM, which a disk ROM reads to
                ; rebuild it lower: MEMSIZ $218 below HIMEM (FILTAB's table
                ; and two file blocks in between), STKTOP 200 below MEMSIZ.
                ld      hl,MAXFIL       ; 0 from the work-area fill
                inc     (hl)            ; MAXFILES=1: files 0 and 1
                ld      hl,$F0A0
                ld      (STKTOP),hl     ; position of BASIC stack
                dec     hl
                dec     hl
                ld      (SAVSTK),hl
                ld      hl,$F168
                ld      (MEMSIZ),hl
                ld      (FRETOP),hl
                inc     hl
                inc     hl
                ld      (FILTAB),hl
                ld      hl,$F16E        ; the first file block
                ld      ($F16A),hl
                ld      (hl),0          ; a file block starts closed
                ld      hl,$F16E + 265  ; the second
                ld      ($F16C),hl
                ld      (hl),0
                ld      hl,$F16E + 9
                ld      (NULBUF),hl

;Transmit RDPRIM to RAM.

                ld      hl,m_rdprim
                ld      de,$F380
                ld      bc,m_prim_end-m_rdprim
                ldir

; Initialize table of screen 0
                ld      hl,$0000
                ld      (TXTNAM),hl
                ld      hl,$0800
                ld      (TXTCGP),hl

; Initialize table of screen 1
                ld      hl,$1800
                ld      (T32NAM),hl
                ld      hl,$2000
                ld      (T32COL),hl
                ld      hl,$0000
                ld      (T32CGP),hl
                ld      hl,$1B00
                ld      (T32ATR),hl
                ld      hl,$3800
                ld      (T32PAT),hl

; Initialize table of screen 2

                ld      hl,$1800
                ld      (GRPNAM),hl
                ld      hl,$2000
                ld      (GRPCOL),hl
                ld      hl,$0000
                ld      (GRPCGP),hl
                ld      hl,$1B00
                ld      (GRPATR),hl
                ld      hl,$3800
                ld      (GRPPAT),hl

; Initialize table fo screen 3
                ld      hl,$0800
                ld      (MLTNAM),hl
                ld      hl,$0000
                ld      (MLTCGP),hl
                ld      hl,$1B00
                ld      (MLTATR),hl
                ld      hl,$3800
                ld      (MLTPAT),hl

        IF VDP = TMS99X8
; The aspect ratio, for GTASPC. On MSX2 CHGMOD sets it.
                ld      hl,$0100
                ld      (ASPCT1),hl
                ld      (ASPCT2),hl
        ENDIF

; QUETAB's queues 0-2 are set up by GICINI, through INITIO.
                ld      hl,QUETAB
                ld      (QUEUES),hl

; other settings
        IF LOCALE_BASIC = LOCAL_BASIC_JP
                ld      a,39
        ELSE
                ld      a,37
        ENDIF
                ld      (LINL40),a
                ld      a,32            ; Set to 29 after splash screen.
                ld      (LINL32),a
                ;TODO: Rely on call to INIT32 instead.
                ld      a,(LINL32)
                ld      (LINLEN),a
                ld      hl,14*256 + 24
                ld      (CRTCNT),hl     ; and CLMLST
                ld      hl,CLIKSW       ; 0 here
                inc     (hl)

                ld      a,COLOR_BORDER
                ld      (BDRCLR),a
                ld      a,COLOR_BACK
                ld      (BAKCLR),a
                ld      a,COLOR_FORE
                ld      (FORCLR),a

                ld      a,$A0
                ld      (RG1SAV),a

                ld      a,(EXPTBL)
                ld      (CGPNT),a
                ld      hl,(4)
                ld      (CGPNT+1),hl

                ret

init_tape:      db      83,92,38,45,15  ; CS120
                db      37,45,14,22,31  ; CS240
                db      83,92,38,45,15  ; the current speed: CS120's
init_tape_end:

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

                ; Test whether $0x is read back as complement.
                and     $0F
                ld      (SSL_REGS),a
                ld      b,a
                ld      a,(SSL_REGS)
                cpl
                cp      b
                jr      nz,check_expanded_not

                ; Test whether $5x is read back as complement.
                ld      a,e
                and     $0F
                or      $50
                ld      (SSL_REGS),a
                ld      b,a
                ld      a,(SSL_REGS)
                cpl
                cp      b
                jr      nz,check_expanded_not

                ; SSL register present -> slot expanded.
                ld      b,$80
                ld      a,e
                jr      check_expanded_next
check_expanded_not:
                ; SSL register present -> slot expanded.
                ld      b,$00
                ld      a,e             ; E = saved SSL value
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

;------------------------
; wait routine
; caution,already EI when call the rouine
; B = frequency of loop
wait_b:
                halt
                djnz    wait_b
                ret

;------------------------
;prn_text
; HL = string with null termination

prn_text:
        IF VDP != TMS99X8
                ld      a,(SCRMOD)
                cp      5
                jr      nc,prn_text_graph
        ENDIF
prn_text_char:
                ld      a,(hl)
                or      a
                ret     z
                call    chput
                inc     hl
                jr      prn_text_char
        IF VDP != TMS99X8
prn_text_graph:
                ld      a,(hl)
                or      a
                ret     z
                ld      ix,$0089
                call    extrom
                inc     hl
                jr      prn_text_graph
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
                push    bc
                push    af

                call    text_bytes_per_line

                ; Calculate left border.
                ld      a,(LINLEN)
                neg
                add     a,c             ; A = bytes_per_line - LINLEN
                inc     a               ; round up
                srl     a               ; A = A / 2
                ld      l,a             ; L = size of left border

                ; Add X coordinate.
                ld      a,(CSRX)
                dec     a               ; from 1-based to 0-based
                add     a,l             ; add border size
                ld      l,a

                ; Convert to 16-bits counters.
                ld      h,0
                ld      b,h

                ; Add Y * bytes_per_line.
                ld      a,(CSRY)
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
; Remark   : On a mismatch it is a Syntax error: H.ERRO is called with
;            E = 2, as BASIC does; without BASIC to go back to, C-BIOS then
;            stops with an error screen.
synchr:
                ld      a,(hl)
                ex      (sp),hl
                cp      (hl)            ; the inline byte
                inc     hl              ; return past it
                ex      (sp),hl
                jr      nz,synchr_error
                                        ; on into CHRGTR
;-------------------------------------
; $0010 CHRGTR
; Function : Steps to the next character of a program text and returns it,
;            skipping spaces, TABs and LFs
; Input    : HL - the current character
; Output   : HL - the next character (spaces, TABs and LFs skipped)
;            A  - that character
;            F  - Z at the end of a statement (00 or ':'), C on a digit;
;                 from ':' up a compare's flags with ':', 00 an OR's, else
;                 a decrement's flags
; Registers: AF, HL
; Remark   : The numeric-constant tokens ($0B-$1F) of BASIC's text are
;            returned as plain characters: C-BIOS has no BASIC.
chrgtr:
                call    H_CHRG
chrgtr_lp:
                inc     hl
                ld      a,(hl)
                cp      ':'
                ret     nc              ; ':' and up
                or      a
                ret     z               ; 00: the end of the line
                cp      ' '
                jr      z,chrgtr_lp
                sub     9
                cp      2
                jr      c,chrgtr_lp     ; TAB and LF
                sub     '0'-9           ; A = the character - '0'
                sub     $CF             ; A = the character + 1, C: a digit
                dec     a
                ret

synchr_error:
                ld      e,2             ; Syntax error
                call    H_ERRO
                ld      de,str_syntax_error
                jp      print_error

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
getypr:
                ld      a,(VALTYP)
                cp      8
                jr      nc,getypr_dbl
                sub     3
                or      a
                scf
                ret
getypr_dbl:
                sub     3
                or      a
                ret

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

;--------------------------------
; $003E INIFNK
; Function : Writes the ten default function key texts into FNKSTR, each
;            padded with 0 to its 16 bytes; the key line is not redrawn
; Registers: AF, BC, DE, HL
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

; The ten texts; the last byte of each has bit 7 set.
inifnk_texts:
                db      "color",' '+$80
                db      "auto",' '+$80
                db      "goto",' '+$80
                db      "list",' '+$80
                db      "run",$0D+$80
                db      "color 15,4,4",$0D+$80
                db      "cload",'"'+$80
                db      "cont",$0D+$80
                db      "list.",$0D,$1E,$1E+$80
                db      $0C,"run",$0D+$80

;--------------------------------
; $009C CHSNS
; Function : Tests the status of the keyboard buffer
; Output   : A = PUTPNT - GETPNT (low bytes), with the flags of that
;            subtraction: Z-flag set if the buffer is empty
; Registers: AF
chsns:
                ei
                push    hl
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
                ld      de,(PUTPNT)
                rst     $20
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
                inc     hl
                ; See comment in keyint (below label key_store).
                ld      a,l
                ; Currently, tniASM doesn't support "&" and SjASM doesn't
                ; support "AND", so we have to hardcode the result.
;                cp      $00FF & (KEYBUF + 40)
                cp      $18
                jr      nz,chget_nowrap
                ld      hl,KEYBUF
chget_nowrap:
                ld      (GETPNT),hl
                ld      a,d             ; F stays that of the cp $18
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
outdo:
                push    af
                call    H_OUTD
                ld      a,(PRTFLG)
                or      a
                jr      nz,outdo_lpt
                pop     af
                jp      chput
outdo_lpt:
                pop     af
                ; on to OUTDLP

;--------------------------------
; $014D OUTDLP
; Function : Printer output
; Input    : A  - code to print
; Output   : F  - as LPTOUT; a TAB keeps F
; Registers: F; A too when not an MSX printer (NTMSXP not 0): a graphic
;            character goes out as a space and A = ' '
; Remark   : Differences with LPTOUT: a TAB goes out as spaces up to the
;            next multiple of 8, and LPTPOS counts the column: 0 after a CR,
;            one more after a character from $20 up, the same after another
;            control code. When NTMSXP is not 0, the graphic header ($01) is
;            held back (A = 1, Z) and the graphic character after it goes
;            out as a space. Not done: BASIC's device I/O error.
outdlp:
                push    af
                cp      9
                jr      z,outdlp_tab
                pop     af
                push    hl
                ld      hl,LPTPOS
                cp      13
                jr      nz,outdlp_nocr
                ld      (hl),0
outdlp_nocr:
                cp      ' '
                jr      c,outdlp_ctrl
                inc     (hl)
outdlp_ctrl:
                inc     hl
                inc     hl              ; NTMSXP
                inc     (hl)
                dec     (hl)
                pop     hl
                jr      z,lptout        ; an MSX printer: as it is
                call    cnvchr
                ret     nc              ; the graphic header: held back
                jr      z,lptout
                ld      a,' '           ; a graphic character: a space
                ; on to LPTOUT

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

outdlp_tab:
                ld      a,' '
                call    outdlp
                ld      a,(LPTPOS)
                and     7
                jr      nz,outdlp_tab
                pop     af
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

;--------------------------------
; $00AB CNVCHR
; Function : tests for the graphic header and transforms the code
; Input    : A  - charactercode
;            GRPHED(FCA6): indicates if previous char was an extension code
; Output:                               C-flag  Z-flag  A
;       if byte is extension byte       low     high    1
;       if byte is normal ASCII         high    high    ASCII code
;       if byte is graphical extension  high    low     extension code
;       GRPHED is updated
; Registers: AF

cnvchr:
                push    hl
                push    af
                ld      hl,GRPHED
                xor     a
                cp      (hl)
                ld      (hl),a                  ; reset GRPHED in advance
                jr      nz,cnvchr_handlegfx

                pop     af                      ; we're not in graphic mode
                cp      1                       ; graphic header?
                jr      nz,cnvchr_normal

                ld      (hl),a                  ; yes! -> Set GRPHED
                jr      cnvchr_normal_exit      ; we've got NC and Z - perfect!

cnvchr_handlegfx:
                pop     af
                sub     $40
                cp      $20                     ; $40-$5F: graphic character,
                jr      c,cnvchr_normal_exit    ; F = $A3 (NZ and C)
                add     a,$40                   ; any other code stays as it is
cnvchr_normal:
                cp      a                       ; Z, and bits 3 and 5 from A
                scf                             ; and C
cnvchr_normal_exit:
                pop     hl
                ret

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
                and     $F0
                or      $06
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
iscntc:
                and     0
                ei
                ret

;--------------------------------
; $00C6 POSIT
; Sets cursor position.
; Input:   H = column
;          L = row
; Changes: AF
; A column of 0 or past LINLEN becomes LINLEN, a row of 0 or past
; CRTCNT + CNSDFG (mod 256) becomes that sum: with the function key line
; on (CNSDFG = $FF) the cursor stays off its row. In SCREEN 2 and up
; POSIT does nothing.
posit:
                ld      a,(SCRMOD)
                cp      2
                ret     nc              ; graphic modes: the cursor stays
                push    de
                push    hl
                ld      de,(LINLEN)     ; E = LINLEN, D = CRTCNT
                ld      a,(CNSDFG)
                add     a,d
                ld      d,a             ; D = the row limit
                ld      a,h
                dec     a
                cp      e               ; Cy: 1 <= column <= LINLEN
                jr      c,posit_x
                ld      h,e
posit_x:        ld      a,l
                dec     a
                cp      d               ; Cy: 1 <= row <= the limit
                jr      c,posit_y
                ld      l,d
posit_y:        ld      (CSRY),hl       ; CSRX follows CSRY
                pop     hl
                pop     de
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
                ld      a,$FF
                call    fnk_span        ; HL = the span's first cell
                push    hl
                call    z,dspfnk_scroll ; the cursor is on the key line's row
                pop     hl
        IF VDP = TMS99X8
                call    setwrt
        ELSE
                call    nsetwr          ; in the active page
        ENDIF
                xor     a
                ld      (GRPHED),a      ; the key line ends a graphic header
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
                jr      z,dspfnk_pad    ; the label's end: spaces after it
                inc     de
                cp      $20
                jr      nc,dspfnk_put
                dec     a
                jr      nz,dspfnk_pad   ; a control code shows as a space
                ld      a,(de)          ; $01: a graphic character
                or      a
                jr      z,dspfnk_pad
                inc     de
                sub     $40
                cp      $20
                jr      c,dspfnk_put    ; $40-$5F: $00-$1F
                add     a,$40           ; any other: itself
                db      $21             ; LD HL,nn: skips the LD A,' '
dspfnk_pad:
                ld      a,' '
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

;--------------------------------
; $00CC ERAFNK
; Function : Turns the function key line off (CNSDFG := 0), blanks its span
;            on row CRTCNT and marks the row in LINTTB
; Output   : A - LINLEN (SCREEN 0 and 1)
; Registers: All
; Remark   : SCREEN 2 and up: only CNSDFG is cleared.
erafnk:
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
                ld      a,(SCRMOD)
                cp      2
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
                ld      a,(CNSDFG)
                inc     a
                ld      a,32
                call    z,bigfil        ; DSPFNK: in the active page; Z again
                call    nz,filvrm       ; ERAFNK: always in page 0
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
                ld      a,(SCRMOD)
                cp      2
                ret     c
                ld      a,(OLDSCR)
                call    H_TOTE
                jp      chgmod          ; back to the mode in OLDSCR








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
                call    extrom
                pop     ix
                ret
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

;--------------------------------
; $013B WSLREG
; Function : Writes value to the primary slot register
; Input    : A  - value value to (see RSLREG)
wslreg:
                out     (PSL_STAT),a
                ret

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
isflio:
                call    H_ISFL
                push    hl
                ld      hl,(PTRFIL)
                ld      a,h
                or      l               ; both bytes of the pointer
                pop     hl
                ret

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
                ld      hl,joypos_kbd_tbl
                ld      d,0
                ld      e,a
                add     hl,de
                ld      a,(hl)
                pop     hl
                pop     bc
                and     a
                ret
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
                ld      a,$0F
                di
                call    rdpsg
                ei
                and     $BF
                or      e
                ld      e,a
                ld      a,$0F
                call    wrtpsg
                ld      a,$0E
                di
                call    rdpsg
                ei
                cpl
                and     $0F             ; 0000RLDU

                ld      hl,joypos_joy_tbl
                ld      b,0
                ld      c,a
                add     hl,bc
                ld      a,(hl)
                pop     de
                pop     hl

                pop     bc
                and     a
                ret

joypos_joy_tbl:
                ;         0   1   2   3   4   5   6   7
                db      $00,$01,$05,$00,$07,$08,$06,$07
                ;         8   9   A   B   C   D   E   F
                db      $03,$02,$04,$03,$00,$01,$05,$00

joypos_kbd_tbl:
                ;         0   1   2   3   4   5   6   7
                db      $00,$07,$01,$08,$05,$06,$00,$07
                ;         8   9   A   B   C   D   E   F
                db      $03,$00,$02,$01,$04,$05,$03,$00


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
                ld      a,$0F
                call    rdpsg
                and     $BF
                or      e
                ld      e,a
                ld      a,$0F
                call    wrtpsg

                ld      a,b
                ld      b,$10           ; button A for 1 and 2
                cp      $02
                jr      c,istrg_a
                ld      b,$20           ; button B for 3 and up
istrg_a:
                ld      a,$0E
                di
                call    rdpsg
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
; $0132 CHGCAP
; Function : Alternates the CAP lamp status
; Input    : A  - #00 is lamp on
;             not #00 is lamp off
; Registers: AF
; Output   : A  - the PPI command written: $0C (lamp on) or $0D (lamp off)
chgcap:
                and     a
                ld      a,$0C           ; PPI command: reset port C bit 6, lamp on
                jr      z,chgcap_out
                inc     a               ; $0D: set bit 6, lamp off
chgcap_out:     out     (PPI_REGS),a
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

; The trap at HL (a TRPTBL entry), when on, had its event: when it is not
; stopped or in its handler either, BASIC runs the handler (ONGSBF := 1).
; Changes: AF
trap_event:
                ld      a,(hl)
                rrca
                ret     nc
                set     2,(hl)
                rrca
                ret     c
                ld      a,1
                ld      (ONGSBF),a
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
                in      a,(VDP_STAT)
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
                ld      a,(SCNCNT)
                dec     a
                ld      (SCNCNT),a
                jr      nz,int_end
                ld      a,KEY_SCAN
                ld      (SCNCNT),a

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

                call    key_in
                ; Check whether KEYBUF is empty and if so, decrement REPCNT to
                ; see if auto-repeating should be started.  The user program
                ; needs to continuously read characters to allow repetition.
                ld      hl,(PUTPNT)
                ld      de,(GETPNT)
                rst     $20
                jr      nz,int_end
                ld      a,(REPCNT)
                dec     a
                ld      (REPCNT),a
                jr      nz,int_end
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

int_end:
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
                ld      ix,OLDKEY
                ld      de,NEWKEY
                ; Use plain or SHIFT version of rows 0-5?
                ; Note that while we have tables for GRAPH and CODE variants,
                ; those are not used yet by this routine.
                ld      a,(NEWKEY + 6)
                rrca
                ld      hl,scode_tbl
                jr      c,scan_start
                ld      hl,scode_tbl_shift
scan_start:
                ld      c,11
key_chk_lp:
                ; B = 0 here: the previous row's walk or skip leaves it so.
                ld      a,(de)
                cp      (ix+0)
                jr      z,key_row_skip  ; Row unchanged: no new key.
                ; Row changed: set the auto-repeat delay.
                ld      a,KEY_DELAY
                ld      (REPCNT),a
                ld      a,(de)
                cpl
                and     (ix+0)
                ex      af,af'                          ; Update OLDKEY.
                ld      a,(de)
                ld      (ix+0),a
                ex      af,af'
                ld      b,$08
key_bit_lp:
                rrca
                jr      c,key_store
key_bit_next:
                inc     hl
                djnz    key_bit_lp
key_row_next:
                inc     ix
                inc     de
                dec     c
                ret     z
                ld      a,c
                cp      5
                jr      nz,key_chk_lp
                ; Switch to new table for rows 6-11.
                ; These rows produce the same characters regardless of which
                ; modifier keys are held.
                ld      hl,scode_tbl_otherkeys
                jr      key_chk_lp

key_row_skip:
                ; Step the table pointer past the row's 8 keys.
                ld      a,l
                add     a,$08
                ld      l,a
                jr      nc,key_row_next
                inc     h
                jr      key_row_next

key_store:
                push    af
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
                jr      nc,key_ascii
                push    hl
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
                jr      key_ascii_done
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
                jr      z,key_ascii_done
                push    hl
                call    key_put_into_buf
                pop     hl
                inc     hl
                jr      put_key_fnk_lp

; Check scan table
key_ascii:
                ld      a,c
                cp      6
                ld      a,(hl)          ; get ASCII value (keeps the flags)
                jr      nc,key_ascii_ctrl       ; C >= 6: rows 0-5
                ; Rows 6-11. HOME is $0B, SHIFT+HOME is $0C (CLS). The table
                ; for these rows has no SHIFT variant, so handle that one key.
                cp      $0B
                jr      nz,key_ascii_stop
                ld      a,(NEWKEY + 6)  ; SHIFT is row 6 bit 0, active low
                rrca                    ; carry set: SHIFT not pressed
                sbc     a,a             ; A := $FF if not pressed, else $00
                add     a,$0C
key_ascii_stop:
                ; STOP is $03. CTRL+STOP queues ^C and sets INTFLG to 3,
                ; STOP alone queues nothing and sets INTFLG to 4.
                cp      $03
                jr      nz,key_ascii_chk
                bit     1,(ix-1)        ; CTRL: row 6, already in OLDKEY
                jr      z,key_ascii_intflg
                inc     a
key_ascii_intflg:
                ld      (INTFLG),a      ; (keeps the flags)
                jr      nz,key_store_end2
key_ascii_chk:
                and     a               ; dead key?
                jr      z,key_store_end2
key_ascii_put:
                ; Store ASCII value in key buffer.
                ; Since a full buffer is indicated by PUTPNT == GETPNT - 1,
                ; it is always safe to store a character, but if the buffer
                ; is full, PUTPNT cannot be increased.

                push    hl
                call    key_put_into_buf
key_ascii_done:
                pop     hl
key_store_end2:
                pop     af
                jp      key_bit_next

key_ascii_ctrl:
                ; Rows 0-5. With CTRL held, a key gives its control code:
                ; a character of $40 or more becomes char AND $1F (which is
                ; stored even when it is 0). Anything below $40 gives nothing
                ; on international machines and itself on Japanese ones.
                ld      a,(NEWKEY + 6)
                and     $02             ; CTRL is row 6 bit 1, active low
                ld      a,(hl)          ; (keeps the flags)
                jr      nz,key_ascii_chk
                cp      $40
        IF LOCALE_KBD = LOCAL_KBD_JP
                jr      c,key_ascii_chk
        ELSE
                jr      c,key_store_end2
        ENDIF
                and     $1F
                jr      key_ascii_put

;--------------------------------
key_put_into_buf:
                ld      hl,(PUTPNT)
                ld      (hl),a
                ; Note: Ashguine 2 has a bug: it puts KEYBUF at FDF0 iso FBF0
                ;       in the name input routine. This writes keys in memory
                ;       reserved for hooks, but since those hooks are only used
                ;       by BASIC, the game doesn't suffer. When PUTPNT reaches
                ;       FE18, it wraps back to FBF0.
                inc     hl
                ld      a,l
;                cp      $00FF & (KEYBUF + 40)
                cp      $18
                jr      nz,key_store_nowrap
                ld      hl,KEYBUF
key_store_nowrap:
                ; Check whether the buffer is full.
                push    de
                ld      de,(GETPNT)
                rst     $20
                pop     de
                ret     z
                ld      (PUTPNT),hl
                ret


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
hang_up_mode:
                jr      $

;------------------------------------
; $0159 CALBAS
; Function : Calls the routine at IX in the main ROM's slot (the BASIC
;            interpreter's), from any slot: CALSLT with IYH = EXPTBL's first
;            byte
; Input    : IX - the address to call
; Output   : Depends on the called routine
; Registers: Depends on the called routine, and IY
calbas:
                ld      iy,(EXPTBL-1)   ; IYH: the main ROM's slot
                jp      calslt

        IF MODEL_MSX != MODEL_MSX1
;--------------------------------
; $0168 EOL
; Function : Deletes to the end of the line, at least one character
; Input    : H  - x-coordinate of cursor
;            L  - y-coordinate of cursor
; Registers: All
eol:
                ld      de,(CSRY)
                push    de
                ld      (CSRY),hl
                call    chput_esc_k ; clear till EOL
                pop     de
                ld      (CSRY),de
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
;------------------------------------
;Display error
;in DE= message address

print_error:
                in      a,(VDP_STAT) ; reset Latch
                ld      hl,vdp_bios
                ld      b,$0C
                ld      c,VDP_ADDR
                otir

                ld      bc,$0800
lp_clearmem:
                xor     a
                out     (VDP_DATA),a
                dec     bc
                ld      a,b
                or      c
                jr      nz,lp_clearmem

                ld      hl,B_Font
                ld      bc,$0800
lp_fontset:
                ld      a,(hl)
                out     (VDP_DATA),a
                inc     hl
                dec     bc
                ld      a,b
                or      c
                jr      nz,lp_fontset

;set cursor to (0,0)
                ld      a,$00
                out     (VDP_ADDR),a
                ld      a,$40
                out     (VDP_ADDR),a

                ld      hl,str_error_prompt

                ld      a,(hl)
lp_errprn:
                out     (VDP_DATA),a
                inc     hl
                ld      a,(hl)
                and     a
                jr      nz,lp_errprn

                ld      a,(de)
lp_strprn:
                out     (VDP_DATA),a
                inc     de
                ld      a,(de)
                and     a
                jr      nz,lp_strprn

                jp      hang_up_mode

                ds      $1bbf - $
                include "font.asm"

        IF VDP != TMS99X8
; For the disk calls of the sub-ROM (BLTVD, BLTDV, BLTMD, BLTDM), at a fixed
; address: one sub-ROM serves every main ROM.
                ds      $23bf - $
                jp      BDOS            ; $23BF: the disk ROM needs page 0 here
                call    H_ERRO          ; $23C2: E = a BASIC error number
                ld      de,str_file_error
                jp      print_error
str_file_error: db      "File error",0

; The settings in the clock chip, block 2: adjust X and Y (registers 1 and 2),
; SCREEN mode (3, bit 0), width (4 and 5, low and high), colours, beep. They
; are valid with the ID 10 in register 0 and a width of 1-80, or 1-32 in
; SCREEN 1. If not, writes this region's defaults and clears block 3 (title,
; password or prompt). Then sets the screen's position, VDP R#18.
; Registers: AF, BC, HL
init_clock:
                ld      a,13
                out     (RTC_ADDR),a
                ld      a,8+2           ; the clock runs, block 2
                out     (RTC_DATA),a
                xor     a
                call    clock_read
                cp      10
                jr      nz,init_clock_set
                ld      a,5
                call    clock_byte
                ld      b,a
                dec     b               ; width - 1
                ld      a,3
                call    clock_read
                rra
                ld      a,79
                jr      nc,init_clock_width
                ld      a,31
init_clock_width:
                cp      b
                jr      c,init_clock_set
                ld      a,2
                call    clock_byte
                ld      b,a
                jr      init_clock_adjust
init_clock_set:
                ld      hl,clock_defaults
                ld      bc,13*256 + RTC_DATA
init_clock_lp:
                ld      a,b
                dec     a
                out     (RTC_ADDR),a
                outi                    ; B := B - 1
                jr      nz,init_clock_lp
                ld      a,13
                out     (RTC_ADDR),a
                ld      b,a
                ld      a,8+3           ; block 3
                out     (RTC_DATA),a
init_clock_clr:
                ld      a,b
                dec     a
                out     (RTC_ADDR),a
                xor     a
                out     (RTC_DATA),a
                djnz    init_clock_clr
init_clock_adjust:                      ; B = Y and X, 0 with the defaults
                ld      c,18
                jp      wrtvdp

; A = the byte in registers A (high half) and A - 1. Changes: BC
clock_byte:
                ld      c,a
                call    clock_read
                rlca
                rlca
                rlca
                rlca
                ld      b,a
                ld      a,c
                dec     a
                call    clock_read
                or      b
                ret

clock_read:
                out     (RTC_ADDR),a
                in      a,(RTC_DATA)
                and     15
                ret

; Registers 12-0: one more, title colour, beep, switches (key line and click
; on), border, background, foreground, width (high, low), mode, adjust Y and X,
; the ID.
clock_defaults:
        IF LOCALE_CHSET = LOCAL_CHSET_JP
                db      0,0,0,3,7,4,15,1,13,1,0,0,10    ; SCREEN 1, width 29
        ELSE
                db      2,0,1,3,4,4,15,2,5,0,0,0,10     ; SCREEN 0, width 37
        ENDIF
        ENDIF
;
; This routine is called just after displaying the logo.
; This fixes the Mirai sprite garbage bug.
;
        IF VDP != TMS99X8
vram_clear:     xor     a
                out     (VDP_ADDR),a
                or      $40
                out     (VDP_ADDR),a

                ld      bc,$4000
vram_clear_lp:  xor     a
                out     (VDP_DATA),a
                dec     bc
                ld      a,b
                or      c
                jr      nz,vram_clear_lp
                ret
        ENDIF

                include "slot.asm"
                include "inlin.asm"      ; behind the font: room for the line editor
        IF MODEL_MSX = MODEL_MSXTR
                include "turbor.asm"     ; behind the font: the turbo R's calls
        ELSE
                include "tape.asm"       ; behind the font: the cassette routines
        ENDIF
                include "player.asm"     ; behind the font: the music player

;---------------------------------
; system messages
;---------------------------------

str_proginfo:
                ;       [01234567890123456789012345678]
                ;db     "C-BIOS 1.23   cbios.github.io"
                include "../derived/asm/version.asm"
                db      $0D,$0A
                include "locale.asm"
                db      $0D,$0A,$0D,$0A,$00
str_proginfo_length:    equ     $ - str_proginfo

str_slot:
                ;       [01234567890123456789012345678]
                db      "Init ROM in slot: ",$00

str_basic:
                ;       [01234567890123456789012345678]
                db      "Cannot execute a BASIC ROM.",$0D,$0A,$00

;-------------------------------------
; error messages
str_error_prompt:
                db      "ERROR:",$00

str_memory_err:
                db      "MEMORY NOT FOUND.",$00

str_syntax_error:
                db      "SYNTAX.",$00

str_nocart:
                ;       [01234567890123456789012345678]
                db      $0D,$0A,$0D,$0A
                db      "No cartridge found.",$0D,$0A
                db      $0D,$0A
                db      "This version of C-BIOS only",$0D,$0A
                db      "starts cartridges",$00
str_disks:
                db      " and disks",$00
str_restart:
                db      ".",$0D,$0A
                db      "Please restart your MSX",$0D,$0A
                db      "(emulator) with one inserted.",$00

;-------------------------------------
; scan code tables
        IF LOCALE_KBD = LOCAL_KBD_US
                        include "scancodes_us.asm"
        ENDIF
        IF LOCALE_KBD = LOCAL_KBD_UK
                        include "scancodes_uk.asm"
        ENDIF
        IF LOCALE_KBD = LOCAL_KBD_FR
                        include "scancodes_fr.asm"
        ENDIF
        IF LOCALE_KBD = LOCAL_KBD_DE
                        include "scancodes_de.asm"
        ENDIF
        IF LOCALE_KBD = LOCAL_KBD_JP
                        include "scancodes_jp.asm"
        ENDIF
; the last rows are not locale specific
scode_tbl_otherkeys:
                db      $00,$00,$00,$00,$00,$00,$00,$00 ;06
                db      $00,$00,$1B,$09,$03,$08,$18,$0D ;07: SELECT is $18
                db      $20,$0B,$12,$7F,$1D,$1E,$1F,$1C ;08
                db      "*+/01234"                      ;09
                db      "56789-,."                      ;0a

;-------------------------------------
vdp_bios:
                db      $00,$80,$70,$81,$00,$82,$01,$84
                db      $F5,$87,$00,$40

                include "statements.asm"

; FM Music Macro is calling the routine(seems to display message).
; in : HL(an address of string with null termination)
                ds      $6678 - $
                call    prn_text ; as a substitution


; ????
                ds      $77CD - $
                ret

; Note: Below are a bunch of routines which do not adhere to any API that
;       I know of. They are called directly by the NMS8250 disk ROM.
;       For comparing the behaviour of the C-BIOS disk ROM which is under
;       development with the known working NMS8250 disk ROM it is useful
;       to be able to run either disk ROM in a C-BIOS machine. Therefore we
;       have stubs for the routines that the NMS8250 disk ROM may call.

; NMS8250 disk ROM can call to this address.
                ds      $7D17 - $
                push    hl
                push    af
                ld      hl,unk7D17_text
                call    print_debug
                pop     af
                pop     hl
                ret
unk7D17_text:   db      "unknown@7D17",0

; A disk ROM calls the routine at the address in this word: it sets up
; the start-up screen before MSX-DOS starts.
                ds      $7D2F - $
        IF VDP != TMS99X8
                dw      call_sdfscr
        ELSE
          IF LOCALE_BASIC = LOCAL_BASIC_JP
                dw      init32
          ELSE
                dw      initxt
          ENDIF
        ENDIF

; NMS8250 disk ROM can call to this address.
                ds      $7D31 - $
; Restore screen parameters from RTC and print welcome message.
        IF VDP != TMS99X8
                ld      ix,$0189        ; SETSCR
                call    extrom
                ; Print BASIC copyright message.
        ENDIF
                ret

        IF VDP != TMS99X8

; NMS8250 disk ROM calls to this address.
; Restore screen parameters from RTC.
call_sdfscr:
                ld      ix,$0185        ; SDFSCR
                jp      extrom
        ENDIF

; NMS8250 disk ROM can call to this address.
                ds      $7E14 - $
                push    hl
                push    af
                ld      hl,unk7E14_text
                call    print_debug
                pop     af
                pop     hl
                ret
unk7E14_text:   db      "unknown@7E14",0

; FM Music Macro is calling this unknown routine.
                ds      $7E6B - $
                ret

        IF MODEL_MSX = MODEL_MSXTR
; The part of slot0_access that runs while page 0 is another subslot's.
slot0_page1:
                ld      a,c
                xor     d
                and     $F0
                xor     d               ; A = the saved SSL, but pages 0 and 1
                bit     4,d
                ld      (SSL_REGS),a
                jr      nz,slot0_write
                ld      e,(hl)
slot0_write:
                jr      z,slot0_done
                ld      (hl),e
slot0_done:
                and     $F0
                ld      (SSL_REGS),a
                jp      slot0_end
        ENDIF

                ds      $8000 - $

; vim:ts=8:expandtab:filetype=z8a:syntax=z8a:
