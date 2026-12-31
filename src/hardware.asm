; C-BIOS hardware related declarations
;
; Copyright (c) 2002-2005 BouKiCHi.  All rights reserved.
; Copyright (c) 2003 Reikan.  All rights reserved.
; Copyright (c) 2004-2005 Maarten ter Huurne.  All rights reserved.
; Copyright (c) 2004 Manuel Bilderbeek.  All rights reserved.
; Copyright (c) 2004-2006 Albert Beevendorp.  All rights reserved.
; Copyright (c) 2004-2005 Joost Yervante Damad.  All rights reserved.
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

;---------------------------------------------------
; I/O ports

DBG_CTRL:       equ     $2E             ; openMSX debugdevice control (mode)
DBG_DATA:       equ     $2F             ; openMSX debugdevice data

PRN_STAT:       equ     $90             ; printer status
PRN_DATA:       equ     $91             ; printer data

VDP_DATA:       equ     $98             ; VDP data port (VRAM read/write)
VDP_ADDR:       equ     $99             ; VDP address (write only)
VDP_STAT:       equ     $99             ; VDP status (read only)
VDP_PALT:       equ     $9A             ; VDP palette latch (write only)
VDP_REGS:       equ     $9B             ; VDP register access (write only)

PSG_REGS:       equ     $A0             ; PSG register write port
PSG_DATA:       equ     $A1             ; PSG value write port
PSG_STAT:       equ     $A2             ; PSG value read port

PSL_STAT:       equ     $A8             ; slot status
KBD_STAT:       equ     $A9             ; keyboard status
GIO_REGS:       equ     $AA             ; General IO Register
PPI_REGS:       equ     $AB             ; PPI register

RTC_ADDR:       equ     $B4             ; RTC address
RTC_DATA:       equ     $B5             ; RTC data

SYSFLAGS:       equ     $F4             ; MSX2+ System flags,
                                        ; preserved after reset
                                        ; bit 5: CPU boot mode (1=R800);
                                        ;        a turbo R keeps a 1
                                        ; bit 7: Boot method
                                        ;        (1=soft boot, no logo)

S1990_REG:      equ     $E4             ; turbo R: the S1990's register number
S1990_DATA:     equ     $E5             ; turbo R: that register
SYSTIMER:       equ     $E6             ; turbo R: counts up every 3.911 us
; The turbo R's PCM. PCM_DATA is the D/A converter, $80 for silence. PCM_CTRL:
; bits 1-0: sound out; bit 2: filter; bit 3: input on; bit 4: hold the input;
; reading bit 7: the input is at or above the D/A converter's level.
PCM_DATA:       equ     $A4
PCM_CTRL:       equ     $A5
PCM_PLAYS:      equ     $03             ; PCM_CTRL while it plays or rests
; C-BIOS's own entries at the end of the turbo R's sub-ROM: the main ROM's
; PCMPLY and PCMREC go on there.
SUB_START:      equ     $3FF1   ; start_msx2
SUB_MEMDEV:     equ     $3FF4   ; BASIC's: mem_device, basic_ramdisk.asm
SUB_ERRTEXT:    equ     $3FF7   ; BASIC's: mem_error_text, basic_ramdisk.asm
SUB_PCMPLY:     equ     $3FFA
SUB_PCMREC:     equ     $3FFD
                                        ; (14 clock cycles at 3.58 MHz)

MIDI_STAT:      equ     $E9             ; turbo R MSX-MIDI status
                                        ; bit 1: a byte is waiting
                                        ; bit 7: the timer has run out

MAP_REG1:       equ     $FC             ; memory mapper: bank in $0000-$3FFF
MAP_REG2:       equ     $FD             ; memory mapper: bank in $4000-$7FFF
MAP_REG3:       equ     $FE             ; memory mapper: bank in $8000-$BFFF
MAP_REG4:       equ     $FF             ; memory mapper: bank in $C000-$FFFF

;---------------------------------------------------
; memory mapped I/O

SSL_REGS:       equ     $FFFF           ; secondary slot select registers

;---------------------------------------------------
; Constants used to define which hardware the BIOS will run on.
; Used by the main_<model>.asm sources.

; VDP models:
TMS99X8:        equ     $9918
V9938:          equ     $9938
V9958:          equ     $9958

; MSX models:
MODEL_MSX1:     equ     0
MODEL_MSX2:     equ     1
MODEL_MSX2P:    equ     2
MODEL_MSXTR:    equ     3

MODEL_SUBROM:   equ     4

; Locales:
; -- ID byte 0
LOCAL_CHSET_JP  equ     $00
LOCAL_CHSET_US  equ     $01
LOCAL_CHSET_KO  equ     $02

; There are charsets which pretend to be INT, but are not... For now only BR:
LOCAL_CHSET_VAR_NONE equ  $00
LOCAL_CHSET_VAR_BR   equ  $01

LOCAL_DATE_YMD  equ     $00
LOCAL_DATE_MDY  equ     $10
LOCAL_DATE_DMY  equ     $20

LOCAL_INT_60HZ  equ     $00
LOCAL_INT_50HZ  equ     $80

; -- ID byte 1
LOCAL_KBD_JP    equ     $00
LOCAL_KBD_US    equ     $01
LOCAL_KBD_FR    equ     $02
LOCAL_KBD_UK    equ     $03
LOCAL_KBD_DE    equ     $04

LOCAL_BASIC_JP  equ     $00
LOCAL_BASIC_US  equ     $01


; BOOLEAN VALUES
YES:            equ     1
NO:             equ     0

; Where slot.asm stands, in the main ROM and in the sub-ROM of every generation but the MSX1
SLOT_PLACE:     equ     $2444
; In the main ROM of an MSX2 and MSX2+: EI and JP (IY)
MAIN_JP_IY:     equ     $0189

; vim:ts=8:expandtab:filetype=z8a:syntax=z8a:
