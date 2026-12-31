; C-BIOS MSX-MUSIC ROM: the FM BIOS
;
; Copyright (c) 2004 Albert Beevendorp.  All rights reserved.
; Copyright (c) 2004 BouKiCHi.  All rights reserved.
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

; The FM BIOS of MSX-MUSIC: calls for the FM sound chip YM2413 (OPLL) and a
; player for music data, as described in the MSX Datapack, volume 2, chapter
; 3.3. The 64 voices are C-BIOS's own.

                org     $4000

                db      "AB"
                dw      0               ; init
                dw      call_statement
                dw      0               ; device
                dw      0               ; basic text
                dw      0,0,0

                ds      8,0
        IF CARTRIDGE
                ; Programs know an FM-PAC by this name. They then turn its
                ; ports on themselves, or call INIOPL.
                db      "PAC2OPLL"
        ELSE
                db      "APRLOPLL"
        ENDIF

                include "systemvars.asm"
                include "hooks.asm"

OPLL_REG:       equ     $7C
OPLL_DATA:      equ     $7D
FMPAC_PORTS:    equ     $7FF6           ; the cartridge: bit 0 turns the two
                                        ; ports on, a reset turns them off

; The work area the program gives (at most 160 bytes). IX points to it.
MW_PLAYING:     equ     0               ; $FF: a tune plays
MW_TIMES:       equ     1               ; how often still, 0 = for ever
MW_TUNE:        equ     2               ; the tune's address
MW_RHYTHM:      equ     4               ; not 0: six melody parts and the drums
MW_STOPPED:     equ     6               ; 1 after MSTOP
MW_LIVE:        equ     7               ; parts that have not ended
MW_PARTS:       equ     8               ; ten parts: channel 0 to 8, the drums
MW_REGS:        equ     MW_PARTS + 10 * 8 ; the chip's registers $00-$38
MW_SIZE:        equ     MW_REGS + $39

; A part. IY points to it.
MP_PTR:         equ     0               ; the next byte of its data; < $100: ended
MP_LEN:         equ     2               ; frames to the next note
MP_GATE:        equ     4               ; frames to the end of the sound, 0 = none
MP_Q:           equ     6               ; eighths of a note that sound; 0 = all
MP_LEGATO:      equ     7               ; not 0: notes run into each other

;--------------------------------
                ds      $4110 - $
                jp      wrtopl
                jp      iniopl
                jp      mstart
                jp      mstop
                jp      rddata
                jp      opldrv
                jp      tstbgm
; A game that wants a table inside the FM BIOS looks at $4128: under $80, the next two bytes are its address. Ours has no such
; table to offer.
                ds      $412B - $, $FF

;--------------------------------
; $4122 TSTBGM
; Function : tells if a tune plays
; Output   : A - 0 if not
; Registers: AF
tstbgm:
                push    hl
                push    de
                push    ix
                call    work_area
                jr      z,tstbgm_end
                ld      a,(ix + MW_PLAYING)
tstbgm_end:
                pop     ix
                pop     de
                pop     hl
                or      a
                ret

;--------------------------------
; $4113 INIOPL
; Function : takes a work area and resets the FM chip
; Input    : HL - the work area, an even address of 160 bytes
; Registers: all; interrupts are on afterwards
iniopl:
                di
                push    hl
        IF CARTRIDGE
                ld      hl,FMPAC_PORTS
                set     0,(hl)
        ENDIF
                call    work_cell
                pop     de
                ld      (hl),e
                inc     hl
                ld      (hl),d
                push    de
                pop     ix
                ex      de,hl
                ld      bc,MW_SIZE - 1
                call    clear
                xor     a
                call    voice_rom
                ld      a,$0E
                ld      e,0
                call    wrtopl
                inc     a
                call    wrtopl
                ld      bc,$0910        ; nine registers from $10
                ld      e,$20
                call    ini_nine
                ld      bc,$0920
                ld      e,$07
                call    ini_nine
                ld      bc,$0930
                ld      e,$B3
                call    ini_nine
                ei
                ret
ini_nine:
                ld      a,c
                call    opl_put
                inc     c
                djnz    ini_nine
                ret

; Clears BC + 1 bytes from HL.
clear:
                ld      d,h
                ld      e,l
                inc     de
                ld      (hl),0
                ldir
                ret

;--------------------------------
; $4116 MSTART
; Function : starts a tune; OPLDRV plays it
; Input    : HL - the tune
;            A  - how often, 0 = for ever
; Registers: all; interrupts are on afterwards
mstart:
                di
                push    af
                push    hl
                call    work_area
                pop     hl
                pop     bc
                jr      z,mstart_end
                ld      (ix + MW_TIMES),b
                ld      (ix + MW_TUNE),l
                ld      (ix + MW_TUNE + 1),h
                ld      (ix + MW_PLAYING),$FF
                ld      a,(hl)          ; the size of the header:
                sub     $12             ; $12 nine parts, $0E the drums and six
                ld      (ix + MW_RHYTHM),a
                ld      e,a
                ld      a,$0E
                call    z,opl_put
                call    tune_begin
mstart_end:
                ei
                ret

; The tune from its beginning. The volumes and voices stay as they are.
tune_begin:
                push    ix
                pop     hl
                ld      bc,MW_STOPPED
                add     hl,bc
                ld      c,MW_REGS - MW_STOPPED - 1
                call    clear
                ld      l,(ix + MW_TUNE)
                ld      h,(ix + MW_TUNE + 1)
                call    channels
                jr      z,tune_parts
                push    hl
                ld      hl,drum_regs
                ld      b,10
tune_drums:
                ld      a,(hl)
                inc     hl
                ld      e,(hl)
                inc     hl
                call    opl_put
                djnz    tune_drums
                pop     hl
                ld      c,9             ; the drums' part comes first
                call    tune_part
                ld      c,5
tune_parts:
                call    tune_part
                dec     c
                jp      p,tune_parts
                                        ; and on into keys_off

; Ends the sound of every melody channel; MSTOP leaves the sustain on.
keys_off:
                call    channels
keys_off_lp:
                call    opl_key
                and     $2F
                bit     0,(ix + MW_STOPPED)
                jr      nz,keys_off_put
                and     $0F
keys_off_put:
                call    opl_again
                dec     c
                jp      p,keys_off_lp
                ret

; C = the highest melody channel. NZ if there are drums.
channels:
                ld      c,8
                ld      a,(ix + MW_RHYTHM)
                or      a
                ret     z
                ld      c,5
                ret

; Part C begins at the place that (HL) gives in the tune. Out: HL past it.
tune_part:
                call    part_iy
                inc     (ix + MW_LIVE)
                ld      e,(hl)
                inc     hl
                ld      d,(hl)
                inc     hl
                push    hl
                ld      l,(ix + MW_TUNE)
                ld      h,(ix + MW_TUNE + 1)
                add     hl,de
                ld      (iy + MP_PTR),l
                ld      (iy + MP_PTR + 1),h
                ld      (iy + MP_LEN),1 ; due at the first call
                pop     hl
                ret

; IY = part C. Changes AF and DE.
part_iy:
                ld      a,c
                add     a,a
                add     a,a
                add     a,a
                add     a,MW_PARTS
                ld      e,a
                ld      d,0
                push    ix
                pop     iy
                add     iy,de
                ret

; The registers that turn channels 6 to 8 into five drums.
drum_regs:
                db      $0E,$20, $16,$20, $17,$50, $18,$C0
                db      $26,$05, $27,$05, $28,$01
                db      $36,$03, $37,$33, $38,$33

;--------------------------------
; $4119 MSTOP
; Function : ends the sound. TSTBGM still says a tune plays that had not ended
; Registers: all; interrupts are on afterwards
mstop:
                di
                call    work_area
                jr      z,mstop_end
                ld      (ix + MW_STOPPED),1
                call    channels
                ld      a,$0E
                ld      e,$20
                call    nz,opl_put
                call    keys_off
mstop_end:
                ei
                ret

;--------------------------------
; $411C RDDATA
; Function : reads one of the 64 voices
; Input    : A  - its number
;            HL - where its 8 bytes go
; Registers: F
rddata:
                push    bc
                push    de
                push    hl
                push    af
                push    hl
                call    voice_addr
                pop     de
                ld      bc,8
                ldir
                pop     af
                pop     hl
                pop     de
                pop     bc
                ret

; HL = voice A. Changes AF and DE.
voice_addr:
                and     $3F
                ld      l,a
                ld      h,0
                add     hl,hl
                add     hl,hl
                add     hl,hl
                ld      de,voices
                add     hl,de
                ret

; Voice A becomes the chip's free voice. Changes AF, DE and HL.
voice_rom:
                call    voice_addr
                ld      de,7
                add     hl,de
                ld      a,e
voice_rom_lp:
                ld      e,(hl)
                call    wrtopl
                dec     hl
                dec     a
                jp      p,voice_rom_lp
                ret

;--------------------------------
; $411F OPLDRV
; Function : plays on by one frame; for H.TIMI
; Registers: none
opldrv:
                push    af
                push    bc
                push    de
                push    hl
                push    ix
                push    iy
                call    work_area
                jr      z,opldrv_end
                ld      a,(ix + MW_PLAYING)
                or      a
                jr      z,opldrv_end
                call    frame
                ld      a,(ix + MW_LIVE)
                or      a
                jr      nz,opldrv_end
                                        ; every part has ended
                or      (ix + MW_TIMES)
                jr      z,opldrv_again
                dec     (ix + MW_TIMES)
                jr      nz,opldrv_again
                ld      (ix + MW_PLAYING),0
                jr      opldrv_end
opldrv_again:
                call    tune_begin
                call    frame
opldrv_end:
                pop     iy
                pop     ix
                pop     hl
                pop     de
                pop     bc
                pop     af
                ret

; One frame of every part: the drums, then the channels from the highest down.
frame:
                call    channels
                jr      z,frame_lp
                ld      c,9
                call    drums
                ld      c,5
frame_lp:
                call    channel
                dec     c
                jp      p,frame_lp
                ret

; Z if the part has ended or its next note is not due. Else HL = its data.
part_due:
                ld      a,(iy + MP_PTR + 1)
                or      a
                ret     z
                ld      a,(ix + MW_STOPPED)
                dec     a
                ret     z
                ld      l,(iy + MP_LEN)
                ld      h,(iy + MP_LEN + 1)
                dec     hl
                ld      (iy + MP_LEN),l
                ld      (iy + MP_LEN + 1),h
                ld      a,h
                or      l
                cp      1
                sbc     a,a             ; NZ if HL = 0
                ld      l,(iy + MP_PTR)
                ld      h,(iy + MP_PTR + 1)
                ret

; The part's data ends.
part_end:
                ld      (iy + MP_PTR + 1),0
                dec     (ix + MW_LIVE)
                ret

; Reads a length at HL: DE and MP_LEN = the length, MP_PTR = past it.
; A byte of 255 adds the next one. Changes AF and HL.
part_length:
                ld      de,0
part_length_lp:
                ld      a,(hl)
                add     a,e
                ld      e,a
                jr      nc,part_length_nc
                inc     d
part_length_nc:
                ld      a,(hl)
                inc     hl
                inc     a
                jr      z,part_length_lp
                ld      (iy + MP_LEN),e
                ld      (iy + MP_LEN + 1),d
                ld      (iy + MP_PTR),l
                ld      (iy + MP_PTR + 1),h
                ret

;--------------------------------
; Channel C.
channel:
                call    part_iy
                ld      l,(iy + MP_GATE)
                ld      h,(iy + MP_GATE + 1)
                ld      a,h
                or      l
                jr      z,channel_data
                dec     hl
                ld      (iy + MP_GATE),l
                ld      (iy + MP_GATE + 1),h
                ld      a,h
                or      l
                or      (iy + MP_LEGATO)
                jr      nz,channel_data
                call    opl_key         ; the sound ends
                and     $EF
                call    opl_again
channel_data:
                call    part_due
                ret     z
channel_lp:
                ld      a,(hl)
                inc     hl
                cp      $60
                jr      c,channel_note
                cp      $FF
                jr      z,part_end
                cp      $87
                jr      nc,channel_lp   ; not used
                sub     $80
                jr      nc,channel_code
                                        ; $60 the volume, $70 the voice
                ld      b,a             ; $E0-$EF, $F0-$FF
                and     $10
                add     a,a
                add     a,a
                add     a,a
                add     a,c
                add     a,$30
                ld      d,a
                ld      a,b
                call    opl_half
                jr      channel_lp

channel_code:
                cp      2
                jr      nc,channel_code2
                push    hl              ; $80 sustain, $81 no sustain
                dec     a
                ld      b,a
                call    opl_key
                xor     b
                and     $DF
                xor     b               ; bit 5 of B, the others stay
                call    opl_again
                pop     hl
                jr      channel_lp

channel_code2:
                sub     4
                cp      2
                jr      c,channel_leg   ; $84 legato off, $85 on
                ld      b,a
                ld      a,(hl)          ; the others have a byte behind them
                inc     hl
                inc     b
                jr      z,channel_own
                inc     b
                jr      z,channel_rom
                and     7               ; $86 the sounding part of a note
                ld      (iy + MP_Q),a
                jr      channel_lp
channel_leg:
                ld      (iy + MP_LEGATO),a
                jr      channel_lp
channel_rom:                            ; $82 a voice from ROM
                push    hl
                call    voice_rom
                pop     hl
                jr      channel_lp
channel_own:                            ; $83 a voice at an address
                push    hl
                ld      h,(hl)
                ld      l,a
                xor     a
channel_own_lp:
                ld      e,(hl)
                call    wrtopl
                inc     hl
                inc     a
                cp      8
                jr      nz,channel_own_lp
                pop     hl
                inc     hl
                jr      channel_lp

; A = the note, 0 a rest; the length follows.
channel_note:
                ld      b,a
                call    part_length
                ld      a,b
                ld      h,a             ; no end of sound after a rest
                ld      l,a
                or      a
                jr      z,channel_gate
                ld      h,d
                ld      l,e
                ld      a,(iy + MP_Q)
                or      a
                jr      z,channel_gate
                                        ; HL = the length * Q / 8, at least 1
                ld      hl,0
channel_mul:
                add     hl,de
                dec     a
                jr      nz,channel_mul
                ld      a,3
channel_div:
                srl     h
                rr      l
                dec     a
                jr      nz,channel_div
                ld      a,h
                or      l
                jr      nz,channel_gate
                inc     l
channel_gate:
                ld      (iy + MP_GATE),l
                ld      (iy + MP_GATE + 1),h
                ld      a,b
                or      a
                ret     z
                dec     a
                ld      b,-2
channel_octave:
                inc     b
                inc     b               ; the octave * 2
                sub     12
                jr      nc,channel_octave
                add     a,12
                ld      e,a
                ld      d,0
                ld      hl,pitches
                add     hl,de
                ld      e,(hl)
                cp      7               ; from G on the pitch is over 255
                ccf
                ld      a,$10
                adc     a,b
                ld      b,a             ; key on, the octave, the pitch's bit 8
                ld      a,c
                add     a,$10
                call    opl_put
                call    opl_key
                and     $20
                or      b
                                        ; and on into opl_again

; Writes A to the register opl_get read. Out: A = the register. Changes E.
opl_again:
                ld      (hl),a
                ld      e,a
                ld      a,d
                                        ; and on into wrtopl

;--------------------------------
; $4110 WRTOPL
; Function : writes a register of the FM chip
; Input    : A - the register
;            E - the value
; Registers: none
wrtopl:
                push    af
                out     (OPLL_REG),a    ; the chip needs 12 clock cycles
        IF TURBO_R = YES
                ld      a,2
                call    opl_wait
        ENDIF
                ld      a,e
                out     (OPLL_DATA),a   ; and here 84
        IF TURBO_R = YES
                ld      a,7
                call    opl_wait
        ELSE
                ex      (sp),hl
                ex      (sp),hl
                ex      (sp),hl
                ex      (sp),hl
        ENDIF
                pop     af
                ret

; Channel C's key, octave and sustain register, as opl_get.
opl_key:
                ld      a,c
                add     a,$20
; Register A as last written. Out: A = its value, HL = its place, D = the register.
opl_get:
                ld      d,a
                add     a,MW_REGS
                push    ix
                pop     hl
                add     a,l
                ld      l,a
                jr      nc,opl_get_nc
                inc     h
opl_get_nc:
                ld      a,(hl)
                ret

; Writes E to register A and remembers it. Changes F.
opl_put:
                push    hl
                push    de
                call    opl_get
                ld      a,e
                call    opl_again
                pop     de
                pop     hl
                ret

; Writes the low four bits of A to a half of register D, the high one if D has
; bit 7 set. Changes AF and DE.
opl_half:
                push    hl
                push    bc
                ld      b,$0F
                bit     7,d
                jr      z,opl_half_low
                add     a,a
                add     a,a
                add     a,a
                add     a,a
                ld      b,$F0
                res     7,d
opl_half_low:
                ld      e,a
                ld      a,d
                call    opl_get
                xor     e
                and     b
                xor     (hl)
                call    opl_again
                pop     bc
                pop     hl
                ret

;--------------------------------
; The drums, part C: a byte of $80 up sets the volume of the drums its low five
; bits name, any other one strikes them. $FF ends.
drums:
                call    part_iy
                call    part_due
                ret     z
drums_lp:
                ld      a,(hl)
                inc     hl
                cp      $FF
                jp      z,part_end
                ld      b,a
                or      a
                jp      m,drums_volume
                call    part_length
                ld      a,$0E
                call    opl_get
                ld      a,b
                xor     $1F
                and     (hl)
                call    opl_again       ; the drums that strike again go off first
                ld      a,(hl)
                or      b
                jr      opl_again
drums_volume:
                and     $1F
                ld      b,a
                ld      c,(hl)
                inc     hl
                push    hl
                ld      hl,drum_volumes
drums_volume_lp:
                ld      d,(hl)
                inc     hl
                ld      a,c
                srl     b
                call    c,opl_half
                inc     b
                dec     b
                jr      nz,drums_volume_lp
                pop     hl
                jr      drums_lp
drum_volumes:                           ; hi-hat, cymbal, tom, snare, bass drum
                db      $37 + $80, $38, $38 + $80, $37, $36

;--------------------------------
; HL = the word in SLTWRK for this ROM's slot, page 1. Changes AF and DE.
work_cell:
                in      a,(PSL_STAT)
                and     $0C
                ld      e,a             ; the primary slot * 4
                rrca
                rrca
                add     a,EXPTBL & $FF
                ld      l,a
                ld      h,EXPTBL / 256
                ld      a,(hl)
                add     a,a
                sbc     a,a             ; $FF if expanded
                inc     l
                inc     l
                inc     l
                inc     l               ; SLTTBL
                and     (hl)
                and     $0C             ; the secondary slot * 4
                ld      d,a
                ld      a,e
                add     a,a
                add     a,a
                add     a,d
                add     a,a             ; 32 bytes for a primary slot, 8 for a secondary
                add     a,(SLTWRK + 2) & $FF
                ld      l,a
                ld      h,SLTWRK / 256
                ret

; IX = the work area. Z if INIOPL has not given one. Changes AF, DE and HL.
work_area:
                call    work_cell
                ld      e,(hl)
                inc     hl
                ld      d,(hl)
                push    de
                pop     ix
                ld      a,d
                or      a
                ret

;--------------------------------
; The low bytes of an octave's pitches, C to B; from G on add 256.
pitches:
                db      $AB,$B5,$C0,$CC,$D8,$E5,$F2,$01,$10,$20,$31,$43

        IF TURBO_R = YES
; Waits more than A - 1 times 14 clock cycles, on either CPU: the R800 is too
; fast to count instructions. Changes AF.
opl_wait:
                push    bc
                ld      c,a
                in      a,(SYSTIMER)
                ld      b,a
opl_wait_lp:
                in      a,(SYSTIMER)
                sub     b
                cp      c
                jr      c,opl_wait_lp
                pop     bc
                ret
        ENDIF

; The voices, as the chip's registers 0 to 7 have them.
voices:
                db      $11,$11,$5B,$04,$F2,$F3,$33,$35 ;  0 piano
                db      $11,$10,$5E,$05,$F3,$F3,$33,$35 ;  1 piano, brighter
                db      $61,$61,$1C,$0E,$82,$71,$25,$16 ;  2 violin
                db      $61,$61,$26,$02,$93,$82,$24,$17 ;  3 flute
                db      $22,$61,$1E,$00,$B2,$91,$15,$17 ;  4 clarinet
                db      $23,$61,$1A,$12,$B2,$91,$15,$17 ;  5 oboe
                db      $21,$61,$16,$07,$83,$91,$15,$17 ;  6 trumpet
                db      $22,$21,$20,$03,$D0,$C0,$07,$06 ;  7 pipe organ
                db      $17,$11,$18,$00,$F9,$F7,$46,$46 ;  8 xylophone
                db      $24,$22,$1E,$02,$F0,$E0,$08,$08 ;  9 organ
                db      $13,$11,$58,$05,$F5,$E4,$33,$35 ; 10 guitar
                db      $1F,$13,$5A,$04,$F6,$F4,$33,$34 ; 11 dulcimer
                db      $1E,$11,$62,$01,$F6,$F3,$34,$25 ; 12 electric piano
                db      $1C,$13,$14,$0D,$F4,$F4,$23,$36 ; 13 clavichord
                db      $13,$11,$10,$1C,$F3,$F4,$23,$36 ; 14 harpsichord
                db      $13,$11,$12,$1B,$F3,$F4,$23,$36 ; 15 harpsichord, thin
                db      $84,$81,$28,$00,$F5,$F3,$33,$24 ; 16 vibraphone
                db      $12,$11,$16,$0E,$F6,$F5,$34,$34 ; 17 koto
                db      $00,$00,$0E,$03,$F7,$E6,$35,$46 ; 18 big drum
                db      $60,$E0,$0A,$17,$80,$90,$04,$06 ; 19 engine
                db      $E5,$E2,$1C,$02,$60,$70,$04,$05 ; 20 saucer
                db      $03,$01,$1C,$00,$F3,$E3,$23,$33 ; 21 synth bell
                db      $03,$01,$1E,$00,$F2,$F3,$22,$32 ; 22 chime
                db      $01,$01,$12,$06,$F5,$F4,$34,$26 ; 23 synth bass
                db      $21,$61,$12,$1D,$C3,$C2,$24,$16 ; 24 synthesizer
                db      $02,$01,$10,$05,$F8,$F7,$46,$46 ; 25 synth percussion
                db      $01,$01,$0C,$17,$F9,$F8,$37,$47 ; 26 synth rhythm
                db      $0C,$06,$14,$04,$F7,$F6,$36,$46 ; 27 tuned drum
                db      $15,$13,$0E,$03,$F6,$F8,$27,$47 ; 28 cowbell
                db      $0F,$0C,$00,$17,$F9,$FB,$19,$59 ; 29 closed hi-hat
                db      $0B,$01,$00,$07,$F6,$F8,$18,$48 ; 30 snare drum
                db      $00,$00,$08,$05,$F8,$F7,$27,$37 ; 31 bass drum
                db      $11,$11,$64,$03,$E2,$D3,$33,$35 ; 32 piano, soft
                db      $17,$11,$64,$03,$F5,$F3,$34,$25 ; 33 electric piano 2
                db      $1A,$13,$5C,$03,$F5,$F4,$33,$34 ; 34 dulcimer 2
                db      $21,$21,$14,$06,$72,$81,$15,$17 ; 35 brass
                db      $61,$60,$2A,$01,$82,$71,$24,$17 ; 36 flute, low
                db      $12,$10,$16,$1C,$F5,$F4,$23,$36 ; 37 clavichord 2
                db      $10,$10,$12,$0E,$F4,$F4,$23,$36 ; 38 clavichord 3
                db      $1C,$13,$1A,$15,$F6,$F5,$34,$34 ; 39 koto 2
                db      $20,$21,$1A,$0A,$C0,$B0,$07,$05 ; 40 pipe organ 2
                db      $13,$13,$22,$04,$F3,$E3,$24,$25 ; 41 tine piano, left
                db      $1F,$13,$28,$00,$F7,$E3,$34,$25 ; 42 tine piano, right
                db      $60,$60,$18,$15,$62,$61,$14,$05 ; 43 orchestra, left
                db      $E2,$61,$1C,$05,$62,$61,$14,$05 ; 44 orchestra, right
                db      $60,$60,$14,$1E,$91,$81,$15,$16 ; 45 synth violin
                db      $24,$22,$18,$0C,$E0,$D0,$08,$08 ; 46 synth organ
                db      $22,$62,$10,$17,$A3,$A2,$25,$17 ; 47 synth brass
                db      $21,$20,$1E,$04,$92,$81,$15,$16 ; 48 tube
                db      $19,$13,$12,$1E,$F7,$F6,$34,$45 ; 49 shamisen
                db      $A6,$E2,$20,$01,$92,$82,$23,$23 ; 50 magic
                db      $21,$21,$0C,$07,$54,$91,$34,$16 ; 51 wah
                db      $60,$E1,$1A,$05,$71,$71,$14,$14 ; 52 wandering
                db      $21,$21,$08,$1F,$E1,$E1,$15,$17 ; 53 hard guitar
                db      $23,$20,$06,$1F,$D0,$D0,$06,$07 ; 54 machine
                db      $E3,$E0,$06,$1F,$D0,$D0,$06,$07 ; 55 machine, shaking
                db      $43,$42,$14,$04,$C6,$E5,$35,$36 ; 56 comic
                db      $48,$43,$0E,$06,$A7,$D6,$26,$36 ; 57 comic effect
                db      $4C,$04,$06,$07,$F4,$F5,$25,$35 ; 58 laser
                db      $2F,$2E,$00,$1F,$F0,$F0,$08,$08 ; 59 noise
                db      $8C,$06,$1E,$01,$F4,$F4,$33,$33 ; 60 star
                db      $CE,$87,$22,$00,$F3,$F3,$32,$32 ; 61 star 2
                db      $E1,$60,$04,$1F,$90,$A0,$05,$06 ; 62 engine 2
                db      $00,$00,$3F,$00,$00,$00,$FF,$FF ; 63 silence

                include "romcall.asm"
                include "fmbasic.asm"
        IF TURBO_R = YES
                include "pcmcall.asm"
        ENDIF

; The CALL statements, for call_statement.
call_names:
                db      "MUSIC",0
                dw      fm_music
                db      "VOICE",0
                dw      fm_voice
                db      "VOICE COPY",0
                dw      fm_voice_copy
                db      "VOICECOPY",0
                dw      fm_voice_copy
                db      "PITCH",0
                dw      fm_pitch
                db      "TEMPER",0
                dw      fm_temper
                db      "TRANSPOSE",0
                dw      fm_transpose
                db      "BGM",0
                dw      fm_bgm
                db      "STOPM",0
                dw      fm_stopm
                db      "PLAY",0
                dw      fm_playing
                db      "AUDREG",0
                dw      fm_audreg
        IF TURBO_R = YES
                db      "PAUSE",0
                dw      pcm_pause
                db      "PCMPLAY",0
                dw      pcm_play
                db      "PCMREC",0
                dw      pcm_rec
        ENDIF
                db      0

                ds      $8000 - $,$FF
